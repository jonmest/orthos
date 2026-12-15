open Model.Ir
open Rust_syntax
open Rust_payload

let outcome_enum (model : model) = model.domain ^ "Outcome"

(* The outcome of a step. Every variant carries the state, so a caller can always continue from
   [outcome.state()]; [Unhandled] is what is left for inputs no rule mentions. *)
let declaration (model : model) =
  let state = model.domain ^ "State" and cmd = model.domain ^ "Command" in
  let outcome = outcome_enum model in
  textf
    {|#[derive(Debug, Clone, PartialEq, Eq)]
pub enum %s {
    Transitioned { rule: &'static str, state: %s, commands: Vec<%s> },
    Rejected { rule: &'static str, reason: &'static str, state: %s },
    Ignored { rule: &'static str, reason: &'static str, state: %s },
    Unhandled { state: %s },
%s}

impl %s {
    /// The state after the step (unchanged unless it transitioned).
    pub fn state(&self) -> &%s {
        match self {
            %s::Transitioned { state, .. }
            | %s::Rejected { state, .. }
            | %s::Ignored { state, .. }
%s            | %s::Unhandled { state } => state,
        }
    }
}
|}
    outcome state cmd state state state
    (if has_fns model then
       Printf.sprintf "    ContractViolated { violation: ContractViolation, state: %s },\n" state
     else "")
    outcome state outcome outcome outcome
    (if has_fns model then
       Printf.sprintf "            | %s::ContractViolated { state, .. }\n" outcome
     else "")
    outcome

(* One arm of [to_audit_record]: the outcome's name, rule, reason, resulting state and commands *)
let audit_arm ~model ~pattern ~name ~rule ~reason ~commands =
  braces ~footer:"),"
    (Printf.sprintf "%s::%s => (" (outcome_enum model) pattern)
    (Layout.concat
       [
         Layout.linef "%s," (string_lit name);
         Layout.linef "%s," rule;
         Layout.linef "%s," reason;
         Layout.linef "%s.name()," (status_of ~model "state");
         Layout.linef "%s," commands;
       ])

let audit_arms (model : model) =
  let transitioned =
    audit_arm ~model
      ~pattern:
        (Printf.sprintf "Transitioned { rule, state, %s }"
           (if model.commands = [] then "commands: _" else "commands"))
      ~name:"transitioned" ~rule:"Some(*rule)" ~reason:"None"
      ~commands:
        (if model.commands = [] then "Vec::new()" else "commands.iter().map(|c| c.name()).collect()")
  in
  let without_commands ~pattern ~name ~rule ~reason =
    audit_arm ~model ~pattern ~name ~rule ~reason ~commands:"Vec::new()"
  in
  [
    transitioned;
    without_commands ~pattern:"Rejected { rule, reason, state }" ~name:"rejected"
      ~rule:"Some(*rule)" ~reason:"Some(*reason)";
    without_commands ~pattern:"Ignored { rule, reason, state }" ~name:"ignored" ~rule:"Some(*rule)"
      ~reason:"Some(*reason)";
    without_commands ~pattern:"Unhandled { state }" ~name:"unhandled" ~rule:"None" ~reason:"None";
  ]
  @
  if has_fns model then
    [
      without_commands ~pattern:"ContractViolated { state, .. }" ~name:"contract-violated"
        ~rule:"None" ~reason:"None";
    ]
  else []

let audit_record_type (model : model) =
  let audit = model.domain ^ "AuditRecord" in
  textf
    {|/// Pure structured audit record with OpenTelemetry-friendly fields.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct %s {
    pub domain: &'static str,
    pub version: i64,
    pub entity_id: String,
    pub event: &'static str,
    pub outcome: &'static str,
    pub rule_id: Option<&'static str>,
    pub reason: Option<&'static str>,
    pub from_state: &'static str,
    pub to_state: &'static str,
    pub commands: Vec<&'static str>,
}

impl %s {
    /// OpenTelemetry-compatible attribute pairs (`orthos.*`).
    pub fn otel_attributes(&self) -> Vec<(&'static str, String)> {
        let mut attrs = vec![
            ("orthos.domain", self.domain.to_string()),
            ("orthos.version", self.version.to_string()),
            ("orthos.entity_id", self.entity_id.clone()),
            ("orthos.event", self.event.to_string()),
            ("orthos.outcome", self.outcome.to_string()),
            ("orthos.from_state", self.from_state.to_string()),
            ("orthos.to_state", self.to_state.to_string()),
            ("orthos.commands", self.commands.join(",")),
        ];
        if let Some(rule_id) = self.rule_id {
            attrs.push(("orthos.rule_id", rule_id.to_string()));
        }
        if let Some(reason) = self.reason {
            attrs.push(("orthos.reason", reason.to_string()));
        }
        attrs
    }
}
|}
    audit audit

let to_audit_record (model : model) =
  let state = model.domain ^ "State" and event = model.domain ^ "Event" in
  let outcome = outcome_enum model and audit = model.domain ^ "AuditRecord" in
  let version = model.identity.version in
  let signature ~prefix =
    Layout.concat
      [
        Layout.line "pub fn to_audit_record(";
        Layout.indent
          (Layout.concat
             [
               Layout.linef "%sentity_id: &str," prefix;
               Layout.linef "%sfrom_state: &%s," prefix state;
               Layout.linef "event: &%s," event;
               Layout.linef "%soutcome: &%s," prefix outcome;
             ]);
        Layout.linef ") -> %s {" audit;
      ]
  in
  let record =
    braces (Printf.sprintf "%s {" audit)
      (Layout.concat
         [
           Layout.linef "domain: %s," (string_lit model.domain);
           Layout.linef "version: %d," version;
           Layout.line "entity_id: entity_id.to_string(),";
           Layout.line "event: event.name(),";
           Layout.line "outcome: outcome_name,";
           Layout.line "rule_id,";
           Layout.line "reason,";
           Layout.linef "from_state: %s.name()," (status_of ~model "from_state");
           Layout.line "to_state,";
           Layout.line "commands,";
         ])
  in
  Layout.concat
    [
      docs [ "Builds a pure structured audit record for a step (zero I/O)." ];
      signature ~prefix:(if rules_by_event model.event_rules = [] then "_" else "");
      Layout.indent
        (if rules_by_event model.event_rules = [] then Layout.line "match *event {}"
         else
           Layout.concat
             [
               braces ~footer:"};"
                 "let (outcome_name, rule_id, reason, to_state, commands) = match outcome {"
                 (Layout.concat (audit_arms model));
               record;
             ]);
      Layout.line "}";
      Layout.blank;
    ]

let layout (model : model) =
  Layout.concat
    [
      declaration model; Layout.blank; audit_record_type model; Layout.blank; to_audit_record model;
    ]
