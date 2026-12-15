open Model.Ir
open Ocaml_payload
open Layout

(* The outcome of a step. Every variant carries the state, so a caller can always continue from
   [state_of_outcome]; [Unhandled] is what is left for inputs no rule mentions. A call that broke a
   pure function's contract abandons the step. *)
let outcome_type ~(model : model) =
  concat
    [
      line "type outcome =";
      line "  | Transitioned of { rule : string; state : state; commands : command list }";
      line "  | Rejected of { rule : string; reason : string; state : state }";
      line "  | Ignored of { rule : string; reason : string; state : state }";
      line "  | Unhandled of { state : state }";
      when_ (has_fns model) (fun () ->
          line "  | Contract_violated of { violation : contract_violation; state : state }");
      blank;
    ]

let state_of_outcome ~(model : model) =
  concat
    [
      line "(* The state after the step (unchanged unless it transitioned) *)";
      line "let state_of_outcome = function";
      line "  | Transitioned { state; _ } | Rejected { state; _ } | Ignored { state; _ }";
      when_ (has_fns model) (fun () -> line "  | Contract_violated { state; _ }");
      line "  | Unhandled { state } ->";
      line "      state";
      blank;
    ]

let audit_arm ~model (pattern, name, rule, reason, commands) =
  concat
    [
      linef "| %s ->" pattern;
      linef "    (%S, %s, %s, status_name %s, %s)" name rule reason
        (status_of ~prefix:"" ~model "state")
        commands;
    ]

let to_audit_record ~(model : model) =
  let spec_version = model.identity.version in
  let arms =
    [
      ( "Transitioned { rule; state; commands }",
        "transitioned",
        "Some rule",
        "None",
        "List.map command_name commands" );
      ("Rejected { rule; reason; state }", "rejected", "Some rule", "Some reason", "[]");
      ("Ignored { rule; reason; state }", "ignored", "Some rule", "Some reason", "[]");
      ("Unhandled { state }", "unhandled", "None", "None", "[]");
    ]
    @
    if has_fns model then
      [ ("Contract_violated { state; _ }", "contract-violated", "None", "None", "[]") ]
    else []
  in
  concat
    [
      line "(* Builds a pure structured audit record for a step (zero I/O) *)";
      line "let to_audit_record (entity_id : string) (from_state : state) (event : event)";
      line "    (outcome : outcome) : audit_record =";
      indent ~by:2
        (concat
           [
             line "let outcome_name, rule_id, reason, to_state, commands =";
             indent ~by:2
               (concat [ line "match outcome with"; concat (List.map (audit_arm ~model) arms) ]);
             line "in";
             line "{";
             indent ~by:2
               (concat
                  [
                    linef "Audit_record.domain = %S;" model.domain;
                    linef "version = %d;" spec_version;
                    line "entity_id;";
                    line "event = event_name event;";
                    line "outcome = outcome_name;";
                    line "rule_id;";
                    line "reason;";
                    linef "from_state = status_name %s;" (status_of ~prefix:"" ~model "from_state");
                    line "to_state;";
                    line "commands;";
                  ]);
             line "}";
           ]);
      blank;
    ]

(* Pure structured audit record (RUN-01) *)
let outcome ~model =
  concat
    [
      outcome_type ~model;
      state_of_outcome ~model;
      text Runtime.ocaml_audit_record;
      blank;
      to_audit_record ~model;
    ]
