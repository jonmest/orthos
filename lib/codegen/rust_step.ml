open Ears.Ast
open Model.Ir
open Rust_syntax
open Rust_payload
open Rust_expr
open Rust_config
open Rust_fns

let outcome_enum (model : model) = model.domain ^ "Outcome"

let non_state_fields (model : model) =
  if has_payloads model then entity_fields model
  else List.filter (fun (name, _) -> name <> model.state_field) model.fields

(* An owned value of the type from a spec expression: a String, Set or
   Map read from a param, a field or a map is cloned, since the state
   and the event are borrowed *)
let owned_value ~model ~param_tys ty e =
  owned_value_with ~prefix:"" ~param_var:Fun.id ~model ~params:(List.map fst param_tys) ~param_tys
    ty e

let command_expr ~(model : model) ~param_tys (ce : command_emit) =
  let cmd_enum = model.domain ^ "Command" in
  if ce.cmd_name = "PersistState" && ce.cmd_args = [] then
    Printf.sprintf "%s::PersistState(next_state.clone())" cmd_enum
  else if ce.cmd_args = [] then Printf.sprintf "%s::%s" cmd_enum ce.cmd_name
  else
    List.map2
      (fun (fname, fty) arg ->
        Printf.sprintf "%s: %s" fname (owned_value ~model ~param_tys (Some fty) arg))
      (command_fields model ce.cmd_name)
      ce.cmd_args
    |> String.concat ", "
    |> Printf.sprintf "%s::%s { %s }" cmd_enum ce.cmd_name

(* The payload of the state a rule enters, or of the one it keeps, with the fields it updates *)
let payload_after ~model ~value ~updates st =
  payload_variant ~prefix:"" ~model st
    (List.map
       (fun (f, _) ->
         ( f,
           match List.assoc_opt f updates with
           | Some rhs -> value f rhs
           | None -> payload_read ~prefix:"" ~model ~state:"state" f ))
       (payload_of model st))

(* A rule that stays in the state variant but updates payload fields: one arm per admitted state *)
let stay_payload ~(model : model) ~value ~updates states =
  let arm st =
    let pfields = payload_of model st in
    let kept = List.filter (fun (f, _) -> not (List.mem_assoc f updates)) pfields in
    let pattern =
      match kept with [] -> ".." | ks -> String.concat ", " (List.map fst ks) ^ ", .."
    in
    let rhs =
      payload_variant ~prefix:"" ~model st
        (List.map
           (fun (f, _) ->
             ( f,
               match List.assoc_opt f updates with
               | Some rhs -> value f rhs
               | None -> f ^ ".clone()" ))
           pfields)
    in
    Layout.linef "%s::%s { %s } => %s," (payload_enum model) st pattern rhs
  in
  braces ~footer:"}," "payload: match &state.payload {"
    (Layout.concat
       (List.map arm states
       @
       if List.length states < List.length model.states then
         [ Layout.line "_ => unreachable!(\"stay updates payload only in admitted states\")," ]
       else []))

(* The status or payload fields of the state a rule moves to *)
let next_status ~(model : model) ~value ~updates (r : event_rule) ~target =
  match (next_state model r ~target ~updates, target) with
  | Enter { target; _ }, _ ->
      [ Layout.linef "payload: %s," (payload_after ~model ~value ~updates target) ]
  | Keep_variant, _ when has_payloads model -> (
      if not (List.exists (fun (f, _) -> is_payload_field model f) updates) then []
      else
        match payload_states model r with
        | [ st ] -> [ Layout.linef "payload: %s," (payload_after ~model ~value ~updates st) ]
        | _ :: _ :: _ as sts -> [ stay_payload ~model ~value ~updates sts ]
        | [] -> [])
  | Keep_variant, Goto state -> [ Layout.linef "status: Status::%s," state ]
  | Keep_variant, Stay -> []

let transition ~(model : model) ~outcome (r : event_rule) ~target ~updates ~commands =
  let param_tys = r.params in
  let value fname rhs = owned_value ~model ~param_tys (List.assoc_opt fname model.fields) rhs in
  let all_flat_updated =
    (not (has_payloads model))
    && (match target with Goto _ -> true | Stay -> false)
    && List.for_all (fun (fname, _) -> List.mem_assoc fname updates) (non_state_fields model)
  in
  let flat_updates =
    List.filter_map
      (fun (fname, rhs) ->
        if is_payload_field model fname then None
        else Some (Layout.linef "%s: %s," fname (value fname rhs)))
      updates
  in
  Layout.concat
    [
      braces ~footer:"};"
        (Printf.sprintf "let next_state = %s {" (model.domain ^ "State"))
        (Layout.concat
           (next_status ~model ~value ~updates r ~target
           @ flat_updates
           @ if all_flat_updated then [] else [ Layout.line "..state.clone()" ]));
      (match commands with
      | [] -> Layout.line "let commands = Vec::new();"
      | cs ->
          braces ~footer:"];" "let commands = vec!["
            (Layout.concat
               (List.map (fun c -> Layout.linef "%s," (command_expr ~model ~param_tys c)) cs)));
      brace_lit ~prefix:"return " ~suffix:";" (outcome ^ "::Transitioned")
        [ Printf.sprintf "rule: %s" (string_lit r.rule_id); "state: next_state"; "commands" ];
    ]

let non_transition ~outcome ~variant (r : event_rule) reason =
  brace_lit ~prefix:"return " ~suffix:";"
    (outcome ^ "::" ^ variant)
    [
      Printf.sprintf "rule: %s" (string_lit r.rule_id);
      Printf.sprintf "reason: %s" (string_lit reason);
      "state: state.clone()";
    ]

let outcome_layout ~(model : model) (r : event_rule) =
  let outcome = outcome_enum model in
  match r.outcome with
  | Transition { target; updates; commands } ->
      transition ~model ~outcome r ~target ~updates ~commands
  | Reject reason -> non_transition ~outcome ~variant:"Rejected" r reason
  | Ignore reason -> non_transition ~outcome ~variant:"Ignored" r reason

let rule_exprs (r : event_rule) =
  Option.to_list r.guard
  @
  match r.outcome with
  | Transition { updates; commands; _ } ->
      List.map snd updates @ List.concat_map (fun (c : command_emit) -> c.cmd_args) commands
  | Reject _ | Ignore _ -> []

let handler_name ev_name = "handle_" ^ Names.snake_case ev_name

let handler_reads_config ~(model : model) rules =
  has_configs model
  && List.exists
       (fun r ->
         List.exists
           (fun e -> List.exists (fun c -> uses_var c.config_name e) model.configs)
           (rule_exprs r))
       rules

let handler_calls_fns ~(model : model) rules =
  rules_call_fns model && List.exists (fun r -> calls_fns model (rule_exprs r)) rules

let is_disjunction = function
  | BinOp ((Or | Implies), _, _) -> true
  | BinOp ((And | Eq | Neq | Lt | Lte | Gt | Gte | Add | Sub | Mul | Div | Mod), _, _)
  | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Var _ | Quant _
  | Not _ | In _ | Index _ | FieldAccess _ | Call _ ->
      false

(* The rule's guard, narrowed first to the admitted states whose payload the rule reads: the guard
   implies it, but may test it after a read *)
let guard_condition ~(model : model) (r : event_rule) =
  let guard =
    match r.guard with
    | Some g -> emit_expr ~model ~param_tys:r.params ~params:(List.map fst r.params) g
    | None -> "true"
  in
  let rhs =
    if Option.fold ~none:false ~some:is_disjunction r.guard then "(" ^ guard ^ ")" else guard
  in
  let in_state st = Printf.sprintf "%s == Status::%s" (status_of ~model "state") st in
  match narrowing_states model r with
  | [] -> guard
  | [ st ] -> Printf.sprintf "%s && %s" (in_state st) rhs
  | sts -> Printf.sprintf "(%s) && %s" (String.concat " || " (List.map in_state sts)) rhs

let rule_block ~model (r : event_rule) =
  Layout.concat
    [
      Layout.linef "// @satisfies(%s)" r.rule_id;
      if_header (guard_condition ~model r);
      Layout.indent (outcome_layout ~model r);
      Layout.line "}";
    ]

let handler_signature ~(model : model) ev_name rules =
  let params = (List.hd rules).params in
  let used_param p = List.exists (fun r -> List.exists (uses_var p) (rule_exprs r)) rules in
  let sig_params =
    [ Printf.sprintf "state: &%s" (model.domain ^ "State") ]
    @ List.map
        (fun (pname, pty) ->
          let bind = if used_param pname then pname else "_" ^ pname in
          Printf.sprintf "%s: %s" bind (rust_ty pty))
        params
    @ (if handler_reads_config ~model rules then
         [ Printf.sprintf "config: &%s" (config_struct model) ]
       else [])
    @ if handler_calls_fns ~model rules then [ "fns: &Checked" ] else []
  in
  let outcome = outcome_enum model in
  Layout.fit
    ~flat:
      (Printf.sprintf "fn %s(%s) -> %s {" (handler_name ev_name) (String.concat ", " sig_params)
         outcome)
    (Layout.concat
       [
         Layout.linef "fn %s(" (handler_name ev_name);
         Layout.indent (Layout.concat (List.map (fun p -> Layout.linef "%s," p) sig_params));
         Layout.linef ") -> %s {" outcome;
       ])

(* Per-event handlers called by [step] / [step_checked] *)
let handler ~(model : model) (ev_name, rules) =
  let rule_blocks =
    List.mapi
      (fun idx r ->
        if idx > 0 then Layout.concat [ Layout.blank; rule_block ~model r ] else rule_block ~model r)
      rules
  in
  Layout.concat
    [
      docs
        [
          Printf.sprintf "Handles `%s` (%s), in rule order." ev_name
            (String.concat ", " (List.map (fun (r : event_rule) -> r.rule_id) rules));
        ];
      handler_signature ~model ev_name rules;
      Layout.indent
        (Layout.concat
           (rule_blocks
           @ [
               Layout.when_ (rules <> []) (fun () -> Layout.blank);
               Layout.linef "%s::Unhandled { state: state.clone() }" (outcome_enum model);
             ]));
      Layout.line "}";
      Layout.blank;
    ]

let step_arm ~(model : model) (ev_name, rules) =
  let event_enum = model.domain ^ "Event" in
  let params = (List.hd rules).params in
  let pattern =
    match params with
    | [] -> Printf.sprintf "%s::%s" event_enum ev_name
    | ps -> Printf.sprintf "%s::%s { %s }" event_enum ev_name (String.concat ", " (List.map fst ps))
  in
  let args =
    [ "state" ] @ List.map fst params
    @ (if handler_reads_config ~model rules then [ "config" ] else [])
    @ if handler_calls_fns ~model rules then [ "fns" ] else []
  in
  let call = Printf.sprintf "%s(%s)" (handler_name ev_name) (String.concat ", " args) in
  Layout.fit
    ~flat:(Printf.sprintf "%s => %s," pattern call)
    (braces (Printf.sprintf "%s => {" pattern) (Layout.line call))

(* The step function: a router over one focused handler per event. With no events the event enum
   is empty: the match has no arms and the state is never read. *)
let step_function ~(model : model) =
  let event_enum = model.domain ^ "Event" and state = model.domain ^ "State" in
  let outcome = outcome_enum model in
  let grouped = rules_by_event model.event_rules in
  let state_param = if grouped = [] then "_state" else "state" in
  let config = config_param ~model ~reads:(rules_read_configs model) in
  let router =
    if grouped = [] then Layout.line "match event {}"
    else braces "match event {" (Layout.concat (List.map (step_arm ~model) grouped))
  in
  Layout.concat
    [
      docs
        [
          Printf.sprintf "Applies one event to the %s: the new state and the commands to run."
            model.entity_name;
        ];
      (if rules_call_fns model then
         (* The rules run with the functions checked; a call that breaks a contract makes the
            outcome the violation *)
         Layout.concat
           [
             braces
               (Printf.sprintf "pub fn step(state: &%s, event: %s%s, fns: &dyn %s) -> %s {" state
                  event_enum config (functions_trait model) outcome)
               (Layout.concat
                  [
                    Layout.line "let checked = Checked::new(fns);";
                    Layout.linef "let outcome = step_checked(state, event%s, &checked);"
                      (config_arg model);
                    braces "match checked.violation() {"
                      (Layout.concat
                         [
                           Layout.linef
                             "Some(violation) => %s::ContractViolated { violation, state: \
                              state.clone() },"
                             outcome;
                           Layout.line "None => outcome,";
                         ]);
                  ]);
             Layout.blank;
             braces
               (Printf.sprintf "fn step_checked(%s: &%s, event: %s%s, fns: &Checked) -> %s {"
                  state_param state event_enum config outcome)
               router;
           ]
       else
         braces
           (Printf.sprintf "pub fn step(%s: &%s, event: %s%s%s) -> %s {" state_param state
              event_enum config (fns_param ~model ~calls:false) outcome)
           router);
    ]

let layout ~(model : model) =
  Layout.concat
    (List.map (handler ~model) (rules_by_event model.event_rules) @ [ step_function ~model ])
