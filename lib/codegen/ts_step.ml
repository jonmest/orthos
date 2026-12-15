open Ears.Ast
open Model.Ir
open Ts_syntax
open Ts_names
module L = Layout

(* [step] is a router over one focused handler per event; a handler tries
   the event's rules in order *)

(* A handler reads the status through [statusOf], so that a later rule may
   test it again after an earlier rule's `return`: TypeScript narrows a local
   on a status test, then rejects the second comparison as having no
   overlap. *)
let status = "statusOf(state)"

let command_fields ~mode ~model ~param_tys (ce : command_emit) =
  let params = List.map fst param_tys in
  let tag = Printf.sprintf "tag: %s" (string_lit ce.cmd_name) in
  if ce.cmd_name = "PersistState" && ce.cmd_args = [] then [ tag; "state: nextState" ]
  else if ce.cmd_args = [] then [ tag ]
  else
    tag
    :: List.map2
         (fun (fname, fty) arg ->
           Printf.sprintf "%s: %s" (ts_field ~mode fname)
             (Ts_expr.to_slot ~model ~param_tys (Some fty) arg
                (Ts_expr.emit_expr_typed ~mode ~status ~model ~param_tys ~params arg)))
         (command_fields model ce.cmd_name)
         ce.cmd_args

(* The value of [rhs] written to the field [f] of the state *)
let field_value ~mode ~model (r : event_rule) f rhs =
  Ts_expr.to_slot ~model ~param_tys:r.params (List.assoc_opt f model.fields) rhs
    (Ts_expr.emit_expr_typed ~mode ~status ~model ~param_tys:r.params
       ~params:(List.map fst r.params) rhs)

let next_state ~mode ~(model : model) (r : event_rule) ~target ~updates =
  let state = state_type model in
  match next_state model r ~target ~updates with
  | Keep_variant ->
      let assigns =
        (match target with
          (* With payloads the rule is already in [state]: to write its tag over the other variants of
           the union, which lack its fields, would not type-check *)
          | Goto _ when has_payloads model -> []
          | Goto state -> [ Printf.sprintf "tag: %S" state ]
          | Stay -> [])
        @ List.map
            (fun (fname, rhs) ->
              Printf.sprintf "%s: %s" (ts_field ~mode fname) (field_value ~mode ~model r fname rhs))
            updates
      in
      let needs_union_cast =
        target = Stay
        && List.length (payload_states model r) > 1
        && List.exists (fun (f, _) -> is_payload_field model f) updates
      in
      object_lit
        ~prefix:(Printf.sprintf "const nextState: %s = " state)
        ~suffix:((if needs_union_cast then " as " ^ state else "") ^ ";")
        ("...state" :: assigns)
  | Enter { target; values } ->
      let assigns =
        List.map
          (fun (f, v) ->
            Printf.sprintf "%s: %s" (ts_field ~mode f)
              (match v with
              | Some rhs -> field_value ~mode ~model r f rhs
              | None -> "state." ^ ts_field ~mode f))
          values
      in
      object_lit
        ~prefix:(Printf.sprintf "const nextState: %s = makeState<%s>(" state (string_lit target))
        ~suffix:");"
        (Printf.sprintf "tag: %S" target :: assigns)

let transition ~mode ~model (r : event_rule) ~target ~updates ~commands =
  let command (c : command_emit) =
    object_lit ~suffix:"," (command_fields ~mode ~model ~param_tys:r.params c)
  in
  L.concat
    [
      next_state ~mode ~model r ~target ~updates;
      L.line "return {";
      L.indent ~by:2
        (L.concat
           [
             L.line {|outcome: "transitioned",|};
             L.linef "rule: %s," (string_lit r.rule_id);
             L.line "state: nextState,";
             (match commands with
             | [] -> L.line "commands: [],"
             | cs ->
                 L.concat
                   [
                     L.line "commands: [";
                     L.indent ~by:2 (L.concat (List.map command cs));
                     L.line "],";
                   ]);
           ]);
      L.line "};";
    ]

let refusal (r : event_rule) outcome reason =
  object_lit ~prefix:"return " ~suffix:";"
    [
      Printf.sprintf "outcome: %s" (string_lit outcome);
      Printf.sprintf "rule: %s" (string_lit r.rule_id);
      Printf.sprintf "reason: %s" (string_lit reason);
      "state";
    ]

let outcome ~mode ~model (r : event_rule) =
  match r.outcome with
  | Transition { target; updates; commands } -> transition ~mode ~model r ~target ~updates ~commands
  | Reject reason -> refusal r "rejected" reason
  | Ignore reason -> refusal r "ignored" reason

(* Whether the guard is one of the binary operators, which bind weaker than [&&] *)
let is_binary_op ops = function
  | Some (BinOp (op, _, _)) -> List.mem op ops
  | Some
      ( IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Var _ | Quant _
      | Not _ | In _ | Index _ | FieldAccess _ | Call _ )
  | None ->
      false

(* The test of a rule: its guard, preceded by a narrowing to the states whose
   payload it reads *)
let guard ~mode ~(model : model) (r : event_rule) =
  let guard_str =
    match r.guard with
    | Some g ->
        Ts_expr.emit_expr_typed ~mode ~status ~model ~param_tys:r.params
          ~params:(List.map fst r.params) g
    | None -> "true"
  in
  let in_state s = Printf.sprintf "isState(state, %s)" (string_lit s) in
  let rhs ops = if is_binary_op ops r.guard then Printf.sprintf "(%s)" guard_str else guard_str in
  match payload_states model r with
  | [] -> guard_str
  | [ s ] ->
      if String.starts_with ~prefix:(in_state s ^ " &&") guard_str then guard_str
      else Printf.sprintf "%s && %s" (in_state s) (rhs [ Or ])
  | states ->
      Printf.sprintf "(%s) && %s"
        (String.concat " || " (List.map in_state states))
        (rhs [ Or; Implies ])

let rule ~mode ~model (r : event_rule) =
  L.concat
    [
      L.linef "// @satisfies(%s)" r.rule_id;
      block (if_head (guard ~mode ~model r)) (outcome ~mode ~model r);
    ]

let handler ~mode ~(model : model) (event, rules) =
  Ts_handler.make ~event ~event_type:(event_type model)
    ~subject:("state", state_type model)
    ~context:(context_params model) ~result:(result_type model)
    ~rules:(List.map (fun (r : event_rule) -> (r.rule_id, rule ~mode ~model r)) rules)

let status_of ~(model : model) =
  L.concat
    [
      L.linef "/** The status of the %s, read without narrowing `state`. */" model.entity_name;
      L.linef "function statusOf(state: %s): %s {" (state_type model) (model_status_type model);
      L.line "  return state.tag;";
      L.line "}";
      L.blank;
    ]

let route handlers =
  match handlers with
  | [] -> L.line {|return { outcome: "unhandled", state };|}
  | _ :: _ ->
      L.concat
        [
          L.line "switch (event.tag) {";
          L.indent ~by:2 (L.concat (List.map Ts_handler.case handlers));
          L.line "}";
        ]

let step_fn ~(model : model) handlers =
  let result = result_type model in
  L.concat
    [
      L.linef "/** Applies one event to the %s: the new state and the commands to run. */"
        model.entity_name;
      Ts_handler.router ~prefix:"export function step" ~result
        (("state", state_type model) :: ("event", event_type model) :: context_params model)
        (Ts_fns.contracted ~calls:(rules_call_fns model) ~result_type:result
           ~broken:{|(violation) => ({ outcome: "contract-violated", violation, state })|}
           (route handlers));
      L.blank;
    ]

(* The handlers of a core and the [step] that routes to them *)
let step_section ~mode ~(model : model) =
  let handlers = List.map (handler ~mode ~model) (rules_by_event model.event_rules) in
  let definitions = L.concat (List.map Ts_handler.definition handlers) in
  L.concat
    [
      L.when_ Ts_identifiers.(mem (read_by definitions) "statusOf") (fun () -> status_of ~model);
      definitions;
      step_fn ~model handlers;
    ]
