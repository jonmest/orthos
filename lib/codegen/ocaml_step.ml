open Ears.Ast
open Model.Ir
open Ocaml_payload
open Ocaml_expr
open Layout

(* The expressions of one rule are written with its event's parameters in scope *)
type scope = { model : model; rule : event_rule }

let param_tys scope = scope.rule.params
let params scope = List.map fst scope.rule.params

let expr scope e =
  emit_expr ~model:scope.model ~param_tys:(param_tys scope) ~params:(params scope) e

(* The value of [rhs] written to the field [f] *)
let field_value scope f rhs =
  to_slot ~model:scope.model ~param_tys:(param_tys scope)
    (List.assoc_opt f scope.model.fields)
    rhs (expr scope rhs)

let command scope (ce : command_emit) =
  if ce.cmd_name = "PersistState" && ce.cmd_args = [] then "PersistState next_state"
  else if ce.cmd_args = [] then ce.cmd_name
  else
    List.map2
      (fun (fname, fty) arg ->
        Printf.sprintf "%s = %s" fname
          (to_slot ~model:scope.model ~param_tys:(param_tys scope) (Some fty) arg (expr scope arg)))
      (command_fields scope.model ce.cmd_name)
      ce.cmd_args
    |> String.concat "; "
    |> Printf.sprintf "%s { %s }" ce.cmd_name

(* --- The assignments of a transition --- *)

(* The payload of state [st], its fields updated or kept as they are *)
let payload scope ~updates ~kept st =
  payload_variant ~prefix:"" ~model:scope.model st
    (List.map
       (fun (f, _) ->
         ( f,
           match List.assoc_opt f updates with
           | Some rhs -> field_value scope f rhs
           | None -> kept f ))
       (payload_of scope.model st))

(* The payload of the state a rule that stays in one of several states updates, matched so that the
   fields it does not update are kept *)
let kept_payload scope ~updates states =
  let model = scope.model in
  let arm st =
    let kept = List.filter (fun (f, _) -> not (List.mem_assoc f updates)) (payload_of model st) in
    let pattern =
      match kept with
      | [] -> Printf.sprintf "Payload.%s _" st
      | ks -> Printf.sprintf "Payload.%s { %s; _ }" st (String.concat "; " (List.map fst ks))
    in
    Printf.sprintf "%s -> %s" pattern (payload scope ~updates ~kept:Fun.id st)
  in
  let excluded =
    List.filter (fun s -> not (List.mem s states)) model.states
    |> List.map (fun s ->
        if payload_of model s = [] then "Payload." ^ s else Printf.sprintf "Payload.%s _" s)
  in
  let fallback =
    match excluded with [] -> "" | xs -> " | " ^ String.concat " | " xs ^ " -> assert false"
  in
  Printf.sprintf "payload = (match state.payload with %s%s)"
    (String.concat " | " (List.map arm states))
    fallback

(* A rule that keeps its status but updates payload fields *)
let keep_payload_assignment scope ~updates =
  match payload_states scope.model scope.rule with
  | [] -> []
  | [ st ] ->
      [
        ( "payload",
          "payload = "
          ^ payload scope ~updates
              ~kept:(fun f -> payload_read ~prefix:"" ~model:scope.model ~state:"state" f)
              st );
      ]
  | _ :: _ :: _ as states -> [ ("payload", kept_payload scope ~updates states) ]

let status_assignment scope ~target ~updates =
  let model = scope.model in
  match next_state model scope.rule ~target ~updates with
  | Enter { target; values = _ } ->
      [
        ( "payload",
          "payload = "
          ^ payload scope ~updates
              ~kept:(fun f -> payload_read ~prefix:"" ~model ~state:"state" f)
              target );
      ]
  | Keep_variant when has_payloads model ->
      if List.exists (fun (f, _) -> is_payload_field model f) updates then
        keep_payload_assignment scope ~updates
      else []
  | Keep_variant -> (
      match target with
      | Goto state -> [ (model.state_field, Printf.sprintf "status = %s" state) ]
      | Stay -> [])

let assignments scope ~target ~updates =
  let model = scope.model in
  status_assignment scope ~target ~updates
  @ List.filter_map
      (fun (fname, rhs) ->
        if is_payload_field model fname then None
        else Some (fname, Printf.sprintf "%s = %s" fname (field_value scope fname rhs)))
      updates

(* [{ state with ... }] listing every field is warning 23, and [{ state with }] is not OCaml *)
let next_state_line scope assigns =
  let model = scope.model in
  let record_fields =
    if has_payloads model then "payload" :: List.map fst (entity_fields model)
    else List.map fst model.fields
  in
  match assigns with
  | [] -> line "let next_state = state in"
  | _ ->
      linef "let next_state = { %s%s } in"
        (if List.for_all (fun f -> List.mem_assoc f assigns) record_fields then ""
         else "state with ")
        (String.concat "; " (List.map snd assigns))

(* --- Outcomes and guards --- *)

let outcome scope =
  let r = scope.rule in
  match r.outcome with
  | Transition { target; updates; commands } ->
      concat
        [
          next_state_line scope (assignments scope ~target ~updates);
          line "Transitioned";
          line "  {";
          linef "    rule = %S;" r.rule_id;
          line "    state = next_state;";
          linef "    commands = %s;"
            (match commands with
            | [] -> "[]"
            | cs -> Printf.sprintf "[ %s ]" (List.map (command scope) cs |> String.concat "; "));
          line "  }";
        ]
  | Reject reason -> linef "Rejected { rule = %S; reason = %S; state }" r.rule_id reason
  | Ignore reason -> linef "Ignored { rule = %S; reason = %S; state }" r.rule_id reason

(* The guard, narrowed first to the admitted states whose payload the rule reads: the guard implies
   it, but may test it after a read *)
let guard scope =
  let model = scope.model in
  let guard_str = match scope.rule.guard with Some g -> expr scope g | None -> "true" in
  let status = status_of ~prefix:"" ~model "state" in
  match narrowing_states model scope.rule with
  | [] -> guard_str
  | [ st ] -> Printf.sprintf "%s = %s && %s" status st guard_str
  | sts ->
      let check =
        String.concat " || " (List.map (fun st -> Printf.sprintf "%s = %s" status st) sts)
      in
      Printf.sprintf "(%s) && %s" check guard_str

let rule_branch ~model idx (r : event_rule) =
  let scope = { model; rule = r } in
  concat
    [
      linef "(* @satisfies(%s) *)" r.rule_id;
      linef "%s %s then" (if idx = 0 then "if" else "else if") (guard scope);
      indent ~by:2 (outcome scope);
    ]

let event_arm ~model ((name, rules) as event) =
  let pattern =
    match Ocaml_events.event_params event with
    | [] -> name
    | ps -> Printf.sprintf "%s { %s }" name (List.map fst ps |> String.concat "; ")
  in
  concat
    [
      linef "| %s ->" pattern;
      indent ~by:4
        (concat [ concat (List.mapi (rule_branch ~model) rules); line "else Unhandled { state }" ]);
    ]

(* With no events the event is never read, so it is bound as [_event] (warning 27 otherwise). *)
let step ~(model : model) =
  let events = rules_by_event model.event_rules in
  let calls = rules_call_fns model in
  concat
    [
      linef "let step (state : state) (%s : event)%s : outcome ="
        (if events = [] then "_event" else "event")
        (Ocaml_fns.context_param ~model ~reads:(rules_read_configs model) ~calls);
      Ocaml_fns.contracted ~calls ~broken:"Contract_violated { violation; state }"
        (if events = [] then line "Unhandled { state }"
         else concat [ line "match event with"; concat (List.map (event_arm ~model) events) ]);
    ]
