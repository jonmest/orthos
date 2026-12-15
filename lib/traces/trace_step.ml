open Ears.Ast
open Trace_types
open Trace_itf
open Trace_eval

type emitted_command = { cmd_name : string; cmd_args : value list }

type step_result =
  | StepTransitioned of {
      rule : string;
      state : (string * value) list;
      commands : emitted_command list;
    }
  | StepRejected of { rule : string; reason : string; state : (string * value) list }
  | StepIgnored of { rule : string; reason : string; state : (string * value) list }
  | StepUnhandled of { state : (string * value) list }

let map_results f xs =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest ->
        let* y = f x in
        go (y :: acc) rest
  in
  go [] xs

let eval_step ?(calls = []) (spec : spec) ~state ~event ~params : (step_result, eval_error) result =
  let calls = { declared = List.map (fun f -> f.fn_name) spec.fns; made = calls } in
  let spec = Ears.Elaborate.spec spec in
  let states = spec.states in
  let state_field = find_state_field_name spec in
  (* Event params shadow fields of the same name, except status *)
  let env = params @ state in
  let rec try_rules = function
    | [] -> Ok (StepUnhandled { state })
    | (r : rule) :: rest -> (
        match r.kind with
        | EventDriven { event = ev; guard; outcome; _ } when ev = event -> (
            let* guard_holds =
              match guard with None -> Ok true | Some g -> eval_bool ~calls ~states ~env g
            in
            if not guard_holds then try_rules rest
            else
              match outcome with
              | Reject reason -> Ok (StepRejected { rule = r.id; reason; state })
              | Ignore reason -> Ok (StepIgnored { rule = r.id; reason; state })
              | Transition { target; updates; commands } ->
                  let* eval_updates =
                    map_results
                      (fun (fname, rhs) ->
                        let* v = eval_expr ~calls ~states ~env rhs in
                        Ok (fname, v))
                      updates
                  in
                  let* eval_cmds =
                    map_results
                      (fun (c : command_emit) ->
                        let* args = map_results (eval_expr ~calls ~states ~env) c.cmd_args in
                        Ok { cmd_name = c.cmd_name; cmd_args = args })
                      commands
                  in
                  (* The fields of the state it lands in: a payload field
                     is set, or carried from the state it leaves, and the
                     payload of a state left behind is dropped *)
                  let next_status =
                    match (target, List.assoc_opt state_field state) with
                    | Goto s, _ -> Some s
                    | Stay, Some (VState s) -> Some s
                    | Stay, (Some (VInt _ | VBool _ | VString _ | VEnum _ | VSet _ | VMap _) | None)
                      ->
                        None
                  in
                  let next_state =
                    List.filter_map
                      (fun (fname, _) ->
                        if fname = state_field then
                          Option.map (fun s -> (fname, VState s)) next_status
                        else if
                          not
                            (Option.fold ~none:true
                               ~some:(fun st -> field_exists_in spec ~state:st fname)
                               next_status)
                        then None
                        else
                          match List.assoc_opt fname eval_updates with
                          | Some new_v -> Some (fname, new_v)
                          | None -> Option.map (fun v -> (fname, v)) (List.assoc_opt fname state))
                      spec.fields
                  in
                  Ok (StepTransitioned { rule = r.id; state = next_state; commands = eval_cmds }))
        | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            try_rules rest)
  in
  try_rules spec.rules
