open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types
open Diff_query
open Diff_rules

let handling_of ~state = function
  | Transition { target = Goto next; _ } -> Moves_to next
  | Transition { target = Stay; _ } -> Moves_to state
  | Reject _ -> Rejected
  | Ignore _ -> Ignored

(* The ways the spec can handle the event in the state: the rules whose
   guard can hold there, and unhandled *)
let cell_branches env ~side ~state ~event =
  let ts, sym, s, e =
    match side with
    | Old -> (env.o_ts, env.o_sym, env.o_s, env.o_e)
    | New -> (env.n_ts, env.n_sym, env.n_s, env.n_e)
  in
  let spec = Symbolic.spec sym in
  if not (List.mem event (Ts.events ts)) then [ (Unhandled, None, truth env) ]
  else
    List.filter_map
      (fun (r : event_rule) ->
        if r.event = event && List.mem state (guard_states spec r.guard) then
          Some (handling_of ~state r.outcome, Some r.id, Ts.fires ts s e r.id)
        else None)
      (event_rules spec)
    @ [ (Unhandled, None, Ts.unhandled ts s e) ]

let cells env =
  let o_spec = o_spec env and n_spec = n_spec env in
  let states = List.filter (fun s -> List.mem s n_spec.states) o_spec.states in
  let handled =
    Ts.events env.o_ts
    @ List.filter (fun e -> not (List.mem e (Ts.events env.o_ts))) (Ts.events env.n_ts)
  in
  let rules_for spec event =
    List.filter_map
      (fun r -> if r.event = event then Some (r.guard, r.outcome) else None)
      (event_rules spec)
  in
  List.concat_map
    (fun event ->
      (* The same rules, in the same order, handle every input alike *)
      if rules_for o_spec event = rules_for n_spec event then []
      else
        let guards =
          List.filter_map
            (fun r -> if r.event = event then r.guard else None)
            (event_rules o_spec @ event_rules n_spec)
        in
        (* the cell names the status *)
        let names =
          List.filter (fun v -> v <> state_field) (fields_read env ~event ~status:false guards)
        in
        List.concat_map
          (fun state ->
            let context =
              env.valid
              @ [ Symbolic.in_state env.n_sym env.n_s state ]
              @ List.filter_map
                  (fun (ts, e) ->
                    if List.mem event (Ts.events ts) then Some (Ts.event_is ts e event) else None)
                  [ (env.o_ts, env.o_e); (env.n_ts, env.n_e) ]
            in
            let pairs =
              List.concat_map
                (fun (h_o, r_o, f_o) ->
                  List.filter_map
                    (fun (h_n, r_n, f_n) ->
                      if h_o <> h_n then Some ((h_o, r_o, h_n, r_n), conj env [ f_o; f_n ])
                      else None)
                    (cell_branches env ~side:New ~state ~event))
                (cell_branches env ~side:Old ~state ~event)
            in
            let what = Printf.sprintf "%s in %s" event state in
            if pairs = [] || not (holds env ~what (context @ [ disj env (List.map snd pairs) ]))
            then []
            else
              List.fold_left
                (fun acc ((before, before_rule, after, after_rule), both) ->
                  if List.exists (fun (c : cell_change) -> c.before = before && c.after = after) acc
                  then acc
                  else
                    match witness_of env ~what ~names ~event (context @ [ both ]) with
                    | Some witness ->
                        acc @ [ { state; event; before; before_rule; after; after_rule; witness } ]
                    | None -> acc)
                [] pairs)
          states)
    handled
