open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types
open Diff_query

let same_level (a : F.level option) (b : F.level option) =
  let is_proved = function
    | Some (F.Proved _) -> true
    | Some (F.Bounded _ | F.Violated) | None -> false
  in
  (is_proved a && is_proved b) || a = b

let evidence_changes ~before ~after =
  let level evidence subject =
    Option.bind evidence
      (List.find_map (fun (e : F.evidence) -> if e.subject = subject then Some e.level else None))
  in
  let subjects evidence =
    match evidence with Some es -> List.map (fun (e : F.evidence) -> e.subject) es | None -> []
  in
  let all =
    subjects before @ List.filter (fun s -> not (List.mem s (subjects before))) (subjects after)
  in
  List.filter_map
    (fun subject ->
      let b = level before subject and a = level after subject in
      if same_level b a then None else Some { subject; before = b; after = a })
    all

let reached ts sym ~depth =
  if depth <= 0 then []
  else
    Bmc.search ts ~depth
      (List.map
         (fun state -> Bmc.At_state (state, fun s -> Symbolic.in_state sym s state))
         (Symbolic.spec sym).states)
    |> List.filter_map (fun (state, outcome) ->
        match outcome with
        | Bmc.Reached path | Bmc.Reached_reordered { path; _ } -> Some (state, path)
        | Bmc.Unreached | Bmc.Gave_up _ -> None)

let reachability env ~depth =
  let o_reached = reached env.o_ts env.o_sym ~depth
  and n_reached = reached env.n_ts env.n_sym ~depth in
  let o_states = (o_spec env).states in
  List.filter_map
    (fun (state, path) ->
      if List.mem_assoc state o_reached then None else Some (Newly_reachable { state; path }))
    n_reached
  @ List.filter_map
      (fun (state, path) ->
        if List.mem state (n_spec env).states && not (List.mem_assoc state n_reached) then
          Some (Newly_unreachable { state; path })
        else None)
      (List.filter (fun (s, _) -> List.mem s o_states) o_reached)

(* v1 states missing from v2 that are not proved unreachable in v1:
   a warning that a migration file is needed before deploying *)
let unmapped_states env ~depth ~proof_timeout_ms ~proof_budget_ms =
  let removed = List.filter (fun s -> not (List.mem s (n_spec env).states)) (o_spec env).states in
  if removed = [] then []
  else
    let budget = Safety.budget proof_budget_ms in
    let props =
      List.map (fun s -> (s, Chc.Bad_state (fun st -> Symbolic.in_state env.o_sym st s))) removed
    in
    Safety.settle env.o_ts ~depth ~timeout_ms:proof_timeout_ms ~budget ~read:(fun _ _ _ -> ()) props
    |> List.filter_map (fun (state, verdict) ->
        match verdict with
        | Safety.Proved _ -> None
        | Violated { path; _ } ->
            Some
              (F.make ~state ~counterexample:path Warning MigrationUnmappedState []
                 (Printf.sprintf
                    "state %s was removed from %s without a migration file; in-flight entities in \
                     %s have nowhere to go"
                    state (n_spec env).domain state))
        | Bounded why ->
            Some
              (F.make ~state Warning MigrationUnmappedState []
                 (Printf.sprintf
                    "state %s was removed from %s without a migration file (%s; not proved \
                     unreachable)"
                    state (n_spec env).domain why)))
