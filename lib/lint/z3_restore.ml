open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_evidence

let find_line env id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) env.spec.rules

(* Generated [restore] accepts every record that satisfies the types and
   the stated invariants. When those are not inductive, one step from such
   a record breaks an invariant: for each invariant a one-step check
   flagged and no path violates, a warning with that record and step (the
   candidate's witness), and the strengthening Spacer found, if any, as an
   invariant to paste. A violated invariant is already an error. *)
let restore_gaps env candidates ~findings ~evidence ~searched =
  let flagged =
    List.filter_map
      (fun c ->
        match c.finding.rule_ids with
        | [ rule; inv ] when c.finding.kind = InvariantViolation && List.mem inv (invariant_ids env)
          ->
            Some (inv, rule, c.finding)
        | _ -> None)
      candidates
  in
  let invariants =
    List.fold_left
      (fun acc (inv, _, _) -> if List.mem inv acc then acc else acc @ [ inv ])
      [] flagged
  in
  let level inv =
    List.find_map
      (fun (e : evidence) ->
        match e.subject with
        | Rule id when id = inv -> Some e.level
        | Rule _ | Obligation _ | Correlation _ -> None)
      evidence
  in
  let suggested inv =
    List.find_map
      (fun f ->
        match (f.rule_ids, f.suggestion) with
        | [ id ], Some sg when f.kind = SuggestedInvariant && id = inv -> Some sg
        | _ -> None)
      findings
  in
  let event_of rule =
    List.find_map
      (fun (r : rule) ->
        match r.kind with
        | EventDriven { event; _ } when r.id = rule -> Some event
        | EventDriven _ | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
      env.spec.rules
  in
  let fresh = Ears.Ast.fresh_rule_ids env.spec (List.length invariants) in
  List.filter_map
    (fun (inv, fresh_id) ->
      match level inv with
      | Some Violated -> None
      | (Some (Proved _ | Bounded _) | None) as level ->
          let _, rule, one_step = List.find (fun (i, _, _) -> i = inv) flagged in
          let event = event_of rule in
          let others = List.filter (fun i -> i <> inv) invariants in
          let gap =
            Printf.sprintf
              "%s is not inductive, so generated `restore` accepts a record from which one step \
               breaks it: the witness satisfies the types and every stated invariant, and then %s \
               fires %s, which breaks %s%s"
              inv
              (Option.value event ~default:"an event")
              rule inv
              (match others with
              | [] -> ""
              | _ -> Printf.sprintf " (also not inductive: %s)" (String.concat ", " others))
          in
          let reach =
            match level with
            | Some (Proved _) ->
                Printf.sprintf
                  "Spacer proved that no state reachable from `create` is such a record"
            | Some (Bounded k) when k > 0 ->
                Printf.sprintf "no path of up to %s from `create` reaches such a record" (steps k)
            | Some (Bounded _) | None | Some Violated ->
                Printf.sprintf "paths from `create` were not searched (depth %d)" searched
          in
          let fix, suggestion =
            match suggested inv with
            | Some ({ stateable = true; invariant } as sg) ->
                ( Printf.sprintf
                    "state the strengthening Spacer found, so that `restore` refuses such records: \
                     [%s] Every %s shall have %s."
                    fresh_id env.spec.entity_name invariant,
                  Some sg )
            | Some { stateable = false; _ } | None ->
                ( "strengthen the stated invariants until every step preserves them (the witness \
                   is a record they must exclude), or make the rule that fires keep it",
                  None )
          in
          Some
            (make ?line:(find_line env inv) ?witness:one_step.witness ?event ?suggestion Warning
               NonInductiveInvariant [ inv; rule ]
               (Printf.sprintf "%s; %s, so only records written outside `step` hit it; %s" gap reach
                  fix)))
    (List.combine invariants fresh)
