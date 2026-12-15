open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_events

let lower_severity = function Error -> Warning | Warning | Note -> Note

(* The witness of a path: the listed scalar fields before its last step,
   then that step's params *)
let path_witness env (path : counterexample) fields =
  let rec last_two before = function
    | [] -> None
    | [ step ] -> Some (before, step)
    | step :: rest -> last_two step.state rest
  in
  match last_two path.initial path.steps with
  | None -> None
  | Some (pre, step) ->
      Some
        (List.filter
           (fun (name, _) ->
             List.mem name fields
             &&
             match List.assoc_opt name env.spec.fields with
             | Some ty -> is_shown_in_full ty
             | None -> false)
           pre
        @ step.params)

(* The finding as the paths settle it. A candidate that is only a note
   and that no path exhibits is dropped: it is not a problem, and it has
   nothing concrete left to show. *)
(* "10s", "2.5s" *)
let seconds ms =
  if ms mod 1000 = 0 then Printf.sprintf "%ds" (ms / 1000)
  else Printf.sprintf "%gs" (float_of_int ms /. 1000.)

let settle env ~searched { finding = f; triage } (outcome : Bmc.outcome option) =
  match (triage, outcome) with
  | None, _ | Some _, None -> Some f
  | Some t, Some (Reached path) ->
      Some
        {
          f with
          message = t.reached;
          witness = path_witness env path t.fields;
          counterexample = Some path;
        }
  | Some t, Some (Reached_reordered { path; other_order }) ->
      (* The witness is the state the two events arrive in, and the first *)
      let first = List.filteri (fun i _ -> i < List.length path.steps - 1) path.steps in
      Some
        {
          f with
          message = t.reached;
          witness = path_witness env { path with steps = first } t.fields;
          counterexample = Some path;
          other_order = Some other_order;
        }
  | Some _, Some Unreached when searched <= 0 -> Some f
  | Some _, Some Unreached when f.severity = Note -> None
  | Some t, Some Unreached ->
      Some { f with severity = lower_severity f.severity; message = t.unreached searched }
  | Some _, Some (Gave_up reason) ->
      Some
        {
          f with
          message = Printf.sprintf "%s (bounded model checking gave up: %s)" f.message reason;
        }

(* How a non-terminal state can deadlock, judged over the states that
   satisfy the invariants *)
let exits env state = with_solver env.bg (fun s -> Ts.exits env.ts s env.s env.e state)

let deadlock env state (exits : Ts.exits) path =
  let message =
    match exits with
    | Sink ->
        Printf.sprintf
          "%s has no way out: no transition can fire in it, and the counterexample below reaches \
           it; declare it `terminal` if the lifecycle ends there, or add a transition out of it"
          state
    | Not_always | Always_some ->
        Printf.sprintf
          "%s can get stuck: in the state the counterexample below reaches, no transition can fire \
           (every event is rejected, ignored or unhandled), so nothing changes it again; add a \
           transition for it, or rule it out with a guard or invariant"
          state
  in
  make ~line:env.spec.initial.init_line ~counterexample:path ~state Warning Deadlock [] message

let gave_up env what reason =
  make ~line:env.spec.initial.init_line Error Unknown []
    (Printf.sprintf "Z3 returned unknown while checking %s: %s" what reason)

(* Settle the candidates; report the states that no path reaches, and the
   reachable non-terminal states where nothing can happen any more. Also
   returns the vacuity candidates that no path showed are not vacuous. *)
let bounded env candidates vacuity =
  let non_terminal =
    List.filter (fun st -> not (List.mem st (terminal_states env.spec))) env.spec.states
    |> List.map (fun st -> (st, exits env st))
  in
  let probes =
    List.concat
      [
        List.filter_map
          (fun (i, c) -> Option.map (fun t -> t.target (Candidate i)) c.triage)
          (List.mapi (fun i c -> (i, c)) candidates);
        List.map
          (fun state -> Bmc.At_state (Reach state, fun st -> Symbolic.in_state env.sym st state))
          env.spec.states;
        List.filter_map
          (fun (state, (exits : Ts.exits)) ->
            match exits with
            | Not_always -> Some (Bmc.At_state (Stuck state, Ts.stuck_in env.ts state))
            | Always_some | Sink -> None)
          non_terminal;
        List.mapi (fun i c -> Vacuity.target (Vacuity i) c) vacuity;
      ]
  in
  let { Bmc.outcomes; completed_depth } =
    let budget_ms = if env.bmc_budget_ms > 0 then Some env.bmc_budget_ms else None in
    Bmc.search_bounded ?budget_ms env.ts ~depth:env.depth probes
  in
  let outcome probe =
    match List.assoc_opt probe outcomes with Some o -> o | None -> Bmc.Unreached
  in
  let settled_candidates =
    List.mapi
      (fun i c -> settle env ~searched:completed_depth c (List.assoc_opt (Candidate i) outcomes))
      candidates
    |> List.filter_map Fun.id
  in
  let reachability =
    List.filter_map
      (fun state ->
        match outcome (Reach state) with
        | Unreached when completed_depth > 0 && state <> env.spec.initial.init_state ->
            Some
              (make ~line:env.spec.initial.init_line ~state Warning UnreachableState []
                 (Printf.sprintf
                    "%s is not reached within %s of a valid initial state: no rule can lead there, \
                     or only through longer paths"
                    state (steps completed_depth)))
        | Gave_up reason -> Some (gave_up env ("whether " ^ state ^ " is reachable") reason)
        | Unreached | Reached _ | Reached_reordered _ -> None)
      env.spec.states
  in
  let deadlocks =
    List.filter_map
      (fun (state, exits) ->
        let probe =
          match (exits : Ts.exits) with
          | Always_some -> None
          | Sink -> Some (Reach state)
          | Not_always -> Some (Stuck state)
        in
        match Option.map outcome probe with
        | Some (Reached path | Reached_reordered { path; _ }) ->
            Some (deadlock env state exits path)
        | Some (Gave_up reason) -> Some (gave_up env (state ^ " for deadlocks") reason)
        | Some Unreached | None -> None)
      non_terminal
  in
  let budget_note =
    if completed_depth < env.depth then
      [
        make ~line:env.spec.initial.init_line Note Unknown []
          (Printf.sprintf
             "bounded model checking stopped at depth %d (of %d): the bounded search budget of %s \
              ran out (raise it with --bmc-budget)"
             completed_depth env.depth (seconds env.bmc_budget_ms));
      ]
    else []
  in
  let unreached_vacuity =
    List.filteri
      (fun i _ ->
        match outcome (Vacuity i) with
        | Unreached -> true
        | Reached _ | Reached_reordered _ | Gave_up _ -> false)
      vacuity
  in
  (settled_candidates @ reachability @ deadlocks @ budget_note, completed_depth, unreached_vacuity)
