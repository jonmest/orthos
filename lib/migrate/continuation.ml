open Ears.Ast
open Smt
module F = Ears.Finding
module P = Ears.Migration_plan
module Mm = Map
module Ts = Transition_system

type origin = Old_invariants | Old_certificate
type result = { findings : F.finding list; evidence : (F.subject * F.level) list; origin : origin }

(* What must hold in every state reachable from a migrated entity *)
type property =
  | Invariant of string
  | Forbid of { id : string; state : string; commands : string list }
  | Release of string  (** the resource is released before the lifecycle ends *)

let subject = function
  | Invariant id | Forbid { id; _ } -> F.Rule id
  | Release resource -> F.Obligation resource

let properties (spec : spec) ~resources =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | Ubiquitous _ | StateDriven _ -> Some (Invariant rule.id)
      | StateForbidEmit { state; commands; _ } -> Some (Forbid { id = rule.id; state; commands })
      (* A temporal rule's monitor reads the entity's history, which a
         migrated entity does not carry *)
      | Temporal _ | EventDriven _ -> None)
    spec.rules
  @ match terminal_states spec with [] -> [] | _ :: _ -> List.map (fun r -> Release r) resources

(* A finding on a path from a migrated entity: through the migration,
   from the old spec's path to the old entity *)
let finding ~severity ~kind (entity : Mm.origin) ids ~head path =
  let clause_ids, counterexample, migrated_by =
    match entity.clause with
    | Some c ->
        ( [ c.id ],
          Mm.through entity.path c path,
          Printf.sprintf "an entity of %s that %s migrates to %s" c.source c.id c.target )
    | None -> ([], path, "a migrated entity")
  in
  F.make ~witness:entity.fields ~counterexample
    ?line:(Option.bind entity.clause (fun (c : P.clause) -> c.line))
    ?state:(Option.map (fun (c : P.clause) -> c.source) entity.clause)
    severity kind (clause_ids @ ids)
    (Printf.sprintf
       "%s %s (counterexample below: the old spec's path to the entity, the migration, then the \
        new version's path)"
       migrated_by head)

let last_rule (path : F.counterexample) =
  match List.rev path.steps with
  | { outcome = Transitioned rule; _ } :: _ -> [ rule ]
  | { outcome = Rejected _ | Ignored _ | Unhandled; _ } :: _ | [] -> []

let final_status (path : F.counterexample) =
  let last = match List.rev path.steps with step :: _ -> step.state | [] -> path.initial in
  match List.assoc_opt state_field last with
  | Some (F.State s) -> s
  | Some (F.Int _ | Bool _ | String _ | Enum _ | Set _ | Map _ | Opaque _) | None ->
      "a terminal state"

let deeper_note deeper = if deeper then "; Spacer found it, longer than the bounded search" else ""

(* A [@critical] rule of the new version needs a proof, as under
   [require_proof] *)
let critical (spec : spec) : F.subject -> bool = function
  | Rule id -> List.exists (fun (r : rule) -> r.id = id && r.critical) spec.rules
  | Obligation _ | Correlation _ -> false

let settled_properties spec ~depth ~require_proof verdicts =
  List.map
    (fun (p, (verdict : Mm.origin Safety.verdict)) ->
      match verdict with
      | Proved { by; _ } -> ([], (subject p, F.Proved by))
      | Violated { path; reading = entity; deeper } ->
          let f =
            let error ids head =
              finding ~severity:F.Error ~kind:F.MigrationReachesViolation entity ids ~head path
            in
            match p with
            | Invariant id ->
                error
                  (last_rule path @ [ id ])
                  (Printf.sprintf
                     "and then breaks %s in the new version: %s leads it to a state where %s \
                      fails%s"
                     id
                     (String.concat "" (last_rule path))
                     id (deeper_note deeper))
            | Forbid { id; state; commands } ->
                error (id :: last_rule path)
                  (Printf.sprintf "and then emits %s in %s in the new version, which %s forbids%s"
                     (String.concat " or " commands) state id (deeper_note deeper))
            | Release r ->
                error (last_rule path)
                  (Printf.sprintf
                     "and then leaks %s in the new version: %s ends its lifecycle in %s with a \
                      unit of it still held, which nothing releases; release it before the \
                      lifecycle ends%s"
                     r
                     (String.concat "" (last_rule path))
                     (final_status path) (deeper_note deeper))
          in
          ([ f ], (subject p, F.Violated))
      | Bounded reason when require_proof || critical spec (subject p) ->
          let who = if critical spec (subject p) then "a @critical rule" else "--require-proof" in
          ( [
              F.make F.Error F.MigrationReachesViolation
                [ F.subject_name (subject p) ]
                (Printf.sprintf
                   "%s is not proved for migrated entities: no path from one breaks it within %s, \
                    but %s; %s needs a proof"
                   (F.subject_name (subject p))
                   (Triage.steps depth) reason who);
            ],
            (subject p, F.Bounded depth) )
      | Bounded _ -> ([], (subject p, F.Bounded depth)))
    verdicts

(* Deadlocks: bounded model checking only, as lint does. A state where
   the new version's own entities get stuck too is lint's finding. *)
let deadlocks map ts ~read ~depth spec =
  let n = Mm.new_sym map in
  let terminals = terminal_states spec in
  if depth <= 0 then []
  else
    (* Judged over the states that satisfy the new invariants, as lint
       judges them *)
    let cx = Mm.one_step map `New ~depth () in
    let stuck_in state =
      match Ts.exits ts (cx.background ()) cx.s cx.e state with
      | Always_some -> None
      | Sink -> Some (Bmc.At_state (state, fun st -> Symbolic.in_state n st state))
      | Not_always -> Some (Bmc.At_state (state, Ts.stuck_in ts state))
    in
    let non_terminal =
      List.filter_map
        (fun st ->
          if List.mem st terminals then None else Option.map (fun t -> (st, t)) (stuck_in st))
        spec.states
    in
    let own =
      List.filter_map
        (fun (state, (outcome : Bmc.outcome)) ->
          match outcome with
          | Reached _ | Reached_reordered _ -> Some state
          | Unreached | Gave_up _ -> None)
        (Bmc.search (Mm.new_ts map) ~depth (List.map snd non_terminal))
    in
    Bmc.search_reading ts ~depth ~read
      (List.filter_map
         (fun (st, target) -> if List.mem st own then None else Some target)
         non_terminal)
    |> List.filter_map (fun (state, outcome, reading) ->
        match ((outcome : Bmc.outcome), reading) with
        | (Reached path | Reached_reordered { path; _ }), Some entity ->
            Some
              (finding ~severity:F.Warning ~kind:F.MigrationDeadlock entity [] path
                 ~head:
                   (Printf.sprintf
                      "and then gets stuck in %s in the new version, where no transition can fire; \
                       add a transition out of %s, or migrate such entities elsewhere"
                      state state))
        | Gave_up reason, _ ->
            Some
              (F.make F.Error F.Unknown []
                 (Printf.sprintf
                    "Z3 returned unknown while checking migrated entities in %s for deadlocks: %s"
                    state reason))
        | (Reached _ | Reached_reordered _ | Unreached), _ -> None)

let check map ~certificates ~depth ~timeout_ms ~budget ~require_proof =
  let n = Mm.new_sym map in
  let spec = Symbolic.spec n in
  let ctx = Mm.context map in
  let assumed st = List.concat_map (fun cert -> Chc.lemmas cert st) certificates in
  let origin = match certificates with [] -> Old_invariants | _ :: _ -> Old_certificate in
  let terminals = terminal_states spec in
  let in_terminal st = Z3.Boolean.mk_or ctx (List.map (Symbolic.in_state n st) terminals) in
  let zero = Z3.Arithmetic.Integer.mk_numeral_i ctx 0 in
  let holding st r = Z3.Arithmetic.mk_gt ctx (Symbolic.held st r) zero in
  (* A migrated entity that breaks an invariant is refused by [restore]
     (M3), and one migrated into a terminal state holding a unit is a leak
     at migration time ({!Migration}): neither continues *)
  let admitted s =
    Mm.valid n s
    @ List.map
        (fun r -> Z3.Boolean.mk_not ctx (Z3.Boolean.mk_and ctx [ in_terminal s; holding s r ]))
        (Symbolic.resources n)
  in
  let from = Mm.continue_from map ~depth ~assumed ~admitted () in
  let ts = from.searched in
  let bad = function
    | Invariant id ->
        Chc.Bad_state (fun st -> Z3.Boolean.mk_not ctx (List.assoc id (Symbolic.invariants n st)))
    | Forbid { state; commands; _ } ->
        Chc.Bad_step (fun st e -> Ts.emits_in ts st e ~state commands)
    | Release r -> Chc.Bad_state (fun st -> Z3.Boolean.mk_and ctx [ in_terminal st; holding st r ])
  in
  let read _ model _ = from.origin model in
  let props = properties spec ~resources:(Symbolic.resources n) in
  let verdicts =
    Safety.settle ts ~depth ~timeout_ms ~budget ~proofs:from.proved ~read
      (List.map (fun p -> (p, bad p)) props)
  in
  let settled = settled_properties spec ~depth ~require_proof verdicts in
  let deadlocks = deadlocks map ts ~read ~depth spec in
  { findings = List.concat_map fst settled @ deadlocks; evidence = List.map snd settled; origin }
