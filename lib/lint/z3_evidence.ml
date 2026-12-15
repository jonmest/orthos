open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_rules
open Z3_bmc

let invariant_ids env = List.map fst env.invariants
let forbid_ids env = List.map (fun (id, _, _) -> id) (forbid_rules env.spec)

(* The invariants (first ID) or forbidden emissions (second) a one-step
   check could not establish *)
let flagged env candidates =
  let invariants = invariant_ids env and forbids = forbid_ids env in
  let flagging kind f =
    List.filter_map
      (fun c ->
        let finding = c.finding in
        if finding.kind = kind || finding.kind = Unknown then f finding.rule_ids else None)
      candidates
  in
  ( flagging InvariantViolation (function
      | [ _; inv ] when List.mem inv invariants -> Some inv
      | _ -> None),
    flagging ForbiddenEmit (function
      | [ forbid; _ ] when List.mem forbid forbids -> Some forbid
      | _ -> None) )

(* The largest subset of the invariants [ids] that is inductive on its
   own: every transition from a state satisfying all of them preserves
   each. With the initial states (which satisfy every invariant) this
   proves them for all reachable states. Drop any that a transition can
   break while only the others are assumed, until none is dropped; Z3
   giving up drops it too, so the set never claims too much. *)
let largest_inductive env les ids =
  let transitions =
    List.filter_map
      (fun le ->
        match le.outcome with
        | Transition _ ->
            Some (guard env le, Symbolic.invariants env.sym (Ts.post env.ts env.s env.e le.rule.id))
        | Reject _ | Ignore _ -> None)
      les
  in
  let rec fix kept =
    let s = solver env in
    Symbolic.add env.sym s env.axioms;
    Symbolic.add env.sym s (List.map (fun id -> List.assoc id env.invariants) kept);
    let preserved inv_id =
      List.for_all
        (fun (g, post) ->
          with_solver s (fun s ->
              Symbolic.add env.sym s [ g; Z3.Boolean.mk_not env.ctx (List.assoc inv_id post) ];
              Z3.Solver.check s [] = UNSATISFIABLE))
        transitions
    in
    match List.filter preserved kept with
    | still when List.length still = List.length kept -> kept
    | still -> fix still
  in
  fix ids

(* The invariants proved inductive: starting from those the one-step
   check did not flag *)
let inductive_invariants env les ~flagged =
  let unflagged = List.filter (fun id -> not (List.mem id flagged)) (invariant_ids env) in
  (* With nothing flagged, the one-step check already assumed exactly these *)
  if flagged = [] then unflagged else largest_inductive env les unflagged

(* The strongest evidence for each invariant and forbidden emission, in
   rule order, before unbounded proofs. [findings] are the settled ones;
   [searched] is the depth paths were checked to (0 when they were not). *)
let evidence env candidates findings ~proved_invariants ~searched =
  let _, flagged_forbids = flagged env candidates in
  let all_proved = List.length proved_invariants = List.length env.invariants in
  let violated =
    List.filter_map
      (fun f ->
        match (f.rule_ids, f.counterexample) with
        | [ _; inv ], Some _ when f.kind = InvariantViolation -> Some inv
        | [ forbid; _ ], Some _ when f.kind = ForbiddenEmit -> Some forbid
        | _ -> None)
      findings
  in
  let level id ~proved =
    if List.mem id violated then Violated else if proved then Proved Inductive else Bounded searched
  in
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | Ubiquitous _ | StateDriven _ ->
          Some
            {
              subject = Rule rule.id;
              level = level rule.id ~proved:(List.mem rule.id proved_invariants);
            }
      | StateForbidEmit _ ->
          Some
            {
              subject = Rule rule.id;
              level = level rule.id ~proved:(all_proved && not (List.mem rule.id flagged_forbids));
            }
      (* {!Temporal} settles temporal rules on a system with monitors *)
      | Temporal _ | EventDriven _ -> None)
    env.spec.rules
