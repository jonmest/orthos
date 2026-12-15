open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_invariants
open Z3_rules
open Z3_events
open Z3_bmc
open Z3_evidence
open Z3_unbounded
open Z3_restore

let default_bmc_budget_ms = Z3_unbounded.default_bmc_budget_ms
let default_proof_budget_ms = Z3_unbounded.default_proof_budget_ms

(* What the one-step checks of other modules need *)
let one_step env les : Triage.context =
  let event_fields event =
    state_field :: List.concat_map (fun le -> if le.event = event then guard_fields le else []) les
  in
  {
    ts = env.ts;
    s = env.s;
    e = env.e;
    background = (fun () -> background env);
    event_fields;
    witness =
      (fun solver ~fields ~event -> witness_of env solver ~fields ~params:(typed_params env event));
  }

let make_env ~imported_specs ~depth ~bmc_budget_ms (spec : spec) =
  let sym = Symbolic.create ~imported_specs spec in
  let s = Symbolic.fresh_state sym ~tag:"" in
  let ts = Ts.create sym in
  let ctx = Symbolic.context sym in
  let axioms = Symbolic.domain_axioms sym s in
  let invariants = Symbolic.invariants sym s in
  {
    spec;
    sym;
    ts;
    ctx;
    s;
    e = Ts.fresh_step ts ~tag:"";
    axioms;
    invariants;
    bg = mk_background ~sym ~axioms ~invariants ~tracked:false;
    bg_tracked = mk_background ~sym ~axioms ~invariants ~tracked:true;
    depth;
    bmc_budget_ms;
    imported_specs;
  }

let check_z3 ~imported_specs ~depth ~bmc_budget_ms ~proof_timeout_ms ~proof_budget_ms (spec : spec)
    : finding list * evidence list option =
  let env = make_env ~imported_specs ~depth ~bmc_budget_ms spec in
  let ts = env.ts in
  (* The invariants must be consistent; every other check would hold
     vacuously otherwise *)
  match Z3.Solver.check env.bg_tracked [] with
  | UNSATISFIABLE ->
      ( [
          finding env Error Contradiction (core env.bg_tracked)
            "static invariants are mutually unsatisfiable (unsat core shown); remaining checks \
             skipped because they would hold vacuously";
        ],
        None )
  | UNKNOWN ->
      ([ unknown env env.bg_tracked [] "static invariants (remaining checks skipped)" ], None)
  | SATISFIABLE -> (
      let les = event_rules spec in
      let by_event = group_by (fun le -> le.event) les in
      let initial = check_initial env in
      let candidates =
        List.concat_map (check_rule env) les
        @ List.concat_map (check_overlaps env) by_event
        @ List.concat_map (check_gaps env) by_event
        @ Replies.candidates (one_step env les)
        @ Idempotence.candidates (one_step env les)
        @ Crash.candidates (one_step env les)
        @ Races.candidates (one_step env les)
        @ Timer_races.candidates (one_step env les)
        @ Correlation.candidates (one_step env les)
        @ Ranges.candidates (one_step env les)
        @ Preconditions.candidates (one_step env les)
      in
      (* Without a valid initial state no path exists, and every bounded
         verdict would be vacuous *)
      match initial with
      | _ :: _ ->
          ( Contracts.unrealizable env.sym @ initial
            @ List.map (fun c -> c.finding) candidates
            @ find_redundancies env,
            None )
      | [] ->
          let dead =
            List.concat_map
              (fun c -> if c.finding.kind = DeadTransition then c.finding.rule_ids else [])
              candidates
          in
          let vacuity = Vacuity.candidates ts ~dead in
          let checked, searched, unreached_vacuity =
            if depth > 0 then bounded env candidates vacuity
            else (List.map (fun c -> c.finding) candidates, 0, vacuity)
          in
          let proved_invariants =
            inductive_invariants env les ~flagged:(fst (flagged env candidates))
          in
          let evidence = evidence env candidates checked ~proved_invariants ~searched in
          let started = Unix.gettimeofday () in
          let checked, evidence =
            if proof_timeout_ms > 0 then
              unbounded env ~timeout_ms:proof_timeout_ms ~budget_ms:proof_budget_ms
                ~proved_invariants checked evidence
            else (checked, evidence)
          in
          let checked =
            checked @ restore_gaps env candidates ~findings:checked ~evidence ~searched
          in
          (* Temporal rules, obligations and correlated replies share what
             is left of the proof budget *)
          let left () =
            proof_budget_ms - int_of_float ((Unix.gettimeofday () -. started) *. 1000.)
          in
          let temporal =
            Temporal.check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms:(left ()) spec
          in
          let obligations =
            Obligations.check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms:(left ()) spec
          in
          let correlation =
            Correlation.check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms:(left ()) spec
          in
          let roles =
            Roles.check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms:(left ()) spec
          in
          let redundancies = find_redundancies env in
          (* An invariant already reported as implied by others or by the
             types is not reported again as vacuous *)
          let reported = List.concat_map (fun f -> f.rule_ids) redundancies in
          let vacuous =
            Vacuity.settle ts ~timeout_ms:proof_timeout_ms
              ~budget:(Safety.budget (left ()))
              ~unreachable:(unreachable_states checked)
              ~explain:(explain env ~proved_invariants ~timeout_ms:proof_timeout_ms)
              (List.filter (fun c -> not (List.mem (Vacuity.rule_id c) reported)) unreached_vacuity)
          in
          ( Contracts.unrealizable env.sym @ checked @ temporal.findings @ obligations.findings
            @ correlation.findings @ roles.findings @ vacuous @ redundancies,
            Some
              (evidence @ temporal.evidence @ obligations.evidence @ correlation.evidence
             @ roles.evidence) ))

type result = { findings : finding list; evidence : evidence list option }

(* Type check first: the Z3 lowering assumes every name resolves and every
   expression is well-typed, so it only runs on a spec without type errors. *)
let lint ?(imported_specs : (string * spec) list = []) ?(depth = Bmc.default_depth)
    ?(bmc_budget_ms = default_bmc_budget_ms) ?(proof_timeout_ms = Chc.default_timeout_ms)
    ?(proof_budget_ms = default_proof_budget_ms) (spec : spec) =
  let type_findings = Ears.Typecheck.check ~imported_specs spec in
  if has_errors type_findings then { findings = type_findings; evidence = None }
  else
    let findings, evidence =
      check_z3 ~imported_specs ~depth ~bmc_budget_ms ~proof_timeout_ms ~proof_budget_ms
        (Ears.Elaborate.spec spec)
    in
    let critical = match evidence with Some ev -> Critical.check spec ev | None -> [] in
    {
      findings =
        type_findings
        @ Set_status.check ~imported_specs spec
        @ Timeouts.check spec @ findings @ critical;
      evidence;
    }

let check_spec ?imported_specs ?depth ?bmc_budget_ms ?proof_timeout_ms ?proof_budget_ms spec =
  (lint ?imported_specs ?depth ?bmc_budget_ms ?proof_timeout_ms ?proof_budget_ms spec).findings

let inductive_basis ?(imported_specs = []) spec =
  let spec = Ears.Elaborate.spec spec in
  let env = make_env ~imported_specs ~depth:0 ~bmc_budget_ms:0 spec in
  largest_inductive env (event_rules spec) (invariant_ids env)
