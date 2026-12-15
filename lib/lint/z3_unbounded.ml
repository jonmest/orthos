open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_bmc
open Z3_evidence

(* A safety rule, as Spacer checks it *)
type safety =
  | Invariant of string
  | Forbid of { id : string; state : string; commands : string list }

let safety_rule env id =
  match List.find_opt (fun (r : rule) -> r.id = id) env.spec.rules with
  | Some { kind = Ubiquitous _ | StateDriven _; _ } -> Invariant id
  | Some { kind = StateForbidEmit { state; commands; _ }; _ } -> Forbid { id; state; commands }
  | Some { kind = Temporal _ | EventDriven _; _ } | None ->
      invalid_arg ("Z3_check.safety_rule: " ^ id ^ " is not an invariant or a forbidden emission")

let safety_id = function Invariant id | Forbid { id; _ } -> id
let invariant_at env st id = List.assoc id (Symbolic.invariants env.sym st)
let forbidden_at env st e state commands = Ts.emits_in env.ts st e ~state commands

let bad_of env = function
  | Invariant id -> Chc.Bad_state (fun st -> Z3.Boolean.mk_not env.ctx (invariant_at env st id))
  | Forbid { state; commands; _ } -> Chc.Bad_step (fun st e -> forbidden_at env st e state commands)

(* The rule a one-step finding against the safety rule blames, when no
   path exhibits it (or paths were not searched): it concerns states that
   may be unreachable, which is what an unbounded verdict settles *)
let unsettled safety f =
  match (f.counterexample, f.rule_ids, safety) with
  | None, [ rule; inv ], Invariant id when f.kind = InvariantViolation && inv = id -> Some rule
  | None, [ forbid; rule ], Forbid { id; _ } when f.kind = ForbiddenEmit && forbid = id -> Some rule
  | _ -> None

(* The raised expression states the lemma as the spec would: it
   type-checks as an invariant of the spec and means exactly the lemma *)
let states_exactly env lemma e =
  let suggested =
    {
      id = "suggested";
      kind = Ubiquitous { entity = env.spec.entity_name; predicate = e };
      line = 0;
      critical = false;
    }
  in
  errors
    (Ears.Typecheck.check ~imported_specs:env.imported_specs
       { env.spec with rules = env.spec.rules @ [ suggested ] })
  = []
  && with_solver env.bg (fun s ->
      Symbolic.add env.sym s
        [
          Z3.Boolean.mk_not env.ctx
            (Z3.Boolean.mk_iff env.ctx lemma (Symbolic.lower env.sym env.s [] e));
        ];
      Z3.Solver.check s [] = UNSATISFIABLE)

(* The lemmas as one expression, in spec syntax where they have one, and
   what the author can do with it *)
let suggestion env lemmas : suggestion * string =
  let raised = List.map (fun l -> (l, Symbolic.to_expr env.sym env.s l)) lemmas in
  let cannot why =
    Printf.sprintf "the spec language cannot state it%s, but the proof does not need it to" why
  in
  match List.filter_map snd raised with
  | e :: es when List.length es + 1 = List.length lemmas ->
      let conj = List.fold_left (fun l r -> BinOp (And, l, r)) e es in
      let stateable = List.for_all2 (fun (l, _) e -> states_exactly env l e) raised (e :: es) in
      let advice =
        if stateable then "consider adding it as a rule to make the proof local"
        else
          match List.sort_uniq String.compare (calls conj) with
          | [] -> cannot ""
          | fns -> cannot (Printf.sprintf " (it uses %s)" (String.concat ", " fns))
      in
      ({ invariant = string_of_expr conj; stateable }, advice)
  | _ ->
      ( {
          invariant =
            String.concat " and "
              (List.map
                 (fun (l, e) ->
                   match e with
                   | Some e -> "(" ^ string_of_expr e ^ ")"
                   | None -> Z3.Expr.to_string l)
                 raised);
          stateable = false;
        },
        cannot "" )

(* How a rule with a certificate is proved, with the note showing the
   inductive invariant the proof needed beyond [inductive] (the invariants
   proved inductive) and [goal] (the rule itself). Needing nothing more, the
   spec's inductive invariants imply it: an inductive proof. *)
let proved env safety cert ~by ~inductive ~goal ~blamed ~timeout_ms =
  let bad = bad_of env safety in
  let cert =
    Option.value (Chc.minimize env.ts ~timeout_ms ~inductive ~goal bad cert) ~default:cert
  in
  match Chc.lemmas cert env.s with
  | [] -> (Inductive, None)
  | lemmas ->
      let suggested, advice = suggestion env lemmas in
      let claim =
        match (safety, blamed) with
        | Invariant _, [] -> ""
        | Invariant _, rules ->
            Printf.sprintf
              ", though it is not inductive on its own: %s can break it, but only from states that \
               are not reachable"
              (String.concat ", " rules)
        | Forbid { state; commands; _ }, _ ->
            Printf.sprintf ": no reachable state lets a rule emit %s in %s"
              (String.concat " or " commands) state
      in
      let id = safety_id safety in
      let proved_by =
        match by with Strengthened -> "with inferred lemmas" | Inductive | Spacer -> "by Spacer"
      in
      ( by,
        Some
          (finding env Note SuggestedInvariant [ id ] ~suggestion:suggested
             (Printf.sprintf
                "%s holds in every reachable state (proved %s)%s. It is implied by this inductive \
                 invariant: %s; %s"
                id proved_by claim suggested.invariant advice)) )

(* Replay a path of [n] steps that Spacer found with bounded model
   checking, which finds the shortest path to the violation *)
let deeper_violation env safety n =
  let target, depth =
    match safety with
    | Invariant id ->
        (Bmc.At_state ((), fun st -> Z3.Boolean.mk_not env.ctx (invariant_at env st id)), n)
    | Forbid { state; commands; _ } ->
        (Bmc.At_step ((), fun st e -> forbidden_at env st e state commands), n + 1)
  in
  match Bmc.search env.ts ~depth [ target ] with
  | [ ((), (Reached path | Reached_reordered { path; _ })) ] -> (
      let rule =
        match List.rev path.steps with
        | { outcome = Transitioned rule; _ } :: _ -> rule
        | { outcome = Rejected _ | Ignored _ | Unhandled; _ } :: _ | [] ->
            invalid_arg "Z3_check: a path violating a safety rule ends in a transition"
      in
      let deeper =
        Printf.sprintf
          "on a path of %s from a valid initial state, longer than the bounded search (found by \
           Spacer; counterexample below; witness is the pre-state of its last step)"
          (steps (List.length path.steps))
      in
      let witness = path_witness env path (List.map fst env.spec.fields) in
      match safety with
      | Invariant id ->
          Ok
            (finding env Error InvariantViolation [ rule; id ] ?witness ~counterexample:path
               (Printf.sprintf "transition %s violates invariant %s %s" rule id deeper))
      | Forbid { id; state; commands } ->
          Ok
            (finding env Error ForbiddenEmit [ id; rule ] ?witness ~counterexample:path
               (Printf.sprintf "%s fires in %s and emits %s, which %s forbids there, %s" rule state
                  (String.concat " or " commands) id deeper)))
  | [ ((), Gave_up reason) ] -> Error reason
  | [ ((), Unreached) ] | [] | _ :: _ :: _ ->
      Error
        (Printf.sprintf "Spacer found a path of %s, which bounded model checking did not replay"
           (steps n))

(* Settle each safety rule that is still only bounded with Spacer, in rule
   order: proved (noting the inductive invariant the proof needed, when
   the spec does not state it), violated on a path longer than the
   bounded search, or still bounded, saying why. Certificates found for
   earlier rules may already prove later ones. *)
let default_bmc_budget_ms = 10_000
let default_proof_budget_ms = Chc.default_budget_ms

(* When Spacer cannot settle a rule (it does not take pure functions, or
   it times out), the invariants and template facts that are inductive
   together may still prove it: worked out once, within one rule's time *)
let strengthener env =
  let strengthened = ref None in
  fun ~timeout_ms ->
    match !strengthened with
    | Some certs -> certs
    | None ->
        let certs =
          Option.to_list
            (Houdini.certificate env.ts ~timeout_ms
               (Lemmas.candidates ~templates:true env.ts
                  ~monitors:(List.map fst (Symbolic.monitors env.sym))))
        in
        strengthened := Some certs;
        certs

(* Each rule gets [timeout_ms] for the proof and as much again to minimize
   its certificate, but no more than what is left of [budget_ms] for all
   rules together: once it is spent, the remaining rules stay bounded *)
let unbounded env ~timeout_ms ~budget_ms ~proved_invariants findings evidence =
  let deadline = Unix.gettimeofday () +. (float_of_int budget_ms /. 1000.) in
  let left () = int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.) in
  let bound searched =
    if searched > 0 then Printf.sprintf "model-checked to depth %d" searched
    else "checked one step from valid states"
  in
  (* The rules left when the budget ran out, with their bound *)
  let skipped = ref [] in
  (* Inductive on their own, each: the invariants proved inductive, and
     every certificate Spacer found so far *)
  let inductive =
    Chc.of_lemmas env.ts (fun st -> List.map (invariant_at env st) proved_invariants)
  in
  let strengthen = strengthener env in
  let findings, evidence, _ =
    List.fold_left
      (fun (findings, evidence, known) (e : evidence) ->
        match (e.subject, e.level) with
        | (Rule _ | Obligation _ | Correlation _), (Proved _ | Violated)
        | (Obligation _ | Correlation _), Bounded _ ->
            (findings, evidence, known)
        | Rule id, Bounded searched -> (
            let safety = safety_rule env id in
            let set level =
              List.map
                (fun (e' : evidence) -> if e'.subject = e.subject then { e' with level } else e')
                evidence
            in
            let gave_up reason =
              ( findings
                @ [
                    finding env Note Unknown [ id ]
                      (Printf.sprintf "Spacer could not prove or refute %s (%s), so it is %s only"
                         id reason (bound searched));
                  ],
                evidence,
                known )
            in
            if left () <= 0 then (
              skipped := !skipped @ [ (id, searched) ];
              (findings, evidence, known))
            else
              let timeout_ms = min timeout_ms (left ()) in
              let bad = bad_of env safety in
              let on_proved ~by cert =
                let inductive st = List.map (invariant_at env st) proved_invariants in
                let goal st =
                  match safety with Invariant id -> [ invariant_at env st id ] | Forbid _ -> []
                in
                let blamed = List.filter_map (unsettled safety) findings in
                let timeout_ms = min timeout_ms (max 1 (left ())) in
                let how, note = proved env safety cert ~by ~inductive ~goal ~blamed ~timeout_ms in
                ( List.filter (fun f -> Option.is_none (unsettled safety f)) findings
                  @ Option.to_list note,
                  set (Proved how),
                  known @ [ cert ] )
              in
              match Chc.prove env.ts ~timeout_ms ~known bad with
              | Proved cert -> on_proved ~by:Spacer cert
              | Reachable n -> (
                  match deeper_violation env safety n with
                  | Ok violation ->
                      (* It replaces the one-step finding against the same pair *)
                      let replaced f =
                        Option.is_some (unsettled safety f) && f.rule_ids = violation.rule_ids
                      in
                      ( List.filter (fun f -> not (replaced f)) findings @ [ violation ],
                        set Violated,
                        known )
                  | Error reason -> gave_up reason)
              | Unknown reason -> (
                  let timeout_ms = min timeout_ms (max 1 (left ())) in
                  match Chc.by_lemmas env.ts ~timeout_ms (known @ strengthen ~timeout_ms) bad with
                  | Some cert -> on_proved ~by:Strengthened cert
                  | None -> gave_up reason)))
      (findings, evidence, [ inductive ])
      evidence
  in
  (* One note for all the rules Spacer did not try, per bound *)
  let budget_notes =
    List.sort_uniq compare (List.map snd !skipped)
    |> List.map (fun searched ->
        let ids =
          List.filter_map (fun (id, k) -> if k = searched then Some id else None) !skipped
        in
        let they_are = match ids with [ _ ] -> "it is" | _ -> "they are" in
        finding env Note Unknown ids
          (Printf.sprintf
             "Spacer did not try %s: the proof budget of %s for all safety rules ran out (raise it \
              with --proof-budget), so %s %s only"
             (String.concat ", " ids) (seconds budget_ms) they_are (bound searched)))
  in
  (findings @ budget_notes, evidence)

(* The states bounded model checking reported unreachable *)
let unreachable_states findings =
  List.filter_map (fun f -> if f.kind = UnreachableState then f.about_state else None) findings

(* The inductive invariant, in spec syntax, that a certificate of a
   vacuity proof shows beyond the invariants proved inductive *)
let explain env ~proved_invariants ~timeout_ms bad cert =
  let inductive st = List.map (invariant_at env st) proved_invariants in
  let cert =
    Option.value
      (Chc.minimize env.ts ~timeout_ms ~inductive ~goal:(fun _ -> []) bad cert)
      ~default:cert
  in
  match Chc.lemmas cert env.s with
  | [] -> None
  | lemmas -> (
      match suggestion env lemmas with
      | { invariant; stateable = true }, _ -> Some invariant
      | { stateable = false; _ }, _ -> None)
