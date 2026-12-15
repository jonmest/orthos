open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_rules

(* Under [condition] (and the invariants), the two rules of one event
   have the same outcome: the same reject or ignore reason, or the same
   state after the step and the same commands with the same arguments *)
let same_outcome env a b ~condition =
  match (a.outcome, b.outcome) with
  | Reject x, Reject y | Ignore x, Ignore y -> x = y
  | Transition ta, Transition tb ->
      List.map (fun c -> c.cmd_name) ta.commands = List.map (fun c -> c.cmd_name) tb.commands
      &&
      let params = Ts.params_of env.e a.event in
      let lower = Symbolic.lower env.sym env.s params in
      let args =
        List.concat
          (List.map2
             (fun (x : command_emit) (y : command_emit) ->
               List.map2
                 (fun p q -> Z3.Boolean.mk_eq env.ctx (lower p) (lower q))
                 x.cmd_args y.cmd_args)
             ta.commands tb.commands)
      in
      let same =
        Symbolic.equal env.sym
          (Ts.post env.ts env.s env.e a.rule.id)
          (Ts.post env.ts env.s env.e b.rule.id)
        :: args
      in
      let s = background env in
      Z3.Solver.add s [ condition; Z3.Boolean.mk_not env.ctx (Z3.Boolean.mk_and env.ctx same) ];
      Z3.Solver.check s [] = UNSATISFIABLE
  | (Transition _ | Reject _ | Ignore _), _ -> false

(* Of two overlapping rules [a] (first in rule order) and [b], the one
   that adds nothing: every input it matches the other matches too, with
   the same outcome. When both match the same inputs, the later one never
   fires. Checked on solvers of its own: the caller's holds the overlap. *)
let redundant env a b =
  let implies x y =
    let s = background env in
    Z3.Solver.add s [ guard env x; Z3.Boolean.mk_not env.ctx (guard env y) ];
    Z3.Solver.check s [] = UNSATISFIABLE
  in
  let subsumed narrow wide =
    implies narrow wide && same_outcome env narrow wide ~condition:(guard env narrow)
  in
  if subsumed b a then Some (b, a) else if subsumed a b then Some (a, b) else None

let redundant_rule env ~witness ~event (narrow, wide) =
  finding env Warning RedundantRule [ narrow.rule.id; wide.rule.id ] ?witness
    (Printf.sprintf
       "%s is redundant: every input of %s it matches, %s matches too, with the same outcome, so \
        it adds nothing (witness: an input both match); delete it, or narrow it if it was meant to \
        do something else"
       narrow.rule.id event wide.rule.id)

(* Two rules for the same event that can both fire *)
let check_overlaps env (event, les) =
  List.filter_map
    (fun (a, b) ->
      with_solver env.bg (fun s ->
          Symbolic.add env.sym s [ guard env a; guard env b ];
          match Z3.Solver.check s [] with
          | SATISFIABLE -> (
              let fields = (state_field :: guard_fields a) @ guard_fields b in
              match redundant env a b with
              | Some pair ->
                  let witness = witness_of env s ~fields ~params:(typed_params env event) in
                  Some (settled (redundant_rule env ~witness ~event pair))
              | None ->
                  let consequence =
                    Printf.sprintf
                      "generated code takes %s (first in rule order) while trace replay accepts \
                       either"
                      a.rule.id
                  in
                  let both =
                    Printf.sprintf "guards of %s and %s for event %s" a.rule.id b.rule.id event
                  in
                  Some
                    {
                      finding =
                        finding env Error OverlappingGuards [ a.rule.id; b.rule.id ]
                          ?witness:(witness_of env s ~fields ~params:(typed_params env event))
                          (Printf.sprintf "%s can both hold; %s" both consequence);
                      triage =
                        Some
                          {
                            target =
                              at_step (fun st e ->
                                  Z3.Boolean.mk_and env.ctx
                                    [
                                      Ts.event_is env.ts e event;
                                      Ts.guard env.ts st e a.rule.id;
                                      Ts.guard env.ts st e b.rule.id;
                                    ]);
                            fields;
                            reached =
                              Printf.sprintf
                                "%s both hold in the last step of a path from a valid initial \
                                 state (counterexample below); %s"
                                both consequence;
                            unreached =
                              (fun depth ->
                                Printf.sprintf
                                  "%s can both hold, but only in states not reached within %s \
                                   (witness is such a state); %s"
                                  both (steps depth) consequence);
                          };
                    })
          | UNKNOWN -> Some (settled (unknown env s [ a.rule.id; b.rule.id ] "overlapping guards"))
          | UNSATISFIABLE -> None))
    (pairs les)

(* For each state where some rule handles the event, inputs that no guard
   covers fall through to "no change" *)
let check_gaps env (event, les) =
  List.filter_map
    (fun state ->
      with_solver env.bg (fun s ->
          Symbolic.add env.sym s [ Symbolic.in_state env.sym env.s state ];
          let handlers =
            List.filter
              (fun le ->
                with_solver s (fun s ->
                    Symbolic.add env.sym s [ guard env le ];
                    Z3.Solver.check s [] <> UNSATISFIABLE))
              les
          in
          if handlers = [] then None
          else
            let ids = List.map (fun le -> le.rule.id) handlers in
            Symbolic.add env.sym s
              [
                Z3.Boolean.mk_not env.ctx (Z3.Boolean.mk_or env.ctx (List.map (guard env) handlers));
              ];
            match Z3.Solver.check s [] with
            | SATISFIABLE ->
                let fields =
                  List.concat_map guard_fields handlers |> List.filter (fun f -> f <> state_field)
                in
                let gap =
                  Printf.sprintf "%s in %s is unhandled for some inputs (no guard of %s holds)"
                    event state (String.concat ", " ids)
                in
                let advice =
                  "such inputs change nothing and emit nothing: handle them, or declare them with \
                   `shall reject with` or `shall ignore because`"
                in
                Some
                  {
                    finding =
                      finding env ~state ~event Warning CoverageGap ids
                        ?witness:(witness_of env s ~fields ~params:(typed_params env event))
                        (Printf.sprintf "%s; %s" gap advice);
                    triage =
                      Some
                        {
                          target =
                            at_step (fun st e ->
                                Z3.Boolean.mk_and env.ctx
                                  [
                                    Symbolic.in_state env.sym st state;
                                    Ts.event_is env.ts e event;
                                    Ts.unhandled env.ts st e;
                                  ]);
                          fields;
                          reached =
                            Printf.sprintf
                              "%s, as the last step of the counterexample below shows; %s" gap
                              advice;
                          unreached =
                            (fun depth ->
                              Printf.sprintf
                                "%s, but only in states not reached within %s (witness is such a \
                                 state)"
                                gap (steps depth));
                        };
                  }
            | UNKNOWN -> Some (settled (unknown env s ids "coverage gap"))
            | UNSATISFIABLE -> None))
    env.spec.states
