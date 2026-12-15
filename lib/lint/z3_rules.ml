open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage
open Z3_env
open Z3_invariants

(* The guard can hold under the invariants *)
let check_dead env le =
  with_solver env.bg_tracked (fun s ->
      Symbolic.assert_and_track env.sym s (guard env le) (Z3.Boolean.mk_const_s env.ctx le.rule.id);
      match Z3.Solver.check s [] with
      | SATISFIABLE -> []
      | UNSATISFIABLE ->
          [
            finding env Error DeadTransition (core s)
              (Printf.sprintf "guard of %s can never hold under the invariants (unsat core shown)"
                 le.rule.id);
          ]
      | UNKNOWN -> [ unknown env s [ le.rule.id ] "dead transition" ])

let forbid_rules (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | StateForbidEmit { state; commands; _ } -> Some (rule.id, state, commands)
      | Ubiquitous _ | StateDriven _ | Temporal _ | EventDriven _ -> None)
    spec.rules

(* The rule cannot fire in a state that forbids a command it emits *)
let check_forbidden env le commands =
  List.filter_map
    (fun (forbid_id, state, forbidden) ->
      let emitted =
        List.filter_map
          (fun (c : command_emit) ->
            if List.mem c.cmd_name forbidden then Some c.cmd_name else None)
          commands
      in
      if emitted = [] then None
      else
        with_solver env.bg (fun s ->
            Symbolic.add env.sym s [ guard env le; Symbolic.in_state env.sym env.s state ];
            match Z3.Solver.check s [] with
            | SATISFIABLE ->
                let fields = state_field :: guard_fields le in
                let what verb =
                  Printf.sprintf "in %s and %s %s, which %s forbids there" state verb
                    (String.concat ", " emitted) forbid_id
                in
                Some
                  {
                    finding =
                      finding env Error ForbiddenEmit [ forbid_id; le.rule.id ]
                        ?witness:(witness_of env s ~fields ~params:(typed_params env le.event))
                        (Printf.sprintf "%s can fire %s" le.rule.id (what "emit"));
                    triage =
                      Some
                        {
                          target =
                            at_step (fun st e ->
                                Z3.Boolean.mk_and env.ctx
                                  [
                                    Symbolic.in_state env.sym st state;
                                    Ts.fires env.ts st e le.rule.id;
                                  ]);
                          fields;
                          reached =
                            Printf.sprintf "%s fires %s (counterexample below)" le.rule.id
                              (what "emits");
                          unreached =
                            (fun depth ->
                              Printf.sprintf
                                "%s could fire %s, but only in states not reached within %s \
                                 (witness is such a state)"
                                le.rule.id (what "emit") (steps depth));
                        };
                  }
            | UNKNOWN ->
                Some (settled (unknown env s [ forbid_id; le.rule.id ] "forbidden emission"))
            | UNSATISFIABLE -> None))
    (forbid_rules env.spec)

(* Inductive invariant preservation: invariants(s) /\ guard(s, e) =>
   invariants(s') *)
let check_inductive env le =
  let post = Ts.post env.ts env.s env.e le.rule.id in
  with_solver env.bg (fun s ->
      Symbolic.add env.sym s [ guard env le ];
      List.filter_map
        (fun (inv_id, post_inv) ->
          with_solver s (fun s ->
              Symbolic.add env.sym s [ Z3.Boolean.mk_not env.ctx post_inv ];
              match Z3.Solver.check s [] with
              | SATISFIABLE ->
                  let fields = List.map fst env.spec.fields in
                  Some
                    {
                      finding =
                        finding env Error InvariantViolation [ le.rule.id; inv_id ]
                          ?witness:(witness_of env s ~fields ~params:(typed_params env le.event))
                          (Printf.sprintf
                             "transition %s can violate post-state invariant %s (witness is the \
                              pre-state)"
                             le.rule.id inv_id);
                      triage =
                        Some
                          {
                            (* Blame the rule only for the step that first breaks
                               the invariant: it held in every state before *)
                            target =
                              (fun id ->
                                Bmc.First_break
                                  ( id,
                                    (fun st -> List.assoc inv_id (Symbolic.invariants env.sym st)),
                                    fun st e ->
                                      let after =
                                        List.assoc inv_id
                                          (Symbolic.invariants env.sym
                                             (Ts.post env.ts st e le.rule.id))
                                      in
                                      Z3.Boolean.mk_and env.ctx
                                        [
                                          Ts.fires env.ts st e le.rule.id;
                                          Z3.Boolean.mk_not env.ctx after;
                                        ] ));
                            fields;
                            reached =
                              Printf.sprintf
                                "transition %s violates invariant %s on a path from a valid \
                                 initial state (counterexample below; witness is the pre-state of \
                                 its last step)"
                                le.rule.id inv_id;
                            unreached =
                              (fun depth ->
                                Printf.sprintf
                                  "transition %s can violate post-state invariant %s from a \
                                   pre-state that satisfies every invariant (witness), but no such \
                                   pre-state is reached within %s of a valid initial state: %s is \
                                   not inductive, and proving it beyond that depth needs a \
                                   stronger invariant"
                                  le.rule.id inv_id (steps depth) inv_id);
                          };
                    }
              | UNKNOWN ->
                  Some (settled (unknown env s [ le.rule.id; inv_id ] "post-state invariant"))
              | UNSATISFIABLE -> None))
        (Symbolic.invariants env.sym post))

(* A terminal state is final: no transition may change the state in it.
   A rule that leaves the status and every field as they are (such as
   [shall stay and emit ...]) may still fire there. *)
let check_terminal_exit env le =
  let changes st e =
    Z3.Boolean.mk_not env.ctx (Symbolic.equal env.sym st (Ts.post env.ts st e le.rule.id))
  in
  List.filter_map
    (fun state ->
      with_solver env.bg (fun s ->
          Symbolic.add env.sym s
            [ guard env le; Symbolic.in_state env.sym env.s state; changes env.s env.e ];
          match Z3.Solver.check s [] with
          | SATISFIABLE ->
              let fields = state_field :: guard_fields le in
              let advice =
                Printf.sprintf
                  "a terminal state is final, so no rule may change the state in it: exclude %s \
                   from the guard, or remove it from `terminal`"
                  state
              in
              Some
                {
                  finding =
                    finding env ~state ~event:le.event Error TerminalExit [ le.rule.id ]
                      ?witness:(witness_of env s ~fields ~params:(typed_params env le.event))
                      (Printf.sprintf "%s can change the state in terminal state %s; %s" le.rule.id
                         state advice);
                  triage =
                    Some
                      {
                        target =
                          at_step (fun st e ->
                              Z3.Boolean.mk_and env.ctx
                                [
                                  Symbolic.in_state env.sym st state;
                                  Ts.fires env.ts st e le.rule.id;
                                  changes st e;
                                ]);
                        fields;
                        reached =
                          Printf.sprintf
                            "%s changes the state in terminal state %s (counterexample below); %s"
                            le.rule.id state advice;
                        unreached =
                          (fun depth ->
                            Printf.sprintf
                              "%s can change the state in terminal state %s, but only in states \
                               not reached within %s (witness is such a state); %s"
                              le.rule.id state (steps depth) advice);
                      };
                }
          | UNKNOWN -> Some (settled (unknown env s [ le.rule.id ] "terminal state"))
          | UNSATISFIABLE -> None))
    (terminal_states env.spec)

let check_rule env le =
  match check_dead env le with
  | _ :: _ as dead -> List.map settled dead
  | [] -> (
      match le.outcome with
      (* A reject or ignore leaves the state unchanged and emits nothing,
         so it trivially preserves the invariants and respects forbidden
         emissions *)
      | Reject _ | Ignore _ -> []
      | Transition { commands; _ } ->
          check_forbidden env le commands @ check_inductive env le @ check_terminal_exit env le)
