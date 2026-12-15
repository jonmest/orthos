open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

(* A transition rule, flattened *)
type transition = { rule : rule; event : string; commands : command_emit list }

let transitions (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; outcome = Transition { commands; _ }; _ } ->
          Some { rule; event; commands }
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

let advice =
  "make the duplicate a no-op: exclude the rule's own post-state from its guard (for example with \
   a condition its updates make false) and handle the repeat with `shall ignore because`, or \
   deduplicate the event in the shell and drop `at-least-once`"

(* [dup] handles the duplicate delivered in [st], the original's post-state,
   with an effect: it changes a field, or emits a command *)
let effective (cx : Triage.context) dup st e =
  let sym = Ts.symbolic cx.ts in
  let ctx = Symbolic.context sym in
  let changes = Z3.Boolean.mk_not ctx (Symbolic.equal sym st (Ts.post cx.ts st e dup.rule.id)) in
  Z3.Boolean.mk_and ctx
    [
      Ts.fires cx.ts st e dup.rule.id;
      (match dup.commands with [] -> changes | _ :: _ -> Z3.Boolean.mk_true ctx);
    ]

let candidate (cx : Triage.context) ~original ~dup =
  let sym = Ts.symbolic cx.ts in
  let ctx = Symbolic.context sym in
  let event = original.event in
  let solver = cx.background () in
  Symbolic.add (Ts.symbolic cx.ts) solver
    [
      Ts.well_formed cx.ts cx.e;
      Ts.fires cx.ts cx.s cx.e original.rule.id;
      effective cx dup (Ts.post cx.ts cx.s cx.e original.rule.id) cx.e;
    ];
  let ids =
    if dup.rule.id = original.rule.id then [ original.rule.id ]
    else [ original.rule.id; dup.rule.id ]
  in
  let line = original.rule.line in
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> None
  | UNKNOWN ->
      Some
        (Triage.settled
           (make ~line Error Unknown ids
              (Printf.sprintf "Z3 returned unknown while checking a duplicate %s after %s: %s" event
                 original.rule.id
                 (Z3.Solver.get_reason_unknown solver))))
  | SATISFIABLE ->
      let does =
        match dup.commands with
        | [] -> "changes the state again"
        | commands ->
            Printf.sprintf "emits %s again"
              (String.concat ", " (List.map (fun (c : command_emit) -> c.cmd_name) commands))
      in
      let handled_by =
        if dup.rule.id = original.rule.id then Printf.sprintf "fires %s again, which" dup.rule.id
        else Printf.sprintf "is handled by %s, which" dup.rule.id
      in
      let head =
        Printf.sprintf
          "%s is not idempotent: %s is delivered at least once, and a duplicate delivered right \
           after %s handled it (same params) %s %s"
          original.rule.id event original.rule.id handled_by does
      in
      let fields = cx.event_fields event in
      Some
        {
          Triage.finding =
            make ~line ~event Error NonIdempotent ids
              ?witness:(cx.witness solver ~fields ~event)
              (Printf.sprintf "%s (witness is the state before the original delivery); %s" head
                 advice);
          triage =
            Some
              {
                target =
                  (fun id ->
                    Bmc.Twice
                      ( id,
                        fun st e st' e' ->
                          Z3.Boolean.mk_and ctx
                            [
                              Ts.fires cx.ts st e original.rule.id;
                              Ts.same_input cx.ts e e' event;
                              effective cx dup st' e';
                            ] ));
                fields;
                reached =
                  Printf.sprintf
                    "%s: the last two steps of the counterexample below are the original and the \
                     duplicate; %s"
                    head advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf
                      "%s, but only from states not reached within %s (witness is the state before \
                       the original delivery); %s"
                      head (Triage.steps depth) advice);
              };
        }

let candidates (cx : Triage.context) =
  let spec = Symbolic.spec (Ts.symbolic cx.ts) in
  let transitions = transitions spec in
  List.concat_map
    (fun event ->
      let rules = List.filter (fun t -> t.event = event) transitions in
      List.concat_map
        (fun original -> List.filter_map (fun dup -> candidate cx ~original ~dup) rules)
        rules)
    spec.at_least_once
