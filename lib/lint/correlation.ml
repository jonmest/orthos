open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

let line_of (spec : spec) id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) spec.rules

(* --- correlation-mismatch: the command carries the key's new value --- *)

(* Each emission of a correlated command by a transition rule: the rule,
   its event, the command's position in its command list, the key field
   and the key's position in the payload *)
type emission = { rule : rule; event : string; position : int; command : string; key : string }

let correlated_emissions (spec : spec) =
  let keyed = correlated spec in
  List.concat_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; outcome = Transition { commands; _ }; _ } ->
          List.concat
            (List.mapi
               (fun position (c : command_emit) ->
                 List.filter_map
                   (fun ((r : reply_decl), key) ->
                     if r.request = c.cmd_name then
                       Some { rule; event; position; command = c.cmd_name; key }
                     else None)
                   keyed)
               commands)
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          [])
    spec.rules

let emitted_key ts st e x =
  List.find_map
    (fun (em : Ts.emission) ->
      if em.rule_id = x.rule.id && em.position = x.position then
        let spec = Symbolic.spec (Ts.symbolic ts) in
        let index =
          match find_signature x.command spec.commands with
          | Some s ->
              let rec go i = function
                | [] -> None
                | (p, _) :: rest -> if p = x.key then Some i else go (i + 1) rest
              in
              go 0 s.sig_params
          | None -> None
        in
        Option.bind index (List.nth_opt em.args)
      else None)
    (Ts.emissions ts st e)

(* The rule fires and emits the command with a key other than the
   field's value after the step *)
let mismatched ts x st e =
  match emitted_key ts st e x with
  | None -> None
  | Some key ->
      let ctx = Symbolic.context (Ts.symbolic ts) in
      let after = Symbolic.field (Ts.post ts st e x.rule.id) x.key in
      Some
        (Z3.Boolean.mk_and ctx
           [ Ts.fires ts st e x.rule.id; Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx key after) ])

let emit_text x =
  let args =
    match x.rule.kind with
    | EventDriven { outcome = Transition { commands; _ }; _ } -> (
        match List.nth_opt commands x.position with
        | Some c -> String.concat ", " (List.map string_of_expr c.cmd_args)
        | None -> "")
    | EventDriven { outcome = Reject _ | Ignore _; _ }
    | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
        ""
  in
  Printf.sprintf "%s(%s)" x.command args

let mismatch (cx : Triage.context) x =
  let line = x.rule.line and id = x.rule.id in
  match mismatched cx.ts x cx.s cx.e with
  | None -> None
  | Some bad -> (
      let solver = cx.background () in
      Symbolic.add (Ts.symbolic cx.ts) solver [ Ts.well_formed cx.ts cx.e; bad ];
      match Z3.Solver.check solver [] with
      | UNSATISFIABLE -> None
      | UNKNOWN ->
          Some
            (Triage.settled
               (make ~line Error Unknown [ id ]
                  (Printf.sprintf "Z3 returned unknown while checking the key %s of %s emits: %s"
                     x.key id
                     (Z3.Solver.get_reason_unknown solver))))
      | SATISFIABLE ->
          let head =
            Printf.sprintf
              "%s emits %s with a %s other than the value %s has after the step (emit arguments \
               read the state before it): the replies carry that %s back, so a rule that checks it \
               against %s takes every one of them for a stale reply, and the entity waits for an \
               answer that never comes"
              id (emit_text x) x.key x.key x.key x.key
          in
          let advice =
            Printf.sprintf
              "emit the new value (for example `set %s = %s + 1 and emit %s(%s + 1)`), or do not \
               change %s in a rule that does not start a new attempt"
              x.key x.key x.command x.key x.key
          in
          let fields = cx.event_fields x.event in
          Some
            {
              Triage.finding =
                make ~line ~event:x.event Error CorrelationMismatch [ id ]
                  ?witness:(cx.witness solver ~fields ~event:x.event)
                  (Printf.sprintf "%s (witness is a state that satisfies the invariants); %s" head
                     advice);
              triage =
                Some
                  {
                    target =
                      Triage.at_step (fun st e ->
                          Option.value (mismatched cx.ts x st e)
                            ~default:(Z3.Boolean.mk_false (Symbolic.context (Ts.symbolic cx.ts))));
                    fields;
                    reached =
                      Printf.sprintf "%s; the counterexample's last step is such an emission; %s"
                        head advice;
                    unreached =
                      (fun depth ->
                        Printf.sprintf
                          "%s, but no such emission happens within %s of a valid initial state; %s"
                          head (Triage.steps depth) advice);
                  };
            })

let candidates (cx : Triage.context) =
  List.filter_map (mismatch cx) (correlated_emissions (Symbolic.spec (Ts.symbolic cx.ts)))

(* --- stale-reply: no reply to a superseded attempt is applied --- *)

type result = { findings : finding list; evidence : evidence list }

(* The steps (1-based) of the path that emit the command, with the key
   each carries *)
let emissions_on (path : counterexample) ~command ~key =
  List.concat
    (List.mapi
       (fun i (step : step) ->
         List.filter_map
           (fun (c : emitted) ->
             if c.command = command then Some (i + 1, List.assoc_opt key c.args) else None)
           step.commands)
       path.steps)

let outcome_rule (step : step) =
  match step.outcome with
  | Transitioned id | Rejected id | Ignored id -> Some id
  | Unhandled -> None

let value_text = function Some v -> string_of_value v | None -> "?"

(* The finding for a path whose last step applies a stale reply *)
let stale (spec : spec) (c : Symbolic.correlation) ~reply ~deeper (path : counterexample) =
  let last = List.nth path.steps (List.length path.steps - 1) in
  let applied = Option.value (outcome_rule last) ~default:"?" in
  let n = List.length path.steps in
  let emitted =
    List.filter (fun (i, _) -> i < n) (emissions_on path ~command:c.command ~key:c.key)
  in
  let carried = Option.bind (List.assoc reply c.answers) (fun p -> List.assoc_opt p last.params) in
  (* The attempt superseded (the earliest emission with the key the reply
     carries, or the earliest one when it carries none) and the one that
     superseded it (the latest); a stale path emits the command twice *)
  let again, again_key = match List.rev emitted with x :: _ -> x | [] -> (0, None) in
  let first, first_key =
    match
      List.find_opt
        (fun (i, k) -> i < again && match carried with Some v -> k = Some v | None -> true)
        emitted
    with
    | Some x -> x
    | None -> ( match emitted with x :: _ -> x | [] -> (0, None))
  in
  let emitters =
    List.sort_uniq compare
      (List.filter_map (fun i -> outcome_rule (List.nth path.steps (i - 1))) [ first; again ])
  in
  let found = if deeper then "; found by Spacer, longer than the bounded search" else "" in
  let key_ty = string_of_ty c.key_ty in
  let message =
    match List.assoc reply c.answers with
    | None ->
        Printf.sprintf
          "%s applies %s in step %d to the attempt of step %d, but %s carries no %s: %s was \
           emitted in step %d and again in step %d with no reply applied in between, and a %s \
           answering step %d cannot be told from one answering step %d (counterexample below%s); \
           give %s the key as its first param (%s(g: %s, ...)) and apply it only when g == %s, \
           ignoring it otherwise"
          applied reply n again reply c.key c.command first again reply first again found reply
          reply key_ty c.key
    | Some p when first_key = again_key ->
        Printf.sprintf
          "%s applies %s(%s = %s) in step %d, but %s was emitted with %s = %s in step %d and again \
           with the same %s in step %d, with no reply applied in between, so the replies of the \
           two attempts cannot be told apart (counterexample below%s); give every emission a new \
           %s (for example `set %s = %s + 1 and emit %s(%s + 1)`)"
          applied reply p (value_text carried) n c.command c.key (value_text first_key) first c.key
          again found c.key c.key c.key c.command c.key
    | Some p ->
        Printf.sprintf
          "%s applies %s(%s = %s) in step %d to the attempt of step %d: %s was emitted with %s = \
           %s in step %d and again with %s = %s in step %d, so this %s answers the attempt of step \
           %d, which step %d superseded (counterexample below%s); apply %s only when %s == %s (in \
           the guard of %s) and ignore it otherwise"
          applied reply p (value_text carried) n again c.command c.key (value_text first_key) first
          c.key (value_text again_key) again reply first again found reply p c.key applied
  in
  make ?line:(line_of spec applied) ~counterexample:path ~event:reply Error StaleReply
    (applied :: List.filter (fun id -> id <> applied) emitters)
    message

let check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms (spec : spec) =
  match correlated spec with
  | [] -> { findings = []; evidence = [] }
  | _ :: _ ->
      let sym = Symbolic.create ~imported_specs ~correlation:true spec in
      let ts = Ts.create sym in
      let handled = Ts.events ts in
      let properties =
        List.concat_map
          (fun (c : Symbolic.correlation) ->
            List.filter_map
              (fun (reply, _) ->
                if List.mem reply handled then
                  Some
                    ( (c, reply),
                      Chc.Bad_step (fun st e -> Ts.applies_stale ts st e ~command:c.command ~reply)
                    )
                else None)
              c.answers)
          (Symbolic.correlations sym)
      in
      let verdicts =
        Safety.settle ts ~depth ~timeout_ms:proof_timeout_ms ~budget:(Safety.budget budget_ms)
          ~read:(fun _ _ _ -> ())
          properties
      in
      let findings =
        List.filter_map
          (fun (((c : Symbolic.correlation), reply), (verdict : unit Safety.verdict)) ->
            match verdict with
            | Proved _ -> None
            | Violated { path; deeper; _ } -> Some (stale spec c ~reply ~deeper path)
            | Bounded reason ->
                if proof_timeout_ms <= 0 then None
                else
                  let line =
                    Option.map
                      (fun (r : reply_decl) -> r.reply_line)
                      (List.find_opt (fun (r : reply_decl) -> r.request = c.command) spec.replies)
                  in
                  Some
                    (make ?line ~event:reply Note Unknown []
                       (Printf.sprintf
                          "Spacer could not prove or refute that no stale %s, a reply to %s, is \
                           applied (%s), so it is %s only"
                          reply c.command reason (Safety.bound depth))))
          verdicts
      in
      (* One level per command: violated if a reply is, otherwise bounded
         if a reply is, otherwise proved (by Spacer: the ghost attempt is
         never an invariant of the spec) *)
      let evidence =
        List.filter_map
          (fun (c : Symbolic.correlation) ->
            let levels =
              List.filter_map
                (fun (((c' : Symbolic.correlation), _), v) ->
                  if c'.command = c.command then Some (Safety.level ~depth v) else None)
                verdicts
            in
            let level =
              if List.mem Violated levels then Violated
              else
                match
                  List.find_opt (function Bounded _ -> true | Proved _ | Violated -> false) levels
                with
                | Some b -> b
                | None -> Proved Spacer
            in
            match levels with
            | [] -> None
            | _ :: _ -> Some { subject = Correlation c.command; level })
          (Symbolic.correlations sym)
      in
      { findings; evidence }
