open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

(* A transition rule that emits irreversible commands before the state is
   saved: each with its 0-based position, and the first command that
   persists the state, if the rule emits one *)
type exposure = {
  rule : rule;
  event : string;
  effects : (string * int) list;
  persist : (string * int) option;
}

let exposures (spec : spec) =
  let persisting = commands_with spec Persists and irreversible = commands_with spec Irreversible in
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; outcome = Transition { commands; _ }; _ } -> (
          let positioned = List.mapi (fun i (c : command_emit) -> (c.cmd_name, i)) commands in
          let persist = List.find_opt (fun (c, _) -> List.mem c persisting) positioned in
          let unsaved i = match persist with Some (_, p) -> i < p | None -> true in
          match List.filter (fun (c, i) -> List.mem c irreversible && unsaved i) positioned with
          | [] -> None
          | effects -> Some { rule; event; effects; persist })
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

let positions n effects =
  String.concat ", "
    (List.map (fun (c, i) -> Printf.sprintf "%s (command %d of %d)" c (i + 1) n) effects)

let candidate (cx : Triage.context) x =
  let spec = Symbolic.spec (Ts.symbolic cx.ts) in
  let id = x.rule.id and line = x.rule.line in
  let solver = cx.background () in
  Symbolic.add (Ts.symbolic cx.ts) solver [ Ts.well_formed cx.ts cx.e; Ts.fires cx.ts cx.s cx.e id ];
  match Z3.Solver.check solver [] with
  (* A rule that never fires is a dead transition, reported as such *)
  | UNSATISFIABLE -> None
  | UNKNOWN ->
      Some
        (Triage.settled
           (make ~line Error Unknown [ id ]
              (Printf.sprintf "Z3 returned unknown while checking whether %s can fire: %s" id
                 (Z3.Solver.get_reason_unknown solver))))
  | SATISFIABLE ->
      let n =
        match x.rule.kind with
        | EventDriven { outcome = Transition { commands; _ }; _ } -> List.length commands
        | EventDriven { outcome = Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            0
      in
      let effect_names = String.concat ", " (List.map fst x.effects) in
      let emits = Printf.sprintf "%s emits %s" id (positions n x.effects) in
      let unsaved, fix =
        match (x.persist, commands_with spec Persists) with
        | Some (persist, p), _ ->
            ( Printf.sprintf "%s before %s (command %d), which saves the state" emits persist (p + 1),
              Printf.sprintf "emit %s first, before %s" persist effect_names )
        | None, [] ->
            ( Printf.sprintf
                "%s, and the spec declares no command that persists the state, so nothing says it \
                 is saved before the effect"
                emits,
              "declare the command that saves the state with `persists` and emit it first" )
        | None, persisting ->
            ( Printf.sprintf "%s and never emits %s, which saves the state" emits
                (String.concat " or " persisting),
              Printf.sprintf "emit %s first, before %s" (String.concat " or " persisting)
                effect_names )
      in
      let at_least_once = List.mem x.event spec.at_least_once in
      let repeat =
        if at_least_once then
          Printf.sprintf
            "a crash after the effect leaves the entity in the state before %s, and %s, delivered \
             at least once, comes again, fires %s again and emits %s a second time"
            x.event x.event id effect_names
        else
          Printf.sprintf
            "a crash after the effect leaves the entity in the state before %s, so the next %s (a \
             retry by the sender) fires %s again and emits %s a second time"
            x.event x.event id effect_names
      in
      let head = Printf.sprintf "%s: %s" unsaved repeat in
      let advice =
        fix
        ^ ", so that a redelivery finds the new state (commands after it must be safe to retry: \
           give the receiver an idempotency key)"
      in
      let fields = cx.event_fields x.event in
      Some
        {
          Triage.finding =
            make ~line ~event:x.event
              (if at_least_once then Error else Warning)
              EffectBeforePersist [ id ]
              ?witness:(cx.witness solver ~fields ~event:x.event)
              (Printf.sprintf "%s (witness is a state that satisfies the invariants); %s" head
                 advice);
          triage =
            Some
              {
                target = Triage.at_step (fun st e -> Ts.fires cx.ts st e id);
                fields;
                reached =
                  Printf.sprintf "%s; the counterexample's last step fires %s; %s" head id advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf "%s, but %s does not fire within %s of a valid initial state; %s"
                      head id (Triage.steps depth) advice);
              };
        }

let candidates (cx : Triage.context) =
  List.filter_map (candidate cx) (exposures (Symbolic.spec (Ts.symbolic cx.ts)))
