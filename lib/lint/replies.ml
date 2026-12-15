open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system
open Triage

type verdict = Sat of Z3.Solver.solver | Unsat | Gave_up of string

let check cx conditions =
  let solver = cx.background () in
  Symbolic.add (Ts.symbolic cx.ts) solver conditions;
  match Z3.Solver.check solver [] with
  | SATISFIABLE -> Sat solver
  | UNSATISFIABLE -> Unsat
  | UNKNOWN -> Gave_up (Z3.Solver.get_reason_unknown solver)

let spec cx = Symbolic.spec (Ts.symbolic cx.ts)
let sym cx = Ts.symbolic cx.ts
let ctx cx = Symbolic.context (sym cx)
let in_state cx st state = Symbolic.in_state (sym cx) st state

(* An event rule, flattened *)
type event_rule = { rule : rule; event : string; outcome : outcome }

let event_rules (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; outcome; _ } -> Some { rule; event; outcome }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

let ids rules = String.concat ", " (List.map (fun r -> r.rule.id) rules)
let is_transition r = match r.outcome with Transition _ -> true | Reject _ | Ignore _ -> false
let is_reject r = match r.outcome with Reject _ -> true | Transition _ | Ignore _ -> false
let is_ignore r = match r.outcome with Ignore _ -> true | Transition _ | Reject _ -> false

let emits command r =
  match r.outcome with
  | Transition { commands; _ } -> List.exists (fun c -> c.cmd_name = command) commands
  | Reject _ | Ignore _ -> false

(* The states a rule can fire in, judged over the states that satisfy the
   invariants (an over-approximation of the reachable ones); a query Z3
   cannot settle counts as "can fire", so nothing is missed *)
let fires_in cx =
  let memo = Hashtbl.create 32 in
  fun r ->
    match Hashtbl.find_opt memo r.rule.id with
    | Some states -> states
    | None ->
        let states =
          List.filter
            (fun state ->
              match
                check cx
                  [
                    in_state cx cx.s state;
                    Ts.well_formed cx.ts cx.e;
                    Ts.fires cx.ts cx.s cx.e r.rule.id;
                  ]
              with
              | Sat _ | Gave_up _ -> true
              | Unsat -> false)
            (spec cx).states
        in
        Hashtbl.add memo r.rule.id states;
        states

(* Where a transition leads from a state it fires in *)
let target_of r state =
  match r.outcome with
  | Transition { target = Goto next; _ } -> next
  | Transition { target = Stay; _ } | Reject _ | Ignore _ -> state

(* The states the machine can be in while a reply to a command emitted by
   [emitter] is outstanding: where the emitter leads, and every state
   reachable from there by transitions on events that are not replies *)
let waiting_states cx fires_in rules ~replies emitter =
  let steps_from state =
    List.filter_map
      (fun r ->
        if is_transition r && (not (List.mem r.event replies)) && List.mem state (fires_in r) then
          Some (target_of r state)
        else None)
      rules
  in
  let rec close seen = function
    | [] -> seen
    | state :: rest ->
        if List.mem state seen then close seen rest
        else close (state :: seen) (steps_from state @ rest)
  in
  let reached = close [] (List.map (target_of emitter) (fires_in emitter)) in
  (* In declaration order *)
  List.filter (fun state -> List.mem state reached) (spec cx).states

let line_of cx id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) (spec cx).rules

let finding cx ?witness ?state ?event severity kind rule_ids message =
  let line = match rule_ids with id :: _ -> line_of cx id | [] -> None in
  make ?witness ?line ?state ?event severity kind rule_ids message

let since_emitted cx ~(emitters : rule list) ~replies goal : Bmc.after =
  let ctx = ctx cx in
  let handled = Ts.events cx.ts in
  {
    trigger =
      (fun st e ->
        Z3.Boolean.mk_or ctx (List.map (fun (r : rule) -> Ts.fires cx.ts st e r.id) emitters));
    between =
      (fun _ e ->
        Z3.Boolean.mk_not ctx
          (Z3.Boolean.mk_or ctx
             (List.filter_map
                (fun reply ->
                  if List.mem reply handled then Some (Ts.event_is cx.ts e reply) else None)
                replies)));
    goal;
  }

(* The path target: some emitter fired, no reply came since, and now
   [goal] holds *)
let outstanding cx ~emitters ~handled_replies goal id =
  Bmc.After
    ( id,
      since_emitted cx ~emitters:(List.map (fun r -> r.rule) emitters) ~replies:handled_replies goal
    )

let advice =
  "a rejected or unhandled reply changes nothing, so the machine goes on waiting for a reply that \
   has already come: handle it with a transition (for example to a failure state) or `stay`, or \
   with `ignore because` if dropping it is intended"

(* A reply rejected, or left unhandled, in a waiting state *)
let unhandled cx fires_in ~command ~emitters ~handled_replies ~reply_rules ~reply state =
  let ctx = ctx cx in
  let rejecters = List.filter is_reject reply_rules in
  let bad st e =
    Z3.Boolean.mk_and ctx
      [
        in_state cx st state;
        Ts.event_is cx.ts e reply;
        Z3.Boolean.mk_or ctx
          (Ts.unhandled cx.ts st e :: List.map (fun r -> Ts.fires cx.ts st e r.rule.id) rejecters);
      ]
  in
  match check cx [ Ts.well_formed cx.ts cx.e; bad cx.s cx.e ] with
  | Unsat -> None
  | Gave_up reason ->
      Some
        (Triage.settled
           (finding cx Error Unknown
              (List.map (fun r -> r.rule.id) emitters)
              (Printf.sprintf "Z3 returned unknown while checking reply %s in %s: %s" reply state
                 reason)))
  | Sat solver ->
      let rejecting = List.filter (fun r -> List.mem state (fires_in r)) rejecters in
      let can_fall_through =
        match
          check cx
            [
              in_state cx cx.s state;
              Ts.well_formed cx.ts cx.e;
              Ts.event_is cx.ts cx.e reply;
              Ts.unhandled cx.ts cx.s cx.e;
            ]
        with
        | Sat _ | Gave_up _ -> true
        | Unsat -> false
      in
      let what =
        match (rejecting, can_fall_through) with
        | [], _ -> "is unhandled for some inputs (no rule matches)"
        | rs, false -> Printf.sprintf "can be rejected by %s" (ids rs)
        | rs, true -> Printf.sprintf "can be rejected by %s or left unhandled" (ids rs)
      in
      let head =
        Printf.sprintf "%s, a reply to %s (emitted by %s), %s in %s, where the reply is outstanding"
          reply command (ids emitters) what state
      in
      let fields = cx.event_fields reply in
      Some
        {
          Triage.finding =
            finding cx ~state ~event:reply Error UnhandledReply
              (List.map (fun r -> r.rule.id) (rejecting @ emitters))
              ?witness:(cx.witness solver ~fields ~event:reply)
              (Printf.sprintf "%s (witness is a state that satisfies the invariants); %s" head
                 advice);
          triage =
            Some
              {
                target = outstanding cx ~emitters ~handled_replies bad;
                fields;
                reached =
                  Printf.sprintf
                    "%s: the counterexample below emits %s and then receives %s in %s, with no \
                     reply in between; %s"
                    head command reply state advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf
                      "%s, but no path reaches that state with the reply outstanding within %s \
                       (witness is a state that satisfies the invariants); %s"
                      head (Triage.steps depth) advice);
              };
        }

(* The replies a waiting state only ever ignores: allowed, and worth a
   look, since the request then goes unanswered there. One note per
   command and state; none in a terminal state, where a lifecycle has ended
   and ignoring is the only way to handle a late reply. *)
let ignored cx fires_in ~command ~emitters ~handled_replies ~rules state =
  let ignored_reply reply =
    let here = List.filter (fun r -> r.event = reply && List.mem state (fires_in r)) rules in
    match (List.filter is_transition here, List.filter is_ignore here) with
    | [], (_ :: _ as ignorers) -> Some (reply, ignorers)
    | _ :: _, _ | [], [] -> None
  in
  match List.filter_map ignored_reply handled_replies with
  | [] -> None
  | _ when List.mem state (terminal_states (spec cx)) -> None
  | ignored ->
      let ctx = ctx cx in
      let replies = List.map fst ignored and ignorers = List.concat_map snd ignored in
      let head =
        match replies with
        | [ reply ] ->
            Printf.sprintf
              "reply ignored in %s: %s, a reply to %s (emitted by %s), is only ever ignored there \
               (%s); make sure this is intended"
              state reply command (ids emitters) (ids ignorers)
        | _ ->
            Printf.sprintf
              "replies ignored in %s: %s, replies to %s (emitted by %s), are only ever ignored \
               there (%s); make sure this is intended"
              state (String.concat ", " replies) command (ids emitters) (ids ignorers)
      in
      let goal st e =
        Z3.Boolean.mk_and ctx
          [
            in_state cx st state;
            Z3.Boolean.mk_or ctx
              (List.map
                 (fun (reply, ignorers) ->
                   Z3.Boolean.mk_and ctx
                     [
                       Ts.event_is cx.ts e reply;
                       Z3.Boolean.mk_or ctx
                         (List.map (fun r -> Ts.fires cx.ts st e r.rule.id) ignorers);
                     ])
                 ignored);
          ]
      in
      let event = match replies with [ reply ] -> Some reply | _ -> None in
      Some
        {
          Triage.finding =
            finding cx ~state ?event Note IgnoredReply
              (List.map (fun r -> r.rule.id) (ignorers @ emitters))
              head;
          triage =
            Some
              {
                target = outstanding cx ~emitters ~handled_replies goal;
                fields = List.sort_uniq compare (List.concat_map cx.event_fields replies);
                reached = head ^ " (counterexample below)";
                (* Unused: a note no path exhibits is dropped *)
                unreached = (fun _ -> head);
              };
        }

(* Each state where a reply to the command can be outstanding, with the
   rules that emitted it and lead there, in declaration order *)
let waiting_with cx fires_in rules (decl : reply_decl) =
  let emitters = List.filter (fun r -> is_transition r && emits decl.request r) rules in
  let waiting =
    List.map (fun r -> (r, waiting_states cx fires_in rules ~replies:decl.reply_events r)) emitters
  in
  List.filter_map
    (fun state ->
      match
        List.filter_map (fun (r, states) -> if List.mem state states then Some r else None) waiting
      with
      | [] -> None
      | emitters -> Some (state, emitters))
    (spec cx).states

let waiting cx decl =
  List.map
    (fun (state, emitters) -> (state, List.map (fun r -> r.rule) emitters))
    (waiting_with cx (fires_in cx) (event_rules (spec cx)) decl)

let candidates cx =
  let spec = spec cx in
  let rules = event_rules spec in
  let fires_in = fires_in cx in
  let handled = Ts.events cx.ts in
  List.concat_map
    (fun (decl : reply_decl) ->
      let command = decl.request and replies = decl.reply_events in
      let emitters = List.filter (fun r -> is_transition r && emits command r) rules in
      let handled_replies = List.filter (fun r -> List.mem r handled) replies in
      (* A reply no rule handles is unhandled wherever it arrives *)
      let never_handled =
        match emitters with
        | [] -> []
        | _ ->
            List.filter_map
              (fun reply ->
                if List.mem reply handled then None
                else
                  Some
                    (Triage.settled
                       (finding cx ~event:reply Error UnhandledReply
                          (List.map (fun r -> r.rule.id) emitters)
                          (Printf.sprintf
                             "%s, a reply to %s (emitted by %s), is handled by no rule, so it \
                              changes nothing in any state; %s"
                             reply command (ids emitters) advice))))
              replies
      in
      let per_state =
        List.concat_map
          (fun (state, emitters) ->
            List.filter_map
              (fun reply ->
                let reply_rules = List.filter (fun r -> r.event = reply) rules in
                unhandled cx fires_in ~command ~emitters ~handled_replies ~reply_rules ~reply state)
              handled_replies
            @ Option.to_list (ignored cx fires_in ~command ~emitters ~handled_replies ~rules state))
          (waiting_with cx fires_in rules decl)
      in
      never_handled @ per_state)
    spec.replies
