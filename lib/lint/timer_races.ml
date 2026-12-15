open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

let sym (cx : Triage.context) = Ts.symbolic cx.ts
let ctx cx = Symbolic.context (sym cx)
let spec cx = Symbolic.spec (sym cx)

(* A transition rule, flattened *)
type handler = { rule : rule; target : target; commands : command_emit list }

(* The transitions on [event], in rule order *)
let transitions_on (spec : spec) event =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event = ev; outcome = Transition { target; commands; _ }; _ } ->
          if ev = event then Some { rule; target; commands } else None
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

let emits command h = List.exists (fun (c : command_emit) -> c.cmd_name = command) h.commands

(* A transition that ends the wait in [state]: it leaves the state and does
   not send the request again (a retry keeps waiting, so a reply or a timer
   after it is not late) *)
let resolves ~state ~request h =
  match h.target with Goto next -> next <> state && not (emits request h) | Stay -> false

let target_in state h = match h.target with Goto next -> next | Stay -> state

let check cx conditions =
  let solver = cx.Triage.background () in
  Symbolic.add (sym cx) solver (Ts.well_formed cx.ts cx.e :: conditions);
  (Z3.Solver.check solver [], solver)

let possible cx conditions =
  match fst (check cx conditions) with SATISFIABLE | UNKNOWN -> true | UNSATISFIABLE -> false

let ids hs = String.concat ", " (List.map (fun h -> h.rule.id) hs)
let dedup xs = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] xs

(* How a timer and a reply to the request it guards race in a waiting
   state, each with the pairs of the first event's transition that ends the
   wait and the handler of the waiting state the second event then fires
   again, or the first event's transitions after which no rule handles the
   second. (A late reply no rule handles is an [unhandled-reply].) *)
type race =
  | Late_reply of (handler * handler) list  (** the timer fires, then the reply arrives *)
  | Stale_timer of (handler * handler) list  (** the reply arrives, then the timer fires *)
  | Dropped_timer of handler list  (** the reply arrives, and the timer finds no rule *)

(* Which event comes first, and which second *)
let order ~timer ~reply = function
  | Late_reply _ -> (timer, reply)
  | Stale_timer _ | Dropped_timer _ -> (reply, timer)

(* In [st], the step [e] chooses the race's first event and one of its
   resolving transitions fires, and then the second event (with the params
   [e] holds for it) fires the handler again, or no rule at all; delivered
   on time instead, in [state], the second event would have fired one of
   [on_time]: it is the same reply, or the same timer, only late *)
let goal cx ~state ~timer ~reply ~on_time race st e =
  let ctx = ctx cx in
  let first, second = order ~timer ~reply race in
  let e1 = Ts.as_event cx.ts e first and e2 = Ts.as_event cx.ts e second in
  let fires st e h = Ts.fires cx.ts st e h.rule.id in
  let then_ (r1 : handler) second_step =
    let post = Ts.post cx.ts st e1 r1.rule.id in
    Z3.Boolean.mk_and ctx [ fires st e1 r1; second_step post ]
  in
  let raced =
    match race with
    | Late_reply pairs | Stale_timer pairs ->
        List.map (fun (r1, r2) -> then_ r1 (fun post -> fires post e2 r2)) pairs
    | Dropped_timer resolvers ->
        List.map (fun r1 -> then_ r1 (fun post -> Ts.unhandled cx.ts post e2)) resolvers
  in
  Z3.Boolean.mk_and ctx
    [
      Symbolic.in_state (sym cx) st state;
      Ts.event_is cx.ts e first;
      Z3.Boolean.mk_or ctx (List.map (fires st e2) on_time);
      Z3.Boolean.mk_or ctx raced;
    ]

let moves state hs =
  String.concat " or "
    (List.map (fun h -> Printf.sprintf "%s moves to %s" h.rule.id (target_in state h)) hs)

let targets state hs = String.concat " and " (dedup (List.map (target_in state) hs))

(* The irreversible commands the handlers emit, in order *)
let irreversible cx hs =
  let effects = commands_with (spec cx) Irreversible in
  dedup
    (List.concat_map
       (fun h ->
         List.filter_map
           (fun (c : command_emit) -> if List.mem c.cmd_name effects then Some c.cmd_name else None)
           h.commands)
       hs)

let effects cx seconds =
  match irreversible cx seconds with
  | [] -> ""
  | cs ->
      Printf.sprintf "; %s emits %s, which cannot be undone" (ids seconds) (String.concat ", " cs)

(* The severity, the rules to blame (the one to change first), the
   finding's head and the advice *)
let describe cx (decl : reply_decl) ~emitters ~state ~timer ~reply race =
  let request =
    Printf.sprintf "%s (emitted by %s)" decl.request
      (String.concat ", " (List.map (fun (r : rule) -> r.id) emitters))
  in
  match race with
  | Late_reply pairs ->
      let firsts = dedup (List.map fst pairs) and seconds = dedup (List.map snd pairs) in
      ( Error,
        seconds @ firsts,
        Printf.sprintf
          "timer race in %s: %s can fire while %s is outstanding (%s), and %s, its reply, can \
           still arrive late; it then fires %s again, written for %s while the reply is awaited, \
           so both the timeout and the reply take effect%s"
          state timer request (moves state firsts) reply (ids seconds) state (effects cx seconds),
        Printf.sprintf
          "say what a late %s does in %s with a rule of its own (compensate, for example with a \
           refund, or `ignore because \"a reply after the timeout\"`), and confine %s to %s (`if \
           status == %s`)"
          reply (targets state firsts) (ids seconds) state state )
  | Stale_timer pairs ->
      let firsts = dedup (List.map fst pairs) and seconds = dedup (List.map snd pairs) in
      ( Error,
        seconds @ firsts,
        Printf.sprintf
          "timer race in %s: %s, a reply to %s, can arrive just before %s fires (%s), and the \
           stale %s then fires %s again, written for %s while the reply is awaited, so both the \
           reply and the timeout take effect%s"
          state reply request timer (moves state firsts) timer (ids seconds) state
          (effects cx seconds),
        Printf.sprintf
          "nothing cancels the timer, so say what a stale %s does in %s with a rule of its own \
           (`ignore because \"a stale timer\"`, or a transition that compensates), and confine %s \
           to %s (`if status == %s`), or, if another wait shares it, key the timer to the wait \
           (`TimerFired(g)` and `g == gen`, with `gen` advanced when the wait ends)"
          timer (targets state firsts) (ids seconds) state state )
  | Dropped_timer firsts ->
      ( Warning,
        firsts,
        Printf.sprintf
          "stale timer in %s: %s, a reply to %s, can arrive just before %s fires (%s), and no rule \
           handles the stale %s in %s, so the generated step returns it unhandled"
          state reply request timer (moves state firsts) timer (targets state firsts),
        Printf.sprintf
          "nothing cancels the timer, so say what a stale %s does in %s: `ignore because \"a stale \
           timer\"`, or a transition that compensates"
          timer (targets state firsts) )

(* The handlers of [event] that can fire in [state] *)
let handlers_in cx state event =
  List.filter
    (fun h ->
      possible cx [ Symbolic.in_state (sym cx) cx.s state; Ts.fires cx.ts cx.s cx.e h.rule.id ])
    (transitions_on (spec cx) event)

let candidate cx (decl : reply_decl) (state, emitters) ~timer ~reply ~on_time race =
  let first, second = order ~timer ~reply race in
  let goal = goal cx ~state ~timer ~reply ~on_time race in
  match check cx [ goal cx.s cx.e ] with
  | UNSATISFIABLE, _ -> None
  | UNKNOWN, solver ->
      Some
        (Triage.settled
           (make Error Unknown
              (List.map (fun (r : rule) -> r.id) emitters)
              (Printf.sprintf "Z3 returned unknown while checking %s then %s in %s: %s" first second
                 state
                 (Z3.Solver.get_reason_unknown solver))))
  | SATISFIABLE, solver ->
      let severity, culprits, head, advice = describe cx decl ~emitters ~state ~timer ~reply race in
      let fields = dedup (cx.event_fields first @ cx.event_fields second) in
      let witness =
        match
          (cx.witness solver ~fields ~event:first, cx.witness solver ~fields:[] ~event:second)
        with
        | Some w, Some params -> Some (w @ params)
        | Some w, None -> Some w
        | None, _ -> None
      in
      let line = match culprits with h :: _ -> Some h.rule.line | [] -> None in
      let rule_ids =
        dedup (List.map (fun h -> h.rule.id) culprits @ List.map (fun (r : rule) -> r.id) emitters)
      in
      Some
        {
          Triage.finding =
            make ?line ~state ~event:second ?witness severity TimerRace rule_ids
              (Printf.sprintf "%s (witness is a state that satisfies the invariants); %s" head
                 advice);
          triage =
            Some
              {
                target =
                  (fun id ->
                    Bmc.Reordered
                      ( id,
                        Replies.since_emitted cx ~emitters ~replies:decl.reply_events goal,
                        second ));
                fields;
                reached =
                  Printf.sprintf "%s (counterexample below, then the on-time order); %s" head advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf
                      "%s, but no path within %s reaches %s with %s outstanding (witness is a \
                       state that satisfies the invariants); %s"
                      head (Triage.steps depth) state decl.request advice);
              };
        }

(* The races between one timer and one reply in a waiting state, each
   narrowed to the rules the one-step check admits it for *)
let races cx (decl : reply_decl) (state, emitters) ~timer ~reply =
  let timer_handlers = handlers_in cx state timer and reply_handlers = handlers_in cx state reply in
  let resolving = List.filter (resolves ~state ~request:decl.request) in
  let admitted ~on_time race =
    possible cx [ goal cx ~state ~timer ~reply ~on_time race cx.s cx.e ]
  in
  let pairs make ~on_time resolvers =
    List.concat_map
      (fun r1 ->
        List.filter
          (fun pair -> admitted ~on_time (make [ pair ]))
          (List.map (fun r2 -> (r1, r2)) on_time))
      resolvers
  in
  let late = pairs (fun p -> Late_reply p) ~on_time:reply_handlers (resolving timer_handlers)
  and stale = pairs (fun p -> Stale_timer p) ~on_time:timer_handlers (resolving reply_handlers)
  and dropped =
    List.filter
      (fun r1 -> admitted ~on_time:timer_handlers (Dropped_timer [ r1 ]))
      (resolving reply_handlers)
  in
  let build ~on_time = function
    | Late_reply [] | Stale_timer [] | Dropped_timer [] -> None
    | (Late_reply (_ :: _) | Stale_timer (_ :: _) | Dropped_timer (_ :: _)) as race ->
        candidate cx decl (state, emitters) ~timer ~reply ~on_time race
  in
  List.filter_map Fun.id
    [
      build ~on_time:reply_handlers (Late_reply late);
      build ~on_time:timer_handlers (Stale_timer stale);
      build ~on_time:timer_handlers (Dropped_timer dropped);
    ]

let candidates (cx : Triage.context) =
  let spec = spec cx in
  let handled = Ts.events cx.ts in
  let timers =
    List.filter (fun ev -> Timeouts.is_timeout_event spec ev && List.mem ev handled) handled
  in
  List.concat_map
    (fun (decl : reply_decl) ->
      let timers = List.filter (fun t -> not (List.mem t decl.reply_events)) timers in
      let replies = List.filter (fun r -> List.mem r handled) decl.reply_events in
      match (timers, replies) with
      | [], _ | _, [] -> []
      | _ :: _, _ :: _ ->
          List.concat_map
            (fun waiting ->
              List.concat_map
                (fun timer ->
                  List.concat_map (fun reply -> races cx decl waiting ~timer ~reply) replies)
                timers)
            (Replies.waiting cx decl))
    spec.replies
