open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

let sym (cx : Triage.context) = Ts.symbolic cx.ts
let ctx cx = Symbolic.context (sym cx)

let event_of (b : Ts.branch) =
  match b.rule with
  | Some { kind = EventDriven { event; _ }; _ } -> Some event
  | Some { kind = Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _; _ } | None -> None

(* The ways a step of [event] can go: its rules, and unhandled *)
let branches_of (cx : Triage.context) st e event =
  List.filter
    (fun (b : Ts.branch) ->
      match (b.rule, event_of b) with
      | None, _ -> true
      | Some _, Some ev -> ev = event
      | Some _, None -> false)
    (Ts.branches cx.ts st e)

let is_transition (rule : rule) =
  match rule.kind with
  | EventDriven { outcome = Transition _; _ } -> true
  | EventDriven { outcome = Reject _ | Ignore _; _ }
  | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
      false

(* The commands a branch emits, with arguments read in its pre-state *)
let emitted (cx : Triage.context) st e (b : Ts.branch) =
  match b.rule with
  | Some rule ->
      List.filter (fun (em : Ts.emission) -> em.rule_id = rule.id) (Ts.emissions cx.ts st e)
  | None -> []

(* The same commands, in any order: the same names, and the same
   arguments when commands of one name are paired in emit order *)
let same_commands cx a b =
  let ctx = ctx cx in
  let by_name l =
    List.stable_sort (fun (x : Ts.emission) (y : Ts.emission) -> compare x.command y.command) l
  in
  let a = by_name a and b = by_name b in
  let names l = List.map (fun (x : Ts.emission) -> x.command) l in
  if names a <> names b then Z3.Boolean.mk_false ctx
  else
    Z3.Boolean.mk_and ctx
      (List.concat
         (List.map2
            (fun (x : Ts.emission) (y : Ts.emission) ->
              List.map2 (Z3.Boolean.mk_eq ctx) x.args y.args)
            a b))

(* In [st], [first] then [second], each with the params [e] holds for it:
   a transition handles [first] and no rule then handles [second], which
   is dropped; and [second] then [first] ends in another state or emits
   other commands. *)
let dropped cx ~first ~second st e =
  let ctx = ctx cx and sym = sym cx in
  let e1 = Ts.as_event cx.ts e first and e2 = Ts.as_event cx.ts e second in
  let one_order (b1 : Ts.branch) =
    let commands = emitted cx st e1 b1 in
    let differs (c1 : Ts.branch) (c2 : Ts.branch) =
      Z3.Boolean.mk_and ctx
        [
          c1.fires;
          c2.fires;
          Z3.Boolean.mk_not ctx
            (Z3.Boolean.mk_and ctx
               [
                 Symbolic.equal sym b1.post c2.post;
                 same_commands cx commands (emitted cx st e2 c1 @ emitted cx c1.post e1 c2);
               ]);
        ]
    in
    Z3.Boolean.mk_and ctx
      [
        b1.fires;
        Ts.unhandled cx.ts b1.post e2;
        Z3.Boolean.mk_or ctx
          (List.concat_map
             (fun c1 -> List.map (differs c1) (branches_of cx c1.post e1 first))
             (branches_of cx st e2 second));
      ]
  in
  Z3.Boolean.mk_and ctx
    [
      Ts.event_is cx.ts e first;
      Z3.Boolean.mk_or ctx
        (List.map one_order (List.filter Ts.changes_state (branches_of cx st e1 first)));
    ]

let ids rules = String.concat ", " (List.map (fun (r : rule) -> r.id) rules)

let advice ~second ~targets =
  Printf.sprintf
    "say what a late %s does in %s: a transition or `stay` that handles it (and compensates, if \
     the first reply's effects must be undone), or `ignore because` or `reject with` if dropping \
     it is intended"
    second (String.concat " and " targets)

let candidate (cx : Triage.context) (decl : reply_decl) (state, emitters) ~first ~second =
  let ctx = ctx cx in
  let in_state st = Symbolic.in_state (sym cx) st state in
  let goal st e = Z3.Boolean.mk_and ctx [ in_state st; dropped cx ~first ~second st e ] in
  let sat conditions =
    let solver = cx.background () in
    Symbolic.add (Ts.symbolic cx.ts) solver (Ts.well_formed cx.ts cx.e :: conditions);
    (Z3.Solver.check solver [], solver)
  in
  match sat [ goal cx.s cx.e ] with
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
      let spec = Symbolic.spec (sym cx) in
      (* The transitions for [first] that can fire in the state *)
      let movers =
        List.filter
          (fun (r : rule) ->
            is_transition r
            && (match r.kind with
              | EventDriven { event; _ } -> event = first
              | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> false)
            &&
            match sat [ in_state cx.s; Ts.fires cx.ts cx.s cx.e r.id ] with
            | (SATISFIABLE | UNKNOWN), _ -> true
            | UNSATISFIABLE, _ -> false)
          spec.rules
      in
      let target (r : rule) =
        match r.kind with
        | EventDriven { outcome = Transition { target = Goto next; _ }; _ } -> next
        | EventDriven { outcome = Transition { target = Stay; _ } | Reject _ | Ignore _; _ }
        | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
            state
      in
      let targets = List.sort_uniq compare (List.map target movers) in
      let moved =
        String.concat " or "
          (List.map
             (fun (r : rule) ->
               if target r = state then Printf.sprintf "%s stays in %s" r.id state
               else Printf.sprintf "%s moves to %s" r.id (target r))
             movers)
      in
      let head =
        Printf.sprintf
          "%s then %s in %s, both replies to %s (emitted by %s), depend on their order: %s, where \
           the second, %s, is dropped (no rule handles it), and %s then %s ends in another state \
           or emits other commands"
          first second state decl.request (ids emitters) moved second second first
      in
      let advice = advice ~second ~targets in
      let fields = List.sort_uniq compare (cx.event_fields first @ cx.event_fields second) in
      let witness =
        match
          (cx.witness solver ~fields ~event:first, cx.witness solver ~fields:[] ~event:second)
        with
        | Some w, Some params -> Some (w @ params)
        | Some w, None -> Some w
        | None, _ -> None
      in
      let line = match movers with r :: _ -> Some r.line | [] -> None in
      let rule_ids = List.map (fun (r : rule) -> r.id) (movers @ emitters) in
      Some
        {
          Triage.finding =
            make ?line ~state ~event:second ?witness Error OrderDependent rule_ids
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
                  Printf.sprintf "%s (counterexample below, then the other order); %s" head advice;
                unreached =
                  (fun depth ->
                    Printf.sprintf
                      "%s, but no path within %s reaches %s with %s outstanding (witness is a \
                       state that satisfies the invariants); %s"
                      head (Triage.steps depth) state decl.request advice);
              };
        }

let candidates (cx : Triage.context) =
  let spec = Symbolic.spec (sym cx) in
  let handled = Ts.events cx.ts in
  List.concat_map
    (fun (decl : reply_decl) ->
      (* Replies that come through an asynchronous channel, which redelivers
         and does not keep order *)
      let replies =
        List.filter (fun r -> List.mem r handled && List.mem r spec.at_least_once) decl.reply_events
      in
      let pairs =
        List.concat_map
          (fun first ->
            List.filter_map
              (fun second -> if first = second then None else Some (first, second))
              replies)
          replies
      in
      match pairs with
      | [] -> []
      | _ :: _ ->
          List.concat_map
            (fun waiting ->
              List.filter_map
                (fun (first, second) -> candidate cx decl waiting ~first ~second)
                pairs)
            (Replies.waiting cx decl))
    spec.replies
