(* Crash consistency (an irreversible effect must come after the command
   that saves the state), order dependence (two replies to one command
   that both arrive must not depend on their order by accident) and timer
   races (a timer and the reply it guards both arrive), with the review
   bench specs as fixtures. *)

open Ears.Ast
open Ears.Finding
open Test_util

let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let show fs = String.concat "\n" (List.map format_finding fs)
let of_kind kind fs = List.filter (fun f -> f.kind = kind) fs

let the kind fs =
  match of_kind kind fs with
  | [ f ] -> f
  | found ->
      Alcotest.failf "expected one %s finding, got %d:\n%s" (string_of_kind kind)
        (List.length found) (show fs)

let none kind fs =
  match of_kind kind fs with
  | [] -> ()
  | found -> Alcotest.failf "expected no %s finding, got:\n%s" (string_of_kind kind) (show found)

let findings ?depth src = (Lint.Z3_check.lint ?depth (parse_string src)).findings
let ids = Alcotest.(list string)

let steps_of (path : counterexample) =
  List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) path.steps

let path_of f =
  match f.counterexample with
  | Some path -> steps_of path
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

let other_order_of f =
  match f.other_order with
  | Some path -> path
  | None -> Alcotest.failf "expected the other order:\n%s" (format_finding f)

(* The last [n] elements *)
let last n l = List.filteri (fun i _ -> i >= List.length l - n) l

(* --- Effects before persistence --- *)

(* A payout: [marker] on the events, [order] the commands of the release *)
let payout ?(marker = "at-least-once") ?(persist = "Save persists,") ?(order = "Save, Pay(amount)")
    ?(rules = "") () =
  Printf.sprintf
    {|
domain Payout {
  entity Payout { amount: Int }
  states { Held, Released }
  initial Held where amount > 0
  terminal Released
  events { Release %s }
  commands {
    %s
    Pay(amount: Int) irreversible,
    Notify
  }
}

[P-01] When Release occurs,
       if status == Held,
       the system shall transition to Released
       and emit %s.
%s|}
    marker persist order rules

let test_parse_roles () =
  let spec = parse_string (payout ()) in
  Alcotest.check ids "persists" [ "Save" ] (commands_with spec Persists);
  Alcotest.check ids "irreversible" [ "Pay" ] (commands_with spec Irreversible);
  let both =
    parse_string
      {|
domain D {
  entity E { n: Int }
  states { A }
  initial A
  events { Ping, Pong }
  commands { C(n: Int) irreversible replies Ping | Pong acquires r, S persists, Plain }
}
|}
  in
  Alcotest.(check bool)
    "a role before replies and resources" true
    (List.assoc_opt "C" both.roles = Some Irreversible
    && replies_of both "C" = [ "Ping"; "Pong" ]
    && effects_of both "C" = [ Acquire "r" ]);
  Alcotest.(check bool) "no role" true (List.assoc_opt "Plain" both.roles = None)

let test_effect_before_persist () =
  let f = the EffectBeforePersist (findings (payout ~order:"Notify, Pay(amount), Save" ())) in
  Alcotest.check ids "the rule" [ "P-01" ] f.rule_ids;
  Alcotest.(check bool) "an error" true (f.severity = Error);
  Alcotest.(check (option string)) "the event" (Some "Release") f.about_event;
  Alcotest.(check bool)
    "the effect and its position" true
    (contains "P-01 emits Pay (command 2 of 3) before Save (command 3)" f.message);
  Alcotest.(check bool)
    "what a redelivery does" true
    (contains "comes again, fires P-01 again and emits Pay a second time" f.message);
  Alcotest.(check bool) "the fix" true (contains "emit Save first, before Pay" f.message);
  Alcotest.check ids "the path ends with the rule" [ "Release -> P-01" ] (path_of f)

let test_persist_first () =
  none EffectBeforePersist (findings (payout ()));
  (* Only irreversible commands matter *)
  none EffectBeforePersist (findings (payout ~order:"Notify, Save, Pay(amount)" ()))

let test_not_redelivered () =
  let f = the EffectBeforePersist (findings (payout ~marker:"" ~order:"Pay(amount), Save" ())) in
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check bool)
    "a retry repeats it" true
    (contains "the next Release (a retry by the sender)" f.message)

let test_never_persisted () =
  let f = the EffectBeforePersist (findings (payout ~order:"Pay(amount)" ())) in
  Alcotest.(check bool)
    "the rule never saves" true
    (contains "P-01 emits Pay (command 1 of 1) and never emits Save" f.message);
  let f = the EffectBeforePersist (findings (payout ~persist:"" ~order:"Pay(amount)" ())) in
  Alcotest.(check bool)
    "the spec never saves" true
    (contains "the spec declares no command that persists the state" f.message)

let test_effect_unreached () =
  (* The only rule that pays fires in states no path reaches: the amount
     starts positive and never changes *)
  let src =
    payout ~order:"Save"
      ~rules:
        {|[P-02] When Release occurs,
       if status == Released and amount < 0,
       the system shall stay
       and emit Pay(amount), Save.
|}
      ()
  in
  let f = the EffectBeforePersist (findings src) in
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check bool) "no path" true (f.counterexample = None);
  Alcotest.(check bool) "says so" true (contains "but P-02 does not fire within 8 steps" f.message)

(* --- Order dependence --- *)

(* A charge whose replies come as webhooks; [late] handles them after the
   sibling *)
let charge ?(marker = "at-least-once") ?(declined = "Failed") ?(late = "") () =
  Printf.sprintf
    {|
domain Order {
  entity Order { amount: Int }
  states { New, Charging, Paid, Failed }
  initial New where amount > 0
  terminal Paid, Failed
  events { Checkout, Captured %s, Declined(reason: String) %s }
  commands {
    Charge(amount: Int) replies Captured | Declined,
    Ship,
    Notify(reason: String)
  }
}

[O-01] When Checkout occurs,
       if status == New,
       the system shall transition to Charging
       and emit Charge(amount).
[O-02] When Captured occurs,
       if status == Charging,
       the system shall transition to Paid
       and emit Ship.
[O-03] When Declined(reason) occurs,
       if status == Charging,
       the system shall transition to %s
       and emit Notify(reason).
%s|}
    marker marker declined late

let test_order_dependent () =
  let fs = of_kind OrderDependent (findings (charge ())) in
  Alcotest.(check int) "one per order" 2 (List.length fs);
  let f = List.find (fun f -> f.about_event = Some "Declined") fs in
  Alcotest.check ids "the rules" [ "O-02"; "O-01" ] f.rule_ids;
  Alcotest.(check bool) "an error" true (f.severity = Error);
  Alcotest.(check (option string)) "the waiting state" (Some "Charging") f.about_state;
  Alcotest.(check bool)
    "the order and the dropped reply" true
    (contains
       "Captured then Declined in Charging, both replies to Charge (emitted by O-01), depend on \
        their order: O-02 moves to Paid, where the second, Declined, is dropped"
       f.message);
  let path = path_of f in
  Alcotest.check ids "the path ends with both replies"
    [ "Checkout -> O-01"; "Captured -> O-02"; "Declined -> unhandled: no rule matches" ]
    path;
  let other = other_order_of f in
  Alcotest.check ids "the other order"
    [ "Declined -> O-03"; "Captured -> unhandled: no rule matches" ]
    (steps_of other);
  (* Both orders start in the same state, with the same params *)
  (match f.counterexample with
  | Some { steps = [ first; captured; declined ]; _ } ->
      Alcotest.(check bool) "from the same state" true (other.initial = first.state);
      Alcotest.(check bool)
        "with the same params" true
        (List.map (fun (s : step) -> (s.event, s.params)) other.steps
        = [ (declined.event, declined.params); (captured.event, captured.params) ])
  | Some _ | None -> Alcotest.fail "expected three steps");
  Alcotest.(check bool)
    "text shows the other order" true
    (contains "other order (the last two events swapped" (format_finding f))

let test_late_reply_handled () =
  (* Each late reply has a rule: both orders are deliberate *)
  none OrderDependent
    (findings
       (charge
          ~late:
            {|[O-04] When Declined(reason) occurs,
       if status == Paid,
       the system shall ignore because "a decline after the capture is stale".
[O-05] When Captured occurs,
       if status == Failed,
       the system shall reject with "a capture after a decline is refunded by the provider".
|}
          ()));
  (* Only one handled: the other order is still reported *)
  let f =
    the OrderDependent
      (findings
         (charge
            ~late:
              {|[O-04] When Declined(reason) occurs,
       if status == Paid,
       the system shall ignore because "a decline after the capture is stale".
|}
            ()))
  in
  Alcotest.(check (option string)) "the late capture" (Some "Captured") f.about_event

let test_synchronous_replies () =
  (* Replies that are not delivered at least once are the only answer *)
  none OrderDependent (findings (charge ~marker:"" ()))

let test_same_outcome () =
  (* Both replies lead to Paid and ship: dropping the second changes
     nothing either way *)
  let src =
    {|
domain Order {
  entity Order { amount: Int }
  states { Charging, Paid }
  initial Charging where amount > 0
  terminal Paid
  events { Captured at-least-once, Settled at-least-once }
  commands { Charge(amount: Int) replies Captured | Settled, Ship }
}

[O-01] When Captured occurs,
       if status == Charging,
       the system shall transition to Paid
       and emit Ship.
[O-02] When Settled occurs,
       if status == Charging,
       the system shall transition to Paid
       and emit Ship.
|}
  in
  none OrderDependent (findings src)

let test_order_dependent_unreached () =
  (* No rule emits the charge within one step *)
  let f =
    List.find
      (fun f -> f.about_event = Some "Declined")
      (of_kind OrderDependent (findings ~depth:1 (charge ())))
  in
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check bool) "no paths" true (f.counterexample = None && f.other_order = None);
  Alcotest.(check bool)
    "says so" true
    (contains "but no path within 1 step reaches Charging" f.message)

(* --- Timer races (ASYNC-02) --- *)

(* A shipment guarded by a timer that refunds. [delivered] and [timer] are
   the guards of the waiting state's handlers; [late] adds rules for late
   and stale events *)
let shipment ?(timer_event = "TimerFired") ?(delivered = "status != New")
    ?(timer = "status != New and status != Refunded") ?(late = "") () =
  Printf.sprintf
    {|
domain Order {
  entity Order { amount: Int }
  states { New, Shipping, Shipped, Refunded }
  initial New where amount > 0
  terminal Shipped, Refunded
  events { Checkout, Delivered, ShipFailed, %s }
  commands {
    Save persists,
    Ship(amount: Int) replies Delivered | ShipFailed,
    Refund(amount: Int) irreversible,
    RecallShipment(amount: Int)
  }
}

[O-01] When Checkout occurs,
       if status == New,
       the system shall transition to Shipping
       and emit Save, Ship(amount).
[O-02] When Delivered occurs,
       if %s,
       the system shall transition to Shipped
       and emit Save.
[O-03] When ShipFailed occurs,
       if status == Shipping,
       the system shall transition to Refunded
       and emit Save, Refund(amount).
[O-04] When %s occurs,
       if %s,
       the system shall transition to Refunded
       and emit Save, Refund(amount).
%s|}
    (if timer_event = "TimerFired" then timer_event else timer_event ^ " timeout")
    delivered timer_event timer late

(* Every late and stale event has a rule of its own *)
let hardened_late =
  {|[O-05] When Delivered occurs,
       if status == Refunded,
       the system shall stay
       and emit RecallShipment(amount).
[O-06] When ShipFailed occurs,
       if status == Refunded,
       the system shall ignore because "a failure after the timeout already refunded".
[O-07] When TimerFired occurs,
       if status == Shipped or status == Refunded,
       the system shall ignore because "a stale timer".
|}

let race_on event fs =
  match
    List.filter (fun f -> f.about_event = Some event && f.severity = Error) (of_kind TimerRace fs)
  with
  | [ f ] -> f
  | found -> Alcotest.failf "expected one timer-race error on %s, got:\n%s" event (show found)

let test_early_timer_late_reply () =
  let f = race_on "Delivered" (findings (shipment ())) in
  Alcotest.check ids "the re-fired handler, the timer, the request" [ "O-02"; "O-04"; "O-01" ]
    f.rule_ids;
  Alcotest.(check (option string)) "the waiting state" (Some "Shipping") f.about_state;
  Alcotest.(check bool)
    "what happens" true
    (contains
       "timer race in Shipping: TimerFired can fire while Ship (emitted by O-01) is outstanding \
        (O-04 moves to Refunded), and Delivered, its reply, can still arrive late; it then fires \
        O-02 again"
       f.message);
  Alcotest.(check bool)
    "the fix" true
    (contains "say what a late Delivered does in Refunded" f.message);
  Alcotest.check ids "the timer fires early, the reply arrives late"
    [ "Checkout -> O-01"; "TimerFired -> O-04"; "Delivered -> O-02" ]
    (path_of f);
  Alcotest.check ids "the on-time order"
    [ "Delivered -> O-02"; "TimerFired -> O-04" ]
    (steps_of (other_order_of f))

let test_stale_timer () =
  let fs = findings (shipment ()) in
  let f = race_on "TimerFired" fs in
  Alcotest.check ids "the re-fired handler, the reply, the request" [ "O-04"; "O-02"; "O-01" ]
    f.rule_ids;
  Alcotest.(check bool)
    "the irreversible effect" true
    (contains "the stale TimerFired then fires O-04 again" f.message
    && contains "O-04 emits Refund, which cannot be undone" f.message);
  Alcotest.check ids "the reply arrives, the stale timer refunds the shipped order"
    [ "Checkout -> O-01"; "Delivered -> O-02"; "TimerFired -> O-04" ]
    (path_of f);
  Alcotest.check ids "the on-time order"
    [ "TimerFired -> O-04"; "Delivered -> O-02" ]
    (steps_of (other_order_of f));
  (* After a failure, the stale timer finds no rule *)
  let dropped =
    match List.filter (fun f -> f.severity = Warning) (of_kind TimerRace fs) with
    | [ f ] -> f
    | found -> Alcotest.failf "expected one stale-timer warning, got:\n%s" (show found)
  in
  Alcotest.check ids "the reply that ended the wait" [ "O-03"; "O-01" ] dropped.rule_ids;
  Alcotest.(check bool)
    "says so" true
    (contains "no rule handles the stale TimerFired in Refunded" dropped.message);
  Alcotest.check ids "the path"
    [ "Checkout -> O-01"; "ShipFailed -> O-03"; "TimerFired -> unhandled: no rule matches" ]
    (path_of dropped)

let test_timeout_event () =
  (* An event marked [timeout] is a timer too *)
  let f = race_on "ShipTimedOut" (findings (shipment ~timer_event:"ShipTimedOut" ())) in
  Alcotest.check ids "the path"
    [ "Checkout -> O-01"; "Delivered -> O-02"; "ShipTimedOut -> O-04" ]
    (path_of f)

let test_hardened () =
  let fs =
    findings
      (shipment ~delivered:"status == Shipping" ~timer:"status == Shipping" ~late:hardened_late ())
  in
  none TimerRace fs;
  none UnhandledReply fs;
  Alcotest.(check (list string))
    "nothing to report" []
    (List.filter_map
       (fun f -> match f.severity with Error | Warning -> Some (format_finding f) | Note -> None)
       fs)

let test_handlers_confined () =
  (* Confining the handlers is not enough: the stale timer is dropped *)
  let fs = findings (shipment ~delivered:"status == Shipping" ~timer:"status == Shipping" ()) in
  Alcotest.(check (list string))
    "only stale-timer warnings" [ "warning"; "warning" ]
    (List.map (fun f -> string_of_severity f.severity) (of_kind TimerRace fs));
  (* and the late reply after the timeout is unhandled *)
  Alcotest.(check bool)
    "late reply unhandled" true
    (List.exists
       (fun f -> f.about_state = Some "Refunded" && f.about_event = Some "Delivered")
       (of_kind UnhandledReply fs))

let test_retry_timer () =
  (* A timer that sends the request again keeps waiting: a reply after it
     is not late *)
  let src =
    {|
domain Order {
  entity Order { tries: Int }
  states { New, Shipping, Shipped }
  initial New where tries == 0
  terminal Shipped
  events { Checkout, Delivered, TimerFired }
  commands { Ship replies Delivered }
}

[O-01] When Checkout occurs,
       if status == New,
       the system shall transition to Shipping
       and emit Ship.
[O-02] When Delivered occurs,
       if status == Shipping,
       the system shall transition to Shipped.
[O-03] When TimerFired occurs,
       if status == Shipping,
       the system shall stay
       and set tries = tries + 1
       and emit Ship.
[O-04] When TimerFired occurs,
       if status != Shipping,
       the system shall ignore because "a stale timer".
[O-05] When Delivered occurs,
       if status == Shipped,
       the system shall ignore because "a duplicate after a retry".
|}
  in
  none TimerRace (findings src)

(* Two waits share a timer handler: keyed to the wait, a stale timer from
   the first cannot end the second *)
let staged ~keyed =
  Printf.sprintf
    {|
domain Flow {
  entity Flow { gen: Int }
  states { New, Fetching, Storing, Done, Failed }
  initial New where gen == 0
  terminal Done, Failed
  events { Start, Fetched, Stored, TimerFired(g: Int) }
  commands { Fetch(gen: Int) replies Fetched, Store(gen: Int) replies Stored }
}

[F-01] When Start occurs,
       if status == New,
       the system shall transition to Fetching
       and set gen = gen + 1
       and emit Fetch(gen + 1).
[F-02] When Fetched occurs,
       if status == Fetching,
       the system shall transition to Storing
       and set gen = gen + 1
       and emit Store(gen + 1).
[F-03] When Stored occurs,
       if status == Storing,
       the system shall transition to Done.
[F-04] When TimerFired(g) occurs,
       if (status == Fetching or status == Storing)%s,
       the system shall transition to Failed.
[F-05] When TimerFired(g) occurs,
       if %sstatus == New or status == Done or status == Failed,
       the system shall ignore because "a stale timer".
[F-06] When Fetched occurs,
       if status != Fetching,
       the system shall ignore because "a late fetch".
[F-07] When Stored occurs,
       if status != Storing,
       the system shall ignore because "a late store".
|}
    (if keyed then " and g == gen" else "")
    (if keyed then "g != gen or " else "")

let test_keyed_timer () =
  none TimerRace (findings (staged ~keyed:true));
  let f = race_on "TimerFired" (findings (staged ~keyed:false)) in
  Alcotest.check ids "the shared handler" [ "F-04"; "F-02"; "F-01" ] f.rule_ids;
  Alcotest.(check bool) "suggests a key" true (contains "key the timer to the wait" f.message);
  Alcotest.check ids "the stale timer of the fetch fails the store"
    [ "Start -> F-01"; "Fetched -> F-02"; "TimerFired -> F-04" ]
    (path_of f)

let test_early_timer_breaks_invariant () =
  (* Timers are not restricted: the safety check finds the early timeout
     followed by the late reply *)
  let src =
    {|
domain Order {
  entity Order { amount: Int, shipped: Bool, refunded: Bool }
  states { New, Shipping, Done }
  initial New where amount > 0 and not shipped and not refunded
  terminal Done
  events { Checkout, Delivered, TimerFired }
  commands { Ship(amount: Int) replies Delivered, Refund(amount: Int) }
}

[O-01] When Checkout occurs,
       if status == New,
       the system shall transition to Shipping
       and emit Ship(amount).
[O-02] When Delivered occurs,
       if status != New,
       the system shall stay
       and set shipped = true.
[O-03] When TimerFired occurs,
       if status == Shipping,
       the system shall transition to Done
       and set refunded = true
       and emit Refund(amount).
[O-04] Every Order shall have not (shipped and refunded).
|}
  in
  (* Both orders break it: the late reply, and the stale timer *)
  let paths =
    List.filter_map
      (fun f -> Option.map steps_of f.counterexample)
      (of_kind InvariantViolation (findings src))
  in
  Alcotest.(check (list (list string)))
    "the early timer then the late reply, and the reverse"
    [
      [ "Checkout -> O-01"; "TimerFired -> O-03"; "Delivered -> O-02" ];
      [ "Checkout -> O-01"; "Delivered -> O-02"; "TimerFired -> O-03" ];
    ]
    paths

let test_timer_race_unreached () =
  let f =
    List.find
      (fun f -> f.about_event = Some "Delivered")
      (of_kind TimerRace (findings ~depth:1 (shipment ())))
  in
  Alcotest.(check bool) "a warning" true (f.severity = Warning);
  Alcotest.(check bool) "no paths" true (f.counterexample = None && f.other_order = None);
  Alcotest.(check bool)
    "says so" true
    (contains "but no path within 1 step reaches Shipping" f.message)

(* --- Reports --- *)

let test_json () =
  let spec = temp_spec (charge ()) in
  let code, out, _ = run [ "lint"; "--format"; "json"; spec ] in
  Alcotest.(check int) "errors fail the run" 1 code;
  let open Yojson.Safe.Util in
  let findings = Yojson.Safe.from_string out |> member "findings" |> to_list in
  let raced = List.filter (fun f -> f |> member "kind" |> to_string = "order-dependent") findings in
  Alcotest.(check int) "both orders" 2 (List.length raced);
  List.iter
    (fun f ->
      let other = f |> member "other_order" in
      Alcotest.(check int)
        "two steps in the other order" 2
        (other |> member "steps" |> to_list |> List.length);
      Alcotest.(check bool) "from a full state" true (other |> member "initial" |> to_list <> []))
    raced;
  let spec = temp_spec (payout ~order:"Pay(amount), Save" ()) in
  let _, out, _ = run [ "lint"; "--format"; "json"; spec ] in
  let f =
    List.find
      (fun f -> f |> member "kind" |> to_string = "effect-before-persist")
      (Yojson.Safe.from_string out |> member "findings" |> to_list)
  in
  Alcotest.(check bool) "no other order elsewhere" true (f |> member "other_order" = `Null);
  Alcotest.(check string) "the event" "Release" (f |> member "event" |> to_string)

let test_diff () =
  let old_spec = parse_string (payout ()) in
  let source = payout () in
  let marked = "Pay(amount: Int) irreversible," in
  let at = index_of marked source in
  let new_spec =
    parse_string
      (String.sub source 0 at ^ "Pay(amount: Int),"
      ^ String.sub source
          (at + String.length marked)
          (String.length source - at - String.length marked))
  in
  let t = Diff.compare ~depth:2 ~proof_timeout_ms:0 ~proof_budget_ms:0 old_spec new_spec in
  let changes = List.map (fun (c : Diff.interface_change) -> (c.name, c.delta)) t.interface in
  Alcotest.(check bool)
    "the role is part of the interface" true
    (List.assoc_opt "Pay" changes
    = Some (Diff.Changed { before = "Pay(amount: Int) irreversible"; after = "Pay(amount: Int)" }))

(* --- Review benchmark --- *)

let fixture name = Filename.concat "fixtures/exp01" name

let lint_fixture name =
  let spec =
    match Ears.Parse.spec_of_file (fixture name) with
    | Ok spec -> spec
    | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:name e)
  in
  let imported_specs =
    List.map
      (fun (i : import_decl) ->
        match Ears.Parse.spec_of_file (fixture i.import_path) with
        | Ok s -> (i.import_alias, s)
        | Error e ->
            Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:i.import_path e))
      spec.imports
  in
  (Lint.Z3_check.lint ~imported_specs spec).findings

(* K3: in ChargingPayment, PaymentCaptured then PaymentDeclined ends in
   AwaitingShipment with the decline dropped; the other order ends in
   Compensating with the capture dropped *)
let test_k3 () =
  let fs = of_kind OrderDependent (lint_fixture "order_saga.orthos") in
  let f =
    match List.filter (fun f -> f.about_event = Some "PaymentDeclined") fs with
    | [ f ] -> f
    | _ -> Alcotest.failf "expected the late decline:\n%s" (show fs)
  in
  Alcotest.(check bool) "an error" true (f.severity = Error);
  Alcotest.(check (option string)) "in ChargingPayment" (Some "ChargingPayment") f.about_state;
  Alcotest.(check bool)
    "captured then declined: the second dropped" true
    (contains "PaymentCaptured then PaymentDeclined in ChargingPayment" f.message
    && contains "ORD-23 moves to AwaitingShipment, where the second, PaymentDeclined, is dropped"
         f.message);
  Alcotest.check ids "the path ends with both"
    [ "PaymentCaptured -> ORD-23"; "PaymentDeclined -> unhandled: no rule matches" ]
    (last 2 (path_of f));
  Alcotest.check ids "the other order ends elsewhere"
    [ "PaymentDeclined -> ORD-24"; "PaymentCaptured -> unhandled: no rule matches" ]
    (steps_of (other_order_of f));
  (match (other_order_of f).steps with
  | [ declined; _ ] ->
      Alcotest.(check bool)
        "in Compensating" true
        (List.assoc_opt "status" declined.state = Some (State "Compensating"))
  | _ -> Alcotest.fail "expected two steps");
  (* And the late capture after a decline *)
  Alcotest.(check bool)
    "the reverse" true
    (List.exists (fun f -> f.about_event = Some "PaymentCaptured" && f.severity = Error) fs)

(* K4: ESC-11/12/14 move money before PersistState *)
let test_k4 () =
  let fs = of_kind EffectBeforePersist (lint_fixture "escrow.orthos") in
  Alcotest.(check (list (pair string string)))
    "the money effects, each an error"
    [ ("ESC-11", "error"); ("ESC-12", "error"); ("ESC-14", "error") ]
    (List.map (fun f -> (String.concat "," f.rule_ids, string_of_severity f.severity)) fs);
  let f = List.find (fun f -> f.rule_ids = [ "ESC-12" ]) fs in
  Alcotest.(check bool)
    "the transfer before the save" true
    (contains "ESC-12 emits TransferToSeller (command 1 of 3) before PersistState (command 2)"
       f.message);
  Alcotest.check ids "the path releases" [ "Fund -> ESC-11"; "Release -> ESC-12" ] (path_of f)

(* The examples persist before moving money and handle late replies *)
let test_examples_clean () =
  List.iter
    (fun path ->
      let spec =
        match Ears.Parse.spec_of_file path with
        | Ok spec -> spec
        | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:path e)
      in
      let imported_specs =
        List.map
          (fun (i : import_decl) ->
            match
              Ears.Parse.spec_of_file (Filename.concat (Filename.dirname path) i.import_path)
            with
            | Ok s -> (i.import_alias, s)
            | Error e ->
                Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:i.import_path e))
          spec.imports
      in
      let fs = (Lint.Z3_check.lint ~imported_specs ~proof_timeout_ms:0 spec).findings in
      none EffectBeforePersist fs;
      none OrderDependent fs)
    [ "../examples/escrow/escrow.orthos"; "../examples/order_saga/order_saga.orthos" ]

let () =
  Alcotest.run "orthos distribution"
    [
      ( "effects and persistence",
        [
          Alcotest.test_case "parse roles" `Quick test_parse_roles;
          Alcotest.test_case "effect before persist" `Quick test_effect_before_persist;
          Alcotest.test_case "persist first" `Quick test_persist_first;
          Alcotest.test_case "not redelivered" `Quick test_not_redelivered;
          Alcotest.test_case "never persisted" `Quick test_never_persisted;
          Alcotest.test_case "unreached" `Quick test_effect_unreached;
        ] );
      ( "order dependence",
        [
          Alcotest.test_case "order-dependent" `Quick test_order_dependent;
          Alcotest.test_case "late reply handled" `Quick test_late_reply_handled;
          Alcotest.test_case "synchronous replies" `Quick test_synchronous_replies;
          Alcotest.test_case "same outcome" `Quick test_same_outcome;
          Alcotest.test_case "unreached" `Quick test_order_dependent_unreached;
        ] );
      ( "timer races",
        [
          Alcotest.test_case "early timer, late reply" `Quick test_early_timer_late_reply;
          Alcotest.test_case "stale timer" `Quick test_stale_timer;
          Alcotest.test_case "timeout event" `Quick test_timeout_event;
          Alcotest.test_case "hardened" `Quick test_hardened;
          Alcotest.test_case "handlers confined" `Quick test_handlers_confined;
          Alcotest.test_case "retry timer" `Quick test_retry_timer;
          Alcotest.test_case "keyed timer" `Quick test_keyed_timer;
          Alcotest.test_case "early timer breaks an invariant" `Quick
            test_early_timer_breaks_invariant;
          Alcotest.test_case "unreached" `Quick test_timer_race_unreached;
        ] );
      ( "reports",
        [ Alcotest.test_case "json" `Quick test_json; Alcotest.test_case "diff" `Quick test_diff ]
      );
      ( "review benchmark",
        [
          Alcotest.test_case "K3" `Quick test_k3;
          Alcotest.test_case "K4" `Quick test_k4;
          Alcotest.test_case "examples" `Quick test_examples_clean;
        ] );
    ]
