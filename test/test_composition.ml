(* Composition soundness: request/reply completeness (a reply must never be
   rejected or left unhandled while it is outstanding) and set_status (a
   parent may not force a child into a state the child would have to
   establish). *)

open Ears.Ast
open Ears.Finding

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

let lint ?imported_specs src = Lint.Z3_check.check_spec ?imported_specs (parse_string src)
let ids = Alcotest.(list string)
let opt_string = Alcotest.(option string)

(* Each step of a finding's counterexample: the event and how it went *)
let path_of f =
  match f.counterexample with
  | Some path ->
      List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) path.steps
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

(* A charge whose replies are Captured and Declined; [rules] completes it *)
let charge ?(entity = "tries: Int") ?(states = "Idle, Charging, Held, Paid, Failed")
    ?(terminal = "Paid, Failed") ?(events = "Start, Hold, Captured, Declined(code: Int)") rules =
  Printf.sprintf
    {|
domain Pay {
  entity Pay { %s }
  states { %s }
  initial Idle where tries == 0
  terminal %s
  events { %s }
  commands { Charge replies Captured | Declined, Notify }
}

[P-01] When Start() occurs,
       if status == Idle,
       the system shall transition to Charging
       and emit Charge.
%s|}
    entity states terminal events rules

(* --- Grammar and type checking --- *)

let test_parse () =
  let spec =
    parse_string
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs, if status == Charging, the system shall transition to Failed.
|})
  in
  Alcotest.(check int) "commands" 2 (List.length spec.commands);
  match spec.replies with
  | [ r ] ->
      Alcotest.(check string) "request" "Charge" r.request;
      Alcotest.check ids "replies" [ "Captured"; "Declined" ] r.reply_events;
      Alcotest.(check int) "line" 8 r.reply_line;
      Alcotest.check ids "replies_of" [ "Captured"; "Declined" ] (replies_of spec "Charge");
      Alcotest.check ids "no replies" [] (replies_of spec "Notify")
  | rs -> Alcotest.failf "expected one reply declaration, got %d" (List.length rs)

let test_typecheck () =
  let check src = Ears.Typecheck.check (parse_string src) in
  let spec replies =
    Printf.sprintf
      {|
domain D {
  entity D { }
  states { A }
  initial A
  events { Captured, Declined }
  commands { Charge replies %s }
}
[D-1] When Captured() occurs, the system shall stay and emit Charge.
[D-2] When Declined() occurs, the system shall stay.
|}
      replies
  in
  let unknown = the UnknownName (check (spec "Capturd | Declined")) in
  Alcotest.(check string)
    "names the event and suggests"
    "command Charge replies Capturd, which is not a declared event (did you mean Captured?)"
    unknown.message;
  Alcotest.(check (option int)) "located at the command" (Some 7) unknown.line;
  let twice = the DuplicateDeclaration (check (spec "Captured | Captured")) in
  Alcotest.(check string) "duplicate" "command Charge lists reply Captured twice" twice.message;
  Alcotest.check ids "clean" []
    (List.map (fun f -> f.message) (errors (check (spec "Captured | Declined"))));
  (* A command name is not an event *)
  ignore (the UnknownName (check (spec "Charge")))

(* --- Request/reply completeness --- *)

(* A reply rejected in the state its request leads to *)
let test_rejected_reply () =
  let fs =
    lint
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs,
       if status == Charging and code > 0,
       the system shall transition to Failed.
[P-04] When Declined(code: Int) occurs,
       if status == Charging and code <= 0,
       the system shall reject with "a decline needs a code".
|})
  in
  let f = the UnhandledReply fs in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.check ids "rejecting rule, then emitting rule" [ "P-04"; "P-01" ] f.rule_ids;
  Alcotest.check opt_string "state" (Some "Charging") f.about_state;
  Alcotest.check opt_string "event" (Some "Declined") f.about_event;
  Alcotest.check ids "path: emit, then the reply is rejected"
    [ "Start -> P-01"; "Declined -> rejected by P-04" ]
    (path_of f);
  Alcotest.(check bool)
    "message names the request and the state" true
    (String.starts_with
       ~prefix:"Declined, a reply to Charge (emitted by P-01), can be rejected by P-04 in Charging"
       f.message)

(* Every reply handled where it is outstanding: nothing to report *)
let test_handled_replies () =
  let fs =
    lint
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs, if status == Charging, the system shall transition to Failed.
|})
  in
  none UnhandledReply fs;
  none IgnoredReply fs

(* A reply handled by staying in the waiting state is handled *)
let test_reply_handled_by_stay () =
  let fs =
    lint
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs,
       if status == Charging and tries < 3,
       the system shall stay
       and set tries = tries + 1
       and emit Charge.
[P-04] When Declined(code: Int) occurs,
       if status == Charging and tries >= 3,
       the system shall transition to Failed.
|})
  in
  none UnhandledReply fs;
  none IgnoredReply fs

(* Held is reached from Charging before the reply arrives, so the reply
   must be handled there too; no rule mentions Declined in Held, which a
   coverage check does not see *)
let reachable_before_reply =
  charge
    {|
[P-02] When Hold() occurs, if status == Charging, the system shall transition to Held.
[P-03] When Captured() occurs,
       if status == Charging or status == Held,
       the system shall transition to Paid.
[P-04] When Declined(code: Int) occurs, if status == Charging, the system shall transition to Failed.
|}

let test_reply_needed_before_it_arrives () =
  let fs = lint reachable_before_reply in
  let f = the UnhandledReply fs in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.check ids "the emitting rule" [ "P-01" ] f.rule_ids;
  Alcotest.check opt_string "state" (Some "Held") f.about_state;
  Alcotest.check ids "path: emit, move on, then the reply"
    [ "Start -> P-01"; "Hold -> P-02"; "Declined -> unhandled: no rule matches" ]
    (path_of f);
  none CoverageGap fs

(* Once the reply has arrived, the machine no longer waits for it: a later
   state need not handle it *)
let test_no_wait_after_the_reply () =
  let fs =
    lint
      (charge ~states:"Idle, Charging, Paid, Failed, Shipped"
         ~events:"Start, Hold, Captured, Declined(code: Int), Ship"
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs, if status == Charging, the system shall transition to Failed.
[P-04] When Hold() occurs, if status == Paid, the system shall transition to Shipped.
[P-05] When Ship() occurs, if status == Shipped, the system shall transition to Paid.
|})
  in
  none UnhandledReply fs

(* An explicit ignore is allowed, with a note *)
let test_ignored_reply () =
  let fs =
    lint
      (reachable_before_reply
     ^ {|
[P-05] When Declined(code: Int) occurs,
       if status == Held,
       the system shall ignore because "a held charge is settled by hand".
|}
      )
  in
  none UnhandledReply fs;
  let f = the IgnoredReply fs in
  Alcotest.(check bool) "a note" true (f.severity = Note);
  Alcotest.check ids "ignoring rule, then emitting rule" [ "P-05"; "P-01" ] f.rule_ids;
  Alcotest.check opt_string "state" (Some "Held") f.about_state;
  Alcotest.check ids "path"
    [ "Start -> P-01"; "Hold -> P-02"; "Declined -> ignored by P-05" ]
    (path_of f);
  Alcotest.(check bool)
    "asks to confirm" true
    (String.starts_with ~prefix:"reply ignored in Held: " f.message)

(* One note per command and state, listing every reply ignored there *)
let test_ignored_replies_grouped () =
  let fs =
    lint
      (charge
         {|
[P-02] When Hold() occurs, if status == Charging, the system shall transition to Held.
[P-03] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-04] When Declined(code: Int) occurs, if status == Charging, the system shall transition to Failed.
[P-05] When Captured() occurs, if status == Held, the system shall ignore because "settled by hand".
[P-06] When Declined(code: Int) occurs, if status == Held, the system shall ignore because "settled by hand".
[P-07] When Start() occurs, if status == Held, the system shall transition to Paid.
|})
  in
  let f = the IgnoredReply fs in
  Alcotest.check ids "ignoring rules, then emitting rule" [ "P-05"; "P-06"; "P-01" ] f.rule_ids;
  Alcotest.check opt_string "state" (Some "Held") f.about_state;
  Alcotest.check opt_string "no single event" None f.about_event;
  Alcotest.(check bool)
    "lists both" true
    (String.starts_with ~prefix:"replies ignored in Held: Captured, Declined, replies to Charge"
       f.message)

(* A terminal state may not move, so ignoring a late reply there is the
   only way to handle it: no note *)
let test_ignored_reply_in_terminal_state () =
  let fs =
    lint
      (charge ~states:"Idle, Charging, Held, Paid, Failed, Cancelled"
         ~terminal:"Paid, Failed, Cancelled"
         ~events:"Start, Hold, Captured, Declined(code: Int), Cancel"
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs, if status == Charging, the system shall transition to Failed.
[P-04] When Cancel() occurs, if status == Charging, the system shall transition to Cancelled.
[P-05] When Captured() occurs, if status == Cancelled, the system shall ignore because "too late".
[P-06] When Declined(code: Int) occurs, if status == Cancelled, the system shall ignore because "too late".
|})
  in
  none UnhandledReply fs;
  none IgnoredReply fs

(* A note that no path exhibits is dropped; without bounded model checking
   every candidate stands *)
let test_unreached_ignore_dropped () =
  let src =
    charge
      {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs,
       if status == Charging and tries == 0,
       the system shall transition to Failed.
[P-04] When Declined(code: Int) occurs,
       if status == Charging and tries != 0,
       the system shall ignore because "only first attempts are declined".
[P-05] When Hold() occurs,
       if status == Charging and tries > 0,
       the system shall transition to Held.
[P-06] When Captured() occurs, if status == Held, the system shall transition to Paid.
[P-07] When Declined(code: Int) occurs, if status == Held, the system shall ignore because "held".
|}
  in
  none IgnoredReply (lint src);
  ignore (the IgnoredReply (Lint.Z3_check.check_spec ~depth:0 (parse_string src)))

(* An ignore that only drops some inputs, next to a transition, is not
   worth a note (a stale reply, for example) *)
let test_partly_ignored_reply () =
  let fs =
    lint
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs,
       if status == Charging and code > 0,
       the system shall transition to Failed.
[P-04] When Declined(code: Int) occurs,
       if status == Charging and code <= 0,
       the system shall ignore because "a stale decline".
|})
  in
  none UnhandledReply fs;
  none IgnoredReply fs

(* A gap only in states no path reaches is a warning, without a path *)
let test_unreached_gap () =
  let fs =
    lint
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs,
       if status == Charging and tries == 0,
       the system shall transition to Failed.
|})
  in
  let f = the UnhandledReply fs in
  Alcotest.(check bool) "warning" true (f.severity = Warning);
  Alcotest.(check bool) "no path" true (f.counterexample = None);
  Alcotest.(check bool) "a witness" true (f.witness <> None)

(* A reply that no rule handles is one error for the command *)
let test_reply_never_handled () =
  let fs =
    lint
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
|})
  in
  let f = the UnhandledReply fs in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.check ids "the emitting rule" [ "P-01" ] f.rule_ids;
  Alcotest.check opt_string "event" (Some "Declined") f.about_event;
  Alcotest.check opt_string "no state" None f.about_state

(* Without bounded model checking the one-step finding stands *)
let test_depth_zero () =
  let spec =
    parse_string
      (charge
         {|
[P-02] When Captured() occurs, if status == Charging, the system shall transition to Paid.
[P-03] When Declined(code: Int) occurs, if status == Charging and code > 0, the system shall transition to Failed.
|})
  in
  let f = the UnhandledReply (Lint.Z3_check.check_spec ~depth:0 spec) in
  Alcotest.(check bool) "error" true (f.severity = Error);
  Alcotest.(check bool) "no path" true (f.counterexample = None)

let test_json_kinds () =
  Alcotest.(check (list string))
    "kebab-case names"
    [ "unhandled-reply"; "ignored-reply"; "unsound-set-status" ]
    (List.map string_of_kind [ UnhandledReply; IgnoredReply; UnsoundSetStatus ])

(* --- set_status --- *)

let child ?(where = "name == \"\"") ?(extra = "") () =
  parse_string
    (Printf.sprintf
       {|
domain Kid {
  entity Kid { name: String, visits: Int }
  states { New, Named, Done }
  initial New where %s
  events { SetName(n: String), Finish }
  commands { }
}

[K-01] Every Kid shall have visits >= 0.
[K-02] While in Named, Kid shall have name != "".
[K-03] While in Done, Kid shall have status == Done.
%s
[K-10] When SetName(n: String) occurs,
       if status == New and n != "",
       the system shall transition to Named
       and set name = n.
[K-11] When Finish() occurs, if status == Named, the system shall transition to Done.
|}
       where extra)

let parent target =
  Printf.sprintf
    {|
import "./kid.orthos" as Kid

domain Parent {
  entity Parent { kids: Map<String, Kid> }
  states { Open }
  initial Open
  events { Add(id: String) }
  commands { }
}

[PA-01] When Add(id: String) occurs,
        if status == Open,
        the system shall stay
        and set kids = set_status(kids, id, Kid::%s).
|}
    target

let set_status_findings ?(child = child ()) target =
  of_kind UnsoundSetStatus (lint ~imported_specs:[ ("Kid", child) ] (parent target))

let test_set_status_into_constrained_state () =
  match set_status_findings "Named" with
  | [ f ] ->
      Alcotest.(check bool) "error" true (f.severity = Error);
      Alcotest.check ids "parent rule, then child invariants" [ "PA-01"; "K-02" ] f.rule_ids;
      Alcotest.(check (option int)) "at the parent rule" (Some 12) f.line;
      Alcotest.(check bool)
        "says what to do" true
        (String.starts_with
           ~prefix:
             "PA-01 forces the Kid sub-machine into Named with set_status, but Kid's invariant \
              K-02 constrains its fields in Named"
           f.message)
  | fs -> Alcotest.failf "expected one unsound-set-status finding:\n%s" (show fs)

(* Invariants that read no child field (only its status) are no obstacle;
   neither is a state without invariants *)
let test_set_status_unconstrained_states () =
  Alcotest.(check int) "Done" 0 (List.length (set_status_findings "Done"))

(* Creating a child in its initial state is sound when it has a valid
   initial state, even if invariants constrain its fields there *)
let test_set_status_initial_state () =
  let constrained = child ~extra:"[K-04] While in New, Kid shall have visits == 0." () in
  Alcotest.(check int)
    "initial state" 0
    (List.length (set_status_findings ~child:constrained "New"));
  let impossible =
    child ~where:"name == \"\" and visits == 1"
      ~extra:"[K-04] While in New, Kid shall have visits == 0." ()
  in
  match set_status_findings ~child:impossible "New" with
  | [ f ] ->
      Alcotest.check ids "names the invariant" [ "PA-01"; "K-04" ] f.rule_ids;
      Alcotest.(check bool)
        "says why" true
        (String.ends_with
           ~suffix:
             "New is Kid's initial state, but no field values satisfy its initial declaration and \
              invariants"
           f.message)
  | fs -> Alcotest.failf "expected one unsound-set-status finding:\n%s" (show fs)

(* LINT-12: a sub-machine status in Map<K, Kid> can only hold Kid's declared
   states, so a guard excluding all of Kid's states is dead (not spuriously SAT). *)
let test_submachine_status_bounds () =
  let kid =
    parse_string
      {|
domain Kid {
  entity Kid { v: Int }
  states { Idle, Active }
  initial Idle where v == 0
  terminal Active
  events { Start }
  commands { Save }
}

[K-01] When Start occurs, if status == Idle, the system shall transition to Active and emit Save.
|}
  in
  let parent =
    parse_string
      {|
import "./kid.orthos" as Kid

domain Parent {
  entity Parent { kids: Map<String, Kid> }
  states { Open, Closed }
  initial Open
  terminal Closed
  events { Check(k: String) }
  commands { Save }
}

[P-01] When Check(k) occurs,
       if status == Open and k in kids
          and kids[k]->status != Kid::Idle and kids[k]->status != Kid::Active,
       the system shall transition to Closed and emit Save.
|}
  in
  let fs = Lint.Z3_check.check_spec ~imported_specs:[ ("Kid", kid) ] ~depth:0 parent in
  let f = the DeadTransition fs in
  Alcotest.(check (list string)) "dead transition P-01" [ "P-01" ] f.rule_ids

(* ASYNC-02: waiting states without a timeout handler get a missing-timeout note;
   adding a TimerFired / timeout event transition or `waits indefinitely` clears it. *)
let test_async02_timeouts () =
  let base_without_timeout =
    {|
domain Charge {
  entity Charge { tries: Int }
  states { Idle, Charging, Paid, Failed }
  initial Idle where tries == 0
  terminal Paid, Failed
  events { Start, Captured, Declined }
  commands { CallBank replies Captured | Declined }
}

[C-01] When Start occurs, if status == Idle,
       the system shall transition to Charging and emit CallBank.
[C-02] When Captured occurs, if status == Charging,
       the system shall transition to Paid.
[C-03] When Declined occurs, if status == Charging,
       the system shall transition to Failed.
|}
  in
  let fs1 = lint base_without_timeout in
  let f = the MissingTimeout fs1 in
  Alcotest.(check bool) "flags Charging" true (Test_util.contains "Charging" f.message);
  let with_timeout =
    {|
domain Charge {
  entity Charge { tries: Int }
  states { Idle, Charging, Paid, Failed }
  initial Idle where tries == 0
  terminal Paid, Failed
  events { Start, Captured, Declined, BankTimedOut timeout }
  commands { CallBank replies Captured | Declined }
}

[C-01] When Start occurs, if status == Idle,
       the system shall transition to Charging and emit CallBank.
[C-02] When Captured occurs, if status == Charging,
       the system shall transition to Paid.
[C-03] When Declined occurs, if status == Charging,
       the system shall transition to Failed.
[C-04] When BankTimedOut occurs, if status == Charging,
       the system shall transition to Failed.
|}
  in
  none MissingTimeout (lint with_timeout);
  let waits_forever =
    {|
domain Charge {
  entity Charge { tries: Int }
  states { Idle, Charging, Paid, Failed }
  initial Idle where tries == 0
  terminal Paid, Failed
  waits indefinitely Charging
  events { Start, Captured, Declined }
  commands { CallBank replies Captured | Declined }
}

[C-01] When Start occurs, if status == Idle,
       the system shall transition to Charging and emit CallBank.
[C-02] When Captured occurs, if status == Charging,
       the system shall transition to Paid.
[C-03] When Declined occurs, if status == Charging,
       the system shall transition to Failed.
|}
  in
  none MissingTimeout (lint waits_forever)

let () =
  Alcotest.run "orthos composition"
    [
      ( "replies grammar",
        [
          Alcotest.test_case "parse" `Quick test_parse;
          Alcotest.test_case "type check" `Quick test_typecheck;
          Alcotest.test_case "finding kinds" `Quick test_json_kinds;
        ] );
      ( "replies lint",
        [
          Alcotest.test_case "rejected reply" `Quick test_rejected_reply;
          Alcotest.test_case "handled replies" `Quick test_handled_replies;
          Alcotest.test_case "reply handled by stay" `Quick test_reply_handled_by_stay;
          Alcotest.test_case "reply needed before it arrives" `Quick
            test_reply_needed_before_it_arrives;
          Alcotest.test_case "no wait after the reply" `Quick test_no_wait_after_the_reply;
          Alcotest.test_case "ignored reply" `Quick test_ignored_reply;
          Alcotest.test_case "ignored replies grouped" `Quick test_ignored_replies_grouped;
          Alcotest.test_case "ignored in a terminal state" `Quick
            test_ignored_reply_in_terminal_state;
          Alcotest.test_case "unreached ignore dropped" `Quick test_unreached_ignore_dropped;
          Alcotest.test_case "partly ignored reply" `Quick test_partly_ignored_reply;
          Alcotest.test_case "unreached gap" `Quick test_unreached_gap;
          Alcotest.test_case "reply never handled" `Quick test_reply_never_handled;
          Alcotest.test_case "depth 0" `Quick test_depth_zero;
        ] );
      ( "set_status",
        [
          Alcotest.test_case "into a constrained state" `Quick
            test_set_status_into_constrained_state;
          Alcotest.test_case "unconstrained states" `Quick test_set_status_unconstrained_states;
          Alcotest.test_case "initial state" `Quick test_set_status_initial_state;
          Alcotest.test_case "sub-machine status bounds (LINT-12)" `Quick
            test_submachine_status_bounds;
          Alcotest.test_case "waiting-state timeout check (ASYNC-02)" `Quick test_async02_timeouts;
        ] );
    ]
