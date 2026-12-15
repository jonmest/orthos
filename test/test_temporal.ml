(* Temporal rules: absence after a trigger (optionally until a closing
   occurrence) and precedence, compiled to monitors and settled by bounded
   model checking (paths) and Spacer (proofs) *)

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

let ids = Alcotest.(list string)

(* A payment; [audit] guards the rule that logs in any state, [rules] are
   the temporal rules *)
let payment ?(audit = "") rules =
  Printf.sprintf
    {|
domain Pay {
  entity Payment { amount: Int, captured: Bool }
  states { New, Authorized, Captured, Refunded, Voided }
  initial New where amount > 0 and not captured
  terminal Refunded, Voided
  events { Authorize, Capture, Refund, Void, Audit }
  commands { Charge, Release, RefundCard, Log }
}

[P-01] When Authorize occurs, if status == New,
       the system shall transition to Authorized and emit Log.
[P-02] When Capture occurs, if status == Authorized,
       the system shall transition to Captured and set captured = true and emit Charge.
[P-03] When Refund occurs, if status == Captured,
       the system shall transition to Refunded and emit RefundCard.
[P-04] When Void occurs, if status == New or status == Authorized,
       the system shall transition to Voided and emit Release.
[P-05] When Audit occurs, %sthe system shall stay and emit Log.

%s
|}
    audit rules

let lint ?depth ?proof_timeout_ms src =
  Lint.Z3_check.lint ?depth ?proof_timeout_ms (parse_string src)

(* The level lint gives each temporal rule (the rules whose ID starts
   with T) *)
let level ?depth ?proof_timeout_ms src id =
  let r = lint ?depth ?proof_timeout_ms src in
  match
    List.find_map
      (fun e -> if e.subject = Rule id then Some e.level else None)
      (Option.value r.evidence ~default:[])
  with
  | Some l -> l
  | None -> Alcotest.failf "no evidence for %s:\n%s" id (show r.findings)

let check_level what expected actual =
  Alcotest.(check string)
    what expected
    (match actual with
    | Proved m -> "proved " ^ string_of_proof_method m
    | Bounded k -> Printf.sprintf "bounded %d" k
    | Violated -> "violated")

let path_of f =
  match f.counterexample with
  | Some path ->
      List.map (fun (s : step) -> s.event ^ " -> " ^ string_of_step_outcome s.outcome) path.steps
  | None -> Alcotest.failf "expected a counterexample:\n%s" (format_finding f)

let violation src = the TemporalViolation (lint src).findings

(* --- Syntax --- *)

let pattern_of src =
  match (parse_string (payment src)).rules |> List.rev with
  | { kind = Temporal p; _ } :: _ -> p
  | _ -> Alcotest.failf "no temporal rule in %s" src

let test_parse () =
  let check what src expected = Alcotest.(check bool) what true (pattern_of src = expected) in
  check "absence after a state" "[T-01] After Voided, the system shall never emit Log or Charge."
    (Absence { after = [ Enters "Voided" ]; never = [ Emits "Log"; Emits "Charge" ]; until = [] });
  check "a bare event, a command and verbs that carry over"
    "[T-01] After Void or Charge is emitted, the system shall never enter Captured or Refunded or \
     accept Audit."
    (Absence
       {
         after = [ Accepts "Void"; Emits "Charge" ];
         never = [ Enters "Captured"; Enters "Refunded"; Accepts "Audit" ];
         until = [];
       });
  check "until"
    "[T-01] After Authorized, the system shall not emit Log until Captured or Release is emitted."
    (Absence
       {
         after = [ Enters "Authorized" ];
         never = [ Emits "Log" ];
         until = [ Enters "Captured"; Emits "Release" ];
       });
  check "precedence" "[T-01] The system shall enter Refunded or Voided only after Log is emitted."
    (Precedence { occurs = [ Enters "Refunded"; Enters "Voided" ]; only_after = [ Emits "Log" ] });
  (* The rule text parses back to the same pattern *)
  List.iter
    (fun src ->
      let p = pattern_of src in
      Alcotest.(check bool)
        ("round trip: " ^ src) true
        (pattern_of (Printf.sprintf "[T-02] %s." (string_of_pattern p)) = p))
    [
      "[T-01] After Void or Charge is emitted, the system shall never enter Captured or Refunded \
       or accept Audit.";
      "[T-01] After Authorized, the system shall not emit Log or Charge until Captured or Release \
       is emitted.";
      "[T-01] The system shall emit RefundCard or enter Refunded only after Capture or Charge is \
       emitted.";
    ]

let test_syntax_errors () =
  let error src =
    match Ears.Parse.spec_of_string (payment src) with
    | Ok _ -> Alcotest.failf "expected a syntax error for %s" src
    | Error e -> Ears.Parse.string_of_error ~file:"<test>" e
  in
  Alcotest.(check bool)
    "a misspelt never" true
    (contains "expected never" (error "[T-01] After Voided, the system shall nevr emit Log."));
  Alcotest.(check bool)
    "until is required after shall not" true
    (contains "expected until"
       (error "[T-01] After Voided, the system shall not emit Log unless Captured."));
  Alcotest.(check bool)
    "is emitted" true
    (contains "expected emitted"
       (error "[T-01] After Charge is sent, the system shall never emit Log."));
  (* The words are keywords only where a temporal rule expects them *)
  let spec =
    parse_string
      {|domain D {
  entity E { only: Int, after: Int, until: Int, never: Bool }
  states { A }
  initial A
  events { Go }
  commands { }
}
[D-01] When Go occurs, if never, the system shall stay and set only = after + until.|}
  in
  Alcotest.(check int) "fields named only, after, until and never" 5 (List.length spec.fields)

let test_typecheck () =
  let message src = (the UnknownName (Ears.Typecheck.check (parse_string (payment src)))).message in
  Alcotest.(check string)
    "an unknown name" "Refundedd is no declared state or event (did you mean Refunded?)"
    (message "[T-01] After Refundedd, the system shall never emit Log.");
  Alcotest.(check string)
    "a command named bare"
    "Charge is no declared state or event; Charge is a command: write `Charge is emitted` or `emit \
     Charge`"
    (message "[T-01] After Charge, the system shall never emit Log.");
  Alcotest.(check bool)
    "an unknown state to enter" true
    (contains "unknown state Nowhere"
       (message "[T-01] After Voided, the system shall never enter Nowhere."));
  Alcotest.(check bool)
    "an unknown command" true
    (contains "undeclared command Logg"
       (message "[T-01] After Voided, the system shall never emit Logg."))

(* --- Absence --- *)

let test_absence_after_state () =
  let src = payment "[T-01] After Voided, the system shall never emit Log." in
  let f = violation src in
  Alcotest.check ids "the temporal rule, then the rule that fired" [ "T-01"; "P-05" ] f.rule_ids;
  Alcotest.check ids "a shortest path" [ "Void -> P-04"; "Audit -> P-05" ] (path_of f);
  Alcotest.(check bool)
    "says what happened" true
    (contains "P-05 emits Log after entering Voided, in step 1, which T-01 forbids" f.message);
  Alcotest.(check (option int)) "at the temporal rule" (Some 21) f.line;
  check_level "violated" "violated" (level src "T-01");
  let fixed =
    payment ~audit:"if status != Voided, " "[T-01] After Voided, the system shall never emit Log."
  in
  none TemporalViolation (lint fixed).findings;
  check_level "proved once the audit cannot fire there" "proved spacer" (level fixed "T-01")

let test_absence_triggers () =
  (* The step that accepts the trigger is not after it *)
  let same_step = payment "[T-01] After Void, the system shall never emit Release." in
  check_level "the trigger's own step" "proved spacer" (level same_step "T-01");
  let command = payment "[T-01] After Charge is emitted, the system shall never enter Voided." in
  check_level "a command trigger" "proved spacer" (level command "T-01");
  let event = payment "[T-01] After Authorize, the system shall never enter Voided." in
  let f = violation event in
  Alcotest.check ids "an event trigger" [ "Authorize -> P-01"; "Void -> P-04" ] (path_of f);
  Alcotest.(check bool)
    "enters" true
    (contains "P-04 enters Voided after accepting Authorize, in step 1" f.message);
  (* The initial state counts as entering its state *)
  let initial = payment "[T-01] After New, the system shall never accept Audit." in
  let f = violation initial in
  Alcotest.check ids "from the initial state" [ "Audit -> P-05" ] (path_of f);
  Alcotest.(check bool)
    "says so" true
    (contains "after entering New, in the initial state" f.message)

let test_absence_until () =
  let src =
    payment "[T-01] After Authorized, the system shall not emit Log until Captured or Voided."
  in
  let f = violation src in
  (* P-01 emits Log as it enters Authorized: not after it *)
  Alcotest.check ids "inside the scope" [ "Authorize -> P-01"; "Audit -> P-05" ] (path_of f);
  Alcotest.(check bool)
    "names the scope" true
    (contains "which T-01 forbids until Captured or Voided" f.message);
  let outside =
    payment ~audit:"if status != Authorized, "
      "[T-01] After Authorized, the system shall not emit Log until Captured or Voided."
  in
  check_level "logging only outside the scope" "proved spacer" (level outside "T-01");
  (* The step that ends the scope is outside it *)
  let ending =
    payment "[T-01] After Authorized, the system shall not emit Charge until Captured."
  in
  check_level "the closing step" "proved spacer" (level ending "T-01")

(* --- Precedence --- *)

let test_precedence () =
  let proved = payment "[T-01] The system shall emit RefundCard only after Charge is emitted." in
  check_level "refund after charge" "proved spacer" (level proved "T-01");
  (* Existence before a terminal state, as a precedence *)
  let src = payment "[T-01] The system shall enter Refunded or Voided only after Log is emitted." in
  let f = violation src in
  Alcotest.check ids "the rule, then the rule that fired" [ "T-01"; "P-04" ] f.rule_ids;
  Alcotest.check ids "voided before any log" [ "Void -> P-04" ] (path_of f);
  Alcotest.(check bool)
    "says what is missing" true
    (contains "P-04 enters Voided without emitting Log before it, which T-01 requires" f.message);
  (* The required occurrence may be in the same step *)
  let same_step = payment "[T-01] The system shall enter Captured only after Capture." in
  check_level "the same step" "proved spacer" (level same_step "T-01")

(* --- Evidence levels --- *)

let test_evidence () =
  let src = payment "[T-01] After Voided, the system shall never emit Log." in
  (* A path longer than the bounded search: Spacer finds it, and bounded
     model checking replays it *)
  let r = lint ~depth:1 src in
  let f = the TemporalViolation r.findings in
  Alcotest.(check bool) "found by Spacer" true (contains "found by Spacer" f.message);
  Alcotest.check ids "replayed" [ "Void -> P-04"; "Audit -> P-05" ] (path_of f);
  let holds = payment "[T-01] The system shall emit RefundCard only after Charge is emitted." in
  check_level "no proofs: bounded" "bounded 8" (level ~proof_timeout_ms:0 holds "T-01");
  Alcotest.(check bool)
    "no note without proofs" true
    (of_kind Unknown (lint ~proof_timeout_ms:0 holds).findings = [])

(* Spacer does not take this pure function; the monitor's lemma (no
   PayOut twice once one was emitted: closed outside Closed, and Closed
   is terminal) proves it all the same, and the evidence says how *)
let test_strengthened () =
  let src =
    {|domain Sub {
  entity Sub { paid: Int, used: Int, refunded: Int }
  states { Active, Cancelled, Closed }
  initial Active where paid > 0 and used == 0 and refunded == 0
  terminal Closed
  events { Use, Cancel, Settle }
  commands { PayOut(amount: Int) irreversible }
  pure fn refund(paid: Int, used: Int) -> Int
    requires 0 <= paid and 0 <= used
    ensures 0 <= result and result <= paid
}

[S-01] Every Sub shall have 0 <= refunded and refunded <= paid and used >= 0.
[S-02] When Use occurs, if status == Active, the system shall stay and set used = used + 1.
[S-03] When Cancel occurs, if status == Active, the system shall transition to Cancelled.
[S-04] When Settle occurs, if status == Cancelled,
       the system shall transition to Closed
       and set refunded = refund(paid, used)
       and emit PayOut(refund(paid, used)).
[T-01] After PayOut is emitted, the system shall never emit PayOut.
|}
  in
  check_level "proved with inferred lemmas" "proved strengthened" (level src "T-01")

(* --- Diff, lock, review --- *)

let test_diff_and_lock () =
  let compare o n =
    Diff.compare ~depth:Smt.Bmc.default_depth ~proof_timeout_ms:Smt.Chc.default_timeout_ms
      ~proof_budget_ms:Lint.Z3_check.default_proof_budget_ms
      (parse_string (payment o))
      (parse_string (payment n))
  in
  let base = "[T-01] After Voided, the system shall never emit Log or Release." in
  let verdicts t =
    List.map
      (fun (c : Diff.safety_change) ->
        match c.verdict with
        | Weakened { allowed; _ } -> "weakened: " ^ Option.value allowed ~default:"-"
        | Strengthened { forbidden; _ } -> "strengthened: " ^ Option.value forbidden ~default:"-"
        | Restated -> "restated")
      (List.filter (fun (c : Diff.safety_change) -> c.id = "T-01") (t : Diff.t).safety)
  in
  let strings = Alcotest.(list string) in
  Alcotest.check strings "removed" [ "weakened: -" ] (verdicts (compare base ""));
  Alcotest.check strings "fewer forbidden"
    [ "weakened: emit Release after entering Voided" ]
    (verdicts (compare base "[T-01] After Voided, the system shall never emit Log."));
  Alcotest.check strings "more forbidden"
    [ "strengthened: emit Charge after entering Voided" ]
    (verdicts
       (compare base "[T-01] After Voided, the system shall never emit Log or Release or Charge."));
  Alcotest.check strings "reordered" [ "restated" ]
    (verdicts (compare base "[T-01] After Voided, the system shall never emit Release or Log."));
  Alcotest.check strings "another trigger"
    [
      "weakened: emit Log or Release after entering Voided";
      "strengthened: emit Log or Release after entering Refunded";
    ]
    (verdicts (compare base "[T-01] After Refunded, the system shall never emit Log or Release."));
  Alcotest.check strings "a scope that ends"
    [ "weakened: emit Log or Release after entering Voided and then accepting Audit" ]
    (verdicts
       (compare base "[T-01] After Voided, the system shall not emit Log or Release until Audit."));
  Alcotest.check strings "a precedence that needs less"
    [ "weakened: emit RefundCard after only accepting Capture" ]
    (verdicts
       (compare "[T-01] The system shall emit RefundCard only after Charge is emitted."
          "[T-01] The system shall emit RefundCard only after Charge is emitted or Capture."));
  Alcotest.check strings "another pattern"
    [
      "weakened: what a precedence pattern decides (it was an absence pattern)";
      "strengthened: what a precedence pattern decides (it was an absence pattern)";
    ]
    (verdicts (compare base "[T-01] The system shall emit Log only after Charge is emitted."));
  let t = compare base "[T-01] After Voided, the system shall never emit Log." in
  Alcotest.(check bool) "weakens" true (Diff.weakens t);
  let old_spec = parse_string (payment base)
  and new_spec = parse_string (payment "[T-01] After Voided, the system shall never emit Log.") in
  let f = the LockedRuleViolation (Reports.Lock.findings ~old_spec ~new_spec t [ "T-01" ]) in
  Alcotest.(check bool)
    "the lock names the change" true
    (contains "locked rule T-01 was weakened: it now allows emit Release after entering Voided"
       f.message)

let test_review () =
  let spec = parse_string (payment "[T-01] After Voided, the system shall never emit Log.") in
  Alcotest.(check string)
    "rule text" "After Voided, the system shall never emit Log"
    (Reports.Diff_report.rule_text (List.nth spec.rules 5));
  Alcotest.(check bool)
    "the hash covers it" true
    (Ears.Spec_hash.hash spec
    <> Ears.Spec_hash.hash
         (parse_string (payment "[T-01] After Voided, the system shall never emit Release.")))

let () =
  Alcotest.run "orthos temporal"
    [
      ( "syntax",
        [
          Alcotest.test_case "parse" `Quick test_parse;
          Alcotest.test_case "syntax errors" `Quick test_syntax_errors;
          Alcotest.test_case "type check" `Quick test_typecheck;
        ] );
      ( "absence",
        [
          Alcotest.test_case "after a state" `Quick test_absence_after_state;
          Alcotest.test_case "triggers" `Quick test_absence_triggers;
          Alcotest.test_case "until" `Quick test_absence_until;
        ] );
      ("precedence", [ Alcotest.test_case "precedence" `Quick test_precedence ]);
      ( "evidence",
        [
          Alcotest.test_case "levels" `Quick test_evidence;
          Alcotest.test_case "strengthened when Spacer cannot run" `Quick test_strengthened;
        ] );
      ( "tools",
        [
          Alcotest.test_case "diff and lock" `Quick test_diff_and_lock;
          Alcotest.test_case "review" `Quick test_review;
        ] );
    ]
