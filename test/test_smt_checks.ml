open Ears.Ast
open Ears.Finding
open Lint.Z3_check
open Test_util

let test_readme_payment_spec () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Authorized, Captured, Refunded }
  initial Pending
  events { Capture(req_amount: Int) }
  commands { PersistState, NotifySettlement }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] While in Pending, a Payment shall not emit NotifySettlement.
[POL-03] When Capture(req_amount) occurs,
         if status == Authorized and req_amount == amount,
         the system shall transition to Captured
         and emit PersistState, NotifySettlement.
[POL-04] When Capture(req_amount) occurs,
         if status == Authorized and req_amount != amount,
         the system shall reject with "capture must match the authorized amount".
|}
  in
  let spec = parse_string src in
  Alcotest.(check string) "domain" "Payment" spec.domain;
  Alcotest.(check string) "entity_name" "Payment" spec.entity_name;
  Alcotest.(check int) "num states" 4 (List.length spec.states);
  Alcotest.(check int) "num rules" 4 (List.length spec.rules);
  (* No rule leads out of Pending: the example is about invariants *)
  let fs = check_spec spec in
  expect_no_errors fs;
  Alcotest.(check (list string))
    "unreachable states, and a dead end"
    [
      "unreachable-state Authorized";
      "unreachable-state Captured";
      "unreachable-state Refunded";
      "deadlock Pending";
    ]
    (List.map
       (fun f -> string_of_kind f.kind ^ " " ^ List.hd (String.split_on_char ' ' f.message))
       fs)

let test_contradiction_unsat_core () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Authorized }
  initial Pending
  events { }
  commands { }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] Every Payment shall have amount > 1.
[POL-03] Every Payment shall have amount == 1.
|}
  in
  let spec = parse_string src in
  let fs = check_spec spec in
  Alcotest.(check int) "stops after contradiction" 1 (List.length fs);
  let f = the_finding Contradiction fs in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  Alcotest.(check (list string)) "unsat core" [ "POL-02"; "POL-03" ] (sorted_ids f)

let test_redundancy_detection () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Authorized }
  initial Pending
  events { }
  commands { }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] Every Payment shall have amount > 1.
|}
  in
  let spec = parse_string src in
  match check_spec ~depth:0 spec with
  | [ { severity = Warning; kind = RedundantInvariant; rule_ids; _ } ] ->
      Alcotest.(check (list string))
        "redundant POL-01 subsumed by POL-02" [ "POL-01"; "POL-02" ] rule_ids
  | fs ->
      Alcotest.failf "Expected POL-01 to be flagged redundant by POL-02, got:\n%s"
        (show_findings fs)

let test_state_domain_bounds () =
  let src =
    {|
domain Toggle {
  entity Toggle { count: Int }
  states { On, Off }
  initial On
  events { }
  commands { }
}

[R-01] Every Toggle shall have count > 0.
[R-02] While in On, Toggle shall have count < 0.
[R-03] While in Off, Toggle shall have count < 0.
|}
  in
  let spec = parse_string src in
  let f = the_finding Contradiction (check_spec spec) in
  Alcotest.(check (list string))
    "exhaustive state contradiction" [ "R-01"; "R-02"; "R-03" ] (sorted_ids f)

let test_dead_transition () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Captured }
  initial Pending
  events { Capture(req_amount: Int) }
  commands { }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] When Capture(req_amount) occurs,
         if req_amount == amount and req_amount < 0,
         the system shall transition to Captured.
|}
  in
  let spec = parse_string src in
  let f = the_finding DeadTransition (check_spec spec) in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  Alcotest.(check (list string)) "dead transition core" [ "POL-01"; "POL-02" ] (sorted_ids f)

let test_forbidden_emit_conflict () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Captured }
  initial Pending
  events { ForceCapture }
  commands { NotifySettlement }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] While in Pending, a Payment shall not emit NotifySettlement.
[POL-03] When ForceCapture occurs,
         if status == Pending,
         the system shall transition to Captured
         and emit NotifySettlement.
|}
  in
  let spec = parse_string src in
  let f = the_finding ForbiddenEmit (check_spec spec) in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  Alcotest.(check (list string)) "forbidden emit conflict" [ "POL-02"; "POL-03" ] (sorted_ids f)

let test_parens_and_negatives () =
  let src =
    {|
domain Account {
  entity Account { balance: Int }
  states { Open, Closed }
  initial Open
  events { }
  commands { }
}

[ACC-01] Every Account shall have (balance >= -100) and (not (balance < -100)).
|}
  in
  let spec = parse_string src in
  expect_no_findings (check_spec ~depth:0 spec)

(* Printed expressions parse back to the same expression *)
let test_expr_round_trip () =
  let src =
    {|
domain R {
  entity R { a: Int, b: Int, ok: Bool }
  states { S }
  initial S
  events { }
  commands { }
}

[R-01] Every R shall have (a == 1 or b == 2) and ok.
[R-02] Every R shall have a - (b - 1) >= 0 or not (a == b and ok).
[R-03] Every R shall have (a < b) == ok and a + -1 != b.
|}
  in
  let predicates spec =
    List.filter_map
      (fun (r : rule) ->
        match r.kind with Ubiquitous { predicate; _ } -> Some predicate | _ -> None)
      spec.rules
  in
  let spec = parse_string src in
  Alcotest.(check (list string))
    "printed"
    [
      "(a == 1 or b == 2) and ok";
      "a - (b - 1) >= 0 or not (a == b and ok)";
      "(a < b) == ok and a + -1 != b";
    ]
    (List.map string_of_expr (predicates spec));
  List.iter
    (fun e ->
      let reparsed =
        parse_string
          (Printf.sprintf "%s\n[R-09] Every R shall have %s.\n"
             (String.concat "\n" (List.filteri (fun i _ -> i < 9) (String.split_on_char '\n' src)))
             (string_of_expr e))
      in
      Alcotest.(check bool)
        ("round trip: " ^ string_of_expr e)
        true
        (List.rev (predicates reparsed) |> List.hd = e))
    (predicates spec)

let witness_int f name =
  match witness_value f name with
  | Int n -> n
  | v -> Alcotest.failf "witness %s is not an Int: %s" name (string_of_value v)

let test_overlapping_guards () =
  let src =
    {|
domain Gate {
  entity Gate { limit: Int }
  states { Idle, Busy }
  initial Idle
  events { Go(n: Int) }
  commands { }
}

[G-01] Every Gate shall have limit > 0.
[G-02] When Go(n: Int) occurs,
       if status == Idle and n > 0,
       the system shall transition to Busy.
[G-03] When Go(n: Int) occurs,
       if status == Idle and n > limit,
       the system shall reject with "over the limit".
|}
  in
  let fs = check_spec (parse_string src) in
  let f = the_finding OverlappingGuards fs in
  Alcotest.(check bool) "is error" true (f.severity = Error);
  Alcotest.(check (list string)) "both rule ids" [ "G-02"; "G-03" ] f.rule_ids;
  Alcotest.check value "witness state" (State "Idle") (witness_value f "status");
  let n = witness_int f "n" in
  let limit = witness_int f "limit" in
  Alcotest.(check bool) "witness satisfies both guards" true (n > 0 && n > limit && limit > 0)

let test_disjoint_guards_not_flagged () =
  let src =
    {|
domain Gate {
  entity Gate { limit: Int }
  states { Idle, Busy }
  initial Idle
  events { Go(n: Int) }
  commands { }
}

[G-01] When Go(n: Int) occurs,
       if status == Idle and n > limit,
       the system shall transition to Busy.
[G-02] When Go(n: Int) occurs,
       if status == Idle and n <= limit,
       the system shall stay in Idle.
[G-03] When Go(n: Int) occurs,
       if status == Busy,
       the system shall transition to Idle.
|}
  in
  expect_no_findings (check_spec (parse_string src))

let test_event_signature_mismatch () =
  let src =
    {|
domain Gate {
  entity Gate { }
  states { Idle, Busy }
  initial Idle
  events { Go(n: Int) }
  commands { }
}

[G-01] When Go(n: Int) occurs,
       if status == Idle and n > 0,
       the system shall transition to Busy.
[G-02] When Go(m: Int) occurs,
       if status == Idle and m > 5,
       the system shall transition to Busy.
[G-03] When Go(flag: Bool) occurs,
       if status == Busy and flag,
       the system shall transition to Idle.
|}
  in
  let fs = check_spec (parse_string src) in
  let mismatches =
    List.filter (fun f -> f.kind = SignatureMismatch) fs |> List.map (fun f -> f.rule_ids)
  in
  (* Each rule is checked against the declaration, so G-01 is not involved *)
  Alcotest.(check (list (list string))) "signature mismatches" [ [ "G-02" ]; [ "G-03" ] ] mismatches;
  (* Type errors stop the run before Z3 *)
  Alcotest.(check int)
    "no Z3 findings" 0
    (List.length (List.filter (fun f -> f.kind = OverlappingGuards) fs))

let test_coverage_gap () =
  let src =
    {|
domain Payment {
  entity Payment { amount: Int }
  states { Pending, Authorized, Captured }
  initial Pending
  events { Capture(req_amount: Int) }
  commands { }
}

[POL-01] Every Payment shall have amount > 0.
[POL-02] When Capture(req_amount) occurs,
         if status == Authorized and req_amount == amount,
         the system shall transition to Captured.
|}
  in
  let fs = check_spec ~depth:0 (parse_string src) in
  (* Only Authorized is reported: no rule handles Capture in Pending or Captured *)
  let f = the_finding CoverageGap fs in
  Alcotest.(check bool) "is warning" true (f.severity = Warning);
  Alcotest.(check (list string)) "rule ids" [ "POL-02" ] f.rule_ids;
  Alcotest.(check bool)
    "mentions state" true
    (contains_substring ~sub:"Capture in Authorized" f.message);
  Alcotest.(check bool)
    "witness leaves the guard false" true
    (witness_value f "req_amount" <> witness_value f "amount");
  expect_no_errors fs

let test_covered_event_not_flagged () =
  let src =
    {|
domain Toggle {
  entity Toggle { count: Int }
  states { On, Off }
  initial On
  events { Flip(n: Int) }
  commands { }
}

[T-01] Every Toggle shall have count >= 0.
[T-02] When Flip(n: Int) occurs,
       if status == On and n >= 0,
       the system shall transition to Off.
[T-03] When Flip(n: Int) occurs,
       if status == On and n < 0,
       the system shall stay in On.
[T-04] When Flip(n: Int) occurs,
       if (status == Off and count >= 0) or (status == Off and n > 3),
       the system shall transition to On.
|}
  in
  expect_no_findings (check_spec (parse_string src))

let test_gap_without_state_condition () =
  let src =
    {|
domain Toggle {
  entity Toggle { }
  states { On, Off }
  initial On
  events { Ping(n: Int) }
  commands { }
}

[T-01] When Ping(n: Int) occurs,
       if n > 0,
       the system shall stay in On.
|}
  in
  let gaps =
    check_spec (parse_string src)
    |> List.filter (fun f -> f.kind = CoverageGap)
    |> List.map (fun f -> f.message)
  in
  Alcotest.(check int) "one gap per state" 2 (List.length gaps);
  Alcotest.(check bool)
    "Off reported" true
    (List.exists (contains_substring ~sub:"Ping in Off") gaps)

let test_all_findings_in_one_run () =
  let src =
    {|
domain Shop {
  entity Shop { stock: Int, audited: Bool }
  states { Open, Closed, Locked }
  initial Open
  events { Lock, Sell(qty: Int) }
  commands { Alarm }
}

[S-01] Every Shop shall have stock >= 0.
[S-02] Every Shop shall have stock >= -1.
[S-03] While in Locked, Shop shall have audited.
[S-04] While in Open, a Shop shall not emit Alarm.
[S-05] When Lock() occurs,
       if status == Open,
       the system shall transition to Locked
       and emit Alarm.
[S-06] When Sell(qty: Int) occurs,
       if status == Open and qty > 0,
       the system shall stay in Open
       and set stock = stock - qty.
[S-07] When Sell(qty: Int) occurs,
       if status == Open and qty > 10,
       the system shall transition to Closed.
|}
  in
  let fs = check_spec (parse_string src) in
  let ids kind = (the_finding kind fs).rule_ids in
  Alcotest.(check (list string)) "forbidden emit" [ "S-04"; "S-05" ] (ids ForbiddenEmit);
  Alcotest.(check (list (list string)))
    "invariant violations"
    [ [ "S-05"; "S-03" ]; [ "S-06"; "S-01" ]; [ "S-06"; "S-02" ] ]
    (List.filter (fun f -> f.kind = InvariantViolation) fs |> List.map (fun f -> f.rule_ids));
  Alcotest.(check (list string)) "overlap" [ "S-06"; "S-07" ] (ids OverlappingGuards);
  Alcotest.(check (list string)) "gap" [ "S-06"; "S-07" ] (ids CoverageGap);
  Alcotest.(check (list string)) "redundant" [ "S-02"; "S-01" ] (ids RedundantInvariant);
  Alcotest.(check bool) "has errors" true (has_errors fs)

let test_z3_inductive_post_state_violation () =
  let src =
    {|
domain Wizard {
  entity Wizard { general_accepted: Bool }
  states { AgreementsStep, ConfirmStep }
  initial AgreementsStep
  events { Proceed }
  commands { }
}

[W-01] While in ConfirmStep, Wizard shall have general_accepted.
[W-02] When Proceed() occurs,
       if status == AgreementsStep,
       the system shall transition to ConfirmStep.
|}
  in
  let spec = parse_string src in
  let f = the_finding InvariantViolation (check_spec spec) in
  Alcotest.(check (list string)) "transition, invariant" [ "W-02"; "W-01" ] f.rule_ids;
  Alcotest.(check (option (list (pair string value))))
    "pre-state witness"
    (Some [ ("status", State "AgreementsStep"); ("general_accepted", Bool false) ])
    f.witness

let () =
  Alcotest.run "orthos smt_checks"
    [
      ( "ears+smt",
        [
          Alcotest.test_case "README Payment spec" `Quick test_readme_payment_spec;
          Alcotest.test_case "contradiction unsat core" `Quick test_contradiction_unsat_core;
          Alcotest.test_case "redundancy detection" `Quick test_redundancy_detection;
          Alcotest.test_case "state domain bounds" `Quick test_state_domain_bounds;
          Alcotest.test_case "dead transition" `Quick test_dead_transition;
          Alcotest.test_case "forbidden emit conflict" `Quick test_forbidden_emit_conflict;
          Alcotest.test_case "parens and negative ints" `Quick test_parens_and_negatives;
          Alcotest.test_case "printed expressions parse back" `Quick test_expr_round_trip;
          Alcotest.test_case "Z3 inductive post-state violation" `Quick
            test_z3_inductive_post_state_violation;
          Alcotest.test_case "overlapping guards" `Quick test_overlapping_guards;
          Alcotest.test_case "disjoint guards not flagged" `Quick test_disjoint_guards_not_flagged;
          Alcotest.test_case "event signature mismatch" `Quick test_event_signature_mismatch;
          Alcotest.test_case "coverage gap" `Quick test_coverage_gap;
          Alcotest.test_case "covered event not flagged" `Quick test_covered_event_not_flagged;
          Alcotest.test_case "gap without state condition" `Quick test_gap_without_state_condition;
          Alcotest.test_case "all findings in one run" `Quick test_all_findings_in_one_run;
        ] );
    ]
