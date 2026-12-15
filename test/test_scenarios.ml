let load_spec path =
  let src = In_channel.with_open_bin path In_channel.input_all in
  match Ears.Parse.spec_of_string src with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error in %s: %s" path (Ears.Parse.string_of_error ~file:path e)

let test_scenarios_pass_and_fail () =
  let spec = load_spec "../examples/escrow/escrow.orthos" in
  let text =
    {|
// Happy path: fund with KYC
scenario "fund escrow with valid KYC":
  given { status = Created, amount = 100, fee = 5, kyc_verified = true, dispute_open = false }
  when Fund(deposit_amount = 100)
  then outcome == transitioned and rule == ESC-11 and status == Funded and emits PersistState, ReserveFunds, EmitAuditLog

// Multi-step: fund then reject release without positive approval code
scenario "reject release with zero approval":
  given { status = Created, amount = 100, fee = 5, kyc_verified = true, dispute_open = false }
  when Fund(deposit_amount = 100)
  when Release(approval_code = 0)
  then outcome == rejected and rule == ESC-18 and status == Funded

// Deliberately wrong assertion
scenario "wrong expected state":
  given { status = Created, amount = 100, fee = 5, kyc_verified = true, dispute_open = false }
  when Fund(deposit_amount = 100)
  then status == Released
|}
  in
  match Traces.Scenario.parse_string text with
  | Error msg -> Alcotest.fail msg
  | Ok scs ->
      Alcotest.(check int) "parsed 3 scenarios" 3 (List.length scs);
      let results = Traces.Scenario.run_all spec scs in
      let outcomes = List.map (fun (r : Traces.Scenario.run_result) -> r.outcome = Pass) results in
      Alcotest.(check (list bool)) "pass, pass, fail" [ true; true; false ] outcomes

let test_flow02_counterexample_to_scenario_and_dedup () =
  let buggy =
    {|
domain Pay {
  entity Pay { amount: Int, refunded: Int }
  states { Pending, Captured, Refunded }
  initial Pending where amount > 0 and refunded == 0
  terminal Refunded
  events { Capture, Refund(req: Int) }
  commands { PersistState persists }
}

[P-01] Every Pay shall have refunded <= amount.
[P-02] When Capture occurs, if status == Pending,
       the system shall transition to Captured and emit PersistState.
[P-03] When Refund(req) occurs, if status == Captured and req > 0,
       the system shall stay and set refunded = refunded + req and emit PersistState.
|}
  in
  let spec =
    match Ears.Parse.spec_of_string buggy with Ok s -> s | Error _ -> Alcotest.fail "parse failed"
  in
  let lint_res = Lint.Z3_check.lint spec in
  let emitted = List.filter_map Traces.Scenario.of_finding lint_res.findings in
  Alcotest.(check bool) "emits >= 1 regression scenario from counterexample" true (emitted <> []);
  let tmp = Filename.temp_file "orthos_reg_" ".scenarios" in
  Sys.remove tmp;
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists tmp then Sys.remove tmp)
    (fun () ->
      (match Traces.Scenario.append_dedup ~path:tmp emitted with
      | Ok n -> Alcotest.(check bool) "wrote >= 1 scenario" true (n >= 1)
      | Error msg -> Alcotest.fail msg);
      (* Second append must deduplicate to 0 *)
      (match Traces.Scenario.append_dedup ~path:tmp emitted with
      | Ok n -> Alcotest.(check int) "deduplicates identical traces" 0 n
      | Error msg -> Alcotest.fail msg);
      (* Written file parses back cleanly *)
      let content = In_channel.with_open_bin tmp In_channel.input_all in
      match Traces.Scenario.parse_string content with
      | Ok parsed -> Alcotest.(check bool) "re-parsed scenarios" true (parsed <> [])
      | Error msg -> Alcotest.fail ("failed to re-parse emitted scenarios: " ^ msg))

let () =
  Alcotest.run "orthos scenarios (BEH-03 / FLOW-02)"
    [
      ( "scenarios",
        [
          Alcotest.test_case "parse and run Given/When/Then" `Quick test_scenarios_pass_and_fail;
          Alcotest.test_case "counterexample to regression scenario + dedup" `Quick
            test_flow02_counterexample_to_scenario_and_dedup;
        ] );
    ]
