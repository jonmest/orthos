let load_spec path =
  let src = In_channel.with_open_bin path In_channel.input_all in
  match Ears.Parse.spec_of_string src with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error in %s: %s" path (Ears.Parse.string_of_error ~file:path e)

let test_subscription_assurance_report () =
  let path = "../examples/subscription/subscription.orthos" in
  let spec = load_spec path in
  let res = Lint.Z3_check.lint spec in
  let report =
    Reports.Assur_report.build ~depth:Smt.Bmc.default_depth ~findings:res.findings
      ~evidence:res.evidence spec
  in
  Alcotest.(check string) "domain" "Subscription" report.domain;
  Alcotest.(check int) "0 errors" 0 report.errors;
  Alcotest.(check int) "1 pure fn" 1 (List.length report.fns);
  let fn = List.hd report.fns in
  Alcotest.(check string) "fn name" "refund" fn.fn_name;
  Alcotest.(check bool) "realizable" true fn.realizable;
  Alcotest.(check bool) "has Z3 boundary vectors" true (fn.z3_boundary_vectors >= 5);
  (* All 3 codegen targets proved equivalent *)
  Alcotest.(check int) "3 codegen targets" 3 (List.length report.codegen);
  List.iter
    (fun (tv : Reports.Assur_report.target_validation) ->
      match tv.status with
      | `Proved (ev, br) ->
          Alcotest.(check bool) (tv.target ^ " checked events") true (ev >= 1);
          Alcotest.(check bool) (tv.target ^ " checked branches") true (br >= 1)
      | `Failed msg -> Alcotest.failf "%s validation failed: %s" tv.target msg
      | `Skipped -> Alcotest.failf "%s unexpectedly skipped" tv.target)
    report.codegen;
  let md = Reports.Assur_report.to_markdown report in
  Alcotest.(check bool) "md has Rules table" true (Test_util.contains "## Rules" md);
  Alcotest.(check bool) "md has Pure Functions" true (Test_util.contains "## Pure Functions" md);
  Alcotest.(check bool)
    "md has Translation Validation" true
    (Test_util.contains "Generated Core Equivalence" md);
  Alcotest.(check bool)
    "md notes SUB-01 assumes refund" true
    (Test_util.contains "| `SUB-01` | invariant | proved (inductive) | refund |" md);
  let json = Reports.Assur_report.to_json ~file:path report in
  let open Yojson.Safe.Util in
  Alcotest.(check string) "json domain" "Subscription" (json |> member "domain" |> to_string);
  Alcotest.(check int)
    "json 3 codegen entries" 3
    (List.length (json |> member "codegen" |> to_list))

let test_cli_report () =
  match
    Test_util.run
      [ "doc"; "--as"; "assurance"; "../examples/escrow/escrow.orthos"; "--format"; "json" ]
  with
  | 0, stdout_s, _ ->
      let json = Yojson.Safe.from_string stdout_s in
      let open Yojson.Safe.Util in
      Alcotest.(check string) "cli json domain" "Escrow" (json |> member "domain" |> to_string);
      Alcotest.(check int) "cli 0 errors" 0 (json |> member "errors" |> to_int)
  | _, stdout_s, stderr_s ->
      Alcotest.failf "orthos doc --as assurance failed:\nstdout: %s\nstderr: %s" stdout_s stderr_s

let () =
  Alcotest.run "orthos assurance report (ASSUR-01)"
    [
      ( "report",
        [
          Alcotest.test_case "subscription markdown + json + 3-target validation" `Quick
            test_subscription_assurance_report;
          Alcotest.test_case "CLI orthos doc --as assurance --format json" `Quick test_cli_report;
        ] );
    ]
