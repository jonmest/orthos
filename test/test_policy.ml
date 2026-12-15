let check_policy_lints path =
  let spec =
    match Ears.Parse.spec_of_file path with
    | Ok s -> s
    | Error e -> Alcotest.failf "parse %s failed: %s" path e.message
  in
  let type_errs = Ears.Finding.errors (Ears.Typecheck.check spec) in
  Alcotest.(check int) (path ^ " type-checks cleanly") 0 (List.length type_errs);
  let res = Lint.Z3_check.lint spec in
  let errs = Ears.Finding.errors res.findings in
  Alcotest.(check int) (path ^ " lints with 0 errors") 0 (List.length errs)

let test_all_policy_packs_lint () =
  check_policy_lints "../policies/gdpr_pii.orthos";
  check_policy_lints "../policies/payment_settlement.orthos";
  check_policy_lints "../policies/refund_window.orthos"

let test_cli_policy_check () =
  (* A policy pack trivially refines itself *)
  let code_ok =
    Sys.command
      "../bin/main.exe policy check --policy ../policies/payment_settlement.orthos \
       ../policies/payment_settlement.orthos --format json >/dev/null 2>&1"
  in
  Alcotest.(check int) "conforming spec passes orthos policy check" 0 code_ok;

  (* A non-conforming spec that leaks @pii into EmitAuditMetric is rejected *)
  let bad = Filename.temp_file "orthos_bad_gdpr_" ".orthos" in
  let oc = open_out bad in
  output_string oc
    {|domain GdprPiiPolicy {
  entity Subject {
    email: String @pii,
    consented: Bool,
    erased: Bool
  }
  states { Unconsented, Active, Erased }
  initial Unconsented where (not consented) and (not erased)
  terminal Erased
  events { GrantConsent, ProcessData, RequestErasure }
  commands {
    PersistState persists,
    SendConsentReceipt(addr: String) external allows pii,
    EmitAuditMetric(event_name: String) external,
    PurgePiiRecords irreversible
  }
}
[B-01] When GrantConsent occurs, if status == Unconsented and (not erased), the system shall transition to Active and set consented = true and emit PersistState, EmitAuditMetric(email).
|};
  close_out oc;
  let code_bad =
    Sys.command
      (Printf.sprintf
         "../bin/main.exe policy check --policy ../policies/gdpr_pii.orthos %s --format json \
          >/dev/null 2>&1"
         bad)
  in
  Alcotest.(check bool) "leaky spec rejected by orthos policy check" true (code_bad <> 0)

let () =
  Alcotest.run "policy packs (STD-02)"
    [
      ( "STD-02",
        [
          Alcotest.test_case "all 3 policy packs parse, typecheck, and lint cleanly" `Quick
            test_all_policy_packs_lint;
          Alcotest.test_case "CLI orthos policy check (pass & reject)" `Quick test_cli_policy_check;
        ] );
    ]
