let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let base_spec =
  {|
domain Wallet {
  entity Wallet { balance: Int }
  states { Open, Closed }
  initial Open where balance >= 0
  terminal Closed
  events { Deposit(n: Int), Withdraw(n: Int), Close }
  commands { Save, Notify(amount: Int) }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] When Deposit(n) occurs, if status == Open and n > 0,
       the system shall stay and set balance = balance + n and emit Save.
[W-03] When Withdraw(n) occurs, if status == Open and n > 0 and n <= balance,
       the system shall stay and set balance = balance - n and emit Save, Notify(n).
[W-04] When Close occurs, if status == Open and balance == 0,
       the system shall transition to Closed and emit Save.
|}

let test_self_refines () =
  let s = parse_string base_spec in
  let r = Spec_equiv.Refine.check s s in
  Alcotest.(check bool) "self refines" true r.refines

let test_narrow_guard_and_stronger_init_refines () =
  let old_spec = parse_string base_spec in
  let new_spec =
    parse_string
      {|
domain Wallet {
  entity Wallet { balance: Int }
  states { Open, Closed }
  initial Open where balance == 0
  terminal Closed
  events { Deposit(n: Int), Withdraw(n: Int), Close }
  commands { Save, Notify(amount: Int) }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] When Deposit(n) occurs, if status == Open and n >= 10,
       the system shall stay and set balance = balance + n and emit Save.
[W-03] When Withdraw(n) occurs, if status == Open and n > 0 and n <= balance,
       the system shall stay and set balance = balance - n and emit Save, Notify(n).
[W-04] When Close occurs, if status == Open and balance == 0,
       the system shall transition to Closed and emit Save.
|}
  in
  let r = Spec_equiv.Refine.check old_spec new_spec in
  Alcotest.(check bool) "narrower guard & init refines" true r.refines

let test_stuttering_step () =
  let old_spec = parse_string base_spec in
  let new_spec =
    parse_string
      {|
domain Wallet {
  entity Wallet { balance: Int, audit_count: Int }
  states { Open, Closed }
  initial Open where balance >= 0 and audit_count == 0
  terminal Closed
  events { Deposit(n: Int), Withdraw(n: Int), Close, Audit }
  commands { Save, Notify(amount: Int), LogAudit }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] When Deposit(n) occurs, if status == Open and n > 0,
       the system shall stay and set balance = balance + n and emit Save.
[W-03] When Withdraw(n) occurs, if status == Open and n > 0 and n <= balance,
       the system shall stay and set balance = balance - n and emit Save, Notify(n).
[W-04] When Close occurs, if status == Open and balance == 0,
       the system shall transition to Closed and emit Save.
[W-05] When Audit occurs, if status == Open,
       the system shall stay and set audit_count = audit_count + 1 and emit LogAudit.
|}
  in
  let r_stutter = Spec_equiv.Refine.check ~allow_stutter:true old_spec new_spec in
  Alcotest.(check bool) "stuttering step refines when allowed" true r_stutter.refines;
  let r_strict = Spec_equiv.Refine.check ~allow_stutter:false old_spec new_spec in
  Alcotest.(check bool) "stuttering step rejected with --no-stutter" false r_strict.refines

let test_widened_guard_rejected () =
  let old_spec = parse_string base_spec in
  let new_spec =
    parse_string
      {|
domain Wallet {
  entity Wallet { balance: Int }
  states { Open, Closed }
  initial Open where balance >= 0
  terminal Closed
  events { Deposit(n: Int), Withdraw(n: Int), Close }
  commands { Save, Notify(amount: Int) }
}

[W-01] Every Wallet shall have balance >= 0.
[W-02] When Deposit(n) occurs, if status == Open and n >= 0,
       the system shall stay and set balance = balance + n and emit Save.
[W-03] When Withdraw(n) occurs, if status == Open and n > 0 and n <= balance,
       the system shall stay and set balance = balance - n and emit Save, Notify(n).
[W-04] When Close occurs, if status == Open and balance == 0,
       the system shall transition to Closed and emit Save.
|}
  in
  let r = Spec_equiv.Refine.check old_spec new_spec in
  Alcotest.(check bool) "widened guard (n >= 0 emitting Save) fails refinement" false r.refines;
  Alcotest.(check bool)
    "has concrete witness" true
    (List.exists (fun (v : Spec_equiv.Refine.violation) -> Option.is_some v.witness) r.violations)

let test_cli_refine () =
  let args =
    [|
      "../bin/main.exe";
      "diff";
      "--require";
      "refines";
      "../examples/escrow/escrow.orthos";
      "../examples/escrow/escrow.orthos";
    |]
  in
  let ic, oc, ec = Unix.open_process_args_full "../bin/main.exe" args (Unix.environment ()) in
  close_out oc;
  let stdout_s = In_channel.input_all ic in
  let stderr_s = In_channel.input_all ec in
  match Unix.close_process_full (ic, oc, ec) with
  | Unix.WEXITED 0 ->
      Alcotest.(check bool) "prints OK refines" true (Test_util.contains "refines" stdout_s)
  | _ -> Alcotest.failf "orthos diff --require refines failed:\n%s\n%s" stdout_s stderr_s

let () =
  Alcotest.run "orthos diff --require refinesment (PROOF-02)"
    [
      ( "refine",
        [
          Alcotest.test_case "self refines" `Quick test_self_refines;
          Alcotest.test_case "narrowed guard + stronger init refines" `Quick
            test_narrow_guard_and_stronger_init_refines;
          Alcotest.test_case "stuttering transition allowed/disallowed" `Quick test_stuttering_step;
          Alcotest.test_case "widened guard fails with witness" `Quick test_widened_guard_rejected;
          Alcotest.test_case "CLI orthos diff --require refines" `Quick test_cli_refine;
        ] );
    ]
