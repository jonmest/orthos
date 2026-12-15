let parse_string s =
  match Ears.Parse.spec_of_string s with
  | Ok spec -> spec
  | Error e -> Alcotest.failf "parse error: %s" (Ears.Parse.string_of_error ~file:"<test>" e)

let with_temp_dir f =
  let dir = Filename.temp_file "orthos_cert_test_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let rec rm_rf path =
    if Sys.file_exists path then
      if Sys.is_directory path then (
        Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
        Unix.rmdir path)
      else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let test_inductive_bundle_and_external_z3 () =
  let src =
    In_channel.with_open_bin "../examples/subscription/subscription.orthos" In_channel.input_all
  in
  let spec = parse_string src in
  match Lint.Certify.certify_spec spec with
  | Error fs -> Alcotest.failf "unexpected lint errors: %d" (List.length fs)
  | Ok bundle ->
      Alcotest.(check string) "domain" "Subscription" bundle.domain;
      Alcotest.(check int) "2 safety rules" 2 (List.length bundle.rules);
      with_temp_dir (fun out_dir ->
          match Reports.Cert_report.write_bundle ~out_dir ~check_with:"z3" bundle with
          | Error msg -> Alcotest.failf "write_bundle failed: %s" msg
          | Ok report ->
              Alcotest.(check bool)
                "all verified by external z3" true
                (Reports.Cert_report.all_verified report);
              let manifest = Filename.concat out_dir "certificate.json" in
              Alcotest.(check bool) "certificate.json exists" true (Sys.file_exists manifest);
              let json = Yojson.Safe.from_file manifest in
              let open Yojson.Safe.Util in
              Alcotest.(check string)
                "manifest domain" "Subscription"
                (json |> member "domain" |> to_string);
              let rules = json |> member "rules" |> to_list in
              Alcotest.(check int) "manifest has 2 rules" 2 (List.length rules);
              List.iter
                (fun r ->
                  Alcotest.(check string) "rule proved" "proved" (r |> member "status" |> to_string);
                  let obs = r |> member "obligations" |> to_list in
                  Alcotest.(check bool)
                    "has >= 3 obligations (init, step, safe)" true
                    (List.length obs >= 3);
                  List.iter
                    (fun o ->
                      let rel = o |> member "path" |> to_string in
                      Alcotest.(check bool)
                        ("smt2 exists: " ^ rel) true
                        (Sys.file_exists (Filename.concat out_dir rel));
                      Alcotest.(check string)
                        "verified" "verified"
                        (o |> member "check" |> to_string))
                    obs)
                rules)

let test_spacer_proved_bundle_and_external_z3 () =
  (* INV-01 is NOT inductive on its own (since x >= 0 isn't stated), so Spacer
     synthesizes a strengthening invariant (e.g. x >= 0) to prove it. *)
  let src =
    {|
domain Counter {
  entity Counter { x: Int, y: Int }
  states { Running, Done }
  initial Running where x == 0 and y == 0
  terminal Done
  events { Inc, Finish }
  commands { Save }
}

[CNT-01] Every Counter shall have y >= 0.
[CNT-02] When Inc occurs, if status == Running,
         the system shall stay and set x = x + 1, y = y + x.
[CNT-03] When Finish occurs, if status == Running,
         the system shall transition to Done and emit Save.
|}
  in
  let spec = parse_string src in
  match Lint.Certify.certify_spec spec with
  | Error fs -> Alcotest.failf "unexpected lint errors: %d" (List.length fs)
  | Ok bundle -> (
      match bundle.rules with
      | [ { rule_id = "CNT-01"; status = Proved { how = Spacer; lemmas; obligations } } ] ->
          Alcotest.(check bool) "has inductive lemmas" true (lemmas <> []);
          Alcotest.(check bool) "has obligations" true (List.length obligations >= 3);
          with_temp_dir (fun out_dir ->
              match Reports.Cert_report.write_bundle ~out_dir ~check_with:"z3" bundle with
              | Error msg -> Alcotest.failf "write_bundle failed: %s" msg
              | Ok report ->
                  Alcotest.(check bool)
                    "Spacer certificate verified by external z3" true
                    (Reports.Cert_report.all_verified report))
      | _ -> Alcotest.fail "expected CNT-01 to be proved by Spacer")

let test_unchecked_bundle_is_not_verified () =
  let src =
    In_channel.with_open_bin "../examples/subscription/subscription.orthos" In_channel.input_all
  in
  let spec = parse_string src in
  match Lint.Certify.certify_spec spec with
  | Error fs -> Alcotest.failf "unexpected lint errors: %d" (List.length fs)
  | Ok bundle ->
      with_temp_dir (fun out_dir ->
          match Reports.Cert_report.write_bundle ~out_dir bundle with
          | Error msg -> Alcotest.failf "write_bundle failed: %s" msg
          | Ok report ->
              Alcotest.(check bool) "the proofs hold" true (Reports.Cert_report.all_proved report);
              Alcotest.(check bool)
                "an unchecked obligation is not verified" false
                (Reports.Cert_report.all_verified report);
              Alcotest.(check bool) "manifest records no checker" true (report.checker = None);
              Alcotest.(check bool)
                "text says unchecked" true
                (Test_util.contains "unchecked" (Reports.Cert_report.to_text report)))

let test_tampered_smt2_rejected () =
  let bad_smt2 = "(declare-const x Int)\n(assert (= x 1))\n(check-sat)\n(exit)\n" in
  match Smt.Smtlib_export.check_with_solver ~solver:"z3" bad_smt2 with
  | Ok () -> Alcotest.fail "expected sat obligation to be rejected"
  | Error msg -> Alcotest.(check bool) "mentions sat" true (Test_util.contains "sat" msg)

let test_violated_rule_unproved () =
  let src =
    {|
domain Bad {
  entity Bad { x: Int }
  states { Open, Closed }
  initial Open where x == 0
  terminal Closed
  events { Break }
  commands { Save }
}

[BAD-01] Every Bad shall have x >= 0.
[BAD-02] When Break occurs, if status == Open,
         the system shall transition to Closed and set x = -1 and emit Save.
|}
  in
  let spec = parse_string src in
  match Lint.Certify.certify_spec spec with
  | Error _ -> Alcotest.fail "expected bundle with unproved rule, not static error"
  | Ok bundle ->
      with_temp_dir (fun out_dir ->
          match Reports.Cert_report.write_bundle ~out_dir bundle with
          | Error msg -> Alcotest.fail msg
          | Ok report ->
              Alcotest.(check bool)
                "not all verified" false
                (Reports.Cert_report.all_verified report))

let test_cli_certify () =
  with_temp_dir (fun out_dir ->
      let args =
        [|
          "../bin/main.exe";
          "export";
          "--to";
          "certificates";
          "../examples/subscription/subscription.orthos";
          "-o";
          out_dir;
          "--check-with";
          "z3";
          "--format";
          "json";
        |]
      in
      let ic, oc, ec = Unix.open_process_args_full "../bin/main.exe" args (Unix.environment ()) in
      close_out oc;
      let stdout_s = In_channel.input_all ic in
      let stderr_s = In_channel.input_all ec in
      match Unix.close_process_full (ic, oc, ec) with
      | Unix.WEXITED 0 ->
          let json = Yojson.Safe.from_string stdout_s in
          let open Yojson.Safe.Util in
          Alcotest.(check string)
            "cli json domain" "Subscription"
            (json |> member "domain" |> to_string);
          Alcotest.(check bool)
            "certificate.json written" true
            (Sys.file_exists (Filename.concat out_dir "certificate.json"))
      | _ ->
          Alcotest.failf "orthos export --to certificates failed:\nstdout: %s\nstderr: %s" stdout_s
            stderr_s)

let test_lean_proof_export () =
  let spec =
    match Ears.Parse.spec_of_file "../examples/escrow/escrow.orthos" with
    | Ok s -> s
    | Error e -> Alcotest.failf "parse escrow failed: %s" e.message
  in
  let lean =
    match Reports.Lean_proof.generate spec with
    | Ok src -> src
    | Error msg -> Alcotest.failf "Lean 4 export failed: %s" msg
  in
  let has sub =
    try
      ignore (Str.search_forward (Str.regexp_string sub) lean 0);
      true
    with Not_found -> false
  in
  Alcotest.(check bool) "namespace Escrow" true (has "namespace Escrow");
  Alcotest.(check bool) "inductive Status" true (has "inductive Status where");
  Alcotest.(check bool) "structure State" true (has "structure State where");
  Alcotest.(check bool) "inductive Event" true (has "inductive Event where");
  Alcotest.(check bool) "init_implies_inv" true (has "theorem init_implies_inv");
  Alcotest.(check bool)
    "per-branch theorem step_ESC_11_preserves_inv" true
    (has "theorem step_ESC_11_preserves_inv");
  Alcotest.(check bool) "step_preserves_inv" true (has "theorem step_preserves_inv");
  Alcotest.(check bool) "end Escrow" true (has "end Escrow");
  (match Reports.Lean_proof.validate_structure lean with
  | Ok () -> ()
  | Error msg -> Alcotest.failf "Lean structure validation failed: %s" msg);
  let out_dir = Filename.temp_file "orthos_lean_" "" in
  Sys.remove out_dir;
  let cmd =
    Printf.sprintf
      "../bin/main.exe export --to certificates ../examples/escrow/escrow.orthos --proof-format \
       lean -o %s"
      out_dir
  in
  let code = Sys.command (cmd ^ " >/dev/null 2>&1") in
  Alcotest.(check int) "CLI certify --proof-format lean exits 0" 0 code;
  Alcotest.(check bool)
    "Escrow.lean written" true
    (Sys.file_exists (Filename.concat out_dir "Escrow.lean"))

let test_lean_unsupported_graceful () =
  let spec =
    match Ears.Parse.spec_of_file "../examples/subscription/subscription.orthos" with
    | Ok s -> s
    | Error e -> Alcotest.failf "parse subscription failed: %s" e.message
  in
  match Reports.Lean_proof.generate spec with
  | Ok _ -> Alcotest.fail "expected unsupported error for pure fn / config spec"
  | Error _ -> ()

(* A certificate flag is refused for the other targets, and the bundle needs
   its directory *)
let test_cli_export_flags () =
  let escrow = "../examples/escrow/escrow.orthos" in
  List.iter
    (fun (args, expected) ->
      let code, _, err = Test_util.run (("export" :: args) @ [ escrow ]) in
      Alcotest.(check bool)
        (expected ^ " is refused") true
        (code <> 0 && Test_util.contains expected err))
    [
      ([ "--to"; "openapi"; "--allow-unchecked" ], "--allow-unchecked");
      ([ "--to"; "client-ts"; "--proof-format"; "lean" ], "--proof-format");
      ([ "--to"; "certificates" ], "-o DIR");
    ]

let () =
  Alcotest.run "orthos export --to certificates"
    [
      ( "smtlib",
        [
          Alcotest.test_case "inductive bundle verified by external z3" `Quick
            test_inductive_bundle_and_external_z3;
          Alcotest.test_case "Spacer bundle verified by external z3" `Quick
            test_spacer_proved_bundle_and_external_z3;
          Alcotest.test_case "unchecked bundle is not verified" `Quick
            test_unchecked_bundle_is_not_verified;
          Alcotest.test_case "tampered sat obligation rejected" `Quick test_tampered_smt2_rejected;
          Alcotest.test_case "violated rule marked unproved" `Quick test_violated_rule_unproved;
          Alcotest.test_case "CLI orthos export --to certificates --check-with z3" `Quick
            test_cli_certify;
          Alcotest.test_case "CLI export: flags of another target" `Quick test_cli_export_flags;
          Alcotest.test_case "Lean 4 proof export (Tier 2B)" `Quick test_lean_proof_export;
          Alcotest.test_case "Lean 4 skips unsupported constructs gracefully" `Quick
            test_lean_unsupported_graceful;
        ] );
    ]
