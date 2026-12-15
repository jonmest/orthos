open Cli_util
open Report
open Load
open Lint_run

let run_certify format depth proof out_dir check_with allow_unchecked proof_format spec_file =
  if proof_format <> "smt2" && proof_format <> "lean" && proof_format <> "both" then (
    Printf.eprintf "ERROR: unsupported --proof-format %S (supported: smt2, lean, both)\n"
      proof_format;
    2)
  else
    let r = start_report ~load_error:2 format "certify" spec_file in
    let spec, imported_specs = load_checked_spec_and_imports r spec_file in
    let check_with = if allow_unchecked then None else check_with in
    let write_lean () =
      match Reports.Lean_proof.generate spec with
      | Ok lean_src ->
          (try Unix.mkdir out_dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
          let lean_path = Filename.concat out_dir (spec.domain ^ ".lean") in
          write_file lean_path lean_src;
          if format = Text then Printf.printf "OK: wrote %s (Lean 4 proof certificate)\n" lean_path;
          Ok lean_path
      | Error reason -> Error reason
    in
    if proof_format = "lean" then (
      match write_lean () with
      | Ok _ -> 0
      | Error reason ->
          Printf.eprintf "ERROR: %s\n" reason;
          1)
    else
      match
        Lint.Certify.certify_spec ~imported_specs ~depth ~proof_timeout_ms:proof.per_rule_ms
          ~proof_budget_ms:proof.budget_ms spec
      with
      | Error findings ->
          List.iter (fun f -> Printf.eprintf "%s\n" (Ears.Finding.format_finding f)) findings;
          1
      | Ok bundle -> (
          match Reports.Cert_report.write_bundle ~out_dir ?check_with bundle with
          | Error msg ->
              Printf.eprintf "ERROR: %s\n" msg;
              2
          | Ok report ->
              (if proof_format = "both" then
                 match write_lean () with
                 | Ok _ -> ()
                 | Error reason ->
                     if format = Text then Printf.eprintf "Note: Lean 4 export skipped: %s\n" reason);
              (match format with
              | Text -> print_string (Reports.Cert_report.to_text report)
              | Json -> print_json (Reports.Cert_report.to_json report));
              (* Without an external check the bundle is usable but not verified;
             --allow-unchecked asks for exactly that, so only the proofs have
             to hold. *)
              let ok =
                if allow_unchecked then Reports.Cert_report.all_proved report
                else Reports.Cert_report.all_verified report
              in
              if ok then 0 else 1)
