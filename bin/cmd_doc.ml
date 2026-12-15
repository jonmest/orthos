open Cli_util
open Report
open Load
open Lint_run

let run_doc spec_file out_opt =
  let spec = load_checked_spec (start_report Text "doc" spec_file) spec_file in
  output_document out_opt ~what:"stakeholder spec" (Reports.Doc.generate_markdown spec)

let run_viz spec_file out_opt =
  let spec = load_checked_spec (start_report Text "viz" spec_file) spec_file in
  output_document out_opt ~what:"interactive diagram" (Reports.Viz.generate_html spec)

let run_report format depth proof no_validate spec_file out_opt =
  let r =
    start_report ~load_error:2
      (match format with Markdown -> Text | Document_json -> Json)
      "report" spec_file
  in
  let spec, imported_specs = load_checked_spec_and_imports r spec_file in
  let res =
    Lint.Z3_check.lint ~imported_specs ~depth ~proof_timeout_ms:proof.per_rule_ms
      ~proof_budget_ms:proof.budget_ms spec
  in
  let validate_targets = if no_validate then [] else [ "ts"; "rust"; "ocaml" ] in
  let report =
    Reports.Assur_report.build ~imported_specs ~validate_targets ~depth ~findings:res.findings
      ~evidence:res.evidence spec
  in
  let content =
    match format with
    | Markdown -> Reports.Assur_report.to_markdown report
    | Document_json ->
        Yojson.Safe.pretty_to_string (Reports.Assur_report.to_json ~file:spec_file report) ^ "\n"
  in
  ignore (output_document out_opt ~what:"assurance report" content);
  if Ears.Finding.has_errors res.findings then 1 else 0

let run_publish fmt_str out_opt spec_file =
  match Reports.Publish.format_of_string fmt_str with
  | Error msg ->
      Printf.eprintf "ERROR: %s\n" msg;
      2
  | Ok fmt ->
      let r = start_report ~load_error:2 Text "publish" spec_file in
      let spec, imported_specs = load_checked_spec_and_imports r spec_file in
      let lint =
        match fmt with
        | Openapi | Asyncapi -> Some (Lint.Z3_check.lint ~imported_specs spec).findings
        | Client_ts -> None
      in
      let output = Reports.Publish.generate ~imported_specs ?lint fmt spec in
      (match out_opt with
      | None -> print_string output
      | Some path ->
          write_file path output;
          Printf.printf "OK: published %s contract to %s\n" fmt_str path);
      0
