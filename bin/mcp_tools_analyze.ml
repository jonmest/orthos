open Mcp_summary
open Mcp_run
open Mcp_args
open Mcp_schema

let simplify_tool : Mcp.tool =
  {
    name = "orthos_simplify";
    description =
      "Propose or apply proved spec simplifications (SIMPLIFY-01 §4–§7): redundant guard \
       conjuncts, shared-transition grouping, rule merging, and indistinguishable-state proposals. \
       Every safe simplification is proved bisimilar before being suggested or applied.";
    input_schema =
      schema
        (spec_properties
        @ [
            ( "apply_safe",
              `Assoc
                [
                  ("type", `String "boolean");
                  ( "description",
                    `String
                      "Apply proved identity-map simplifications (§4–§6) in place (requires \
                       spec_path)." );
                ] );
            ( "bump",
              `Assoc
                [
                  ("type", `String "boolean");
                  ("description", `String "Increment spec version when applying to a frozen spec.");
                ] );
            timeout_property;
          ]);
    call =
      (fun args ->
        to_tool_result
          (let* timeout = timeout_of args in
           let* apply_safe = bool_arg args "apply_safe" in
           let* bump = bool_arg args "bump" in
           with_spec args (fun ~scrub path ->
               let cli_args =
                 [ "harden"; "--only"; "simplify"; "--format"; "json" ]
                 @ (if apply_safe = Some true then [ "--apply-safe" ] else [])
                 @ (if bump = Some true then [ "--bump" ] else [])
                 @ [ path ]
               in
               Ok (structured_result ~tool:"simplify" ~scrub (run_cli ~timeout cli_args)))));
  }

let mutate_tool : Mcp.tool =
  {
    name = "orthos_mutate";
    description =
      "Run spec mutation testing (BEH-07): mutate EventDriven rules and report which mutants are \
       killed by lint/scenarios vs which survive (indicating under-specified invariants). Each \
       survivor has the path on which it behaves differently and what the spec and the mutant do \
       at its last step (spec_does, mutant_does): decide which is right, then pin the spec's step \
       with a scenario or change the rule. Equivalent mutants are not gaps.";
    input_schema =
      schema
        (spec_properties
        @ [
            ( "max",
              `Assoc
                [
                  ("type", `String "integer");
                  ("description", `String "Maximum mutants to test (default 60).");
                ] );
            depth_property;
            timeout_property;
          ]);
    call =
      (fun args ->
        to_tool_result
          (let* timeout = timeout_of args in
           let* max_n = int_arg args "max" in
           let* depth = int_arg args "depth" in
           with_spec args (fun ~scrub path ->
               let cli_args =
                 [ "harden"; "--only"; "mutants"; "--format"; "json" ]
                 @ depth_args depth
                 @ (match max_n with Some n -> [ "--max-mutants"; string_of_int n ] | None -> [])
                 @ [ path ]
               in
               Ok (structured_result ~tool:"mutate" ~scrub (run_cli ~timeout cli_args)))));
  }

let report_tool : Mcp.tool =
  {
    name = "orthos_report";
    description =
      "Generate an assurance report (ASSUR-01) showing the exact evidence level per rule and pure \
       function (proved, translation-validated, model-checked, tested).";
    input_schema =
      schema
        (spec_properties
        @ [
            ( "no_validate",
              `Assoc
                [
                  ("type", `String "boolean");
                  ( "description",
                    `String "Skip translation validation of generated TS/Rust/OCaml cores." );
                ] );
            depth_property;
            timeout_property;
          ]);
    call =
      (fun args ->
        to_tool_result
          (let* timeout = timeout_of args in
           let* no_val = bool_arg args "no_validate" in
           let* depth = int_arg args "depth" in
           with_spec args (fun ~scrub path ->
               let cli_args =
                 [ "doc"; "--as"; "assurance"; "--format"; "json" ]
                 @ depth_args depth
                 @ (if no_val = Some true then [ "--no-validate" ] else [])
                 @ [ path ]
               in
               Ok (structured_result ~tool:"report" ~scrub (run_cli ~timeout cli_args)))));
  }
