open Test_util

let kinds_of report = List.map J.(fun f -> f |> member "kind" |> to_string) (findings_of report)

let gate_src =
  {|domain Gate {
  entity Gate { limit: Int, spare: Bool }
  states { Idle, Busy }
  initial Idle where limit > 0
  terminal Busy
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

let test_cli_lint_json () =
  let gate = temp_file ~suffix:".orthos" gate_src in
  let code, report = json_report [ "lint"; gate ] in
  Alcotest.(check int) "exit code" 1 code;
  let open J in
  Alcotest.(check int) "version" 1 (report |> member "version" |> to_int);
  Alcotest.(check string) "command" "lint" (report |> member "command" |> to_string);
  Alcotest.(check string) "file" gate (report |> member "file" |> to_string);
  Alcotest.(check bool) "ok" false (report |> member "ok" |> to_bool);
  let summary = report |> member "summary" in
  Alcotest.(check (pair int int))
    "summary" (1, 2)
    (summary |> member "errors" |> to_int, summary |> member "warnings" |> to_int);
  Alcotest.(check (list string))
    "kinds, errors first"
    [ "overlapping-guards"; "unused"; "coverage-gap" ]
    (kinds_of report);
  let f = finding_of_kind report "overlapping-guards" in
  Alcotest.(check string) "severity" "error" (f |> member "severity" |> to_string);
  Alcotest.(check (list string)) "rules" [ "G-02"; "G-03" ] (f |> member "rules" |> strings);
  Alcotest.(check string) "finding file" gate (f |> member "file" |> to_string);
  Alcotest.(check int) "line" 11 (f |> member "line" |> to_int);
  Alcotest.(check bool) "no trace" true (f |> member "trace_states" = `Null);
  let witness =
    f |> member "witness" |> to_list
    |> List.map (fun w ->
        (w |> member "name" |> to_string, (w |> member "type" |> to_string, w |> member "value")))
  in
  Alcotest.(check (list string)) "witness names" [ "status"; "limit"; "n" ] (List.map fst witness);
  Alcotest.(check bool) "typed state" true (List.assoc "status" witness = ("state", `String "Idle"));
  (match List.assoc "n" witness with
  | "int", `Int n -> Alcotest.(check bool) "n satisfies G-02" true (n > 0)
  | _ -> Alcotest.fail "n is not a typed int");
  let unused = finding_of_kind report "unused" in
  Alcotest.(check string) "warning" "warning" (unused |> member "severity" |> to_string);
  Alcotest.(check bool) "no witness" true (unused |> member "witness" = `Null)

let test_cli_lint_text_unchanged () =
  let gate = temp_file ~suffix:".orthos" gate_src in
  let code, out, err = run [ "lint"; gate ] in
  Alcotest.(check int) "exit code" 1 code;
  Alcotest.(check string) "stdout" "" out;
  Alcotest.(check string)
    "finding line"
    (gate
   ^ ":11: error[overlapping-guards] G-02, G-03: guards of G-02 and G-03 for event Go both hold in \
      the last step of a path from a valid initial state (counterexample below); generated code \
      takes G-02 (first in rule order) while trace replay accepts either")
    (List.hd (String.split_on_char '\n' err));
  Alcotest.(check bool)
    "counterexample" true
    (contains_substring
       ~sub:
         "\n\
         \  counterexample (1 step from the initial state):\n\
         \    0. initial: status = Idle, limit = "
       err);
  Alcotest.(check bool)
    "witness line" true
    (contains_substring ~sub:"\n  witness: status = Idle, limit = " err);
  Alcotest.(check bool)
    "summary line" true
    (contains_substring ~sub:(gate ^ ": 1 error, 2 warnings\n") err)

let test_cli_lint_json_ok () =
  let spec =
    temp_file ~suffix:".orthos"
      {|domain Gate {
  entity Gate { limit: Int }
  states { Idle }
  initial Idle
  terminal Idle
  events { }
  commands { }
}

[G-01] Every Gate shall have limit > 0.
|}
  in
  let code, report = json_report [ "lint"; spec ] in
  Alcotest.(check int) "exit code" 0 code;
  Alcotest.(check bool) "ok" true J.(report |> member "ok" |> to_bool);
  Alcotest.(check (list string)) "no findings" [] (kinds_of report)

let test_cli_emit_scenarios () =
  let target = Filename.temp_file "orthos_test" ".scenarios" in
  Sys.remove target;
  let clean =
    temp_spec
      "domain Gate {\n\
      \  entity Gate { limit: Int }\n\
      \  states { Idle }\n\
      \  initial Idle where limit > 0\n\
      \  terminal Idle\n\
      \  events { }\n\
      \  commands { }\n\
       }\n"
  in
  let code, _, err = run [ "lint"; "--emit-scenarios"; target; clean ] in
  Alcotest.(check int) "a clean spec passes" 0 code;
  Alcotest.(check bool) "and says nothing was appended" true (contains "nothing appended" err);
  Alcotest.(check bool) "without creating the file" false (Sys.file_exists target);
  let leaky =
    temp_spec
      {|domain Pay {
  entity Pay { amount: Int, refunded: Int }
  states { Pending, Captured }
  initial Pending where amount > 0 and refunded == 0
  events { Capture, Refund(req: Int) }
  commands { }
}

[P-01] Every Pay shall have refunded <= amount.
[P-02] When Capture occurs, if status == Pending, the system shall transition to Captured.
[P-03] When Refund(req) occurs, if status == Captured and req > 0,
       the system shall stay and set refunded = refunded + req.
|}
  in
  let _, _, err = run [ "lint"; "--emit-scenarios"; target; leaky ] in
  Alcotest.(check bool) "a violation is appended" true (contains "regression scenario(s)" err);
  Alcotest.(check bool) "to the file" true (Sys.file_exists target);
  Sys.remove target;
  let code, _, err = run [ "lint"; "--emit-scenarios"; "/nonexistent/dir/x.scenarios"; leaky ] in
  Alcotest.(check bool)
    "an unwritable file is an error" true
    (code <> 0 && contains "cannot write" err)

let test_cli_syntax_error () =
  let spec = temp_file ~suffix:".orthos" "domain X {\n  entity" in
  let code, report = json_report [ "lint"; spec ] in
  Alcotest.(check int) "exit code" 1 code;
  let f = finding_of_kind report "syntax-error" in
  Alcotest.(check int) "line" 2 J.(f |> member "line" |> to_int);
  let code, out, err = run [ "lint"; spec ] in
  Alcotest.(check int) "text exit code" 1 code;
  Alcotest.(check string) "text stdout" "" out;
  Alcotest.(check string) "text" (spec ^ ":2:9: syntax error: unexpected end of file\n") err

let bad_escrow_trace =
  {|{ "states": [
  { "current": { "status": "Created", "amount": 50, "fee": 10, "kyc_verified": true, "dispute_open": false }, "lastEmitted": [] },
  { "current": { "status": "Released", "amount": 500, "fee": 10, "kyc_verified": true, "dispute_open": false }, "lastEmitted": [ "TransferToSeller" ] }
] }|}

let test_cli_verify_json () =
  let spec = temp_file ~suffix:".orthos" escrow_spec_src in
  let trace = temp_file ~suffix:".itf.json" bad_escrow_trace in
  let code, report = json_report [ "verify"; spec; "--trace"; trace ] in
  Alcotest.(check int) "exit code" 1 code;
  let open J in
  Alcotest.(check string) "trace" trace (report |> member "trace" |> to_string);
  Alcotest.(check (list string))
    "kinds"
    [ "trace-invariant-violation"; "trace-forbidden-emit"; "trace-illegal-transition" ]
    (kinds_of report);
  let inv = finding_of_kind report "trace-invariant-violation" in
  Alcotest.(check (list string)) "rule" [ "ESC-01" ] (inv |> member "rules" |> strings);
  Alcotest.(check string) "points at the spec" spec (inv |> member "file" |> to_string);
  Alcotest.(check int) "rule line" 21 (inv |> member "line" |> to_int);
  Alcotest.(check (list int)) "state" [ 0 ] (inv |> member "trace_states" |> ints);
  let step = finding_of_kind report "trace-illegal-transition" in
  Alcotest.(check string) "points at the trace" trace (step |> member "file" |> to_string);
  Alcotest.(check (list int)) "step" [ 0; 1 ] (step |> member "trace_states" |> ints);
  let not_initial =
    temp_file ~suffix:".itf.json"
      {|{ "states": [ { "current": { "status": "Funded", "amount": 500, "fee": 10, "kyc_verified": true, "dispute_open": false }, "lastEmitted": [] } ] }|}
  in
  let _, report = json_report [ "verify"; spec; "--trace"; not_initial ] in
  let f = finding_of_kind report "trace-not-initial" in
  Alcotest.(check (list string)) "initial rule" [ "initial" ] (f |> member "rules" |> strings);
  Alcotest.(check int) "initial line" 10 (f |> member "line" |> to_int)

let test_cli_verify_text_unchanged () =
  let spec = temp_file ~suffix:".orthos" escrow_spec_src in
  let trace = temp_file ~suffix:".itf.json" bad_escrow_trace in
  let code, out, err = run [ "verify"; spec; "--trace"; trace ] in
  Alcotest.(check int) "exit code" 1 code;
  Alcotest.(check string) "stdout" "" out;
  Alcotest.(check string)
    "stderr"
    "TRACE VERIFICATION FAILED (3 violations):\n\
    \  - State #0: invariant [ESC-01] violated\n\
    \  - State #1: [ESC-07] forbids emitting TransferToSeller while in Created\n\
    \  - Transition #0 -> #1 (Created -> Released, emitted=[TransferToSeller]): no matching rule \
     allows this transition\n"
    err

let test_cli_verify_replay_errors () =
  let spec =
    temp_file ~suffix:".orthos"
      {|domain Counter {
  entity Counter { n: Int }
  states { Open }
  initial Open
  events { Bump }
  commands { }
}

[C-02] When Bump occurs, if status == Open,
       the system shall stay in Open and set n = n + 1.
|}
  in
  let overflow = temp_file ~suffix:".itf.json" (counter_trace [ max_int; 0 ]) in
  let code, report = json_report [ "verify"; spec; "--trace"; overflow ] in
  Alcotest.(check int) "overflow is a finding, not a crash" 1 code;
  let f = finding_of_kind report "trace-int-overflow" in
  Alcotest.(check int) "rule line" 9 J.(f |> member "line" |> to_int);
  Alcotest.(check (list int)) "state" [ 0 ] J.(f |> member "trace_states" |> ints);
  let wrong_type =
    temp_file ~suffix:".itf.json"
      {|{ "states": [ { "current": { "status": "Open", "n": true } } ] }|}
  in
  let code, report = json_report [ "verify"; spec; "--trace"; wrong_type ] in
  Alcotest.(check int) "invalid trace exit code" 1 code;
  let f = finding_of_kind report "invalid-trace" in
  Alcotest.(check string) "points at the trace" wrong_type J.(f |> member "file" |> to_string);
  Alcotest.(check (list int)) "whole trace" [] J.(f |> member "trace_states" |> ints)

let test_cli_gen_and_check_json () =
  let gate = temp_file ~suffix:".orthos" gate_src in
  let out = Filename.temp_file "orthos_test" ".ts" in
  let code, report = json_report [ "gen"; gate; "-o"; out ] in
  Alcotest.(check int) "gen refuses a spec with errors" 1 code;
  Alcotest.(check bool) "not ok" false J.(report |> member "ok" |> to_bool);
  Alcotest.(check bool) "reports why" true (List.mem "overlapping-guards" (kinds_of report));
  let code, stdout, _ = run [ "gen"; gate; "--format"; "json" ] in
  Alcotest.(check int) "gen json needs -o" 1 code;
  Alcotest.(check string) "and prints no report" "" stdout

let () =
  Alcotest.run "orthos cli"
    [
      ( "cli",
        [
          Alcotest.test_case "lint --format json" `Quick test_cli_lint_json;
          Alcotest.test_case "lint text output" `Quick test_cli_lint_text_unchanged;
          Alcotest.test_case "lint --format json, clean spec" `Quick test_cli_lint_json_ok;
          Alcotest.test_case "lint --emit-scenarios" `Quick test_cli_emit_scenarios;
          Alcotest.test_case "syntax error" `Quick test_cli_syntax_error;
          Alcotest.test_case "verify --format json" `Quick test_cli_verify_json;
          Alcotest.test_case "verify text output" `Quick test_cli_verify_text_unchanged;
          Alcotest.test_case "verify replay errors" `Quick test_cli_verify_replay_errors;
          Alcotest.test_case "gen and check --format json" `Quick test_cli_gen_and_check_json;
        ] );
    ]
