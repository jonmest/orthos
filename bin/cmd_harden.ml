open Cli_util
open Report
open Load

(* --- test --- *)

let scenario_json passed total results =
  let result (rr : Traces.Scenario.run_result) =
    let status, errs = match rr.outcome with Pass -> ("pass", []) | Fail es -> ("fail", es) in
    `Assoc
      [
        ("name", `String rr.scenario.name);
        ("status", `String status);
        ("errors", `List (List.map (fun e -> `String e) errs));
      ]
  in
  `Assoc
    [
      ("ok", `Bool (passed = total));
      ("passed", `Int passed);
      ("total", `Int total);
      ("results", `List (List.map result results));
    ]

let print_scenarios_text passed total results =
  List.iter
    (fun (rr : Traces.Scenario.run_result) ->
      match rr.outcome with
      | Pass -> Printf.printf "PASS: %s\n" rr.scenario.name
      | Fail errs ->
          Printf.printf "FAIL: %s\n" rr.scenario.name;
          List.iter (fun e -> Printf.printf "  - %s\n" e) errs)
    results;
  Printf.printf "%d/%d scenarios passed\n" passed total

let run_test format spec_file scenario_file =
  let r = start_report ~load_error:2 format "test" spec_file in
  let spec, _ = load_checked_spec_and_imports r spec_file in
  match Traces.Scenario.parse_string (read_file scenario_file) with
  | Error msg ->
      Printf.eprintf "ERROR: %s: %s\n" scenario_file msg;
      2
  | Ok scenarios ->
      let results = Traces.Scenario.run_all spec scenarios in
      let passed =
        List.length
          (List.filter (fun (rr : Traces.Scenario.run_result) -> rr.outcome = Pass) results)
      in
      let total = List.length results in
      (match format with
      | Text -> print_scenarios_text passed total results
      | Json -> print_json (scenario_json passed total results));
      if passed = total then 0 else 1

(* --- mutate --- *)

(* A mutant is also killed by any scenario of [scenario_file] that it fails *)
let scenario_killer scenario_file =
  match Traces.Scenario.parse_string (read_file scenario_file) with
  | Error msg ->
      Printf.eprintf "ERROR: %s: %s\n" scenario_file msg;
      exit 2
  | Ok scenarios ->
      fun mutant ->
        List.find_map
          (fun (rr : Traces.Scenario.run_result) ->
            match rr.outcome with Pass -> None | Fail _ -> Some ("scenario: " ^ rr.scenario.name))
          (Traces.Scenario.run_all mutant scenarios)

let mutant_json (e : Lint.Mutate.result_entry) =
  let status, details =
    match e.status with
    | Killed by -> ("killed", [ ("killed_by", `String by) ])
    | Equivalent { proved; depth } ->
        ("equivalent", [ ("proved", `Bool proved); ("depth", `Int depth) ])
    | Unsettled why -> ("survived", [ ("unsettled", `String why) ])
    | Survived { path; other } ->
        let spec_does, mutant_does = Lint.Mutate.question path other in
        ( "survived",
          [
            ("path", Ears.Report.counterexample_json path);
            ("spec_does", `String spec_does);
            ("mutant_does", `String mutant_does);
          ] )
  in
  `Assoc
    ([
       ("rule_id", `String e.rule_id);
       ("description", `String e.description);
       ("status", `String status);
     ]
    @ details)

let mutation_json (rep : Lint.Mutate.report) =
  `Assoc
    [
      ("domain", `String rep.domain);
      ("total", `Int rep.total);
      ("killed", `Int rep.killed);
      ("survived", `Int rep.survived);
      ("equivalent", `Int rep.equivalent);
      ("kill_rate_pct", `Float (Lint.Mutate.kill_rate rep));
      ("entries", `List (List.map mutant_json rep.entries));
    ]

(* The scenarios that pin the spec's step on each survivor's path: adding
   one answers its question with "the spec is right" *)
let pinning_scenarios (rep : Lint.Mutate.report) =
  List.filter_map
    (fun (e : Lint.Mutate.result_entry) ->
      match e.status with
      | Survived { path; _ } ->
          Traces.Scenario.pinning
            ~name:(Printf.sprintf "pins %s against mutant: %s" e.rule_id e.description)
            path
      | Killed _ | Equivalent _ | Unsettled _ -> None)
    rep.entries

let capture_into file rep =
  match Traces.Scenario.append_dedup ~path:file (pinning_scenarios rep) with
  | Ok n ->
      Printf.eprintf
        "%d scenario(s) added to %s, each pinning the spec's step on a survivor's path; delete any \
         whose mutant is right and change its rule instead\n"
        n file;
      0
  | Error msg ->
      Printf.eprintf "ERROR: %s\n" msg;
      2

let mutate_and_report format ~depth ~max_mutants ~strict ~capture scenarios_opt spec imported_specs
    =
  let extra_kill =
    Option.map scenario_killer
      (Option.bind scenarios_opt (fun f -> if Sys.file_exists f then Some f else None))
  in
  let rep = Lint.Mutate.run ~imported_specs ~depth ~max_mutants ?extra_kill spec in
  (match format with
  | Text -> print_string (Lint.Mutate.to_text rep)
  | Json -> print_json (mutation_json rep));
  let captured =
    match (capture, scenarios_opt) with
    | true, Some file -> capture_into file rep
    | true, None ->
        Printf.eprintf "ERROR: --capture needs --scenarios FILE to write the scenarios to\n";
        2
    | false, _ -> 0
  in
  if captured <> 0 then captured else if strict && rep.survived > 0 then 1 else 0

let run_mutate format depth max_mutants strict scenarios_opt capture spec_file =
  let r = start_report ~load_error:2 format "mutate" spec_file in
  let spec, imported_specs = load_checked_spec_and_imports r spec_file in
  match scenarios_opt with
  | Some file when (not (Sys.file_exists file)) && not capture ->
      Printf.eprintf "ERROR: %s: no such scenario file\n" file;
      2
  | Some _ | None ->
      mutate_and_report format ~depth ~max_mutants ~strict ~capture scenarios_opt spec
        imported_specs

(* --- simplify --- *)

let has_frozen_snapshot source =
  String.split_on_char '\n' source
  |> List.exists (fun line -> String.starts_with ~prefix:"// orthos-version:" (String.trim line))

let print_simplify_report format rep =
  match format with
  | Text -> print_string (Spec_equiv.Simplify.to_text rep)
  | Json -> print_json (Spec_equiv.Simplify.to_json rep)

let apply_safe_simplifications format ~bump ~spec_file ~source ~imported_specs
    (spec : Ears.Ast.spec) =
  match Spec_equiv.Simplify.apply_safe ~imported_specs ~bump ~source spec with
  | Error msg ->
      Printf.eprintf "ERROR: %s\n" msg;
      1
  | Ok (new_src, applied) ->
      if applied <> [] then write_file spec_file new_src;
      print_simplify_report format
        {
          Spec_equiv.Simplify.domain = spec.domain;
          suggestions = applied;
          state_distinctions = [];
          applied = List.map (fun (s : Spec_equiv.Simplify.suggestion) -> s.id) applied;
        };
      0

let run_simplify format apply_safe bump spec_file =
  let r = start_report ~load_error:2 format "simplify" spec_file in
  let spec, imported_specs = load_checked_spec_and_imports r spec_file in
  let source = read_file spec_file in
  if apply_safe && has_frozen_snapshot source && not bump then (
    Printf.eprintf
      "ERROR: %s has a frozen version snapshot; pass --bump to increment the version before \
       applying simplifications\n"
      spec_file;
    1)
  else if apply_safe then
    apply_safe_simplifications format ~bump ~spec_file ~source ~imported_specs spec
  else (
    print_simplify_report format (Spec_equiv.Simplify.analyze ~imported_specs spec);
    0)

(* --- harden --- *)

let run_harden format depth max_mutants scenarios_opt spec_file =
  let r = start_report ~load_error:2 format "harden" spec_file in
  let spec, imported_specs = load_checked_spec_and_imports r spec_file in
  let answers =
    Cmd_questions.load_answers r ~answers_file:(Reports.Answers.default_path spec_file) ~spec_file
  in
  let hardening =
    Reports.Harden.analyse ~imported_specs
      ?extra_kill:(Option.map scenario_killer scenarios_opt)
      ~recorded:(Reports.Answers.recorded answers)
      ~marked:answers.marked ~depth ~max_mutants spec
  in
  (match format with
  | Text -> print_string (Reports.Harden.to_text hardening)
  | Json -> print_json (Reports.Harden.to_json hardening));
  0
