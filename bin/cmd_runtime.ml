open Cli_util
open Report
open Load

(* The [--max-wait] deadlines, in order; the first that does not parse is the error *)
let rec parse_deadlines = function
  | [] -> Ok []
  | s :: rest ->
      let* deadline = Traces.Batch_verify.parse_deadline s in
      let* deadlines = parse_deadlines rest in
      Ok (deadline :: deadlines)

(* Run [k] on the deadlines of [max_waits], or end with status 2 *)
let with_deadlines max_waits k =
  match parse_deadlines max_waits with
  | Ok deadlines -> k deadlines
  | Error msg ->
      Printf.eprintf "ERROR: %s\n" msg;
      2

let print_batch_report format report =
  (match format with
  | Text -> print_string (Traces.Batch_verify.to_text report)
  | Json -> print_json (Traces.Batch_verify.to_json report));
  if report.Traces.Batch_verify.violations = [] then 0 else 1

let report_trace_violations r ~locate violations =
  emit r (List.map locate violations) ~text:(fun () ->
      Printf.eprintf "TRACE VERIFICATION FAILED (%s):\n"
        (plural (List.length violations) "violation");
      List.iter (fun v -> Printf.eprintf "  - %s\n" (Traces.Trace.string_of_violation v)) violations)

let verify_batch format spec_file batch_path max_waits now_ms =
  with_deadlines max_waits (fun deadlines ->
      let r = start_report ~load_error:2 format "verify" spec_file in
      let spec = load_checked_spec r spec_file in
      print_batch_report format
        (Traces.Batch_verify.verify_batch ~deadlines ?now_ms spec batch_path))

let verify_migration_trace format migration_file trace_file =
  let r = start_report ~trace:trace_file format "verify" migration_file in
  let lm = load_migration r migration_file in
  let static_errs = Ears.Finding.errors lm.static in
  if static_errs <> [] then (
    emit r (located migration_file static_errs) ~text:(fun () ->
        List.iter (print_finding ~file:migration_file) static_errs);
    abort r 1);
  finish r
    (match Traces.Trace.verify_migration_trace lm.plan (read_file trace_file) with
    | Ok { states_checked; transitions_checked } ->
        say r "OK: %s verified (%d states, %d transitions across %s v%d -> v%d)" trace_file
          states_checked transitions_checked lm.plan.name lm.plan.old_spec.version
          lm.plan.new_spec.version;
        0
    | Error violations ->
        report_trace_violations r
          ~locate:
            (Traces.Trace.located_of_violation ~spec_file:lm.to_file ~trace_file lm.plan.new_spec)
          violations;
        1)

(* A trace of a system: its states keyed by component and member *)
let verify_system_trace format system_file trace_file =
  let r = start_report ~trace:trace_file format "verify" system_file in
  let checked = load_checked_system r system_file in
  finish r
    (match System.Replay.verify ~system_file ~trace_file checked (read_file trace_file) with
    | Ok { states; steps; members } ->
        say r "OK: %s verified (%d states, %d steps, %s against %s)" trace_file states steps
          (plural members "member") checked.product.system.name;
        0
    | Error findings ->
        emit r findings ~text:(fun () ->
            Printf.eprintf "TRACE VERIFICATION FAILED (%s):\n"
              (plural (List.length findings) "violation");
            print_located findings ());
        1)

(* A trace of one spec: a JSONL event export, or an ITF trace *)
let verify_spec_trace format spec_file trace_file max_waits now_ms =
  if is_system_file spec_file then verify_system_trace format spec_file trace_file
  else
    let r = start_report ~trace:trace_file format "verify" spec_file in
    let spec = load_checked_spec r spec_file in
    if Filename.check_suffix trace_file ".jsonl" then
      with_deadlines max_waits (fun deadlines ->
          print_batch_report format
            (Traces.Batch_verify.verify_jsonl ~deadlines ?now_ms ~source:trace_file spec
               (read_file trace_file)))
    else
      finish r
        (match Traces.Trace.verify_trace spec (read_file trace_file) with
        | Ok { states_checked; transitions_checked } ->
            say r "OK: %s verified (%d states, %d transitions against %s)" trace_file states_checked
              transitions_checked spec.domain;
            0
        | Error violations ->
            report_trace_violations r
              ~locate:(Traces.Trace.located_of_violation ~spec_file ~trace_file spec)
              violations;
            1)

let run_verify format spec_file_opt migration_file_opt batch_path_opt max_waits now_ms
    trace_file_opt =
  match (spec_file_opt, migration_file_opt, batch_path_opt, trace_file_opt) with
  | Some spec_file, None, Some batch_path, _ ->
      verify_batch format spec_file batch_path max_waits now_ms
  | _, _, Some _, _ ->
      prerr_endline "ERROR: --batch requires a SPEC.orthos file";
      2
  | None, None, None, _ ->
      prerr_endline "ERROR: orthos verify requires a SPEC.orthos file or --migration FILE.migrate";
      2
  | _, _, None, None ->
      prerr_endline "ERROR: orthos verify requires --trace FILE or --batch DIR_OR_JSONL";
      2
  | _, Some migration_file, None, Some trace_file ->
      verify_migration_trace format migration_file trace_file
  | Some spec_file, None, None, Some trace_file ->
      verify_spec_trace format spec_file trace_file max_waits now_ms

let alert_printer format alert =
  (match format with
  | Text -> print_endline (Traces.Monitor.alert_to_text alert)
  | Json -> print_endline (Yojson.Safe.to_string (Traces.Monitor.alert_to_json alert)));
  flush stdout

let run_monitor format input_opt max_waits spec_file =
  with_deadlines max_waits (fun deadlines ->
      let r = start_report ~load_error:2 format "verify" spec_file in
      let spec = load_checked_spec r spec_file in
      let mon = Traces.Monitor.create ~deadlines spec in
      let ic, should_close =
        match input_opt with None | Some "-" -> (stdin, false) | Some path -> (open_in path, true)
      in
      let sum = Traces.Monitor.run_channel mon ic ~on_alert:(alert_printer format) in
      if should_close then close_in ic;
      (match format with
      | Text ->
          Printf.printf "Follow summary (%s): %d entity(ies), %d event(s), %d alert(s)\n" sum.domain
            sum.entities_tracked sum.events_processed sum.alerts_emitted
      | Json -> print_endline (Yojson.Safe.to_string (Traces.Monitor.summary_to_json sum)));
      if sum.alerts_emitted = 0 then 0 else 1)

let mine_draft domain_opt out_opt input_file =
  let domain =
    match domain_opt with
    | Some d -> d
    | None -> String.capitalize_ascii (Filename.remove_extension (Filename.basename input_file))
  in
  match Traces.Mine.mine_jsonl ~domain (read_file input_file) with
  | Error msg ->
      Printf.eprintf "ERROR: %s\n" msg;
      1
  | Ok spec_src ->
      (match out_opt with
      | None -> print_string spec_src
      | Some path ->
          write_file path spec_src;
          Printf.printf "OK: mined draft spec to %s\n" path);
      0

(* FIND-04: exit 1 when production did something the spec forbids *)
let mine_against format spec_file input_file =
  let r = start_report ~load_error:2 format "mine" spec_file in
  let spec = load_checked_spec r spec_file in
  let diff = Traces.Log_diff.compare ~source:input_file spec (read_file input_file) in
  (match format with
  | Text -> print_string (Traces.Log_diff.to_text diff)
  | Json -> print_json (Traces.Log_diff.to_json diff));
  if diff.forbidden = [] then 0 else 1

let run_mine format domain_opt out_opt against input_file =
  match against with
  | Some spec_file -> mine_against format spec_file input_file
  | None -> mine_draft domain_opt out_opt input_file
