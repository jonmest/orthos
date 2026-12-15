open Cli_util
open Report
open Load
open Lint_run
open Migrate_run
open Cmd_questions
module Lock = Reports.Lock

(* Imported specs' errors, as errors of the spec under review *)
let import_errors import_findings =
  List.concat_map
    (fun (path, fs) ->
      List.map
        (fun (f : Ears.Finding.finding) ->
          { f with message = Printf.sprintf "in imported spec %s: %s" path f.message })
        (Ears.Finding.errors fs))
    import_findings

(* The rules the spec's lock file locks, if it has a usable one *)
let locked_rules spec_file =
  let lock_file = Lock.default_path spec_file in
  if not (Sys.file_exists lock_file) then []
  else
    match Lock.of_string (read_file lock_file) with
    | Ok (lock, _) when Lock.spec lock = Filename.basename spec_file -> Lock.locked lock
    | Ok _ | Error _ ->
        Printf.eprintf
          "Note: %s is not a usable lock for %s (run `orthos lock --check`); no rule is marked \
           locked\n"
          lock_file spec_file;
        []

let review_document format ~spec_file spec review questions =
  match format with
  | Markdown ->
      Reports.Review.to_markdown review
      ^ Option.fold ~none:""
          ~some:(fun (result, shown) ->
            "\n" ^ Reports.Questions_report.to_markdown ~file:spec_file spec result shown)
          questions
  | Document_json ->
      let json = Reports.Review.to_json ~file:spec_file review in
      let json =
        match (json, questions) with
        | `Assoc fields, Some (result, shown) ->
            `Assoc
              (fields
              @ [
                  ("questions", Reports.Questions_report.to_json ~file:spec_file spec result shown);
                ])
        | json, (Some _ | None) -> json
      in
      Yojson.Safe.pretty_to_string json ^ "\n"

(* The review document: it is produced even for a spec with errors, which
   it lists, and the exit status says whether there were any *)
(* A system file's review: the system's components, invariants and rules;
   each member spec has its own review *)
let review_system format depth proof ~migration ~questions file out_opt =
  if Option.is_some migration || questions then (
    prerr_endline
      "ERROR: --migration and --questions apply to a spec; review each member spec for them";
    2)
  else
    let review =
      Reports.System_review.build ~depth ~timeout_ms:proof.per_rule_ms ~budget_ms:proof.budget_ms
        file
    in
    let content =
      match format with
      | Markdown -> Reports.System_review.to_markdown review
      | Document_json -> Yojson.Safe.pretty_to_string (Reports.System_review.to_json review) ^ "\n"
    in
    ignore (output_document out_opt ~what:"review" content);
    if Ears.Finding.has_errors (Reports.System_review.findings review) then 1 else 0

let run_review format depth proof migration_opt questions spec_file out_opt =
  if is_system_file spec_file then
    review_system format depth proof ~migration:migration_opt ~questions spec_file out_opt
  else
    let r = start_report Text "review" spec_file in
    let spec = parse_file r spec_file in
    let imported_specs, import_findings = load_imports r spec_file spec in
    let { Lint.Z3_check.findings; evidence } = lint_with ~depth proof ~imported_specs spec in
    let findings = import_errors import_findings @ findings in
    let locked = locked_rules spec_file in
    let migration =
      Option.map
        (fun mig_file ->
          let lm = load_migration r mig_file in
          let plan, mig_findings, checked = check_loaded_migration ~depth proof lm in
          { Reports.Review.plan; findings = mig_findings; checked })
        migration_opt
    in
    let review =
      Reports.Review.build ~imported_specs ~locked ?migration ~depth ~source:(read_file spec_file)
        ~findings ~evidence spec
    in
    (* Questions need a type-correct spec *)
    let questions =
      if questions && not (Ears.Finding.has_errors findings) then
        let _, result =
          ask_questions r ~depth proof ~imported_specs
            ~answers_file:(Reports.Answers.default_path spec_file)
            ~spec_file spec
        in
        Some (result, Reports.Questions_report.shown spec result)
      else None
    in
    ignore
      (output_document out_opt ~what:"review"
         (review_document format ~spec_file spec review questions));
    if Ears.Finding.has_errors findings then 1 else 0

(* The exit status of [diff]: 1 when the change weakens a safety rule (and
   that is not allowed), 2 when a spec cannot be loaded *)
(* 1 when the change weakens safety and that is not allowed *)
let weakening_status allow_weakening = function
  | [] -> 0
  | ids when allow_weakening ->
      Printf.eprintf "Note: the change weakens %s (allowed by --allow-weakening)\n"
        (String.concat ", " ids);
      0
  | ids ->
      Printf.eprintf
        "ERROR: the change weakens %s; review it, then pass --allow-weakening to accept it\n"
        (String.concat ", " ids);
      1

(* Two versions of a system file *)
let diff_systems format depth proof allow_weakening ~migrations old_file new_file out_opt =
  if migrations then (
    prerr_endline
      "ERROR: --emit-migration and --migration apply to a spec; diff each member spec for them";
    2)
  else
    let diff =
      Reports.System_diff.build ~depth ~timeout_ms:proof.per_rule_ms ~budget_ms:proof.budget_ms
        ~old_file ~new_file
    in
    let content =
      match format with
      | Markdown -> Reports.System_diff.to_markdown diff
      | Document_json -> Yojson.Safe.pretty_to_string (Reports.System_diff.to_json diff) ^ "\n"
    in
    ignore (output_document out_opt ~what:"diff" content);
    if not (Reports.System_diff.loaded diff) then 2
    else weakening_status allow_weakening (Reports.System_diff.weakened diff)

let run_diff format depth proof allow_weakening emit_migration_opt migration_opt old_file new_file
    out_opt =
  match (is_system_file old_file, is_system_file new_file) with
  | true, true ->
      diff_systems format depth proof allow_weakening
        ~migrations:(Option.is_some emit_migration_opt || Option.is_some migration_opt)
        old_file new_file out_opt
  | true, false | false, true ->
      prerr_endline "ERROR: diff compares two specs or two system files, not one of each";
      2
  | false, false ->
      let make_report file =
        start_report ~load_error:2
          (match format with Markdown -> Text | Document_json -> Json)
          "diff" file
      in
      let load file = load_checked_spec_and_imports (make_report file) file in
      let old_spec, old_imports = load old_file in
      let new_spec, new_imports = load new_file in
      (match emit_migration_opt with
      | None -> ()
      | Some path ->
          let draft = Reports.Diff_report.draft_migration ~old_file ~new_file old_spec new_spec in
          write_file path draft;
          Printf.eprintf "OK: drafted migration %s\n" path);
      let migration =
        Option.map
          (fun mig_file ->
            let lm = load_migration (make_report mig_file) mig_file in
            let plan, mig_findings, checked = check_loaded_migration ~depth proof lm in
            { Reports.Diff_report.plan; findings = mig_findings; checked })
          migration_opt
      in
      let diff =
        Diff.compare ~old_imports ~new_imports ~depth ~proof_timeout_ms:proof.per_rule_ms
          ~proof_budget_ms:proof.budget_ms old_spec new_spec
      in
      let content =
        match format with
        | Markdown -> Reports.Diff_report.to_markdown ?migration ~old_file ~new_file diff
        | Document_json ->
            Yojson.Safe.pretty_to_string
              (Reports.Diff_report.to_json ?migration ~old_file ~new_file diff)
            ^ "\n"
      in
      ignore (output_document out_opt ~what:"diff" content);
      weakening_status allow_weakening (Diff.weakened diff)
