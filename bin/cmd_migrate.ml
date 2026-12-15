open Cli_util
open Report
open Load
open Migrate_render
open Lint_run

let system_evidence_json evidence =
  `List
    (List.map
       (fun (e : Ears.Finding.evidence) ->
         `Assoc
           [
             ("subject", `String (Ears.Finding.subject_name e.subject));
             ("level", `String (Migrate.describe_level e.level));
           ])
       evidence)

let print_json r ~migration_file ~code ?system (lm : loaded_migration) checked findings =
  let errs = Ears.Finding.errors findings in
  let system_located, system_evidence =
    match system with Some (located, evidence) -> (located, evidence) | None -> ([], [])
  in
  let report =
    Ears.Report.to_json ~command:r.command ~file:migration_file ~ok:(code = 0)
      (located migration_file (errs @ Ears.Finding.warnings findings @ Ears.Finding.notes findings)
      @ system_located)
  in
  let migration = migration_json lm.plan ~from_file:lm.from_file ~to_file:lm.to_file checked in
  let document =
    match report with
    | `Assoc fields ->
        `Assoc
          (fields
          @ [ ("migration", migration) ]
          @
          match system with
          | Some _ -> [ ("system", system_evidence_json system_evidence) ]
          | None -> [])
    | other -> other
  in
  print_json document

let print_clauses (plan : Ears.Migration_plan.t) =
  prerr_endline "Clauses:";
  List.iter
    (fun (c : Ears.Migration_plan.clause) ->
      Printf.eprintf "  %-20s %s%s\n" c.id (clause_text c)
        (if c.implicit then " (implicit)" else ""))
    plan.clauses;
  match plan.config_changes with
  | [] -> ()
  | changes ->
      prerr_endline "Configuration changes:";
      List.iter
        (fun (c : Ears.Migration_plan.config_change) ->
          Printf.eprintf "  %-20s %s -> %s\n" c.change_id
            (Ears.Ast.string_of_expr c.before)
            (Ears.Ast.string_of_expr c.after))
        changes

let print_evidence (checked : Migrate.result option) =
  match checked with
  | None -> prerr_endline "Evidence: none; fix the errors above first"
  | Some checked ->
      prerr_endline "Evidence:";
      List.iter
        (fun (e : Migrate.evidence) ->
          Printf.eprintf "  %-40s %s\n" (migration_evidence_text e) (Migrate.describe_level e.level))
        checked.evidence;
      prerr_endline
        (match checked.continued_from with
        | Old_invariants ->
            "Migrated entities come from old entities that satisfy the old invariants"
        | Old_certificate ->
            "Migrated entities come from old entities that satisfy the old invariants and the \
             inductive invariants Spacer proved for the checks above")

(* [system] holds the findings about the system, printed before *)
let print_text r ~migration_file ~code ?(system = []) (plan : Ears.Migration_plan.t) checked
    findings =
  let print = List.iter (print_finding ~file:migration_file) in
  print (Ears.Finding.errors findings);
  print (Ears.Finding.warnings findings);
  print (Ears.Finding.notes findings);
  let errs = Ears.Finding.errors (findings @ system)
  and warnings = Ears.Finding.warnings (findings @ system) in
  print_clauses plan;
  print_evidence checked;
  if code = 0 then
    say r "OK: %s %d -> %d (%s, %s)" plan.name plan.old_spec.version plan.new_spec.version
      (plural (List.length plan.clauses) "clause")
      (plural (List.length warnings) "warning")
  else
    Printf.eprintf "%s: %s, %s\n" migration_file
      (plural (List.length errs) "error")
      (plural (List.length warnings) "warning")

(* The system's invariants for the stored members, located in the system
   file *)
let check_system r ~depth proof ~require_proof (lm : loaded_migration) system_file =
  let loaded = load_system r system_file in
  let result =
    System.Migration.check ~depth ~timeout_ms:proof.per_rule_ms ~budget_ms:proof.budget_ms
      ~require_proof loaded lm.plan
  in
  (located system_file result.findings, result.evidence)

let print_system_text (located, evidence) =
  List.iter (fun ({ file; finding } : Ears.Report.located) -> print_finding ~file finding) located;
  if evidence <> [] then (
    prerr_endline "System invariants for the stored members:";
    List.iter
      (fun (e : Ears.Finding.evidence) ->
        Printf.eprintf "  %-40s %s\n"
          (Ears.Finding.subject_name e.subject)
          (Migrate.describe_level e.level))
      evidence)

let run_migrate_check format depth proof require_proof system_file migration_file =
  let r = start_report ~load_error:2 format "migrate check" migration_file in
  let lm = load_migration r migration_file in
  let checked = Migrate_run.solve ~depth ~require_proof proof lm in
  let findings = Migrate_run.findings lm checked in
  let system = Option.map (check_system r ~depth proof ~require_proof lm) system_file in
  let system_errors =
    match system with
    | Some (located, _) ->
        List.exists (fun ({ finding; _ } : Ears.Report.located) -> finding.severity = Error) located
    | None -> false
  in
  let code = if Ears.Finding.errors findings = [] && not system_errors then 0 else 1 in
  (match r.format with
  | Json -> print_json r ~migration_file ~code ?system lm checked findings
  | Text ->
      Option.iter print_system_text system;
      let system =
        match system with
        | Some (located, _) ->
            List.map (fun ({ finding; _ } : Ears.Report.located) -> finding) located
        | None -> []
      in
      print_text r ~migration_file ~code ~system lm.plan checked findings);
  code
