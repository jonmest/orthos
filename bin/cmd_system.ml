open Cli_util
open Report
open Lint_run

(* What lint proved about a system file's invariants, per population:
   "REG-05, REG-07 proved for any number of remotes" *)
let system_summary (result : System.Lint.result) =
  let by_population at_level =
    List.fold_left
      (fun acc (e : Ears.Finding.evidence) ->
        if not (at_level e.level) then acc
        else
          let id = Ears.Finding.subject_name e.subject in
          let pop =
            String.concat " and " (Option.value (List.assoc_opt id result.populations) ~default:[])
          in
          let ids = Option.value (List.assoc_opt pop acc) ~default:[] in
          (pop, ids @ [ id ]) :: List.remove_assoc pop acc)
      [] result.evidence
    |> List.rev
  in
  let line verb at_level =
    List.map
      (fun (pop, ids) -> Printf.sprintf "%s %s %s" (String.concat ", " ids) verb pop)
      (by_population at_level)
  in
  line "proved for any number of" (function
    | Ears.Finding.Proved _ -> true
    | Bounded _ | Violated -> false)
  @ line "model-checked only, for any number of" (function
    | Ears.Finding.Bounded _ -> true
    | Proved _ | Violated -> false)
  @ line "violated, by a path with one member of" (function
    | Ears.Finding.Violated -> true
    | Proved _ | Bounded _ -> false)

let lint_system ~depth ~proof ~require_proof r file =
  let loaded = System.Load.load file in
  emit r loaded.findings ~text:(fun () ->
      List.iter
        (fun ({ file; finding } : Ears.Report.located) -> print_finding ~file finding)
        loaded.findings);
  match loaded.loaded with
  | None -> 1
  | Some loaded -> (
      let checked, findings = System.Check.check loaded in
      let report findings = ignore (report_findings r ~file [] findings) in
      match checked with
      | None ->
          report findings;
          1
      | Some checked ->
          let result =
            System.Lint.lint ~depth ~timeout_ms:proof.per_rule_ms ~budget_ms:proof.budget_ms checked
          in
          r.evidence <- Some result.evidence;
          let all = findings @ result.findings @ proof_findings ~require_proof result.evidence in
          report all;
          if Ears.Finding.has_errors all then 1
          else (
            say r "OK: %s (%s)" loaded.system.name
              (String.concat "; "
                 (system_summary result
                 @ (match Ears.Finding.warnings all with
                   | [] -> []
                   | ws -> [ plural (List.length ws) "warning" ])
                 @
                 match Ears.Finding.notes all with
                 | [] -> []
                 | ns -> [ plural (List.length ns) "note" ]));
            0))
