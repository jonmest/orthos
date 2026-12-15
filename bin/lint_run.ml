open Cli_util
open Report
open Load

(* Report imported specs' errors (in text, their warnings are only counted:
   lint the imported spec directly to see them), then the spec's own
   findings with errors first. Returns true when any error was reported. *)
let report_findings r ~file import_findings findings =
  let open Ears.Finding in
  let errs = errors findings and warns = warnings findings in
  let notes = notes findings in
  let import_errs = List.concat_map (fun (path, fs) -> located path (errors fs)) import_findings in
  let has_errors = errs <> [] || import_errs <> [] in
  emit r
    (import_errs @ located file (errs @ warns @ notes))
    ~text:(fun () ->
      List.iter
        (fun (path, fs) ->
          let errs = errors fs and warns = warnings fs in
          if errs <> [] then (
            Printf.eprintf "Imported spec %s has %s:\n" path (plural (List.length errs) "error");
            List.iter (print_finding ~indent:"  " ~file:path) errs);
          if warns <> [] then
            Printf.eprintf "Note: imported spec %s has %s (run `orthos lint %s`)\n" path
              (plural (List.length warns) "warning")
              path)
        import_findings;
      List.iter (print_finding ~file) errs;
      List.iter (print_finding ~file) warns;
      List.iter (print_finding ~file) notes;
      if has_errors then
        Printf.eprintf "%s: %s, %s\n" file
          (plural (List.length errs + List.length import_errs) "error")
          (plural (List.length warns) "warning"));
  has_errors

(* Lint a spec and its imports, reporting the findings: the spec and its
   own findings, or the exit code when there were errors *)
(* How long Spacer may try unbounded proofs: per safety rule, and for all
   of them together *)
type proof_time = { bmc_budget_ms : int; per_rule_ms : int; budget_ms : int }

let default_proof_time =
  {
    bmc_budget_ms = Lint.Z3_check.default_bmc_budget_ms;
    per_rule_ms = Smt.Chc.default_timeout_ms;
    budget_ms = Lint.Z3_check.default_proof_budget_ms;
  }

(* What each safety rule's evidence assumes: the contracts of the pure
   functions its proof relies on *)
let assumed_contracts (spec : Ears.Ast.spec) =
  List.filter_map
    (fun (rule : Ears.Ast.rule) ->
      match Ears.Ast.contracts_assumed spec rule with [] -> None | fns -> Some (rule.id, fns))
    (List.filter Ears.Ast.is_safety_rule spec.rules)

let lint_with ~depth proof ~imported_specs spec =
  Lint.Z3_check.lint ~imported_specs ~depth ~bmc_budget_ms:proof.bmc_budget_ms
    ~proof_timeout_ms:proof.per_rule_ms ~proof_budget_ms:proof.budget_ms spec

(* [--require-proof]: evidence that is only bounded (model-checked to a
   depth, or one step from valid states) becomes an error instead of a note,
   so a run cannot quietly regress from a proof to a weaker result when the
   solver times out. A [@critical] rule already has its own error
   ([critical-unproved]), in [findings], so it gets no second one. *)
let proof_findings ~require_proof ?(findings = []) (evidence : Ears.Finding.evidence list) =
  let critical =
    List.concat_map
      (fun (f : Ears.Finding.finding) ->
        if f.kind = Ears.Finding.CriticalUnproved then f.rule_ids else [])
      findings
  in
  if not require_proof then []
  else
    List.filter_map
      (fun (e : Ears.Finding.evidence) ->
        let id =
          match e.subject with
          | Ears.Finding.Rule id | Ears.Finding.Obligation id -> id
          | Ears.Finding.Correlation c -> c
        in
        match e.level with
        | Ears.Finding.Bounded _ when List.mem id critical -> None
        | Ears.Finding.Bounded k ->
            let how =
              if k > 0 then Printf.sprintf "model-checked to depth %d" k
              else "checked one step from valid states"
            in
            Some
              (Ears.Finding.make Error Unknown [ id ]
                 (Printf.sprintf
                    "%s is %s only, not proved for all reachable states (--require-proof)" id how))
        | Ears.Finding.Proved _ | Ears.Finding.Violated -> None)
      evidence

let lint_spec ?(depth = Smt.Bmc.default_depth) ?(proof = default_proof_time)
    ?(require_proof = false) r file =
  let spec = parse_file r file in
  let imported_specs, import_findings = load_imports r file spec in
  let { Lint.Z3_check.findings; evidence } = lint_with ~depth proof ~imported_specs spec in
  let proof_errors = proof_findings ~require_proof ~findings (Option.value evidence ~default:[]) in
  let findings = findings @ proof_errors in
  if r.command = "lint" then (
    r.evidence <- evidence;
    r.assumes <- assumed_contracts spec);
  if report_findings r ~file import_findings findings then
    let all = findings @ List.concat_map snd import_findings in
    (* Z3 giving up is not a verdict on the spec; a rule that is only bounded
       under --require-proof is a policy failure, not an undecided run *)
    let only_unknown =
      proof_errors = []
      && List.for_all
           (fun (f : Ears.Finding.finding) -> f.kind = Ears.Finding.Unknown)
           (Ears.Finding.errors all)
    in
    Error (if only_unknown then 2 else 1)
  else Ok (spec, findings, evidence)
