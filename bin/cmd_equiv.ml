open Cli_util
open Report
open Load

let load_equivalence_map r map_file =
  match Ears.Parse.equivalence_of_file map_file with
  | Ok m -> m
  | Error e ->
      emit r
        (located map_file [ Ears.Finding.make ~line:e.line Error SyntaxError [] e.message ])
        ~text:(fun () -> prerr_endline (Ears.Parse.string_of_error ~file:map_file e));
      abort r r.load_error

let equiv_issues ~old_file ~new_file ~map_opt (result : Spec_equiv.t) =
  let file_of = function
    | Spec_equiv.Old -> old_file
    | Spec_equiv.New -> new_file
    | Spec_equiv.Map_file -> Option.value map_opt ~default:new_file
  in
  List.map
    (fun (i : Spec_equiv.issue) -> { Ears.Report.file = file_of i.side; finding = i.finding })
    result.issues

let print_equiv_text ~old_file ~new_file ~map_opt (result : Spec_equiv.t) issues =
  let rests_on =
    match result.basis with
    | [] -> "the field types"
    | ids -> "the field types and " ^ String.concat ", " ids
  in
  let excluded =
    match result.excluded with
    | [] -> ""
    | ids -> Printf.sprintf " (not %s: not inductive, see `orthos lint`)" (String.concat ", " ids)
  in
  let map_text = match map_opt with Some m -> " under " ^ m | None -> "" in
  List.iter (fun (l : Ears.Report.located) -> print_finding ~file:l.file l.finding) issues;
  if Spec_equiv.equivalent result then
    Printf.eprintf
      "OK: %s is equivalent to %s%s; proved on every state the old core can hold, from %s%s\n"
      new_file old_file map_text rests_on excluded
  else
    let errors = List.filter (fun (l : Ears.Report.located) -> l.finding.severity = Error) issues in
    Printf.eprintf "NOT EQUIVALENT: %s and %s%s (%s)%s\n" old_file new_file map_text
      (plural (List.length errors) "error")
      (if result.skipped then "; the semantic checks did not run" else "");
    if not result.skipped then Printf.eprintf "The checks rest on %s%s\n" rests_on excluded

let print_equiv_json ~old_file ~new_file ~map_opt (result : Spec_equiv.t) issues =
  let equivalent = Spec_equiv.equivalent result in
  let ids xs = `List (List.map (fun x -> `String x) xs) in
  let report = Ears.Report.to_json ~command:"diff" ~file:new_file ~ok:equivalent issues in
  let extra =
    [
      ("old", `String old_file);
      ("new", `String new_file);
      ("map", match map_opt with Some m -> `String m | None -> `Null);
      ("equivalent", `Bool equivalent);
      ("checked", `Bool (not result.skipped));
      ("basis", ids result.basis);
      ("excluded", ids result.excluded);
    ]
  in
  print_json (match report with `Assoc members -> `Assoc (members @ extra) | json -> json)

(* The exit status of [equiv]: 1 when the specs are not equivalent (or Z3
   gave up), 2 when a file cannot be loaded *)
let run_equiv format map_opt old_file new_file =
  let r = start_report ~load_error:2 format "diff" new_file in
  let old_spec, old_imports = load_checked_spec_and_imports r old_file in
  let new_spec, new_imports = load_checked_spec_and_imports r new_file in
  let map = Option.map (load_equivalence_map r) map_opt in
  let result = Spec_equiv.check ~old_imports ~new_imports ?map old_spec new_spec in
  let issues = equiv_issues ~old_file ~new_file ~map_opt result in
  (match format with
  | Text -> print_equiv_text ~old_file ~new_file ~map_opt result issues
  | Json -> print_equiv_json ~old_file ~new_file ~map_opt result issues);
  if Spec_equiv.equivalent result then 0 else 1

let run_refine format no_stutter old_file new_file =
  let make_report file = start_report ~load_error:2 format "diff" file in
  let old_spec, old_imports = load_checked_spec_and_imports (make_report old_file) old_file in
  let new_spec, new_imports = load_checked_spec_and_imports (make_report new_file) new_file in
  let res =
    Spec_equiv.Refine.check ~old_imports ~new_imports ~allow_stutter:(not no_stutter) old_spec
      new_spec
  in
  (match format with
  | Text -> print_string (Spec_equiv.Refine.to_text ~old_file ~new_file res)
  | Json ->
      let json =
        `Assoc
          [
            ("refines", `Bool res.refines);
            ("old_file", `String old_file);
            ("new_file", `String new_file);
            ("basis", `List (List.map (fun s -> `String s) res.basis));
            ( "violations",
              `List
                (List.map
                   (fun (v : Spec_equiv.Refine.violation) ->
                     `Assoc
                       [
                         ("obligation", `String v.obligation);
                         ("event", match v.event with None -> `Null | Some e -> `String e);
                         ("message", `String v.message);
                       ])
                   res.violations) );
          ]
      in
      print_json json);
  if res.refines then 0 else 1

let violation_json (v : Spec_equiv.Refine.violation) =
  `Assoc [ ("obligation", `String v.obligation); ("message", `String v.message) ]

(* The policy check ends at the product spec's own lint errors *)
let report_policy_lint_failure format ~spec_file ~policy_spec ~prod_spec lint_errs =
  match format with
  | Text ->
      Printf.eprintf "POLICY CHECK FAILED: %s has %d lint error(s)\n" spec_file
        (List.length lint_errs);
      List.iter (print_finding ~file:spec_file) lint_errs
  | Json ->
      print_json
        (`Assoc
           [
             ("ok", `Bool false);
             ("policy", `String (policy_spec : Ears.Ast.spec).domain);
             ("spec", `String (prod_spec : Ears.Ast.spec).domain);
             ("stage", `String "lint");
             ("error_count", `Int (List.length lint_errs));
           ])

let report_policy_refinement format ~policy_spec ~prod_spec (res : Spec_equiv.Refine.t) =
  match format with
  | Text ->
      if res.refines then
        Printf.printf "OK: %s formally refines policy %s (STD-02)\n" prod_spec.Ears.Ast.domain
          policy_spec.Ears.Ast.domain
      else (
        Printf.printf "POLICY CHECK FAILED: %s does not refine policy %s (%d violation(s))\n"
          prod_spec.domain policy_spec.domain (List.length res.violations);
        List.iter
          (fun (v : Spec_equiv.Refine.violation) ->
            Printf.printf "  - [%s] %s\n" v.obligation v.message)
          res.violations)
  | Json ->
      print_json
        (`Assoc
           [
             ("ok", `Bool res.refines);
             ("policy", `String policy_spec.domain);
             ("spec", `String prod_spec.domain);
             ("stage", `String "refinement");
             ("violations", `List (List.map violation_json res.violations));
           ])

let run_policy_check format policy_file spec_file =
  let r_pol = start_report ~load_error:2 format "policy" policy_file in
  let policy_spec, policy_imps = load_checked_spec_and_imports r_pol policy_file in
  let r_sp = start_report ~load_error:2 format "policy" spec_file in
  let prod_spec, prod_imps = load_checked_spec_and_imports r_sp spec_file in
  let prod_lint = Lint.Z3_check.lint ~imported_specs:prod_imps prod_spec in
  match Ears.Finding.errors prod_lint.findings with
  | _ :: _ as lint_errs ->
      report_policy_lint_failure format ~spec_file ~policy_spec ~prod_spec lint_errs;
      1
  | [] ->
      let res =
        Spec_equiv.Refine.check ~allow_stutter:true ~old_imports:policy_imps ~new_imports:prod_imps
          policy_spec prod_spec
      in
      report_policy_refinement format ~policy_spec ~prod_spec res;
      if res.refines then 0 else 1
