open Cli_util
open Report
open Load
open Lint_run

let generator ~core_module ~core_crate ~ocaml_module ~migrations ~ts_number ~ts_camel = function
  | "ts" -> Some (Codegen.Ts.generate ~migrations ~use_number:ts_number ~use_camel:ts_camel)
  | "ts-sim" ->
      Some (Codegen.Sim_ts.generate ~core_module ~use_number:ts_number ~use_camel:ts_camel)
  | "ts-test" ->
      Some (Codegen.Prop_ts.generate ~core_module ~use_number:ts_number ~use_camel:ts_camel)
  | "ocaml" -> Some (Codegen.Ocaml.generate ~migrations)
  | "ocaml-test" -> Some (Codegen.Prop_ocaml.generate ~core_module:ocaml_module)
  | "rust" -> Some (Codegen.Rust.generate ~migrations)
  | "rust-test" -> Some (Codegen.Prop_rust.generate ~core_crate)
  | _ -> None

let check_generated_file r ~path ~label ~expected =
  let status =
    if not (Sys.file_exists path) then Codegen.Header.Missing
    else Codegen.Header.check ~expected ~actual:(read_file path)
  in
  match status with
  | Codegen.Header.Up_to_date ->
      say r "OK: %s is up to date (%s)" path label;
      true
  | Missing ->
      let msg = Printf.sprintf "generated file %s is missing; run `orthos gen` to create it" path in
      emit r
        (located path [ Ears.Finding.make Error GeneratedMissing [] msg ])
        ~text:(fun () -> Printf.eprintf "ERROR: %s\n" msg);
      false
  | Stale { expected_hash; actual_hash } ->
      let fmt_hash = function Some h -> h | None -> "none" in
      let msg =
        Printf.sprintf
          "generated file %s is stale (spec hash mismatch: file has %s, spec is %s); run `orthos \
           gen` to regenerate it"
          path (fmt_hash actual_hash) (fmt_hash expected_hash)
      in
      emit r
        (located path [ Ears.Finding.make Error GeneratedStale [] msg ])
        ~text:(fun () -> Printf.eprintf "ERROR: %s\n" msg);
      false
  | Hand_edited ->
      let msg =
        Printf.sprintf
          "generated file %s has been hand-edited (content differs from freshly generated output); \
           revert manual edits or regenerate with `orthos gen`"
          path
      in
      emit r
        (located path [ Ears.Finding.make Error GeneratedDrifted [] msg ])
        ~text:(fun () -> Printf.eprintf "ERROR: %s\n" msg);
      false

let rec ensure_dir path =
  if path = "" || path = "." || path = "/" || Sys.file_exists path then ()
  else (
    ensure_dir (Filename.dirname path);
    Unix.mkdir path 0o755)

type options = {
  output_format : Report.format;
  input_file : string;
  target : string;
  out_opt : string option;
  out_dir_opt : string option;
  with_tests : bool;
  check : bool;
  validate : bool;
  migration_files : string list;
  ts_number : bool;
  ts_camel : bool;
}

(* The spec a model was generated from, with the specs it imports *)
type source = Ears.Ast.spec * (string * Ears.Ast.spec) list

let base_name o =
  String.lowercase_ascii (Filename.remove_extension (Filename.basename o.input_file))

let generator_for o ~migrations =
  let base_name = base_name o in
  generator
    ~core_module:("./" ^ base_name ^ ".ts")
    ~core_crate:base_name
    ~ocaml_module:(String.capitalize_ascii base_name)
    ~migrations ~ts_number:o.ts_number ~ts_camel:o.ts_camel o.target

(* The first thing wrong with the combination of options, if any *)
let option_problem o =
  match (generator_for o ~migrations:[], o.output_format, o.out_opt, o.out_dir_opt, o.check) with
  | None, _, _, _, _ ->
      Some
        (Printf.sprintf
           "unsupported target %S (supported: ts, ts-sim, ts-test, ocaml, ocaml-test, rust, \
            rust-test)"
           o.target)
  | _, _, Some _, Some _, _ -> Some "-o/--out and --out-dir cannot be used together"
  | _, _, _, Some _, _ when o.target <> "ts" ->
      Some
        (Printf.sprintf "--out-dir modular output is currently supported for --target ts (got %S)"
           o.target)
  | Some _, _, None, None, true ->
      Some "--check requires -o FILE or --out-dir DIR to specify the generated output to check"
  | Some _, Json, None, None, false ->
      Some "--format json prints the report on stdout; pass -o FILE for the generated code"
  | Some _, (Text | Json), _, _, _ -> None

let invalid_ir r o message =
  emit r
    (located o.input_file [ Ears.Finding.make Error InvalidIr [] message ])
    ~text:(fun () -> Printf.eprintf "ERROR: %s\n" message);
  abort r 1

let cannot_generate r o msg = invalid_ir r o ("cannot generate code: " ^ msg)

let refuse_errors r file =
  say r "ERROR: Refusing to generate code: %s has errors (see above)" file;
  abort r 1

let model_of_spec r o =
  match lint_spec r o.input_file with
  | Ok (spec, _, _) ->
      let imps = imported_specs r o.input_file spec in
      (Model.Ir.of_spec ~imported_specs:imps spec, (spec, imps))
  | Error _ -> refuse_errors r o.input_file

let migration_hop r mig_file =
  let lm = load_migration r mig_file in
  let errs = Ears.Finding.errors lm.static in
  if errs <> [] then (
    emit r (located mig_file errs) ~text:(fun () ->
        List.iter (print_finding ~file:mig_file) errs;
        Printf.eprintf "ERROR: Refusing to generate code: %s has errors (see above)\n" mig_file);
    abort r 1);
  {
    Codegen.Migration_chain.old_model =
      Model.Ir.of_spec ~imported_specs:lm.old_imports lm.plan.old_spec;
    new_model = Model.Ir.of_spec ~imported_specs:lm.new_imports lm.plan.new_spec;
    plan = lm.plan;
  }

let load_migrations r o model =
  match
    Codegen.Migration_chain.validate ~current:model (List.map (migration_hop r) o.migration_files)
  with
  | Ok migrations -> migrations
  | Error msg -> invalid_ir r o msg

(* Translation validation: [validator] proves the generated step equivalent to
   the spec, or the run ends *)
let run_validation r ~target
    (validator :
      ?imported_specs:(string * Ears.Ast.spec) list ->
      Ears.Ast.spec ->
      string ->
      (Validate.Equiv.summary, Validate.Equiv.failure) result) ((spec, imported_specs) : source)
    code =
  match validator ~imported_specs spec code with
  | Ok { Validate.Equiv.events_checked; branches_checked } ->
      say r "OK: translation validation proved %s step() equivalence (%d events, %d branches)"
        target events_checked branches_checked
  | Error failure ->
      Printf.eprintf "ERROR: translation validation failed: %s\n"
        (Validate.Equiv.string_of_failure failure);
      abort r 1

(* --- Modular TS output (--out-dir) --- *)

let validate_modular r files source =
  match List.assoc_opt "core.ts" files with
  | Some core_code -> run_validation r ~target:"ts" Validate.Equiv.validate_ts source core_code
  | None -> abort r 2

let generate_modular r o ~out_dir ~migrations ~source model =
  let files =
    match
      Codegen.Ts.generate_modular ~migrations ~use_number:o.ts_number ~use_camel:o.ts_camel model
    with
    | exception Invalid_argument msg -> cannot_generate r o msg
    | files -> files
  in
  let files =
    if o.with_tests then
      files
      @ [
          ( base_name o ^ ".prop.test.ts",
            Codegen.Prop_ts.generate ~core_module:"./index.js" ~use_number:o.ts_number
              ~use_camel:o.ts_camel model );
        ]
    else files
  in
  if o.validate then validate_modular r files source;
  if o.check then
    let all_ok =
      List.for_all
        (fun (name, expected) ->
          check_generated_file r ~path:(Filename.concat out_dir name) ~label:("ts modular " ^ name)
            ~expected)
        files
    in
    finish r (if all_ok then 0 else 1)
  else (
    ensure_dir out_dir;
    List.iter
      (fun (name, content) ->
        let path = Filename.concat out_dir name in
        write_file path content;
        say r "OK: generated %s (ts modular)" path)
      files;
    finish r 0)

(* --- Single-file output --- *)

let validate_single r o source code =
  let validator =
    match o.target with
    | "ts" -> Some Validate.Equiv.validate_ts
    | "rust" -> Some Validate.Equiv.validate_rust
    | "ocaml" -> Some Validate.Equiv.validate_ocaml
    | _ -> None
  in
  match validator with
  | None ->
      Printf.eprintf "ERROR: --validate is supported for --target ts, rust, or ocaml (got %S)\n"
        o.target;
      abort r 2
  | Some validator -> run_validation r ~target:o.target validator source code

(* The OCaml interface written next to an OCaml core *)
let mli_for o ~migrations model out_path =
  if o.target = "ocaml" && Filename.check_suffix out_path ".ml" then
    Some (Filename.remove_extension out_path ^ ".mli", Codegen.Ocaml.generate_mli ~migrations model)
  else None

(* The property tests written next to a core, with --with-tests *)
let prop_test_for o model out_path =
  if not o.with_tests then None
  else
    let stem = Filename.remove_extension out_path in
    let base = Filename.basename stem in
    match o.target with
    | "ts" ->
        let core_module = "./" ^ Filename.basename out_path in
        Some
          ( stem ^ ".prop.test.ts",
            Codegen.Prop_ts.generate ~core_module ~use_number:o.ts_number ~use_camel:o.ts_camel
              model )
    | "rust" -> Some (stem ^ "_prop_test.rs", Codegen.Prop_rust.generate ~core_crate:base model)
    | "ocaml" ->
        let ocaml_mod = String.capitalize_ascii base in
        Some (stem ^ "_prop_test.ml", Codegen.Prop_ocaml.generate ~core_module:ocaml_mod model)
    | _ -> None

let check_single r o ~out_path ~code ~mli ~prop_test =
  let main_ok =
    check_generated_file r ~path:out_path ~label:(o.target ^ " target") ~expected:code
  in
  let mli_ok =
    match mli with
    | Some (mli_path, mli) ->
        check_generated_file r ~path:mli_path ~label:"ocaml interface" ~expected:mli
    | None -> true
  in
  let test_ok =
    match prop_test with
    | Some (test_path, test_code) ->
        check_generated_file r ~path:test_path ~label:"property tests" ~expected:test_code
    | None -> true
  in
  finish r (if main_ok && mli_ok && test_ok then 0 else 1)

let write_single r o ~code ~mli ~prop_test =
  (match o.out_opt with
  | None -> print_string code
  | Some out_path ->
      write_file out_path code;
      say r "OK: generated %s (%s target)" out_path o.target;
      Option.iter
        (fun (mli_path, mli) ->
          write_file mli_path mli;
          say r "OK: generated %s (ocaml interface)" mli_path)
        (mli out_path);
      Option.iter
        (fun (test_path, test_code) ->
          write_file test_path test_code;
          say r "OK: generated %s (property tests)" test_path)
        (prop_test out_path));
  finish r 0

let generate_single r o ~migrations ~source model =
  (* [option_problem] has accepted the target *)
  let generate = Option.get (generator_for o ~migrations) in
  (* Specs reach here type-checked; a construct the target cannot express is
     reported rather than emitted. *)
  match generate model with
  | exception Invalid_argument msg -> cannot_generate r o msg
  | code ->
      if o.validate then validate_single r o source code;
      let mli = mli_for o ~migrations model and prop_test = prop_test_for o model in
      if o.check then
        (* [option_problem] requires -o or --out-dir with --check *)
        let out_path = Option.get o.out_opt in
        check_single r o ~out_path ~code ~mli:(mli out_path) ~prop_test:(prop_test out_path)
      else write_single r o ~code ~mli ~prop_test

let run_gen_spec o =
  match option_problem o with
  | Some message ->
      prerr_endline ("ERROR: " ^ message);
      1
  | None -> (
      let r = start_report o.output_format "gen" o.input_file in
      let model, source = model_of_spec r o in
      let migrations = load_migrations r o model in
      match o.out_dir_opt with
      | Some out_dir -> generate_modular r o ~out_dir ~migrations ~source model
      | None -> generate_single r o ~migrations ~source model)

let run_gen_system format input_file target out_opt ts_number ts_camel =
  if target <> "ts" && target <> "rust" then (
    Printf.eprintf
      "ERROR: system file codegen currently supports --target ts and --target rust (got %S)\n"
      target;
    1)
  else
    let r = start_report ~load_error:2 format "gen" input_file in
    let loaded = System.Load.load input_file in
    match loaded.loaded with
    | None ->
        List.iter
          (fun ({ file; finding } : Ears.Report.located) -> print_finding ~file finding)
          loaded.findings;
        1
    | Some loaded_sys -> (
        let checked, shape_findings = System.Check.check loaded_sys in
        match checked with
        | None ->
            List.iter (print_finding ~file:input_file) shape_findings;
            1
        | Some checked_sys ->
            let lint_res = System.Lint.lint checked_sys in
            let errs = Ears.Finding.errors (shape_findings @ lint_res.findings) in
            if errs <> [] then (
              List.iter (print_finding ~file:input_file) errs;
              Printf.eprintf "ERROR: Refusing to generate code: %s has errors (see above)\n"
                input_file;
              1)
            else
              let code =
                match target with
                | "rust" -> Codegen.System_rust.generate loaded_sys
                | _ ->
                    Codegen.System_ts.generate ~use_number:ts_number ~use_camel:ts_camel loaded_sys
              in
              (match out_opt with
              | None -> print_string code
              | Some out_path ->
                  write_file out_path code;
                  say r "OK: generated %s (system %s target)" out_path target);
              finish r 0)

let run_gen output_format input_file target out_opt out_dir_opt with_tests check validate
    migration_files ts_number ts_camel =
  if is_system_file input_file then
    run_gen_system output_format input_file target out_opt ts_number ts_camel
  else
    run_gen_spec
      {
        output_format;
        input_file;
        target;
        out_opt;
        out_dir_opt;
        with_tests;
        check;
        validate;
        migration_files;
        ts_number;
        ts_camel;
      }
