open Cli_util
open Report

let is_system_file file = Filename.check_suffix file ".system"

(* A file that does not parse ends the run: nothing downstream can use it.
   A system file is not a spec: the commands that take one say so *)
let parse_source r path =
  if is_system_file path then (
    let message =
      Printf.sprintf
        "this is a system file, not a spec: `orthos %s` takes a spec; a system file is checked \
         with `orthos lint`, reviewed with `orthos doc --as review`, compared with `orthos diff`, \
         locked with `orthos lock` and generated with `orthos gen`"
        r.command
    in
    emit r
      (located path [ Ears.Finding.make ~line:1 Error SyntaxError [] message ])
      ~text:(fun () -> Printf.eprintf "%s:1:1: %s\n" path message);
    abort r r.load_error);
  match Ears.Parse.source_of_file path with
  | Ok source -> source
  | Error e ->
      emit r
        (located path [ Ears.Finding.make ~line:e.line Error SyntaxError [] e.message ])
        ~text:(fun () -> prerr_endline (Ears.Parse.string_of_error ~file:path e));
      abort r r.load_error

(* A definitions file with errors ends the run: the specs that import it
   would report its mistakes as theirs *)
let check_definitions r path definitions =
  match Ears.Finding.errors (Ears.Typecheck.check_definitions definitions) with
  | [] -> definitions
  | errs ->
      emit r (located path errs) ~text:(fun () ->
          List.iter (print_finding ~file:path) errs;
          Printf.eprintf "%s: %s\n" path (plural (List.length errs) "error"));
      abort r r.load_error

(* The file an import names, which must exist *)
let import_file r base_file (imp : Ears.Ast.import_decl) =
  let full_path = Filename.concat (Filename.dirname base_file) imp.import_path in
  if not (Sys.file_exists full_path) then (
    let message = Printf.sprintf "%S (resolved to %s) not found" imp.import_path full_path in
    emit r
      (located base_file [ Ears.Finding.make Error ImportNotFound [] ("import " ^ message) ])
      ~text:(fun () -> Printf.eprintf "ERROR: Import error: %s\n" message);
    abort r r.load_error)
  else full_path

(* The spec linked with the definitions files it imports (each checked):
   their constants and predicates become the spec's, qualified *)
let link_definitions r base_file (spec : Ears.Ast.spec) =
  let definitions =
    List.filter_map
      (fun (imp : Ears.Ast.import_decl) ->
        let path = import_file r base_file imp in
        match parse_source r path with
        | Definitions d -> Some (imp.import_alias, check_definitions r path d)
        | Spec _ -> None)
      spec.imports
  in
  Ears.Link.spec ~definitions spec

(* A spec file, linked with the definitions files it imports. A
   definitions file where a spec is expected ends the run. *)
let parse_file r path =
  match parse_source r path with
  | Spec spec -> link_definitions r path spec
  | Definitions _ ->
      let message =
        "this is a definitions file, not a spec: import it from a spec (import \"...\" as name) \
         and use its names as name::..., or lint it with `orthos lint`"
      in
      emit r
        (located path [ Ears.Finding.make ~line:1 Error SyntaxError [] message ])
        ~text:(fun () -> Printf.eprintf "%s:1:1: %s\n" path message);
      abort r r.load_error

(* Parse each spec imported as a sub-machine, keyed by its alias, with its
   resolved path. The spec is linked: its imports are sub-machines. *)
let parse_imports r base_file (spec : Ears.Ast.spec) =
  List.map
    (fun (imp : Ears.Ast.import_decl) ->
      let full_path = import_file r base_file imp in
      (imp.import_alias, full_path, parse_file r full_path))
    spec.imports

(* The specs [spec] imports, keyed by alias *)
let imported_specs r base_file spec =
  List.map (fun (alias, _, s) -> (alias, s)) (parse_imports r base_file spec)

(* Each imported spec is checked on its own; its findings are returned
   alongside the parsed imports so callers can report them with the rest. *)
let load_imports r base_file spec =
  let imports = parse_imports r base_file spec in
  ( List.map (fun (alias, _, s) -> (alias, s)) imports,
    List.map (fun (_, path, s) -> (path, Lint.Z3_check.check_spec s)) imports )

(* Commands that do not run Z3 still refuse a spec with type errors: their
   output would refer to names that do not exist. Returns the spec and the
   specs it imports, by alias. *)
let load_checked_spec_and_imports r file =
  let spec = parse_file r file in
  let imported_specs = imported_specs r file spec in
  let errs = Ears.Finding.errors (Ears.Typecheck.check ~imported_specs spec) in
  if errs <> [] then (
    emit r (located file errs) ~text:(fun () ->
        List.iter (print_finding ~file) errs;
        Printf.eprintf "%s: %s\n" file (plural (List.length errs) "error"));
    abort r r.load_error);
  (spec, imported_specs)

let load_checked_spec r file = fst (load_checked_spec_and_imports r file)

(* The spec's hash, which covers the states of the specs it imports *)
let spec_hash (spec : Ears.Ast.spec) imported_specs =
  Ears.Spec_hash.hash
    ~imported_states:
      (List.map (fun (alias, (s : Ears.Ast.spec)) -> (alias, s.states)) imported_specs)
    spec

type loaded_migration = {
  from_file : string;
  to_file : string;
  old_imports : (string * Ears.Ast.spec) list;
  new_imports : (string * Ears.Ast.spec) list;
  plan : Ears.Migration_plan.t;
  static : Ears.Finding.finding list;
}

let load_migration r migration_file =
  let m =
    match Ears.Parse.migration_of_file migration_file with
    | Ok m -> m
    | Error e ->
        emit r
          (located migration_file [ Ears.Finding.make ~line:e.line Error SyntaxError [] e.message ])
          ~text:(fun () -> prerr_endline (Ears.Parse.string_of_error ~file:migration_file e));
        abort r r.load_error
  in
  let beside path = Filename.concat (Filename.dirname migration_file) path in
  let from_file = beside m.from_path and to_file = beside m.to_path in
  List.iter
    (fun path ->
      if not (Sys.file_exists path) then (
        let message = Printf.sprintf "the migration names %s, which does not exist" path in
        emit r
          (located migration_file [ Ears.Finding.make Error ImportNotFound [] message ])
          ~text:(fun () -> Printf.eprintf "ERROR: %s\n" message);
        abort r r.load_error))
    [ from_file; to_file ];
  let old_spec, old_imports = load_checked_spec_and_imports r from_file in
  let new_spec, new_imports = load_checked_spec_and_imports r to_file in
  let snapshot =
    Ears.Version_snapshot.verify ~source:(read_file from_file)
      ~hash:(spec_hash old_spec old_imports)
  in
  let plan, static = Ears.Migration_plan.resolve ~old_imports ~old_spec ~new_spec m in
  { from_file; to_file; old_imports; new_imports; plan; static = snapshot @ static }

let print_located (located : Ears.Report.located list) () =
  List.iter (fun ({ file; finding } : Ears.Report.located) -> print_finding ~file finding) located

let load_system r file =
  let outcome = System.Load.load file in
  emit r outcome.findings ~text:(print_located outcome.findings);
  match outcome.loaded with Some loaded -> loaded | None -> abort r 2

let load_checked_system r file =
  match System.Check.check (load_system r file) with
  | Some checked, _ -> checked
  | None, findings ->
      let located = List.map (fun finding -> { Ears.Report.file; finding }) findings in
      emit r located ~text:(print_located located);
      abort r 2
