type t = { findings : Ears.Finding.finding list; evidence : Ears.Finding.evidence list option }

let syntax_error (e : Ears.Parse.error) =
  Ears.Finding.make ~line:e.line Error SyntaxError []
    (Printf.sprintf "%s (column %d)" e.message e.col)

let is_migration path = Filename.check_suffix path ".migrate"
let is_system path = Filename.check_suffix path ".system"

let read_file path =
  try Ok (In_channel.with_open_bin path In_channel.input_all) with Sys_error e -> Error e

type imported =
  | Machine of string * string * Ears.Ast.spec  (** alias, file, spec *)
  | Shared of string * Ears.Ast.definitions  (** alias, definitions file *)

(* An import that cannot be loaded is reported on its [import] line, and
   stops the run as it does in [orthos lint]: the rest of the findings would
   be about names the import should have declared. So does a definitions
   file with errors. *)
let load_imports ~path symbols (spec : Ears.Ast.spec) =
  let dir = Filename.dirname path in
  let line_of alias = Symbols.import_line symbols alias in
  let failure alias kind message =
    Error [ Ears.Finding.make ?line:(line_of alias) Error kind [] message ]
  in
  List.fold_left
    (fun acc (imp : Ears.Ast.import_decl) ->
      match acc with
      | Error _ -> acc
      | Ok loaded -> (
          let full = Filename.concat dir imp.import_path in
          match read_file full with
          | Error _ ->
              failure imp.import_alias ImportNotFound
                (Printf.sprintf "import %S (resolved to %s) not found" imp.import_path full)
          | Ok text -> (
              match Ears.Parse.source_of_string text with
              | Error e ->
                  failure imp.import_alias SyntaxError
                    (Printf.sprintf "imported file %s: line %d: %s" full e.line e.message)
              | Ok (Spec imported) -> Ok (Machine (imp.import_alias, full, imported) :: loaded)
              | Ok (Definitions d) -> (
                  match Ears.Finding.errors (Ears.Typecheck.check_definitions d) with
                  | [] -> Ok (Shared (imp.import_alias, d) :: loaded)
                  | (f : Ears.Finding.finding) :: _ ->
                      failure imp.import_alias f.kind
                        (Printf.sprintf "imported definitions %s:%s %s" full
                           (match f.line with Some l -> Printf.sprintf "%d:" l | None -> "")
                           f.message)))))
    (Ok []) spec.imports
  |> Result.map List.rev

let lint_spec ~path symbols spec =
  match load_imports ~path symbols spec with
  | Error findings -> { findings; evidence = None }
  | Ok loaded ->
      let definitions =
        List.filter_map (function Shared (alias, d) -> Some (alias, d) | Machine _ -> None) loaded
      in
      let imports =
        List.filter_map (function Machine (a, f, s) -> Some (a, f, s) | Shared _ -> None) loaded
      in
      let spec = Ears.Link.spec ~definitions spec in
      let imported_specs = List.map (fun (alias, _, s) -> (alias, s)) imports in
      let import_errors =
        List.concat_map
          (fun (alias, full, imported) ->
            Ears.Finding.errors (Lint.Z3_check.check_spec imported)
            |> List.map (fun (f : Ears.Finding.finding) ->
                Ears.Finding.make
                  ?line:(Symbols.import_line symbols alias)
                  Error f.kind []
                  (Printf.sprintf "imported spec %s: %s" full f.message)))
          imports
      in
      let { Lint.Z3_check.findings; evidence } = Lint.Z3_check.lint ~imported_specs spec in
      { findings = import_errors @ findings; evidence }

(* A system file: its own findings on their lines; a member spec's (which
   does not load or type-check) named by its file *)
let lint_system ~path text =
  let loaded = System.Load.load ~text path in
  let here ({ file; finding } : Ears.Report.located) =
    if file = path then finding
    else { finding with line = None; message = Printf.sprintf "%s: %s" file finding.message }
  in
  match loaded.loaded with
  | None -> { findings = List.map here loaded.findings; evidence = None }
  | Some loaded -> (
      match System.Check.check loaded with
      | None, findings -> { findings; evidence = None }
      | Some checked, findings ->
          let result = System.Lint.lint checked in
          { findings = findings @ result.findings; evidence = Some result.evidence })

let run ~path text =
  let symbols = Symbols.of_text text in
  try
    if is_migration path then
      (* a migration is checked against the two specs it names, which needs
         the files on disk: the editor reports only its syntax *)
      match Ears.Parse.migration_of_string text with
      | Ok _ -> { findings = []; evidence = None }
      | Error e -> { findings = [ syntax_error e ]; evidence = None }
    else if is_system path then lint_system ~path text
    else
      match Ears.Parse.source_of_string text with
      | Error e -> { findings = [ syntax_error e ]; evidence = None }
      | Ok (Spec spec) -> lint_spec ~path symbols spec
      | Ok (Definitions d) -> { findings = Ears.Typecheck.check_definitions d; evidence = None }
  with e ->
    {
      findings =
        [
          Ears.Finding.make Error Unknown []
            ("internal error while checking: " ^ Printexc.to_string e);
        ];
      evidence = None;
    }
