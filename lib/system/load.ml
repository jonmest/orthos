open Ears

type t = {
  file : string;
  system : System_ast.t;
  members : (string * Ast.spec) list;
  definitions : (string * Ast.definitions) list;
}

type outcome = { loaded : t option; findings : Report.located list }

let located file findings = List.map (fun finding -> { Report.file; finding }) findings
let error ?line kind message = Finding.make ?line Error kind [] message

(* A definitions file a spec or the system imports, type-checked *)
let definitions_of path (d : Ast.definitions) =
  match Finding.errors (Typecheck.check_definitions d) with
  | [] -> Ok d
  | errs -> Error (located path errs)

(* A member spec, linked with the definitions files it imports, which are
   resolved next to it *)
let link_member path (spec : Ast.spec) =
  let dir = Filename.dirname path in
  let resolved =
    List.map
      (fun (imp : Ast.import_decl) ->
        let full = Filename.concat dir imp.import_path in
        if not (Sys.file_exists full) then
          Error
            (located path
               [
                 error ImportNotFound
                   (Printf.sprintf "import %S (resolved to %s) not found" imp.import_path full);
               ])
        else
          match Parse.source_of_file full with
          | Error e -> Error (located full [ error ~line:e.line SyntaxError e.message ])
          | Ok (Ast.Definitions d) ->
              Result.map (fun d -> Some (imp.import_alias, d)) (definitions_of full d)
          | Ok (Ast.Spec _) -> Ok None)
      spec.imports
  in
  match List.filter_map (function Error e -> Some e | Ok _ -> None) resolved with
  | [] ->
      let definitions = List.filter_map (function Ok d -> d | Error _ -> None) resolved in
      Ok (Link.spec ~definitions spec)
  | errs -> Error (List.concat errs)

(* An import of the system file: a member spec, type-checked on its own,
   or a definitions file *)
let import file (imp : Ast.import_decl) =
  let full = Filename.concat (Filename.dirname file) imp.import_path in
  if not (Sys.file_exists full) then
    Error
      (located file
         [
           error ImportNotFound
             (Printf.sprintf "import %S (resolved to %s) not found" imp.import_path full);
         ])
  else
    match Parse.source_of_file full with
    | Error e -> Error (located full [ error ~line:e.line SyntaxError e.message ])
    | Ok (Ast.Definitions d) ->
        Result.map (fun d -> `Definitions (imp.import_alias, d)) (definitions_of full d)
    | Ok (Ast.Spec spec) -> (
        match link_member full spec with
        | Error e -> Error e
        | Ok spec -> (
            if
              (* A member that imports specs as sub-machines is outside v1;
               the shape check reports it, so it is not type-checked here *)
              spec.imports <> []
            then Ok (`Member (imp.import_alias, spec))
            else
              match Finding.errors (Typecheck.check spec) with
              | [] -> Ok (`Member (imp.import_alias, spec))
              | errs -> Error (located full errs)))

let load ?text file =
  let parsed =
    match text with
    | Some src -> Ok (Parse.system_of_string src)
    | None -> ( try Ok (Parse.system_of_file file) with Sys_error reason -> Error reason)
  in
  match parsed with
  | Error reason -> { loaded = None; findings = located file [ error ImportNotFound reason ] }
  | Ok (Error e) ->
      { loaded = None; findings = located file [ error ~line:e.line SyntaxError e.message ] }
  | Ok (Ok system) -> (
      let imports = List.map (import file) system.imports in
      match List.concat_map (function Error e -> e | Ok _ -> []) imports with
      | [] ->
          let members =
            List.filter_map
              (function Ok (`Member m) -> Some m | Ok (`Definitions _) | Error _ -> None)
              imports
          and definitions =
            List.filter_map
              (function Ok (`Definitions d) -> Some d | Ok (`Member _) | Error _ -> None)
              imports
          in
          { loaded = Some { file; system; members; definitions }; findings = [] }
      | findings -> { loaded = None; findings })
