(* Frozen versions of a spec: a header recording the hash, then the text *)

let path ~spec_file (spec : Ast.spec) =
  Filename.concat
    (Filename.concat (Filename.dirname spec_file) "versions")
    (Printf.sprintf "%s@%d.orthos"
       (Filename.remove_extension (Filename.basename spec_file))
       spec.version)

let hash_label = "// hash: "

let header (spec : Ast.spec) ~hash =
  String.concat "\n"
    [
      Printf.sprintf "// Frozen by `orthos version freeze`: %s version %d." spec.domain spec.version;
      "// Do not edit: migrations from this version check that it has this hash.";
      hash_label ^ hash;
      "";
    ]

(* The position of the first [sub] in [s] *)
let find s sub =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then None else if String.sub s i n = sub then Some i else go (i + 1)
  in
  go 0

(* An import path as seen from [versions/]: one directory deeper *)
let from_versions path =
  if Filename.is_relative path then
    let path =
      if String.starts_with ~prefix:"./" path then String.sub path 2 (String.length path - 2)
      else path
    in
    "../" ^ path
  else path

(* The frozen copy of a definitions file: named by its content, so that a
   snapshot keeps the definitions it was frozen with when the shared file
   changes, and two snapshots frozen with the same definitions share one copy *)
let definitions_copy ~import_path ~source =
  Printf.sprintf "%s@%s.orthos"
    (Filename.remove_extension (Filename.basename import_path))
    (String.sub (Digest.to_hex (Digest.string source)) 0 12)

let render ~source (spec : Ast.spec) ~hash ~frozen_uses =
  let replacements =
    List.map
      (fun (imp : Ast.import_decl) -> (imp.import_path, from_versions imp.import_path))
      spec.imports
    @ List.map
        (fun (imp : Ast.import_decl) ->
          match List.assoc_opt imp.import_path frozen_uses with
          | Some copy -> (imp.import_path, "./" ^ copy)
          | None -> (imp.import_path, from_versions imp.import_path))
        spec.uses
  in
  let rewrite line =
    if String.starts_with ~prefix:"import" (String.trim line) then
      List.fold_left
        (fun line (old_path, new_path) ->
          let quoted = Printf.sprintf "%S" old_path in
          match find line quoted with
          | Some i ->
              String.sub line 0 i ^ Printf.sprintf "%S" new_path
              ^ String.sub line
                  (i + String.length quoted)
                  (String.length line - i - String.length quoted)
          | None -> line)
        line replacements
    else line
  in
  header spec ~hash ^ String.concat "\n" (List.map rewrite (String.split_on_char '\n' source))

(* Read from the header: the comment lines the snapshot starts with *)
let recorded_hash source =
  let rec go = function
    | line :: rest when String.starts_with ~prefix:"//" line ->
        if String.starts_with ~prefix:hash_label line then
          let n = String.length hash_label in
          Some (String.trim (String.sub line n (String.length line - n)))
        else go rest
    | _ :: _ | [] -> None
  in
  go (String.split_on_char '\n' source)

let verify ~source ~hash =
  match recorded_hash source with
  | None ->
      [
        Finding.make Error MigrationVersionMismatch []
          "the old spec is not a frozen snapshot: freeze it with `orthos version freeze` and \
           migrate from the file it writes";
      ]
  | Some recorded when recorded <> hash ->
      [
        Finding.make Error MigrationVersionMismatch []
          (Printf.sprintf
             "the snapshot was edited after it was frozen: it records %s, but its text hashes to %s"
             recorded hash);
      ]
  | Some _ -> []
