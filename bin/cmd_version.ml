open Cli_util
open Report
open Load

let run_freeze spec_file =
  let r = start_report ~load_error:2 Text "version freeze" spec_file in
  let spec, imports = load_checked_spec_and_imports r spec_file in
  let hash = spec_hash spec imports in
  let snapshot = Ears.Version_snapshot.path ~spec_file spec in
  let fail fmt =
    Printf.ksprintf
      (fun message ->
        say r "ERROR: %s" message;
        finish r 1)
      fmt
  in
  match if Sys.file_exists snapshot then Some (read_file snapshot) else None with
  | Some existing -> (
      match Ears.Version_snapshot.recorded_hash existing with
      | Some recorded when recorded = hash ->
          say r "OK: %s version %d is already frozen in %s (%s)" spec.domain spec.version snapshot
            hash;
          finish r 0
      | Some _ | None ->
          fail
            "%s already holds a different version %d of %s: the spec changed since it was frozen, \
             so bump `version N` in %s, then freeze again"
            snapshot spec.version spec.domain spec_file)
  | None -> (
      let dir = Filename.dirname snapshot in
      (* Each definitions file is frozen too, as a copy named by its content *)
      let freeze_definitions (imp : Ears.Ast.import_decl) =
        let path =
          if Filename.is_relative imp.import_path then
            Filename.concat (Filename.dirname spec_file) imp.import_path
          else imp.import_path
        in
        let source = read_file path in
        let copy = Ears.Version_snapshot.definitions_copy ~import_path:imp.import_path ~source in
        let target = Filename.concat dir copy in
        if not (Sys.file_exists target) then write_file target source;
        (imp.import_path, copy)
      in
      match
        if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
        let frozen_uses = List.map freeze_definitions spec.uses in
        write_file snapshot
          (Ears.Version_snapshot.render ~source:(read_file spec_file) spec ~hash ~frozen_uses)
      with
      | exception Sys_error message -> fail "cannot write the snapshot: %s" message
      | () ->
          (* The snapshot must load, imports included, to the same hash *)
          let frozen, frozen_imports = load_checked_spec_and_imports r snapshot in
          if spec_hash frozen frozen_imports <> hash then (
            Sys.remove snapshot;
            fail "the snapshot of %s does not reproduce its hash; nothing was frozen" spec_file)
          else (
            say r "OK: %s version %d frozen in %s (%s)" spec.domain spec.version snapshot hash;
            finish r 0))
