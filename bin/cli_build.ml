(* The generation commands: code, documents, tests, mutations and migrations *)

open Cmdliner
open Cli_args

let gen_input_arg =
  let doc = "Path to the spec (.orthos) or system file (.system)." in
  Arg.(required & pos 0 (some non_dir_file) None & info [] ~docv:"INPUT.{orthos,system}" ~doc)

let target_arg =
  let doc =
    "Target language/template for Sans-I/O codegen (ts, ts-sim, ts-test, ocaml, ocaml-test, rust, \
     rust-test)."
  in
  Arg.(value & opt string "ts" & info [ "target" ] ~docv:"LANG" ~doc)

let with_tests_arg =
  let doc =
    "When used with --target ts|rust|ocaml -o <file>, also emit property tests alongside the \
     generated core."
  in
  Arg.(value & flag & info [ "with-tests" ] ~doc)

let gen_migrations_arg =
  let doc =
    "Migration file (.migrate) to compile into frozen version types, migrateFromV<n>, and a \
     chaining restore. Repeat for multi-version chains."
  in
  Arg.(value & opt_all non_dir_file [] & info [ "migration" ] ~docv:"FILE.migrate" ~doc)

let gen_check_arg =
  let doc =
    "Regenerate in memory and compare against $(b,-o FILE) without writing. Exits 0 if identical, \
     1 if the file is missing, stale (spec hash mismatch), or hand-edited."
  in
  Arg.(value & flag & info [ "check" ] ~doc)

let gen_validate_arg =
  let doc =
    "Prove with Z3 that the generated step() function (ts, rust, or ocaml) is semantically \
     equivalent to the .orthos spec before writing output."
  in
  Arg.(value & flag & info [ "validate" ] ~doc)

let out_dir_arg =
  let doc =
    "With --target ts, emit a modular multi-file directory (types.ts, core.ts, codec.ts, index.ts) \
     instead of a single file."
  in
  Arg.(value & opt (some string) None & info [ "out-dir" ] ~docv:"DIR" ~doc)

let ts_number_arg =
  let doc =
    "With --target ts, compile Int to IEEE-754 safe integer `number` instead of `bigint` (opt-out; \
     weakens exact integer guarantees past 2^53 - 1)."
  in
  Arg.(value & flag & info [ "ts-number" ] ~doc)

let ts_camel_case_arg =
  let doc =
    "With --target ts (and ts-sim/ts-test), name TS fields and parameters in lowerCamelCase \
     instead of the spec's snake_case. The persisted wire format keeps the spec's names."
  in
  Arg.(value & flag & info [ "ts-camel-case" ] ~doc)

let gen_cmd =
  let doc = "Compile a verified EARS spec into a locked Sans-I/O core." in
  let info = Cmd.info "gen" ~doc in
  Cmd.v info
    Term.(
      const Cmd_gen.run_gen $ format_arg $ gen_input_arg $ target_arg $ out_file_arg $ out_dir_arg
      $ with_tests_arg $ gen_check_arg $ gen_validate_arg $ gen_migrations_arg $ ts_number_arg
      $ ts_camel_case_arg)

let freeze_cmd =
  let doc =
    "Freeze the spec's current version: write a hash-checked copy to versions/NAME@N.orthos next \
     to the spec (N is its $(b,version)), for migration files to name as the version they migrate \
     from. Commit the snapshot. Refuses when that version is already frozen with another hash: the \
     spec changed without a version bump."
  in
  Cmd.v (Cmd.info "freeze" ~doc) Term.(const Cmd_version.run_freeze $ spec_file_arg)

let version_cmd =
  let doc = "Manage the versions of a spec." in
  Cmd.group (Cmd.info "version" ~doc) [ freeze_cmd ]

let migration_file_arg =
  Arg.(
    required & pos 0 (some file) None & info [] ~docv:"MIGRATION.migrate" ~doc:"The migration file.")

let migrate_check_cmd =
  let doc =
    "Check a migration file against the frozen old version and the new spec it names: static \
     findings (unknown names, type errors, missing and undropped fields, terminal states \
     reopened), then, with Z3, that every entity the old version can produce is mapped (totality), \
     that clauses do not overlap or die, and that each clause preserves every invariant of the new \
     spec in its target. Each check is a safety property of the old version and reports lint's \
     evidence: proved (inductive, or by Spacer), violated (with a path of the old spec), or \
     bounded by the depth. Exits 1 on an error finding, 2 when a file cannot be loaded."
  in
  let system_arg =
    let doc =
      "A system file that imports the migration's new version: also check that the migration keeps \
       the system's invariants (of one member and of two, and the parent links) for the stored \
       members, on the paths of the system with the old version."
    in
    Arg.(value & opt (some file) None & info [ "system" ] ~docv:"SYSTEM.system" ~doc)
  in
  Cmd.v (Cmd.info "check" ~doc)
    Term.(
      const Cmd_migrate.run_migrate_check
      $ format_arg $ depth_arg $ proof_time_arg $ require_proof_arg $ system_arg
      $ migration_file_arg)

let migrate_cmd =
  let doc = "Check migrations of persisted entities between versions of a spec." in
  Cmd.group (Cmd.info "migrate" ~doc) [ migrate_check_cmd ]

let test_cmd =
  let doc =
    "Run spec-level Given/When/Then scenarios (BEH-03) against SPEC.orthos. Exits 0 if all pass, 1 \
     on scenario failure, 2 on parse/load error."
  in
  let scenario_arg =
    Arg.(
      required
      & pos 1 (some non_dir_file) None
      & info [] ~docv:"FILE.scenarios" ~doc:"Scenario file.")
  in
  Cmd.v (Cmd.info "test" ~doc)
    Term.(const Cmd_harden.run_test $ format_arg $ spec_file_arg $ scenario_arg)

let cmds = [ gen_cmd; test_cmd; version_cmd; migrate_cmd ]
