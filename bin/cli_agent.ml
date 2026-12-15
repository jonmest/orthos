(* The review, agent and editor commands *)

open Cmdliner
open Cli_args

type requirement = Equivalent | Refines

(* --format for diff: a document (md, the default) for the behaviour diff,
   text for a --require check, json for both *)
type diff_format = Md | Text | Json

let diff_old_arg =
  Arg.(
    required
    & pos 0 (some non_dir_file) None
    & info [] ~docv:"OLD.orthos" ~doc:"The spec before the change.")

let diff_new_arg =
  Arg.(
    required
    & pos 1 (some non_dir_file) None
    & info [] ~docv:"NEW.orthos" ~doc:"The spec after the change.")

let diff_require =
  Arg.(
    value
    & opt (some (enum [ ("equivalent", Equivalent); ("refines", Refines) ])) None
    & info [ "require" ] ~docv:"RELATION"
        ~doc:"Check one relation instead: $(b,equivalent) or $(b,refines).")

let diff_format =
  Arg.(
    value
    & opt (some (enum [ ("md", Md); ("text", Text); ("json", Json) ])) None
    & info [ "format" ] ~docv:"FORMAT"
        ~doc:
          "$(b,md) (the diff as Markdown, the default without --require), $(b,text) (a --require \
           check's findings on stderr, its default) or $(b,json).")

let diff_allow_weakening =
  Arg.(
    value & flag
    & info [ "allow-weakening" ]
        ~doc:
          "Exit 0 even when the change weakens a safety rule: the weakening was reviewed and \
           accepted.")

let diff_emit_migration =
  Arg.(
    value
    & opt (some string) None
    & info [ "emit-migration" ] ~docv:"FILE.migrate"
        ~doc:
          "Draft a starter .migrate file for moving in-flight entities from OLD.orthos to \
           NEW.orthos.")

let diff_migration =
  Arg.(
    value
    & opt (some non_dir_file) None
    & info [ "migration" ] ~docv:"FILE.migrate"
        ~doc:"Include an In-flight entities section (M1-M7) checked against this migration file.")

let diff_state_map =
  Arg.(
    value
    & opt (some non_dir_file) None
    & info [ "map" ] ~docv:"FILE.equiv"
        ~doc:
          "With --require equivalent: the state map, an equivalence map file (`equivalence \
           Domain`, then migration clauses `[ID] Old -> New.` and `[ID] reverse New -> Old.` for \
           each state several old states merge into). Without it, every state and field maps to \
           itself.")

let diff_no_stutter =
  Arg.(
    value & flag
    & info [ "no-stutter" ]
        ~doc:
          "With --require refines: disallow stuttering transitions (every new transition must \
           match an old transition).")

let run_diff format depth proof allow_weakening emit_migration migration state_map no_stutter
    require old_spec new_spec out =
  let diff_only =
    [
      ("--allow-weakening", allow_weakening);
      ("--emit-migration", emit_migration <> None);
      ("--migration", migration <> None);
      ("-o", out <> None);
      ("--depth", depth <> Smt.Bmc.default_depth);
      ("--proof-timeout, --bmc-budget, --proof-budget", proof <> Lint_run.default_proof_time);
      ("--format md", format = Some Md);
    ]
  in
  let check_format = function Some Json -> Report.Json | Some (Md | Text) | None -> Report.Text in
  match require with
  | None ->
      Cli_util.run_unless_misused
        [
          Cli_util.only_with ~mode:"--require"
            [
              ("--format text", format = Some Text);
              ("--map", state_map <> None);
              ("--no-stutter", no_stutter);
            ];
        ]
        (fun () ->
          let format =
            match format with
            | Some Json -> Report.Document_json
            | Some (Md | Text) | None -> Markdown
          in
          Cmd_review.run_diff format depth proof allow_weakening emit_migration migration old_spec
            new_spec out)
  | Some Equivalent ->
      Cli_util.run_unless_misused
        [
          Cli_util.only_with ~mode:"the behaviour diff (without --require)" diff_only;
          Cli_util.only_with ~mode:"--require refines" [ ("--no-stutter", no_stutter) ];
        ]
        (fun () -> Cmd_equiv.run_equiv (check_format format) state_map old_spec new_spec)
  | Some Refines ->
      Cli_util.run_unless_misused
        [
          Cli_util.only_with ~mode:"the behaviour diff (without --require)" diff_only;
          Cli_util.only_with ~mode:"--require equivalent" [ ("--map", state_map <> None) ];
        ]
        (fun () -> Cmd_equiv.run_refine (check_format format) no_stutter old_spec new_spec)

let diff_cmd =
  let doc =
    "Compare two versions of a spec by behaviour, with Z3: interface changes, rules whose guard \
     got wider or narrower or whose effect changed, (state, event) cells handled differently, \
     safety rules weakened or strengthened, evidence levels and reachability, each with a concrete \
     witness. Exits 1 when the change weakens a safety rule, unless --allow-weakening; 2 when a \
     spec cannot be loaded. With $(b,--require equivalent), prove instead that the two specs \
     generate cores that behave the same on every state they can hold (the same declarations, \
     initial states, restorable records and step results, and no new runtime crash), or show a \
     witness where they differ: use it to certify a refactor. With $(b,--require refines), check \
     that NEW refines OLD (initial states, invariants, and every transition simulated, with \
     stuttering unless --no-stutter). A --require check exits 1 when it fails."
  in
  Cmd.v (Cmd.info "diff" ~doc)
    Term.(
      ret
        (const run_diff $ diff_format $ depth_arg $ proof_time_arg $ diff_allow_weakening
       $ diff_emit_migration $ diff_migration $ diff_state_map $ diff_no_stutter $ diff_require
       $ diff_old_arg $ diff_new_arg $ out_file_arg))

let mcp_cmd =
  let doc =
    "Serve Orthos as Model Context Protocol tools over stdio (lint, review, diff, equiv, \
     questions, check-locks, gen, verify, explain) for coding agents."
  in
  let info = Cmd.info "mcp" ~doc in
  Cmd.v info Term.(const Mcp_tools.serve $ const ())

let lsp_cmd =
  let doc =
    "Serve the Orthos language server over stdio (diagnostics, hover, go to definition, symbols, \
     code lens) for .orthos and .migrate files."
  in
  let serve () = Langserver.Server.serve Unix.stdin stdout in
  Cmd.v (Cmd.info "lsp" ~doc) Term.(const serve $ const ())

let cmds = [ diff_cmd; mcp_cmd; lsp_cmd ]
