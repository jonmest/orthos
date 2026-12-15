(* The runtime commands: verifying, monitoring and mining production traces *)

open Cmdliner
open Cli_args
open Cli_util

let opt_spec_file_arg =
  let doc = "Path to the EARS specification file (.orthos)." in
  Arg.(value & pos 0 (some non_dir_file) None & info [] ~docv:"SPEC.orthos" ~doc)

let opt_migration_arg =
  let doc =
    "Verify a trace spanning a migration (.migrate), using #meta.version to mark the migration \
     step."
  in
  Arg.(value & opt (some non_dir_file) None & info [ "migration" ] ~docv:"FILE.migrate" ~doc)

let opt_trace_file_arg =
  let doc = "Path to an ITF JSON or JSONL execution trace." in
  Arg.(value & opt (some non_dir_file) None & info [ "trace" ] ~docv:"FILE" ~doc)

let batch_path_arg =
  let doc =
    "Verify a JSONL event export or a directory of .jsonl / .itf.json traces in batch (RUN-02, \
     TRACE-02)."
  in
  Arg.(value & opt (some file) None & info [ "batch" ] ~docv:"DIR_OR_JSONL" ~doc)

let max_wait_arg =
  let doc =
    "Real-clock deadline check (RUN-04): <ms> for all waiting states or <State>:<ms> for a \
     specific state. May be repeated."
  in
  Arg.(value & opt_all string [] & info [ "max-wait" ] ~docv:"[STATE:]MS" ~doc)

let now_ms_arg =
  let doc =
    "Current wall-clock timestamp in milliseconds for checking entities still in a waiting state \
     at the end of a trace (RUN-04)."
  in
  Arg.(value & opt (some int) None & info [ "now-ms" ] ~docv:"MS" ~doc)

let verify_cmd =
  let doc =
    "Replay an ITF JSON or JSONL execution trace (or a batch directory) and verify invariants, \
     transitions, outcomes, rules, commands, and deadlines. With $(b,--follow), watch a live JSONL \
     event stream instead (RUN-03): read it from stdin or --input FILE, track each entity's state, \
     and print an alert as soon as an observed outcome, rule, state, command or deadline diverges \
     from the spec."
  in
  let follow =
    Arg.(
      value & flag
      & info [ "follow"; "f" ]
          ~doc:"Watch a live JSONL event stream (stdin, or --input) instead of replaying a trace.")
  and input =
    Arg.(
      value
      & opt (some string) None
      & info [ "input"; "i" ] ~docv:"FILE"
          ~doc:"With --follow: the JSONL stream file (default: stdin).")
  in
  let run format spec migration batch max_wait now_ms trace follow input =
    let misuse =
      if follow then
        [
          only_with ~mode:"a replay (without --follow)"
            [
              ("--trace", trace <> None);
              ("--batch", batch <> None);
              ("--migration", migration <> None);
              ("--now-ms", now_ms <> None);
            ];
          (if spec = None then Some "--follow needs the SPEC.orthos the stream is checked against"
           else None);
        ]
      else [ only_with ~mode:"--follow" [ ("--input", input <> None) ] ]
    in
    run_unless_misused misuse (fun () ->
        match (follow, spec) with
        | true, Some spec -> Cmd_runtime.run_monitor format input max_wait spec
        | true, None | false, _ ->
            Cmd_runtime.run_verify format spec migration batch max_wait now_ms trace)
  in
  Cmd.v (Cmd.info "verify" ~doc)
    Term.(
      ret
        (const run $ format_arg $ opt_spec_file_arg $ opt_migration_arg $ batch_path_arg
       $ max_wait_arg $ now_ms_arg $ opt_trace_file_arg $ follow $ input))

let mine_cmd =
  let doc =
    "Mine a draft .orthos specification from production JSONL event/audit logs (MINE-01), or with \
     $(b,--against), compare a log with a spec (FIND-04): what production did that the spec \
     forbids, and what the spec allows that the log never exercised."
  in
  let domain_arg =
    Arg.(
      value
      & opt (some string) None
      & info [ "domain" ] ~docv:"NAME" ~doc:"Domain name for the mined spec.")
  and input_arg =
    Arg.(
      required
      & pos 0 (some non_dir_file) None
      & info [] ~docv:"TRACE.jsonl" ~doc:"Path to the JSONL event/audit log.")
  and against_arg =
    Arg.(
      value
      & opt (some non_dir_file) None
      & info [ "against" ] ~docv:"SPEC"
          ~doc:
            "Compare the log with this spec instead of drafting one. Exits 1 when production did \
             something the spec forbids.")
  in
  Cmd.v (Cmd.info "mine" ~doc)
    Term.(
      const Cmd_runtime.run_mine $ format_arg $ domain_arg $ out_file_arg $ against_arg $ input_arg)

let cmds = [ verify_cmd; mine_cmd ]
