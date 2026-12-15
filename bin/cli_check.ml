(* The lint and proof commands: checking a spec, its questions, refinements and certificates *)

open Cmdliner
open Cli_args
open Cli_util

let emit_scenarios_arg =
  let doc =
    "Append any counterexample paths found during lint as deduplicated regression scenarios \
     (FLOW-02) to FILE."
  in
  Arg.(value & opt (some string) None & info [ "emit-scenarios" ] ~docv:"FILE.scenarios" ~doc)

let lint_cmd =
  let doc =
    "Parse an EARS spec and check static consistency with Z3. A system file (.system) is \
     type-checked against the shape conditions, and its invariants are proved for any number of \
     members on the generic product. With --require-proof, a rule that is only bounded \
     (model-checked to a depth, or one step from valid states) is an error rather than a note: the \
     run succeeds only when every safety rule is proved for all reachable states."
  in
  let info = Cmd.info "lint" ~doc in
  Cmd.v info
    Term.(
      const Cmd_lint.run_lint $ format_arg $ depth_arg $ proof_time_arg $ require_proof_arg
      $ emit_scenarios_arg $ spec_file_arg)

let lock_file_arg =
  let doc = "The lock file. Default: the spec's name with .lock.json, next to the spec." in
  Arg.(value & opt (some string) None & info [ "lock" ] ~docv:"FILE" ~doc)

let lock_cmd =
  let doc =
    "Lock rules: a human's decision that they may not be removed, weakened or changed in \
     behaviour. Writes the lock file (next to the spec by default) with the locked rule IDs and a \
     snapshot of the spec; adds to the rules already locked. Run it yourself, never from an agent: \
     it refuses to re-write a lock over violated rules unless --accept-changes. With --check, \
     checks the spec against its lock file instead, and writes nothing: every locked rule must \
     still exist, and must not be weakened or changed in behaviour (compared with Z3, so rewriting \
     a rule without changing what it means is fine, and strengthening a locked safety rule only \
     gives a note). Each violation is a locked-rule-violation error with a witness. The check \
     exits 1 on a violation, 2 when the lock file or a spec cannot be loaded."
  in
  let ids_arg =
    Arg.(value & pos_right 0 string [] & info [] ~docv:"RULE-ID" ~doc:"The rules to lock.")
  and all_safety =
    Arg.(
      value & flag
      & info [ "all-safety" ] ~doc:"Lock every invariant and forbidden emission of the spec.")
  and accept =
    Arg.(
      value & flag
      & info [ "accept-changes" ]
          ~doc:
            "Re-write the lock even though locked rules were removed, weakened or changed: a human \
             reviewed the change and accepts it. The lock then takes the spec as it is now.")
  and check =
    Arg.(
      value & flag
      & info [ "check" ]
          ~doc:
            "Check the spec against its lock file instead of writing it (safe for agents and CI).")
  and base =
    Arg.(
      value
      & opt (some string) None
      & info [ "base" ] ~docv:"REV"
          ~doc:
            "With --check: read the lock file from git revision $(docv) (for example origin/main) \
             instead of the working tree, so that a change to the lock file in the same change \
             cannot make the check pass.")
  and mig =
    Arg.(
      value
      & opt (some non_dir_file) None
      & info [ "migration" ] ~docv:"FILE.migrate"
          ~doc:
            "With --check: cross-reference migration findings against locked v2 rules and annotate \
             strengthened locked rules with M3 preservation evidence.")
  and format =
    Arg.(
      value
      & opt (some (enum [ ("text", Report.Text); ("json", Report.Json) ])) None
      & info [ "format" ] ~docv:"FORMAT"
          ~doc:
            "With --check: $(b,text) (findings on stderr, the default) or $(b,json) (one report \
             document on stdout).")
  in
  let run format depth proof ids all_safety accept check lock base mig spec =
    run_unless_misused
      [
        (if check then
           only_with ~mode:"a lock to write (without --check)"
             [ ("RULE-ID", ids <> []); ("--all-safety", all_safety); ("--accept-changes", accept) ]
         else
           only_with ~mode:"--check"
             [
               ("--base", base <> None); ("--migration", mig <> None); ("--format", format <> None);
             ]);
      ]
      (fun () ->
        if check then
          Cmd_locks.run_check_locks
            (Option.value format ~default:Report.Text)
            depth proof lock base mig spec
        else Cmd_locks.run_lock depth proof ids all_safety accept lock spec)
  in
  Cmd.v (Cmd.info "lock" ~doc)
    Term.(
      ret
        (const run $ format $ depth_arg $ proof_time_arg $ ids_arg $ all_safety $ accept $ check
       $ lock_file_arg $ base $ mig $ spec_file_arg))

let policy_cmd =
  let doc =
    "Check a product spec against a reusable compliance policy pack (STD-02) via lint, \
     information-flow labels, and formal refinement."
  in
  let policy_arg =
    Arg.(
      required
      & opt (some non_dir_file) None
      & info [ "policy"; "p" ] ~docv:"POLICY.orthos"
          ~doc:"Path to the base policy pack .orthos spec.")
  in
  let check_sub =
    Cmd.v (Cmd.info "check" ~doc)
      Term.(const Cmd_equiv.run_policy_check $ format_arg $ policy_arg $ spec_file_arg)
  in
  Cmd.group (Cmd.info "policy" ~doc) [ check_sub ]

let cmds = [ lint_cmd; policy_cmd; lock_cmd ]
