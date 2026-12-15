(* orthos harden: how well a spec is pinned down. The worklist by default;
   one of its parts, with that part's own flags, with --only *)

open Cmdliner
open Cli_args
open Cli_util

type part = Questions | Mutants | Simplify

let doc =
  "Show how well a spec is pinned down, as one worklist (ADV-01, FIND-06): the rules to add \
   (unstated guarantees, each with the surviving mutants it kills), the survivors no rule kills, \
   the surprising answers to the questions and the proved simplifications, with the mutation score \
   once every suggested rule is added. With $(b,--only), run one part with its own flags. \
   $(b,questions): a finite checklist of yes/no questions from the spec's structure (after a \
   terminal or marked state, can a command be emitted or a state entered? can a command be emitted \
   twice? can a state be entered again, or reached from another? can a field go down?), each \
   answered with a shortest path or a proof, the surprising ones first, then the unstated \
   guarantees as invariants ready to paste; answers confirmed as intended (--accept) are not asked \
   again while they hold. $(b,mutants): mutation testing (BEH-07) of the event rules, each \
   survivor with the path on which it behaves differently from the spec (FIND-01). $(b,simplify): \
   proved simplifications (SIMPLIFY-01): redundant guard conjuncts, shared transitions, rule \
   merges and indistinguishable states, applied with --apply-safe."

let only =
  Arg.(
    value
    & opt
        (some (enum [ ("questions", Questions); ("mutants", Mutants); ("simplify", Simplify) ]))
        None
    & info [ "only" ] ~docv:"PART"
        ~doc:"Run one part: $(b,questions), $(b,mutants) or $(b,simplify).")

let max_mutants =
  Arg.(
    value
    & opt (some int) None
    & info [ "max-mutants" ] ~docv:"N"
        ~doc:"Maximum mutants to test (30 for the worklist, 60 with --only mutants).")

let scenarios =
  Arg.(
    value
    & opt (some string) None
    & info [ "scenarios" ] ~docv:"FILE.scenarios"
        ~doc:
          "Scenarios (BEH-03) that kill mutants alongside lint. With --capture it may not exist \
           yet.")

let strict =
  Arg.(value & flag & info [ "strict" ] ~doc:"With --only mutants: exit 1 if any mutant survives.")

let capture =
  Arg.(
    value & flag
    & info [ "capture" ]
        ~doc:
          "With --only mutants: append to the --scenarios file a scenario per surviving mutant \
           that pins the spec's step on the path where the two differ, answering its question with \
           \"the spec is right\".")

let all =
  Arg.(
    value & flag
    & info [ "all" ]
        ~doc:
          "With --only questions: show every question (recorded ones too), every guarantee, and \
           the questions the spec decides.")

let after =
  Arg.(
    value & opt_all string []
    & info [ "after" ] ~docv:"STATE"
        ~doc:
          "With --only questions: also ask what can happen after $(docv), as after a terminal \
           state (repeatable). The answers file can list such states under `marked`.")

let accept =
  Arg.(
    value & opt_all string []
    & info [ "accept" ] ~docv:"KEY"
        ~doc:
          "With --only questions: record the current answer to the question with this key as \
           intended, in the answers file (repeatable); it is not shown again while the answer \
           stays the same.")

let answers =
  Arg.(
    value
    & opt (some string) None
    & info [ "answers" ] ~docv:"FILE"
        ~doc:
          "With --only questions: the answers file. Default: the spec's name with .questions.json, \
           next to the spec.")

let log =
  Arg.(
    value
    & opt (some non_dir_file) None
    & info [ "log" ] ~docv:"LOG.jsonl"
        ~doc:
          "With --only questions: a production log (as for $(b,verify --batch)): the facts that \
           held in every state it shows become guarantee candidates too, shown only if the spec \
           proves them.")

let apply_safe =
  Arg.(
    value & flag
    & info [ "apply-safe" ]
        ~doc:"With --only simplify: apply proved identity-map simplifications (§4–§6) in place.")

let bump =
  Arg.(
    value & flag
    & info [ "bump" ]
        ~doc:
          "With --only simplify: increment the spec version when applying simplifications to a \
           frozen spec.")

(* The flags each part owns; the others refuse them *)
type flags = {
  max_mutants : int option;
  scenarios : string option;
  strict : bool;
  capture : bool;
  all : bool;
  after : string list;
  accept : string list;
  answers : string option;
  log : string option;
  apply_safe : bool;
  bump : bool;
  depth : int;
  proof : Lint_run.proof_time;
}

let flags max_mutants scenarios strict capture all after accept answers log apply_safe bump depth
    proof =
  {
    max_mutants;
    scenarios;
    strict;
    capture;
    all;
    after;
    accept;
    answers;
    log;
    apply_safe;
    bump;
    depth;
    proof;
  }

let misuse part f =
  let mutants = [ ("--strict", f.strict); ("--capture", f.capture) ]
  and questions =
    [
      ("--all", f.all);
      ("--after", f.after <> []);
      ("--accept", f.accept <> []);
      ("--answers", f.answers <> None);
      ("--log", f.log <> None);
      ("--proof-timeout, --bmc-budget, --proof-budget", f.proof <> Lint_run.default_proof_time);
    ]
  and simplify = [ ("--apply-safe", f.apply_safe); ("--bump", f.bump) ]
  and mutation = [ ("--max-mutants", f.max_mutants <> None); ("--scenarios", f.scenarios <> None) ]
  and depth = [ ("--depth", f.depth <> Smt.Bmc.default_depth) ] in
  let refuse mode flags = only_with ~mode flags in
  match part with
  | None ->
      [
        refuse "--only mutants" mutants;
        refuse "--only questions" questions;
        refuse "--only simplify" simplify;
      ]
  | Some Questions ->
      [
        refuse "--only mutants" mutants;
        refuse "--only simplify" simplify;
        refuse "the worklist or --only mutants" mutation;
      ]
  | Some Mutants -> [ refuse "--only questions" questions; refuse "--only simplify" simplify ]
  | Some Simplify ->
      [
        refuse "--only mutants" mutants;
        refuse "--only questions" questions;
        refuse "the worklist or --only mutants" mutation;
        refuse "the worklist, --only questions or --only mutants" depth;
      ]

let run format part f spec =
  run_unless_misused (misuse part f) (fun () ->
      match part with
      | None ->
          Cmd_harden.run_harden format f.depth
            (Option.value f.max_mutants ~default:30)
            f.scenarios spec
      | Some Questions ->
          Cmd_questions.run_questions format f.depth f.proof f.all f.after f.accept f.answers f.log
            spec
      | Some Mutants ->
          Cmd_harden.run_mutate format f.depth
            (Option.value f.max_mutants ~default:60)
            f.strict f.scenarios f.capture spec
      | Some Simplify -> Cmd_harden.run_simplify format f.apply_safe f.bump spec)

let harden_cmd =
  let flags =
    Term.(
      const flags $ max_mutants $ scenarios $ strict $ capture $ all $ after $ accept $ answers
      $ log $ apply_safe $ bump $ depth_arg $ proof_time_arg)
  in
  Cmd.v (Cmd.info "harden" ~doc) Term.(ret (const run $ format_arg $ only $ flags $ spec_file_arg))

let cmds = [ harden_cmd ]
