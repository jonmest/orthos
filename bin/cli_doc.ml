(* orthos doc: the documents about a spec, one per reader, chosen with --as *)

open Cmdliner
open Cli_args
open Cli_util

type reader = Stakeholder | Review | Assurance | Diagram

let doc =
  "Write a document about a spec, for one reader. $(b,stakeholder) (the default): Markdown and \
   Mermaid, the spec in plain terms. $(b,review): the review document of a spec or system: \
   findings, evidence levels, every rule with a solver-found example, the state x event table and \
   the lifecycle diagram. $(b,assurance): per rule, per pure function and per generated target, \
   where proof ends and testing or runtime checks begin. $(b,diagram): a self-contained \
   interactive browser diagram with pan, zoom, focus and SVG/PNG snapshots."

let reader =
  Arg.(
    value
    & opt
        (enum
           [
             ("stakeholder", Stakeholder);
             ("review", Review);
             ("assurance", Assurance);
             ("diagram", Diagram);
           ])
        Stakeholder
    & info [ "as" ] ~docv:"READER"
        ~doc:"The document: $(b,stakeholder), $(b,review), $(b,assurance) or $(b,diagram).")

let format =
  Arg.(
    value
    & opt (some (enum [ ("md", Report.Markdown); ("json", Report.Document_json) ])) None
    & info [ "format" ] ~docv:"FORMAT"
        ~doc:
          "With --as review or --as assurance: $(b,md) (Markdown, the default) or $(b,json) (the \
           same content as structured data).")

let migration =
  Arg.(
    value
    & opt (some non_dir_file) None
    & info [ "migration" ] ~docv:"FILE.migrate"
        ~doc:
          "With --as review: include a Migration section (clauses, evidence levels, host \
           assumptions).")

let questions =
  Arg.(
    value & flag
    & info [ "questions" ]
        ~doc:
          "With --as review: add the sections \"Questions for the author\" and \"Unstated \
           guarantees\" (as `orthos harden --only questions` shows them, with the answers recorded \
           next to the spec).")

let no_validate =
  Arg.(
    value & flag
    & info [ "no-validate" ]
        ~doc:"With --as assurance: skip SMT translation validation of the generated cores.")

let misuse reader ~format ~depth ~proof ~migration ~questions ~no_validate =
  let review = [ ("--migration", migration <> None); ("--questions", questions) ]
  and assurance = [ ("--no-validate", no_validate) ]
  and analysed =
    [
      ("--format", format <> None);
      ("--depth", depth <> Smt.Bmc.default_depth);
      ("--proof-timeout, --bmc-budget, --proof-budget", proof <> Lint_run.default_proof_time);
    ]
  in
  match reader with
  | Stakeholder | Diagram ->
      [
        only_with ~mode:"--as review" review;
        only_with ~mode:"--as assurance" assurance;
        only_with ~mode:"--as review or --as assurance" analysed;
      ]
  | Review -> [ only_with ~mode:"--as assurance" assurance ]
  | Assurance -> [ only_with ~mode:"--as review" review ]

let run reader format depth proof migration questions no_validate spec out =
  run_unless_misused (misuse reader ~format ~depth ~proof ~migration ~questions ~no_validate)
    (fun () ->
      let format = Option.value format ~default:Report.Markdown in
      match reader with
      | Stakeholder -> Cmd_doc.run_doc spec out
      | Diagram -> Cmd_doc.run_viz spec out
      | Review -> Cmd_review.run_review format depth proof migration questions spec out
      | Assurance -> Cmd_doc.run_report format depth proof no_validate spec out)

let doc_cmd =
  Cmd.v (Cmd.info "doc" ~doc)
    Term.(
      ret
        (const run $ reader $ format $ depth_arg $ proof_time_arg $ migration $ questions
       $ no_validate $ spec_file_arg $ out_file_arg))

let cmds = [ doc_cmd ]
