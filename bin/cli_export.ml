(* orthos export: a spec as an artifact for another tool, chosen with --to *)

open Cmdliner
open Cli_args
open Cli_util

type target = Openapi | Asyncapi | Client_ts | Certificates

let doc =
  "Export a spec for another tool. $(b,openapi) and $(b,asyncapi): a behavioral contract with \
   x-orthos extensions (STD-01), as OpenAPI 3.1 or AsyncAPI 3.0 JSON. $(b,client-ts): a standalone \
   TypeScript module with the states, the events and which events each state may accept. \
   $(b,certificates): independently checkable SMT-LIB2 and/or Lean 4 proof certificates \
   (initiation, per-branch consecution and safety) with a certificate.json manifest, for every \
   proved safety rule, into the directory -o names; each SMT-LIB2 obligation is checked with z3 \
   unless --allow-unchecked."

let target =
  Arg.(
    required
    & opt
        (some
           (enum
              [
                ("openapi", Openapi);
                ("asyncapi", Asyncapi);
                ("client-ts", Client_ts);
                ("certificates", Certificates);
              ]))
        None
    & info [ "to" ] ~docv:"TARGET"
        ~doc:"$(b,openapi), $(b,asyncapi), $(b,client-ts) or $(b,certificates).")

let out =
  Arg.(
    value
    & opt (some string) None
    & info [ "o"; "out" ] ~docv:"PATH"
        ~doc:
          "Where to write: a file (default: stdout), or for --to certificates the directory of the \
           bundle (required).")

let format =
  Arg.(
    value
    & opt (some (enum [ ("text", Report.Text); ("json", Report.Json) ])) None
    & info [ "format" ] ~docv:"FORMAT"
        ~doc:
          "With --to certificates: how to report the bundle, $(b,text) (the default) or $(b,json).")

let check_with =
  Arg.(
    value
    & opt (some string) None
    & info [ "check-with" ] ~docv:"SOLVER"
        ~doc:
          "With --to certificates: the external SMT-LIB2 solver (z3, the default, or cvc5) that \
           checks every exported obligation.")

let allow_unchecked =
  Arg.(
    value & flag
    & info [ "allow-unchecked" ]
        ~doc:
          "With --to certificates: write the bundle without checking its obligations. The manifest \
           records them as not checked, and they do not count as verified.")

let proof_format =
  Arg.(
    value
    & opt (some (enum [ ("smt2", "smt2"); ("lean", "lean"); ("both", "both") ])) None
    & info [ "proof-format" ] ~docv:"FORMAT"
        ~doc:"With --to certificates: $(b,smt2) (the default), $(b,lean) or $(b,both).")

let run target out format check_with allow_unchecked proof_format depth proof spec =
  let certificates_only =
    only_with ~mode:"--to certificates"
      [
        ("--format", format <> None);
        ("--check-with", check_with <> None);
        ("--allow-unchecked", allow_unchecked);
        ("--proof-format", proof_format <> None);
        ("--depth", depth <> Smt.Bmc.default_depth);
        ("--proof-timeout, --bmc-budget, --proof-budget", proof <> Lint_run.default_proof_time);
      ]
  in
  let contract name = Cmd_doc.run_publish name out spec in
  match target with
  | Openapi -> run_unless_misused [ certificates_only ] (fun () -> contract "openapi")
  | Asyncapi -> run_unless_misused [ certificates_only ] (fun () -> contract "asyncapi")
  | Client_ts -> run_unless_misused [ certificates_only ] (fun () -> contract "client-ts")
  | Certificates -> (
      match out with
      | None -> `Error (true, "--to certificates needs -o DIR, the directory of the bundle")
      | Some dir ->
          `Ok
            (Cmd_certify.run_certify
               (Option.value format ~default:Report.Text)
               depth proof dir
               (Some (Option.value check_with ~default:"z3"))
               allow_unchecked
               (Option.value proof_format ~default:"smt2")
               spec))

let export_cmd =
  Cmd.v (Cmd.info "export" ~doc)
    Term.(
      ret
        (const run $ target $ out $ format $ check_with $ allow_unchecked $ proof_format $ depth_arg
       $ proof_time_arg $ spec_file_arg))

let cmds = [ export_cmd ]
