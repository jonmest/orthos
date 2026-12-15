(* Command-line arguments shared by more than one command group *)

open Cmdliner
open Report
open Lint_run

let format_arg =
  let doc =
    "Output format: $(b,text) (findings on stderr) or $(b,json) (one report document on stdout, \
     see the README)."
  in
  Arg.(
    value
    & opt (enum [ ("text", Text); ("json", Json) ]) Text
    & info [ "format" ] ~docv:"FORMAT" ~doc)

let non_negative_int =
  let parse s =
    match int_of_string_opt s with
    | Some n when n >= 0 -> Ok n
    | Some _ | None -> Error (`Msg (Printf.sprintf "expected a non-negative integer, got %S" s))
  in
  Arg.conv (parse, Format.pp_print_int)

let depth_arg =
  let doc =
    "Bounded model checking depth: search paths of up to $(docv) steps from the valid initial \
     states for invariant violations, forbidden emissions, overlaps, coverage gaps and unreachable \
     states. 0 turns it off."
  in
  Arg.(value & opt non_negative_int Smt.Bmc.default_depth & info [ "depth" ] ~docv:"N" ~doc)

(* Seconds on the command line, milliseconds for Z3 *)
let seconds =
  let parse s =
    match float_of_string_opt s with
    | Some x when x >= 0. && Float.is_finite x -> Ok (int_of_float (Float.round (x *. 1000.)))
    | Some _ | None ->
        Error (`Msg (Printf.sprintf "expected a non-negative number of seconds, got %S" s))
  in
  Arg.conv (parse, fun ppf ms -> Format.fprintf ppf "%g" (float_of_int ms /. 1000.))

let proof_time_arg =
  let per_rule =
    let doc =
      "Time per safety rule, in seconds, for unbounded proofs with Z3's Spacer engine: each \
       invariant or forbidden emission that is neither inductive nor violated within the depth is \
       proved for every reachable state, or refuted with a path of any length. 0 turns it off."
    in
    Arg.(
      value
      & opt seconds default_proof_time.per_rule_ms
      & info [ "proof-timeout" ] ~docv:"SECONDS" ~doc)
  in
  let bmc_budget =
    let doc =
      "Time for bounded model checking, in seconds; once it is spent, the search stops at the \
       deepest step it completed and reports that depth. 0 turns the budget off."
    in
    Arg.(
      value
      & opt seconds default_proof_time.bmc_budget_ms
      & info [ "bmc-budget" ] ~docv:"SECONDS" ~doc)
  in
  let budget =
    let doc =
      "Time for the unbounded proofs of all safety rules together, in seconds; once it is spent, \
       the remaining rules stay bounded, and one note lists them."
    in
    Arg.(
      value
      & opt seconds default_proof_time.budget_ms
      & info [ "proof-budget" ] ~docv:"SECONDS" ~doc)
  in
  Term.(
    const (fun bmc_budget_ms per_rule_ms budget_ms -> { bmc_budget_ms; per_rule_ms; budget_ms })
    $ bmc_budget $ per_rule $ budget)

let require_proof_arg =
  let doc =
    "Make every check that is only bounded (no path within the depth breaks it, but neither \
     induction nor Spacer proves it) an error, for CI."
  in
  Arg.(value & flag & info [ "require-proof" ] ~doc)

let spec_file_arg =
  let doc = "Path to the EARS specification file (.orthos)." in
  Arg.(required & pos 0 (some non_dir_file) None & info [] ~docv:"SPEC.orthos" ~doc)

let out_file_arg =
  let doc = "Write generated output to $(docv) instead of stdout." in
  Arg.(value & opt (some string) None & info [ "o"; "out" ] ~docv:"FILE" ~doc)
