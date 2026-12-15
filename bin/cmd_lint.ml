open Cli_util
open Report
open Load
open Lint_run
open Cmd_system

(* The strongest evidence lint has for the safety rules (or the
   obligations: [noun]): proved for every
   reachable state (inductively, with inferred lemmas, or by Spacer), only checked on bounded
   paths, or violated *)
let levels_summary noun (evidence : (string * Ears.Finding.level) list) =
  let with_level keep =
    List.filter_map (fun (name, level) -> keep level |> Option.map (fun x -> (name, x))) evidence
  in
  let proved = with_level (function Proved how -> Some how | Bounded _ | Violated -> None)
  and bounded = with_level (function Bounded k -> Some k | Proved _ | Violated -> None)
  and violated = with_level (function Violated -> Some () | Proved _ | Bounded _ -> None) in
  let ids rs = String.concat ", " (List.map fst rs) in
  let count rs = plural (List.length rs) noun in
  let by how' = List.filter (fun (_, how) -> how = how') proved in
  let inductive = by Ears.Finding.Inductive
  and others =
    List.filter
      (fun (_, rs) -> rs <> [])
      [ ("with inferred lemmas", by Strengthened); ("by Spacer", by Spacer) ]
  in
  let others_text = List.map (fun (how, rs) -> Printf.sprintf "%s %s" (ids rs) how) others in
  (match (inductive, others) with
    | [], [] -> []
    | rs, [] when bounded = [] && violated = [] -> [ count rs ^ " proved for all reachable states" ]
    | rs, [] -> [ Printf.sprintf "%s proved for all reachable states (%s)" (count rs) (ids rs) ]
    | [], _ ->
        [
          Printf.sprintf "%s proved for all reachable states (%s)" (count proved)
            (String.concat "; " others_text);
        ]
    | inductive, _ ->
        [
          Printf.sprintf "%s proved for all reachable states (%s)" (count proved)
            (String.concat "; " ((ids inductive ^ " inductively") :: others_text));
        ])
  @ (match bounded with
    | [] -> []
    | (_, k) :: _ as rs ->
        [
          Printf.sprintf "%s %s only (%s)" (count rs)
            (if k > 0 then Printf.sprintf "model-checked to depth %d" k
             else "checked one step from valid states")
            (ids rs);
        ])
  @ match violated with [] -> [] | rs -> [ Printf.sprintf "%s violated (%s)" (count rs) (ids rs) ]

(* "SUB-01 assuming refund's contract": the rules whose evidence holds
   only for implementations that meet the contracts *)
let assumptions_summary spec =
  match assumed_contracts spec with
  | [] -> []
  | assumed ->
      let by_contracts =
        List.fold_left
          (fun acc (id, fns) ->
            match List.assoc_opt fns acc with
            | Some ids -> (fns, ids @ [ id ]) :: List.remove_assoc fns acc
            | None -> acc @ [ (fns, [ id ]) ])
          [] assumed
      in
      List.map
        (fun (fns, ids) ->
          Printf.sprintf "%s assuming %s" (String.concat ", " ids) (Ears.Ast.contracts_phrase fns))
        by_contracts

let evidence_summary evidence =
  let about f =
    List.filter_map
      (fun (e : Ears.Finding.evidence) -> Option.map (fun n -> (n, e.level)) (f e.subject))
      evidence
  in
  levels_summary "safety rule"
    (about (function Rule id -> Some id | Obligation _ | Correlation _ -> None))
  @ levels_summary "obligation"
      (about (function Obligation r -> Some r | Rule _ | Correlation _ -> None))
  @ levels_summary "correlation"
      (about (function Correlation c -> Some c | Rule _ | Obligation _ -> None))

(* A definitions file is type-checked: it has no states for the solver *)
let lint_definitions r file (d : Ears.Ast.definitions) =
  ignore (check_definitions r file d);
  say r "OK: definitions file %s (%s, %s)" file
    (plural (List.length d.def_consts) "constant")
    (plural (List.length d.def_predicates) "predicate");
  0

let lint_file ~depth ~proof ~require_proof r file =
  if is_system_file file then lint_system ~depth ~proof ~require_proof r file
  else
    match parse_source r file with
    | Definitions d -> lint_definitions r file d
    | Spec _ -> (
        match lint_spec ~depth ~proof ~require_proof r file with
        | Error code -> code
        | Ok (spec, findings, evidence) ->
            let count what = function [] -> [] | fs -> [ plural (List.length fs) what ] in
            say r "OK: %s (%s)" spec.domain
              (String.concat "; "
                 (Printf.sprintf "%d rules verified consistent" (List.length spec.rules)
                  :: evidence_summary (Option.value evidence ~default:[])
                 @ assumptions_summary spec
                 @ count "warning" (Ears.Finding.warnings findings)
                 @ count "note" (Ears.Finding.notes findings)));
            0)

(* Append the counterexample paths lint found to [path]; failing to write them
   fails the run *)
let emit_scenarios_to r path status =
  let scs =
    List.filter_map
      (fun (loc : Ears.Report.located) -> Traces.Scenario.of_finding loc.finding)
      (List.rev r.found)
  in
  match scs with
  | [] ->
      say r "OK: no counterexample paths found, nothing appended to %s" path;
      status
  | _ :: _ -> (
      match Traces.Scenario.append_dedup ~path scs with
      | Ok n ->
          say r "OK: appended %d regression scenario(s) to %s" n path;
          status
      | Error msg ->
          Printf.eprintf "ERROR: cannot write scenarios to %s: %s\n" path msg;
          max status 1)

let run_lint format depth proof require_proof emit_scenarios file =
  let r = start_report format "lint" file in
  let status = lint_file ~depth ~proof ~require_proof r file in
  let status =
    match emit_scenarios with None -> status | Some path -> emit_scenarios_to r path status
  in
  finish r status
