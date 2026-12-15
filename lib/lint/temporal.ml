open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

type result = { findings : finding list; evidence : evidence list }

let line_of (spec : spec) id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) spec.rules

(* --- Reading a path --- *)

let status_of (w : witness) =
  match List.assoc_opt state_field w with
  | Some (State s) -> Some s
  | Some (Int _ | Bool _ | String _ | Enum _ | Set _ | Map _ | Opaque _) | None -> None

(* What each step of the path did, as temporal rules name it *)
let occurrences (path : counterexample) =
  let rec go pre = function
    | [] -> []
    | (step : step) :: rest ->
        let did =
          match step.outcome with
          | Transitioned _ ->
              (match (status_of pre, status_of step.state) with
                | Some a, Some b when a <> b -> [ Enters b ]
                | Some _, Some _ | Some _, None | None, _ -> [])
              @ (Accepts step.event :: List.map (fun (c : emitted) -> Emits c.command) step.commands)
          | Rejected _ | Ignored _ | Unhandled -> []
        in
        did :: go step.state rest
  in
  go path.initial path.steps

(* "enters S", "accepts E", "emits C", joined with "and" *)
let does occs =
  String.concat " and "
    (List.map
       (function
         | Enters s -> "enters " ^ s | Accepts e -> "accepts " ^ e | Emits c -> "emits " ^ c)
       occs)

let matching wanted did = List.filter (fun o -> List.mem o wanted) did

(* The rule that fired in the path's last step, and what the step did of
   [wanted] *)
let last_step path wanted =
  match (List.rev path.steps, List.rev (occurrences path)) with
  | { outcome = Transitioned rule; _ } :: _, did :: _ -> (rule, matching wanted did)
  | { outcome = Rejected _ | Ignored _ | Unhandled; _ } :: _, _ | [], _ | _ :: _, [] ->
      invalid_arg "Temporal.last_step: a path violating a temporal rule ends in a transition"

(* Where the trigger first occurred: in the initial state, or in a step
   (1-based) *)
let first_trigger path after =
  let initial =
    List.filter_map
      (function
        | Enters s when status_of path.initial = Some s -> Some (Enters s)
        | Enters _ | Accepts _ | Emits _ -> None)
      after
  in
  match initial with
  | _ :: _ -> Printf.sprintf "%s, in the initial state" (doing initial)
  | [] ->
      let rec find i = function
        | [] -> doing after
        | did :: rest -> (
            match matching after did with
            | [] -> find (i + 1) rest
            | found -> Printf.sprintf "%s, in step %d" (doing found) i)
      in
      find 1 (occurrences path)

let violation (spec : spec) id pattern ~deeper path =
  let found = if deeper then "; found by Spacer, longer than the bounded search" else "" in
  let message, rule =
    match pattern with
    | Absence { after; never; until } ->
        let rule, did = last_step path never in
        let scope =
          match until with
          | [] -> ""
          | _ -> Printf.sprintf " until %s" (string_of_occurrences ~verb:false until)
        in
        ( Printf.sprintf
            "%s %s after %s, which %s forbids%s (counterexample below%s); narrow the guard of %s \
             so that it cannot do that after %s"
            rule (does did) (first_trigger path after) id scope found rule (doing after),
          rule )
    | Precedence { occurs; only_after } ->
        let rule, did = last_step path occurs in
        ( Printf.sprintf
            "%s %s without %s before it, which %s requires (counterexample below%s); narrow the \
             guard of %s so that it fires only after %s"
            rule (does did) (doing only_after) id found rule (doing only_after),
          rule )
  in
  make ?line:(line_of spec id) ~counterexample:path Error TemporalViolation [ id; rule ] message

let check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms (spec : spec) =
  match temporal_rules spec with
  | [] -> { findings = []; evidence = [] }
  | rules ->
      let sym = Symbolic.create ~imported_specs ~temporal:true spec in
      let ts = Ts.create sym in
      let verdicts =
        Safety.settle ts ~depth ~timeout_ms:proof_timeout_ms ~budget:(Safety.budget budget_ms)
          ~candidates:(Lemmas.candidates ~templates:true ts ~monitors:(List.map fst rules))
          ~read:(fun _ _ _ -> ())
          (List.map (fun (id, _) -> (id, Chc.Bad_step (fun st e -> Ts.violates ts st e id))) rules)
      in
      let findings =
        List.filter_map
          (fun (id, (verdict : unit Safety.verdict)) ->
            match verdict with
            | Proved _ -> None
            | Violated { path; deeper; _ } ->
                Some (violation spec id (List.assoc id rules) ~deeper path)
            | Bounded reason ->
                if proof_timeout_ms <= 0 then None
                else
                  Some
                    (make ?line:(line_of spec id) Note Unknown [ id ]
                       (Printf.sprintf "Spacer could not prove or refute %s (%s), so it is %s only"
                          id reason (Safety.bound depth))))
          verdicts
      in
      {
        findings;
        evidence =
          List.map
            (fun (id, verdict) -> { subject = Rule id; level = Safety.level ~depth verdict })
            verdicts;
      }
