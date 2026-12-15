open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

type result = { findings : finding list; evidence : evidence list }

let counters (spec : spec) =
  List.filter
    (fun d -> match d.role with Counter -> true | Money | At_most _ | At_least _ -> false)
    spec.field_roles

let last_rule (path : counterexample) =
  match List.rev path.steps with
  | (last : step) :: _ -> (
      match last.outcome with
      | Transitioned r -> Some r
      | Rejected _ | Ignored _ | Unhandled -> None)
  | [] -> None

let violation (d : field_role_decl) ~deeper path =
  let id = field_role_id d in
  let rule = last_rule path in
  let found = if deeper then ", found by Spacer beyond the bounded depth" else "" in
  make ~line:d.role_line ~counterexample:path Error CounterDecreases (id :: Option.to_list rule)
    (Printf.sprintf
       "%s lowers %s, which is declared a counter (counterexample below%s); a counter never \
        decreases: fix the update in %s, or drop the role if %s may go down"
       (Option.value rule ~default:"a transition")
       d.role_field found
       (Option.value rule ~default:"the rule")
       d.role_field)

let check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms (spec : spec) =
  match counters spec with
  | [] -> { findings = []; evidence = [] }
  | decls ->
      let ts = Ts.create (Symbolic.create ~imported_specs spec) in
      let verdicts =
        Safety.settle ts ~depth ~timeout_ms:proof_timeout_ms ~budget:(Safety.budget budget_ms)
          ~candidates:(Lemmas.candidates ~templates:true ts ~monitors:[])
          ~read:(fun _ _ _ -> ())
          (List.map (fun d -> (d, Chc.Bad_step (Ts.moves ts ~field:d.role_field ~down:true))) decls)
      in
      let findings =
        List.filter_map
          (fun (d, (verdict : unit Safety.verdict)) ->
            match verdict with
            | Proved _ -> None
            | Violated { path; deeper; _ } -> Some (violation d ~deeper path)
            | Bounded reason ->
                if proof_timeout_ms <= 0 then None
                else
                  Some
                    (make ~line:d.role_line Note Unknown
                       [ field_role_id d ]
                       (Printf.sprintf
                          "Spacer could not prove or refute that %s never decreases (%s), so it is \
                           %s only"
                          d.role_field reason (Safety.bound depth))))
          verdicts
      in
      {
        findings;
        evidence =
          List.map
            (fun (d, verdict) ->
              { subject = Rule (field_role_id d); level = Safety.level ~depth verdict })
            verdicts;
      }
