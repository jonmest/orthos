open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding

let fact_text (g : Lint.Guarantees.t) =
  match g.state with
  | Some s -> Printf.sprintf "while in %s, %s" s (string_of_expr g.predicate)
  | None -> string_of_expr g.predicate

(* Facts of the old spec that the new one breaks. Unstated guarantees are
   searched for within a small budget, so the diff stays cheap; a
   guarantee not found is not reported *)
let lost_guarantees ~old_imports ~new_imports ~depth ~proof_timeout_ms ~proof_budget_ms old_spec
    new_spec =
  let stated = List.map (fun (id, g) -> (Some id, g)) (Lint.Guarantees.stated old_spec) in
  let unstated =
    if proof_budget_ms <= 0 then []
    else
      List.map
        (fun g -> (None, g))
        (Lint.Guarantees.find ~imported_specs:old_imports ~budget_ms:(min 3000 proof_budget_ms)
           ~proof_timeout_ms:(min 500 proof_timeout_ms) old_spec)
  in
  Lint.Guarantees.broken ~imported_specs:new_imports ~depth ~budget_ms:5000 new_spec
    (stated @ unstated)
  |> List.map (fun ((id, g), path) ->
      let fact = fact_text g in
      let message =
        match id with
        | Some id ->
            Printf.sprintf
              "%s held in every reachable state of the old spec (`%s`); the new spec no longer \
               states it and reaches a state that breaks it, so the change is not only on paper. \
               If that is intended, nothing to do; otherwise restore %s"
              id fact id
        | None ->
            Printf.sprintf
              "the old spec guaranteed `%s` in every reachable state, though no rule stated it; \
               the new spec reaches a state that breaks it. If nothing relied on it, nothing to \
               do; otherwise restore it, and state it as an invariant so lint keeps it"
              fact
      in
      F.make ?state:g.state ~counterexample:path Warning UnstatedGuaranteeLost (Option.to_list id)
        message)
