open Ears.Ast
module Ts = Smt.Transition_system

type impact =
  | Breaks of { path : Ears.Finding.counterexample; deeper : bool }
  | Holds_proved
  | Holds_bounded of { depth : int; reason : string }
  | Independent
  | Already_violated

type row = { fn : string; impacts : (string * impact) list }

let default_depth = 6
let default_timeout_ms = 2_000
let default_budget_ms = 10_000

let breaks = function
  | Breaks _ -> true
  | Holds_proved | Holds_bounded _ | Independent | Already_violated -> false

let holds = function
  | Holds_proved | Holds_bounded _ | Independent -> true
  | Breaks _ | Already_violated -> false

(* The invariants and forbidden emissions: what a broken contract can
   break, as Spacer checks them *)
let safety_rules (spec : spec) =
  List.filter
    (fun (rule : rule) ->
      match rule.kind with
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ -> true
      | Temporal _ | EventDriven _ -> false)
    spec.rules

(* The spec with the ensures of [name] dropped: its contract becomes
   [requires => true], so a call may return any value of its type *)
let without_ensures (spec : spec) name =
  {
    spec with
    fns = List.map (fun f -> if f.fn_name = name then { f with fn_ensures = [] } else f) spec.fns;
  }

let bad sym ts (rule : rule) =
  let ctx = Smt.Symbolic.context sym in
  match rule.kind with
  | Ubiquitous _ | StateDriven _ ->
      Some
        (Smt.Chc.Bad_state
           (fun st -> Z3.Boolean.mk_not ctx (List.assoc rule.id (Smt.Symbolic.invariants sym st))))
  | StateForbidEmit { state; commands; _ } ->
      Some (Smt.Chc.Bad_step (fun st e -> Ts.emits_in ts st e ~state commands))
  | Temporal _ | EventDriven _ -> None

let impact_of ~depth : unit Smt.Safety.verdict -> impact = function
  | Proved _ -> Holds_proved
  | Violated { path; deeper; reading = () } -> Breaks { path; deeper }
  | Bounded reason ->
      (* Z3's reasons can quote whole clauses: the first line says why *)
      let reason = match String.split_on_char '\n' reason with line :: _ -> line | [] -> reason in
      Holds_bounded { depth; reason }

(* Re-check the rules that rely on [f]'s contract, without its ensures *)
let row ~imported_specs ~depth ~timeout_ms ~budget ~violated (spec : spec) (f : fn_decl) =
  let rules = safety_rules spec in
  let relying (rule : rule) =
    (not (List.mem rule.id violated)) && List.mem f.fn_name (contracts_assumed spec rule)
  in
  let settled =
    match List.filter relying rules with
    | [] -> []
    | checked ->
        let weakened = without_ensures spec f.fn_name in
        let sym = Smt.Symbolic.create ~imported_specs weakened in
        let ts = Ts.create sym in
        let properties =
          List.filter_map
            (fun (rule : rule) -> Option.map (fun b -> (rule.id, b)) (bad sym ts rule))
            checked
        in
        (* As lint does: the stated invariants still inductive without the
           contract prove what they imply with an ordinary solver, which
           handles the calls Spacer cannot (an uninterpreted function) *)
        let basis = Z3_check.inductive_basis ~imported_specs weakened in
        let known =
          match basis with
          | [] -> []
          | ids ->
              [
                Smt.Chc.of_lemmas ts (fun st ->
                    let invariants = Smt.Symbolic.invariants sym st in
                    List.map (fun id -> List.assoc id invariants) ids);
              ]
        in
        Smt.Safety.settle ts ~depth ~timeout_ms ~budget ~known ~read:(fun _ _ _ -> ()) properties
        |> List.map (fun (id, verdict) -> (id, impact_of ~depth verdict))
  in
  let impact (rule : rule) =
    if List.mem rule.id violated then Already_violated
    else Option.value (List.assoc_opt rule.id settled) ~default:Independent
  in
  { fn = f.fn_name; impacts = List.map (fun (rule : rule) -> (rule.id, impact rule)) rules }

let analyze ?(imported_specs = []) ?(depth = default_depth) ?(timeout_ms = default_timeout_ms)
    ?(budget_ms = default_budget_ms) ~violated spec =
  let spec = Ears.Elaborate.spec spec in
  let budget = Smt.Safety.budget budget_ms in
  List.filter_map
    (fun (f : fn_decl) ->
      match f.fn_ensures with
      | [] -> None
      | _ :: _ -> Some (row ~imported_specs ~depth ~timeout_ms ~budget ~violated spec f))
    spec.fns
