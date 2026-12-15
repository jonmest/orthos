open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
include Diff_types
include Diff_interface
include Diff_query
include Diff_rules
include Diff_cells
include Diff_safety
include Diff_reach
include Diff_guarantees
include Diff_contracts

let compare ?(old_imports = []) ?(new_imports = []) ~depth ~proof_timeout_ms ~proof_budget_ms
    (old_spec : spec) (new_spec : spec) =
  let o_sym, n_sym = Symbolic.create_pair ~old_imports ~new_imports old_spec new_spec in
  let o_ts = Ts.create o_sym and n_ts = Ts.create n_sym in
  let o_s = Symbolic.fresh_state o_sym ~tag:"pre" and n_s = Symbolic.fresh_state n_sym ~tag:"pre" in
  let o_e = Ts.fresh_step o_ts ~tag:"pre" and n_e = Ts.fresh_step n_ts ~tag:"pre" in
  let valid_in sym s = Symbolic.domain_axioms sym s @ List.map snd (Symbolic.invariants sym s) in
  let env =
    {
      ctx = Symbolic.context o_sym;
      o_orig = old_spec;
      n_orig = new_spec;
      o_sym;
      n_sym;
      o_ts;
      n_ts;
      o_s;
      n_s;
      o_e;
      n_e;
      valid =
        valid_in o_sym o_s @ valid_in n_sym n_s
        @ [ Ts.well_formed o_ts o_e; Ts.well_formed n_ts n_e ];
      gave_up = [];
    }
  in
  let initial =
    compare_sets env ~what:"the initial states"
      ~names:(List.map fst (n_spec env).fields @ List.map fst (o_spec env).fields)
      ~context:[] (Ts.init o_ts o_s) (Ts.init n_ts n_s)
  in
  let rules = match_rules env in
  let cells = cells env in
  let safety = safety env in
  let contracts = contracts env in
  let lint ~imported_specs spec =
    (Lint.Z3_check.lint ~imported_specs ~depth ~proof_timeout_ms ~proof_budget_ms spec).evidence
  in
  let evidence =
    evidence_changes
      ~before:(lint ~imported_specs:old_imports old_spec)
      ~after:(lint ~imported_specs:new_imports new_spec)
  in
  {
    old_spec;
    new_spec;
    depth;
    interface = interface old_spec new_spec;
    initial;
    rules;
    cells;
    safety;
    contracts;
    evidence;
    reachability = reachability env ~depth;
    ranges = ranges old_spec new_spec;
    unmapped_states = unmapped_states env ~depth ~proof_timeout_ms ~proof_budget_ms;
    lost_guarantees =
      lost_guarantees ~old_imports ~new_imports ~depth ~proof_timeout_ms ~proof_budget_ms old_spec
        new_spec;
    gave_up = List.rev env.gave_up;
  }

let newly_violated t =
  List.filter_map
    (fun (e : evidence_change) ->
      match (e.before, e.after) with
      | Some (F.Proved _ | F.Bounded _), Some F.Violated -> Some (F.subject_name e.subject)
      | (None | Some F.Violated), _
      | Some (F.Proved _ | F.Bounded _), (None | Some (F.Proved _ | F.Bounded _)) ->
          None)
    t.evidence

let contract_clause_text c =
  Printf.sprintf "%s %s `%s`" c.fn
    (match c.kind with Requires -> "requires" | Ensures -> "ensures")
    (string_of_expr c.clause)

let weakened t =
  List.fold_left
    (fun acc id -> if List.mem id acc then acc else acc @ [ id ])
    []
    (List.filter_map
       (fun c -> match c.verdict with Weakened _ -> Some c.id | Strengthened _ | Restated -> None)
       t.safety
    @ List.filter_map
        (fun c -> if c.weakens then Some (contract_clause_text c) else None)
        t.contracts
    @ newly_violated t @ loosened t)

let weakens t = weakened t <> []
