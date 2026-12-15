open Ears.Ast
open Smt
module Ts = Transition_system
include Facts

(* --- Selecting --- *)

type candidate = Template of t * int | Stated of string | Unreachable of string

let implied sym ~axioms ~by z =
  let ctx = Symbolic.context sym in
  let solver = Z3.Solver.mk_simple_solver ctx in
  Z3.Solver.add solver (axioms @ by @ [ Z3.Boolean.mk_not ctx z ]);
  Z3.Solver.check solver [] = UNSATISFIABLE

(* Keep, in rank order, each fact the others kept and [by] do not imply;
   then drop, from the least useful up, each fact the rest imply *)
let minimal sym ~axioms ~by ranked =
  let ranked = List.mapi (fun i (g, z) -> (i, g, z)) ranked in
  let terms = List.map (fun (_, _, z) -> z) in
  let kept =
    List.fold_left
      (fun kept ((_, _, z) as fact) ->
        if implied sym ~axioms ~by:(by @ terms kept) z then kept else kept @ [ fact ])
      [] ranked
  in
  List.fold_left
    (fun kept (i, _, z) ->
      let others = List.filter (fun (j, _, _) -> j <> i) kept in
      if implied sym ~axioms ~by:(by @ terms others) z then others else kept)
    kept (List.rev kept)
  |> List.map (fun (_, g, _) -> g)

let fits ?(imported_specs = []) (spec : spec) g =
  let rule = as_rule spec ~id:"guarantee" ~line:0 g in
  Ears.Finding.errors
    (Ears.Typecheck.check ~imported_specs { spec with rules = spec.rules @ [ rule ] })
  = []

(* A Spacer lemma in spec syntax, when it type-checks as an invariant *)
let lemma_fact ~imported_specs (spec : spec) sym st lemma =
  match Symbolic.to_expr sym st lemma with
  | None -> None
  | Some predicate ->
      let g = { state = None; predicate; family = Proof } in
      if fits ~imported_specs spec g then Some g else None

let find ?(imported_specs = []) ?(budget_ms = 5000) ?(proof_timeout_ms = 1000) ?(observed = [])
    (spec : spec) =
  let elaborated = Ears.Elaborate.spec spec in
  let sym = Symbolic.create ~imported_specs elaborated in
  let ts = Ts.create sym in
  let deadline = Unix.gettimeofday () +. (float_of_int budget_ms /. 1000.) in
  let stated = stated spec in
  let templates =
    let own = templates elaborated in
    own
    @ List.filter
        (fun ((g : t), _) ->
          not (List.exists (fun ((h : t), _) -> h.state = g.state && h.predicate = g.predicate) own))
        (Observed.candidates elaborated observed)
  in
  let members =
    List.map (fun (id, g) -> (Stated id, fun st -> holds sym st g)) stated
    @ List.filter_map
        (fun s ->
          if s = spec.initial.init_state then None
          else
            Some
              ( Unreachable s,
                fun st -> Z3.Boolean.mk_not (Symbolic.context sym) (Symbolic.in_state sym st s) ))
        spec.states
    @ List.map (fun (g, score) -> (Template (g, score), fun st -> holds sym st g)) templates
  in
  match Houdini.inductive_subset ts ~deadline members with
  | exception Houdini.Out_of_time -> []
  | proved ->
      let st = Symbolic.fresh_state sym ~tag:"g" in
      let unreachable =
        List.filter_map
          (function Unreachable s, _ -> Some s | (Template _ | Stated _), _ -> None)
          proved
      in
      let about_reachable (g : t) =
        match g.state with Some s -> not (List.mem s unreachable) | None -> true
      in
      (* Spacer, for the stated invariants the templates do not prove *)
      let inductive = Chc.of_lemmas ts (fun st -> List.map (fun (_, h) -> h st) proved) in
      let lemmas =
        List.concat_map
          (fun (id, g) ->
            let left = int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.) in
            if
              proof_timeout_ms <= 0 || left <= 0 || List.exists (fun (k, _) -> k = Stated id) proved
            then []
            else
              match
                Chc.prove ts ~timeout_ms:(min proof_timeout_ms left) ~known:[ inductive ]
                  (Chc.Bad_state
                     (fun st -> Z3.Boolean.mk_not (Symbolic.context sym) (holds sym st g)))
              with
              | Proved cert ->
                  List.filter_map (lemma_fact ~imported_specs spec sym st) (Chc.lemmas cert st)
                  |> List.map (fun g -> (g, 30))
              | Reachable _ | Unknown _ -> [])
          stated
      in
      let facts =
        List.filter_map
          (function
            | Template (g, score), _ -> Some (g, score) | (Stated _ | Unreachable _), _ -> None)
          proved
        @ lemmas
        |> List.filter (fun (g, _) -> about_reachable g)
        |> List.stable_sort (fun (_, a) (_, b) -> compare b a)
      in
      let axioms = Symbolic.domain_axioms sym st in
      let by = List.map (fun (_, g) -> holds sym st g) stated in
      minimal sym ~axioms ~by (List.map (fun (g, _) -> (g, holds sym st g)) facts)
      (* a template may not type-check (a bound outside a named type's
         base): only facts the spec can state are kept *)
      |> List.filter (fits ~imported_specs spec)

(* --- Breaking --- *)

let broken ?(imported_specs = []) ?(depth = Bmc.default_depth)
    ?(budget_ms = Z3_check.default_bmc_budget_ms) (spec : spec) facts =
  let fitting = List.filter (fun (_, g) -> fits ~imported_specs spec g) facts in
  let sym = Symbolic.create ~imported_specs (Ears.Elaborate.spec spec) in
  let ts = Ts.create sym in
  let st = Symbolic.fresh_state sym ~tag:"lost" in
  let axioms = Symbolic.domain_axioms sym st and by = List.map snd (Symbolic.invariants sym st) in
  (* a fact the new invariants imply is broken only where one of them is,
     and lint reports that *)
  let open_facts =
    List.filter (fun (_, g) -> not (implied sym ~axioms ~by (holds sym st g))) fitting
  in
  let targets =
    List.mapi
      (fun i (_, g) ->
        Bmc.At_state (i, fun st -> Z3.Boolean.mk_not (Symbolic.context sym) (holds sym st g)))
      open_facts
  in
  let { Bmc.outcomes; _ } = Bmc.search_bounded ~budget_ms ts ~depth targets in
  List.filter_map
    (fun (i, fact) ->
      match List.assoc_opt i outcomes with
      | Some (Bmc.Reached path | Bmc.Reached_reordered { path; _ }) -> Some (fact, path)
      | Some (Bmc.Unreached | Bmc.Gave_up _) | None -> None)
    (List.mapi (fun i fact -> (i, fact)) open_facts)
