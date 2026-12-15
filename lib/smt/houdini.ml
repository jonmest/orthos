module Ts = Transition_system

exception Out_of_time

let is_true model z =
  match Z3.Model.eval model z true with Some v -> Z3.Boolean.is_true v | None -> false

(* The members that hold in every valid initial state and that every
   transition preserves, given all of them: drop those a model shows
   false, until no model does *)
let inductive_subset ts ~deadline (members : ('k * (Symbolic.state -> Z3.Expr.expr)) list) =
  let sym = Ts.symbolic ts in
  let ctx = Symbolic.context sym in
  let s = Symbolic.fresh_state sym ~tag:"h" and e = Ts.fresh_step ts ~tag:"h" in
  let check formulas =
    if Unix.gettimeofday () > deadline then raise Out_of_time;
    let solver = Z3.Solver.mk_simple_solver ctx in
    let ms = max 1 (int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.)) in
    let params = Z3.Params.mk_params ctx in
    Z3.Params.add_int params (Z3.Symbol.mk_string ctx "timeout") ms;
    Z3.Solver.set_parameters solver params;
    (* A call's value is one its contract allows *)
    Symbolic.add sym solver formulas;
    match Z3.Solver.check solver [] with
    | SATISFIABLE -> Z3.Solver.get_model solver
    | UNSATISFIABLE -> None
    | UNKNOWN -> raise Out_of_time
  in
  let all_of at alive = Z3.Boolean.mk_and ctx (List.map (fun (_, h) -> h at) alive) in
  (* Drop the members false in the post-state of the models of [pre] *)
  let rec prune pre post alive =
    match check (pre alive @ [ Z3.Boolean.mk_not ctx (all_of post alive) ]) with
    | None -> (alive, false)
    | Some model ->
        let kept = List.filter (fun (_, h) -> is_true model (h post)) alive in
        let kept, _ = prune pre post kept in
        (kept, true)
  in
  let initial, _ = prune (fun _ -> [ Ts.init ts s ]) s members in
  let branches = List.filter Ts.changes_state (Ts.branches ts s e) in
  let rec fix alive =
    let alive, dropped =
      List.fold_left
        (fun (alive, dropped) (b : Ts.branch) ->
          let pre alive =
            Symbolic.domain_axioms sym s @ [ all_of s alive; Ts.well_formed ts e; b.fires ]
          in
          let alive, d = prune pre b.post alive in
          (alive, dropped || d))
        (alive, false) branches
    in
    if dropped then fix alive else alive
  in
  fix initial

let certificate ts ~timeout_ms candidates =
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  match inductive_subset ts ~deadline (List.mapi (fun i c -> (i, c)) candidates) with
  | exception Out_of_time -> None
  | [] -> None
  | kept -> Some (Chc.of_lemmas ts (fun st -> List.map (fun (_, c) -> c st) kept))
