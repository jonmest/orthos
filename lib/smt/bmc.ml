type 'a target =
  | At_state of 'a * (Symbolic.state -> Z3.Expr.expr)
  | At_step of 'a * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
  | First_break of
      'a
      * (Symbolic.state -> Z3.Expr.expr)
      * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
  | After of 'a * after
  | Twice of
      'a
      * (Symbolic.state ->
        Transition_system.step ->
        Symbolic.state ->
        Transition_system.step ->
        Z3.Expr.expr)
  | Reordered of 'a * after * string
  | From_start of
      'a
      * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
      * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)

and after = {
  trigger : Symbolic.state -> Transition_system.step -> Z3.Expr.expr;
  between : Symbolic.state -> Transition_system.step -> Z3.Expr.expr;
  goal : Symbolic.state -> Transition_system.step -> Z3.Expr.expr;
}

type outcome =
  | Reached of Ears.Finding.counterexample
  | Reached_reordered of {
      path : Ears.Finding.counterexample;
      other_order : Ears.Finding.counterexample;
    }
  | Unreached
  | Gave_up of string

let default_depth = 8

(* [after] on the path whose earlier states and steps are [states] and
   [steps] (newest first, the same length): some earlier step triggered,
   and every step after it held [between]. Walking from the newest step,
   [held] collects [between] of the steps already passed. *)
let since ctx { trigger; between; _ } states steps =
  let rec triggered held = function
    | [] -> []
    | (state, step) :: older ->
        Z3.Boolean.mk_and ctx (trigger state step :: held)
        :: triggered (between state step :: held) older
  in
  Z3.Boolean.mk_or ctx (triggered [] (List.combine states steps))

(* What a target asks of the path whose last state is the head of
   [states] (newest first), of the step taken there, and of the [steps]
   taken before (newest first); a step target needs a step, which the last
   state of the search does not have *)
let condition ctx target states steps step =
  match (target, states, step) with
  | At_state (_, holds), state :: _, _ -> Some (holds state)
  | At_step (_, holds), state :: _, Some step -> Some (holds state step)
  | First_break (_, kept, breaks), state :: _, Some step ->
      Some (Z3.Boolean.mk_and ctx (breaks state step :: List.map kept states))
  | (After (_, after) | Reordered (_, after, _)), state :: earlier, Some step ->
      Some (Z3.Boolean.mk_and ctx [ after.goal state step; since ctx after earlier steps ])
  | From_start (_, between, goal), state :: earlier, Some step ->
      Some
        (Z3.Boolean.mk_and ctx
           (goal state step :: List.map2 (fun st e -> between st e) earlier steps))
  | Twice (_, holds), state :: before :: _, Some step -> (
      match steps with first :: _ -> Some (holds before first state step) | [] -> None)
  | (At_step _ | First_break _ | After _ | Twice _ | Reordered _ | From_start _), _, None
  | (At_state _ | At_step _ | First_break _ | After _ | Twice _ | Reordered _ | From_start _), [], _
  | Twice _, [ _ ], _ ->
      None

let id_of = function
  | At_state (id, _)
  | At_step (id, _)
  | First_break (id, _, _)
  | After (id, _)
  | Twice (id, _)
  | Reordered (id, _, _)
  | From_start (id, _, _) ->
      id

(* The two continuations of a [Reordered] target, whose first event is
   [step] from [state] to [next]: the second event after it, and both in
   the other order. Fresh states, which the returned condition ties to
   [state] by the transition relation (total and deterministic, so it
   constrains nothing else). *)
type continuations = {
  second : Transition_system.step;
  after_both : Symbolic.state;
  second_first : Symbolic.state;
  after_other_order : Symbolic.state;
}

let continuations ts ~tag state step next event =
  let sym = Transition_system.symbolic ts in
  let fresh suffix = Symbolic.fresh_state sym ~tag:(tag ^ suffix) in
  let k =
    {
      second = Transition_system.as_event ts step event;
      after_both = fresh ".ab";
      second_first = fresh ".b";
      after_other_order = fresh ".ba";
    }
  in
  ( k,
    Z3.Boolean.mk_and (Symbolic.context sym)
      [
        Transition_system.trans ts next k.second k.after_both;
        Transition_system.trans ts state k.second k.second_first;
        Transition_system.trans ts k.second_first step k.after_other_order;
      ] )

(* The last two steps of a path, from the state before them *)
let last_two (path : Ears.Finding.counterexample) : Ears.Finding.counterexample =
  let n = List.length path.steps in
  let before = List.filteri (fun i _ -> i < n - 2) path.steps in
  {
    path with
    initial =
      (match List.rev before with
      | (last : Ears.Finding.step) :: _ -> last.state
      | [] -> path.initial);
    steps = List.filteri (fun i _ -> i >= n - 2) path.steps;
  }

type 'a bounded = { outcomes : ('a * outcome) list; completed_depth : int }

(* The state of one search: the incremental solver, the clock, and per
   target its outcome once known, the reading taken with it, and why Z3
   gave up if it did *)
type ('a, 'r) run = {
  ts : Transition_system.t;
  sym : Symbolic.t;
  ctx : Z3.context;
  solver : Z3.Solver.solver;
  deadline : float option;
  timed_out : bool ref;
  completed : int ref;
  s0 : Symbolic.state;
  targets : (int * 'a target) list;
  results : outcome option array;
  readings : 'r option array;
  gave_up : string option array;
}

let left_ms run =
  match run.deadline with
  | None -> None
  | Some d -> Some (int_of_float ((d -. Unix.gettimeofday ()) *. 1000.))

let model_and_reason (r : Z3.Solver.status) solver ~timed_out_when_unknown =
  match r with
  | SATISFIABLE -> (Z3.Solver.get_model solver, None)
  | UNKNOWN ->
      let why = Z3.Solver.get_reason_unknown solver in
      timed_out_when_unknown why;
      (None, Some why)
  | UNSATISFIABLE -> (None, None)

(* Check [conditions] as assumptions on the incremental solver rather
   than push/pop, so Z3 keeps learned clauses about the unrolled
   transition relation across depths and targets. *)
let check run conditions =
  (* The contracts at the calls the conditions make hold whatever the
     conditions: asserted for good, they cost nothing later *)
  Z3.Solver.add run.solver (Symbolic.contracts run.sym conditions);
  match left_ms run with
  | Some ms when ms <= 0 ->
      run.timed_out := true;
      (Z3.Solver.UNKNOWN, None, Some "timeout")
  | Some ms ->
      let p = Z3.Params.mk_params run.ctx in
      Z3.Params.add_int p (Z3.Symbol.mk_string run.ctx "timeout") ms;
      Z3.Solver.set_parameters run.solver p;
      let r = Z3.Solver.check run.solver conditions in
      let model, reason =
        model_and_reason r run.solver ~timed_out_when_unknown:(fun why ->
            let expired = match left_ms run with Some m -> m <= 0 | None -> false in
            if why = "timeout" || why = "canceled" || expired then run.timed_out := true)
      in
      (r, model, reason)
  | None ->
      let r = Z3.Solver.check run.solver conditions in
      let model, reason = model_and_reason r run.solver ~timed_out_when_unknown:ignore in
      (r, model, reason)

(* Each open target at depth [n], its condition, and the continuations of
   a [Reordered] one; [step] and [next] are absent at the last depth *)
let open_targets run ~n ~states ~steps ~step ~next =
  let state = match states with s :: _ -> s | [] -> run.s0 in
  List.filter_map
    (fun (i, t) ->
      match (run.results.(i), condition run.ctx t states steps step) with
      | Some _, _ | None, None -> None
      | None, Some c -> (
          match (t, step, next) with
          | Reordered (_, _, event), Some step, Some next ->
              let k, tied =
                continuations run.ts ~tag:(Printf.sprintf "%d.%d" n i) state step next event
              in
              Some (i, t, Z3.Boolean.mk_and run.ctx [ c; tied ], Some k)
          | ( ( At_state _ | At_step _ | First_break _ | After _ | Twice _ | Reordered _
              | From_start _ ),
              _,
              _ ) ->
              Some (i, t, c, None)))
    run.targets

(* The outcome of [target] reached at the end of [states] and [steps]
   (newest first), with [k] its continuations if it is [Reordered] *)
let outcome_of run target ~states ~steps ~step ~next k model =
  let read_path states steps =
    Transition_system.read_path run.ts ~states:(List.rev states) ~steps:(List.rev steps)
  in
  match (target, step, next, k) with
  | Reordered _, Some step, Some next, Some k ->
      Reached_reordered
        {
          path = read_path (k.after_both :: next :: states) (k.second :: step :: steps) model;
          other_order =
            last_two
              (read_path
                 (k.after_other_order :: k.second_first :: states)
                 (step :: k.second :: steps) model);
        }
  | (At_step _ | First_break _ | After _ | Twice _ | From_start _), Some step, Some next, _ ->
      Reached (read_path (next :: states) (step :: steps) model)
  | ( (At_state _ | At_step _ | First_break _ | After _ | Twice _ | Reordered _ | From_start _),
      _,
      _,
      _ ) ->
      Reached (read_path states steps model)

(* One query settles every target this depth cannot reach; otherwise each
   open target gets its own *)
let settle_depth run ~read ~states ~steps ~step ~next open_targets =
  let state = match states with s :: _ -> s | [] -> run.s0 in
  let settle_one (i, t, c, k) =
    if not !(run.timed_out) then
      match check run [ c ] with
      | SATISFIABLE, Some model, _ ->
          run.results.(i) <- Some (outcome_of run t ~states ~steps ~step ~next k model);
          run.readings.(i) <- Some (read (id_of t) model state)
      | UNKNOWN, _, reason -> if not !(run.timed_out) then run.gave_up.(i) <- reason
      | (SATISFIABLE | UNSATISFIABLE), _, _ -> ()
  in
  if open_targets <> [] && not !(run.timed_out) then
    match
      check run [ Z3.Boolean.mk_or run.ctx (List.map (fun (_, _, c, _) -> c) open_targets) ]
    with
    | UNSATISFIABLE, _, _ -> ()
    | (SATISFIABLE | UNKNOWN), _, _ ->
        if not !(run.timed_out) then List.iter settle_one open_targets

(* [states] and [steps] so far, newest first *)
let rec unroll run ~depth ~read n states steps =
  let state = match states with s :: _ -> s | [] -> run.s0 in
  let step, next =
    if n < depth then (
      let step = Transition_system.fresh_step run.ts ~tag:(string_of_int n) in
      let next = Symbolic.fresh_state run.sym ~tag:(string_of_int (n + 1)) in
      Symbolic.add run.sym run.solver [ Transition_system.trans run.ts state step next ];
      (Some step, Some next))
    else (None, None)
  in
  let open_targets = open_targets run ~n ~states ~steps ~step ~next in
  settle_depth run ~read ~states ~steps ~step ~next open_targets;
  if not !(run.timed_out) then
    let all_settled = not (Array.exists Option.is_none run.results) in
    if all_settled then run.completed := depth
    else (
      run.completed := n;
      match (step, next) with
      | Some step, Some next -> unroll run ~depth ~read (n + 1) (next :: states) (step :: steps)
      | _ -> ())

let search_reading_bounded ?budget_ms ts ~depth ~read targets =
  let sym = Transition_system.symbolic ts in
  let ctx = Symbolic.context sym in
  let solver = Minimal.solver ctx in
  let deadline =
    match budget_ms with
    | Some ms when ms > 0 -> Some (Unix.gettimeofday () +. (float_of_int ms /. 1000.))
    | Some _ | None -> None
  in
  let s0 = Symbolic.fresh_state sym ~tag:"0" in
  Symbolic.add sym solver [ Transition_system.init ts s0 ];
  let count = List.length targets in
  let run =
    {
      ts;
      sym;
      ctx;
      solver;
      deadline;
      timed_out = ref false;
      completed = ref 0;
      s0;
      targets = List.mapi (fun i t -> (i, t)) targets;
      results = Array.make count None;
      readings = Array.make count None;
      gave_up = Array.make count None;
    }
  in
  unroll run ~depth ~read 0 [ s0 ] [];
  ( List.map
      (fun (i, t) ->
        ( id_of t,
          (match (run.results.(i), run.gave_up.(i)) with
          | Some outcome, _ -> outcome
          | None, Some reason -> Gave_up reason
          | None, None -> Unreached),
          run.readings.(i) ))
      run.targets,
    !(run.completed) )

let search_reading ts ~depth ~read targets = fst (search_reading_bounded ts ~depth ~read targets)

let search_bounded ?budget_ms ts ~depth targets =
  let outcomes, completed_depth =
    search_reading_bounded ?budget_ms ts ~depth ~read:(fun _ _ _ -> ()) targets
  in
  { outcomes = List.map (fun (id, outcome, _) -> (id, outcome)) outcomes; completed_depth }

let search ts ~depth targets = (search_bounded ts ~depth targets).outcomes
