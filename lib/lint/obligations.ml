open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

type result = { findings : finding list; evidence : evidence list }

(* A transition rule, flattened *)
type transition = { rule : rule; target : target; commands : command_emit list }

let transitions (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { outcome = Transition { target; commands; _ }; _ } ->
          Some { rule; target; commands }
      | EventDriven { outcome = Reject _ | Ignore _; _ }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ ->
          None)
    spec.rules

(* What bounded model checking looks for: the rule ending the lifecycle
   with a unit of the resource held, or the rule's command at the
   position releasing a unit of the resource when none is held *)
type probe =
  | Leak of { resource : string; rule : string }
  | Unmatched of { resource : string; rule : string; position : int; command : string }

let units n resource = Printf.sprintf "%d unit%s of %s" n (if n = 1 then "" else "s") resource

let line_of (spec : spec) id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) spec.rules

let dedup xs = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] xs

(* The path's effects on the resource, replayed: the units acquired, the
   units held at its end, and the rules that acquired them, with the
   acquiring command *)
let tally (spec : spec) resource (path : counterexample) =
  List.fold_left
    (fun acc (step : step) ->
      let by =
        match step.outcome with
        | Transitioned id -> [ id ]
        | Rejected _ | Ignored _ | Unhandled -> []
      in
      List.fold_left
        (fun acc (c : emitted) ->
          List.fold_left
            (fun (acquired, held, rules) eff ->
              if resource_of_effect eff <> resource then (acquired, held, rules)
              else
                match eff with
                | Acquire _ ->
                    (acquired + 1, held + 1, dedup (rules @ List.map (fun id -> (id, c.command)) by))
                | Release _ -> (acquired, max 0 (held - 1), rules)
                | Release_all _ -> (acquired, 0, rules))
            acc (effects_of spec c.command))
        acc step.commands)
    (0, 0, []) path.steps

(* The state the path ends in *)
let final_state (path : counterexample) =
  match List.rev path.steps with
  | step :: _ -> (
      match List.assoc_opt state_field step.state with
      | Some (State s) -> Some s
      | Some (Int _ | Bool _ | String _ | Enum _ | Set _ | Map _ | Opaque _) | None -> None)
  | [] -> None

let leaked (spec : spec) ~resource ~rule ~deeper path =
  let acquired, held, acquirers = tally spec resource path in
  let state = final_state path in
  let released =
    match acquired - held with
    | 0 -> "nothing on the path released it"
    | n -> Printf.sprintf "the path released only %d of the %s acquired" n (units acquired resource)
  in
  let where = match state with Some s -> "terminal state " ^ s | None -> "a terminal state" in
  make ?line:(line_of spec rule) ?state ~counterexample:path Error LeakedObligation
    (dedup (rule :: List.map fst acquirers))
    (Printf.sprintf
       "%s ends the lifecycle in %s with %s still held (counterexample below%s): %s acquired it, \
        and %s; release it before the lifecycle ends (for example in the rule that cancels or \
        completes), or declare that a command which uses it up releases it"
       rule where (units held resource)
       (if deeper then "; found by Spacer, longer than the bounded search" else "")
       (String.concat ", "
          (List.map (fun (id, command) -> Printf.sprintf "%s (%s)" id command) acquirers))
       released)

let unmatched (spec : spec) ~resource ~rule ~command path =
  make ?line:(line_of spec rule) ~counterexample:path Warning ReleaseWithoutAcquire [ rule ]
    (Printf.sprintf
       "%s emits %s, which releases one unit of %s, when none is held (counterexample below): \
        nothing on the path acquired it, or every unit was already released; emit it only on paths \
        that hold %s, or declare `releases all %s` if the command gives back whatever is held"
       rule command resource resource resource)

(* The findings of the probes that reached a violation, or gave up, each with its resource *)
let found_of_outcomes (spec : spec) outcomes =
  let gave_up what reason =
    make ~line:spec.initial.init_line Error Unknown []
      (Printf.sprintf "Z3 returned unknown while checking %s: %s" what reason)
  in
  List.filter_map
    (fun (probe, outcome) ->
      match (probe, (outcome : Bmc.outcome)) with
      | Leak { resource; rule }, (Reached path | Reached_reordered { path; _ }) ->
          Some (resource, leaked spec ~resource ~rule ~deeper:false path)
      | Unmatched { resource; rule; command; _ }, (Reached path | Reached_reordered { path; _ }) ->
          Some (resource, unmatched spec ~resource ~rule ~command path)
      | Leak { resource; rule }, Gave_up reason ->
          Some (resource, gave_up (Printf.sprintf "whether %s leaks %s" rule resource) reason)
      | Unmatched { resource; rule; _ }, Gave_up reason ->
          Some
            ( resource,
              gave_up
                (Printf.sprintf "whether %s releases %s when none is held" rule resource)
                reason )
      | (Leak _ | Unmatched _), Unreached -> None)
    outcomes

type env = {
  spec : spec;
  sym : Symbolic.t;
  ctx : Z3.context;
  ts : Ts.t;
  terminals : string list;
  zero : Z3.Expr.expr;
}

let leaks_at env st resource =
  let in_terminal () =
    Z3.Boolean.mk_or env.ctx (List.map (Symbolic.in_state env.sym st) env.terminals)
  in
  Z3.Boolean.mk_and env.ctx
    [ in_terminal (); Z3.Arithmetic.mk_gt env.ctx (Symbolic.held st resource) env.zero ]

let leak_probe env resource (t : transition) =
  Bmc.At_step
    ( Leak { resource; rule = t.rule.id },
      fun st e ->
        Z3.Boolean.mk_and env.ctx
          [ Ts.fires env.ts st e t.rule.id; leaks_at env (Ts.post env.ts st e t.rule.id) resource ]
    )

(* The rules that can end the lifecycle: into a terminal state, or a stay,
   which may fire in one *)
let enders env transitions =
  List.filter
    (fun t -> match t.target with Goto s -> List.mem s env.terminals | Stay -> true)
    transitions

let unmatched_probe env (t : transition) position (c : command_emit) = function
  | Release resource ->
      Some
        (Bmc.At_step
           ( Unmatched { resource; rule = t.rule.id; position; command = c.cmd_name },
             fun st e ->
               Z3.Boolean.mk_and env.ctx
                 [
                   Ts.fires env.ts st e t.rule.id;
                   Z3.Arithmetic.mk_le env.ctx
                     (Ts.held_before env.ts st t.rule.id ~position resource)
                     env.zero;
                 ] ))
  | Acquire _ | Release_all _ -> None

let unmatched_probes env transitions =
  List.concat_map
    (fun t ->
      List.concat
        (List.mapi
           (fun position (c : command_emit) ->
             List.filter_map (unmatched_probe env t position c) (effects_of env.spec c.cmd_name))
           t.commands))
    transitions

let unknown_note env resource ~bound_text reason =
  make ~line:env.spec.initial.init_line Note Unknown []
    (Printf.sprintf
       "Spacer could not prove or refute that %s is released before the lifecycle ends (%s), so it \
        is %s only"
       resource reason bound_text)

(* The leak Spacer says is reachable in [n] steps, replayed by bounded model
   checking, which finds the shortest such path; it ends with the step into
   the terminal state *)
let replay_leak env ~enders resource n =
  List.filter_map
    (fun (probe, outcome) ->
      match (probe, (outcome : Bmc.outcome)) with
      | Leak { resource; rule }, (Reached path | Reached_reordered { path; _ }) ->
          Some (leaked env.spec ~resource ~rule ~deeper:true path)
      | (Leak _ | Unmatched _), (Reached _ | Reached_reordered _ | Unreached | Gave_up _) -> None)
    (Bmc.search env.ts ~depth:(max n 1) (List.map (leak_probe env resource) enders))

(* Spacer, for a resource no path within the depth leaks *)
let prove_resource env ~enders ~proof_timeout_ms ~left ~bound ~bound_text resource =
  if proof_timeout_ms <= 0 then (resource, bound, [])
  else if left () <= 0 then
    ( resource,
      bound,
      [
        make ~line:env.spec.initial.init_line Note Unknown []
          (Printf.sprintf
             "Spacer did not try obligation %s: the proof budget ran out (raise it with \
              --proof-budget), so it is %s only"
             resource bound_text);
      ] )
  else
    let timeout_ms = min proof_timeout_ms (left ()) in
    let note = unknown_note env resource ~bound_text in
    match Chc.prove env.ts ~timeout_ms (Chc.Bad_state (fun st -> leaks_at env st resource)) with
    | Proved _ -> (resource, Proved Spacer, [])
    | Unknown reason -> (resource, bound, [ note reason ])
    | Reachable n -> (
        match replay_leak env ~enders resource n with
        | [] ->
            ( resource,
              bound,
              [
                note
                  (Printf.sprintf
                     "Spacer found a path of %s, which bounded model checking did not replay"
                     (Triage.steps n));
              ] )
        | violations -> (resource, Violated, violations))

let check ~imported_specs ~depth ~proof_timeout_ms ~budget_ms (spec : spec) =
  let terminals = terminal_states spec in
  match (resources spec, terminals) with
  | [], _ | _, [] -> { findings = []; evidence = [] }
  | resources, _ ->
      let deadline = Unix.gettimeofday () +. (float_of_int budget_ms /. 1000.) in
      let left () = int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.) in
      let sym = Symbolic.create ~imported_specs ~obligations:true spec in
      let ctx = Symbolic.context sym in
      let ts = Ts.create sym in
      let zero = Z3.Arithmetic.Integer.mk_numeral_i ctx 0 in
      let env = { spec; sym; ctx; ts; terminals; zero } in
      let transitions = transitions spec in
      let enders = enders env transitions in
      let leak_probes resource = List.map (leak_probe env resource) enders in
      let unmatched_probes = unmatched_probes env transitions in
      let outcomes =
        if depth > 0 then
          Bmc.search ts ~depth (List.concat_map leak_probes resources @ unmatched_probes)
        else []
      in
      let found = found_of_outcomes spec outcomes in
      let leaks resource =
        List.exists (fun (r, f) -> r = resource && f.kind = LeakedObligation) found
      in
      let bound = Bounded (max depth 0) in
      let bound_text =
        if depth > 0 then Printf.sprintf "model-checked to depth %d" depth else "not model-checked"
      in
      let proved =
        List.map
          (fun resource ->
            if leaks resource then (resource, Violated, [])
            else prove_resource env ~enders ~proof_timeout_ms ~left ~bound ~bound_text resource)
          resources
      in
      {
        findings = List.map snd found @ List.concat_map (fun (_, _, fs) -> fs) proved;
        evidence =
          List.map (fun (resource, level, _) -> { subject = Obligation resource; level }) proved;
      }
