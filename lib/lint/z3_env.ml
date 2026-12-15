open Ears.Ast
open Ears.Finding
open Smt
module Ts = Transition_system

(* Group items by key, preserving first-occurrence order of keys and items *)
let group_by key items =
  List.fold_left
    (fun acc x ->
      let k = key x in
      if List.mem_assoc k acc then
        List.map (fun (k', xs) -> if k' = k then (k', xs @ [ x ]) else (k', xs)) acc
      else acc @ [ (k, [ x ]) ])
    [] items

let rec pairs = function [] -> [] | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

(* An event rule with the declared params of its event *)
type event_rule = {
  rule : rule;
  event : string;
  params : (string * ty) list;
  guard : expr option;
  outcome : outcome;
}

let event_rules (spec : spec) =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | EventDriven { event; guard; outcome; _ } ->
          let params =
            match find_signature event spec.events with
            | Some s -> s.sig_params
            | None ->
                invalid_arg
                  ("Z3_env: " ^ event
                 ^ " has a rule but no declaration; the type checker guarantees every rule's event \
                    is declared")
          in
          Some { rule; event; params; guard; outcome }
      | Ubiquitous _ | StateDriven _ | StateForbidEmit _ | Temporal _ -> None)
    spec.rules

(* Everything the checks share: one symbolic pre-state [s] and one step [e]
   whose params every rule of an event reads *)
type env = {
  spec : spec;
  sym : Symbolic.t;
  ts : Ts.t;
  ctx : Z3.context;
  s : Symbolic.state;
  e : Ts.step;
  axioms : Z3.Expr.expr list;
  invariants : (string * Z3.Expr.expr) list;
  bg : Z3.Solver.solver;
  bg_tracked : Z3.Solver.solver;
  depth : int;  (** bounded model checking depth; 0 disables it *)
  bmc_budget_ms : int;  (** bounded model checking time budget in ms; 0 disables it *)
  imported_specs : (string * spec) list;
}

let line_of env id =
  List.find_map (fun (r : rule) -> if r.id = id then Some r.line else None) env.spec.rules

let finding env ?witness ?counterexample ?state ?event ?suggestion severity kind rule_ids message =
  let line = match rule_ids with id :: _ -> line_of env id | [] -> None in
  make ?witness ?counterexample ?line ?state ?event ?suggestion severity kind rule_ids message

let unknown env solver rule_ids what =
  finding env Error Unknown rule_ids
    (Printf.sprintf "Z3 returned unknown while checking %s: %s" what
       (Z3.Solver.get_reason_unknown solver))

let mk_solver ctx = Z3.Solver.mk_simple_solver ctx
let solver env = mk_solver env.ctx

(* A solver with the domain axioms and the invariants, each invariant
   tracked under its rule ID when [tracked] *)
let mk_background ~sym ~axioms ~invariants ~tracked =
  let ctx = Symbolic.context sym in
  let s = mk_solver ctx in
  Symbolic.add sym s axioms;
  List.iter
    (fun (id, z) ->
      if tracked then Symbolic.assert_and_track sym s z (Z3.Boolean.mk_const_s ctx id)
      else Symbolic.add sym s [ z ])
    invariants;
  s

let background ?(tracked = false) env =
  mk_background ~sym:env.sym ~axioms:env.axioms ~invariants:env.invariants ~tracked

let with_solver s f =
  Z3.Solver.push s;
  Fun.protect ~finally:(fun () -> Z3.Solver.pop s 1) (fun () -> f s)

(* The names of the tracked assertions in the unsat core, unquoted: Z3
   prints a name with [:] (a field role's rule) as [|f:money|] *)
let core solver =
  Z3.Solver.get_unsat_core solver
  |> List.map (fun e -> Z3.Symbol.to_string (Z3.FuncDecl.get_name (Z3.Expr.get_func_decl e)))

let typed_params env event =
  let declared =
    match find_signature event env.spec.events with Some s -> s.sig_params | None -> []
  in
  let bound = Ts.params_of env.e event in
  List.map (fun (p, ty) -> (p, List.assoc p bound, ty)) declared

(* A model of [solver] as a witness: the listed scalar fields of the
   pre-state (in declaration order), then the params *)
let witness_of env solver ~fields ~params =
  match Z3.Solver.get_model solver with
  | None -> None
  | Some model ->
      let read ty z = Symbolic.read_value env.sym model ty z in
      Some
        (List.filter_map
           (fun (name, ty) ->
             if
               is_shown_in_full ty && List.mem name fields
               && Symbolic.holds_field env.sym model env.s name
             then Some (name, Symbolic.read_field env.sym model env.s ~candidates:[] (name, ty))
             else None)
           env.spec.fields
        @ List.map (fun (p, z, ty) -> (p, read ty z)) params)

(* Entity fields read by a rule's guard (event params excluded) *)
let guard_fields le =
  match le.guard with
  | None -> []
  | Some g -> List.filter (fun v -> not (List.mem_assoc v le.params)) (expr_vars [] g)

let guard env le = Ts.guard env.ts env.s env.e le.rule.id
