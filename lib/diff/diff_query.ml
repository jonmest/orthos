open Ears.Ast
open Smt
module Ts = Transition_system
module F = Ears.Finding
open Diff_types

(* Both specs over one vocabulary: a pre-state and a step of each, which
   share every constant the specs share. The specs as written ([o_orig],
   [n_orig]) are what reports show; the elaborated ones, in the symbolic
   specs, are what the queries read. *)
type env = {
  ctx : Z3.context;
  o_orig : spec;
  n_orig : spec;
  o_sym : Symbolic.t;
  n_sym : Symbolic.t;
  o_ts : Ts.t;
  n_ts : Ts.t;
  o_s : Symbolic.state;
  n_s : Symbolic.state;
  o_e : Ts.step;
  n_e : Ts.step;
  valid : Z3.Expr.expr list;
      (** the pre-state is valid in both specs (its status a state of both, every invariant of both
          holding), and both steps are well formed *)
  mutable gave_up : string list;  (** newest first *)
}

let o_spec env = Symbolic.spec env.o_sym
let n_spec env = Symbolic.spec env.n_sym
let conj env = Z3.Boolean.mk_and env.ctx
let disj env = Z3.Boolean.mk_or env.ctx
let neg env = Z3.Boolean.mk_not env.ctx
let truth env = Z3.Boolean.mk_true env.ctx

(* Two terms of the specs differ; terms of different sorts (a payload
   whose type changed) always do *)
let differ env a b =
  if Z3.Sort.equal (Z3.Expr.get_sort a) (Z3.Expr.get_sort b) then
    neg env (Z3.Boolean.mk_eq env.ctx a b)
  else truth env

type answer = Sat of Z3.Model.model | Unsat

(* Satisfiable? With a model that keeps the [shown] terms small. Z3 giving
   up is recorded under [what] and read as unsatisfiable: no change is
   claimed. *)
let check env ~what ?(shown = []) constraints =
  let solver = Minimal.solver env.ctx in
  Symbolic.add env.n_sym solver constraints;
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> Unsat
  | UNKNOWN ->
      env.gave_up <- (what ^ ": " ^ Z3.Solver.get_reason_unknown solver) :: env.gave_up;
      Unsat
  | SATISFIABLE -> (
      let small = if shown = [] then None else Minimal.model env.n_sym constraints ~shown in
      match (small, Z3.Solver.get_model solver) with
      | Some m, _ | None, Some m -> Sat m
      | None, None -> Unsat)

let holds env ~what constraints =
  match check env ~what constraints with Sat _ -> true | Unsat -> false

type side = Old | New

(* The fields among [names] that a witness shows, in the new spec's order
   and then the old one's: a field both specs share reads once, from the
   new spec; one they declare differently reads from each *)
let shown_fields env names =
  let pick (spec : spec) =
    List.filter (fun (f, ty) -> List.mem f names && is_shown_in_full ty) spec.fields
  in
  List.map (fun f -> (New, f)) (pick (n_spec env))
  @ List.filter_map
      (fun ((name, _) as f) ->
        if List.mem_assoc name (n_spec env).fields && Symbolic.shares_field env.o_sym name then None
        else Some (Old, f))
      (pick (o_spec env))

let declared_params (spec : spec) event =
  match find_signature event spec.events with Some s -> s.sig_params | None -> []

(* The event's params in each spec that handles it, with the spec that
   reads them: the new spec's, then any the old spec has alone *)
let shown_params env event =
  let side ts e sym spec =
    if List.mem event (Ts.events ts) then
      List.map
        (fun (p, ty) -> (p, ty, List.assoc p (Ts.params_of e event), sym))
        (declared_params spec event)
    else []
  in
  let news = side env.n_ts env.n_e env.n_sym (n_spec env) in
  news
  @ List.filter
      (fun (_, _, z, _) -> not (List.exists (fun (_, _, z', _) -> Z3.Expr.equal z z') news))
      (side env.o_ts env.o_e env.o_sym (o_spec env))

let read_witness env model ~fields ~params : witness =
  (* A payload field is shown only in the states that hold it *)
  let held = function
    | New, (name, _) -> Symbolic.holds_field env.n_sym model env.n_s name
    | Old, (name, _) -> Symbolic.holds_field env.o_sym model env.o_s name
  in
  List.map
    (fun (side, ((name, _) as f)) ->
      match side with
      | New -> (name, Symbolic.read_field env.n_sym model env.n_s ~candidates:[] f)
      | Old ->
          let label = if List.mem_assoc name (n_spec env).fields then name ^ " (old)" else name in
          (label, Symbolic.read_field env.o_sym model env.o_s ~candidates:[] f))
    (List.filter held fields)
  @ List.map (fun (p, ty, z, sym) -> (p, Symbolic.read_value sym model ty z)) params

(* A witness of the constraints, showing the fields among [names] and the
   event's params *)
let witness_of env ~what ~names ?event constraints =
  let fields = shown_fields env names in
  let params = match event with Some e -> shown_params env e | None -> [] in
  let shown =
    List.concat_map
      (fun (side, (name, _)) ->
        Symbolic.field_terms (match side with New -> env.n_s | Old -> env.o_s) name)
      fields
    @ List.map (fun (_, _, z, _) -> z) params
  in
  match check env ~what ~shown constraints with
  | Sat model -> Some (read_witness env model ~fields ~params)
  | Unsat -> None

(* How the inputs [after] admits compare with those [before] admits, under
   [context] *)
let compare_sets env ~what ~names ?event ~context before after =
  let admitted = witness_of env ~what ~names ?event (context @ [ after; neg env before ])
  and excluded = witness_of env ~what ~names ?event (context @ [ before; neg env after ]) in
  match (admitted, excluded) with
  | None, None -> Same
  | Some w, None -> Wider w
  | None, Some w -> Narrower w
  | Some admitted, Some excluded -> Different { admitted; excluded }
