open Ears.Ast
module F = Ears.Finding
module Emap = Ears.Equiv_map
module S = Smt.Symbolic
open Equiv_issue

type answer = Sat of Z3.Model.model | Unsat | Gave_up of string

(* A clause of [m] or [r] over symbolic states *)
type compiled = {
  clause : Emap.clause;
  applies : S.state -> Z3.Expr.expr;
      (** the state is in the clause's source state, its guard holds, and no earlier clause of the
          state applies *)
  image : S.state -> S.state;
}

type env = {
  ctx : Z3.context;
  o : S.t;
  n : S.t;
  o_written : spec;
  n_written : spec;
  configs : (string * Z3.Expr.expr) list;  (** one term per configuration value, for every state *)
  basis : string list;
  forward : compiled list;
  reverse : compiled list;
  mutable tags : int;
  mutable issues : issue list;  (** newest first *)
}

let conj env = Z3.Boolean.mk_and env.ctx
let disj env = Z3.Boolean.mk_or env.ctx
let neg env = Z3.Boolean.mk_not env.ctx
let truth env = Z3.Boolean.mk_true env.ctx
let add env i = env.issues <- i :: env.issues

let fresh_tag env prefix =
  env.tags <- env.tags + 1;
  Printf.sprintf "%s%d" prefix env.tags

(* Every state reads the same configuration values *)
let align configs st = List.fold_left (fun st (c, z) -> S.set_field st c z) st configs
let fresh env sym prefix = align env.configs (S.fresh_state sym ~tag:(fresh_tag env prefix))

let holds model z =
  match Z3.Model.eval model z true with Some v -> Z3.Boolean.is_true v | None -> false

let check env ~shown constraints =
  let solver = Smt.Minimal.solver env.ctx in
  (* The contracts of pure functions, instantiated at every call *)
  S.add env.o solver constraints;
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> Unsat
  | UNKNOWN -> Gave_up (Z3.Solver.get_reason_unknown solver)
  | SATISFIABLE -> (
      match Smt.Minimal.model env.o constraints ~shown with
      | Some m -> Sat m
      | None -> (
          match Z3.Solver.get_model solver with Some m -> Sat m | None -> Gave_up "no model"))

let gave_up env what reason =
  add env
    (issue ~side:New F.Unknown []
       "Z3 gave up while checking %s (%s), so equivalence is not established" what reason)

(* The terms a witness of the state shows, made small *)
let shown_terms sym st =
  List.concat_map
    (fun (f, ty) -> if is_shown_in_full ty then S.field_terms st f else [])
    (S.spec sym).fields

let state_witness sym model st =
  S.read_state sym model st ~candidates:(fun _ -> []) @ S.read_configs sym model st

let status_of witness =
  match List.assoc_opt state_field witness with
  | Some (F.State s) -> Some s
  | Some (F.Int _ | F.Bool _ | F.String _ | F.Enum _ | F.Set _ | F.Map _ | F.Opaque _) | None ->
      None

(* --- The map over symbolic states --- *)

(* The clauses of one direction, from [from] (written as [written]) into
   [into] *)
let compile env ~from ~into ~(written : spec) (clauses : Emap.clause list) =
  let elaborate e = Ears.Elaborate.expr written e in
  let guard (c : Emap.clause) st =
    match c.guard with Some g -> S.lower from st [] (elaborate g) | None -> truth env
  in
  let into_spec = S.spec into in
  (* A field of an enum the other spec does not declare alike is set to a
     literal of [into]'s, which only [into] can lower *)
  let foreign f =
    match List.assoc_opt f into_spec.fields with
    | Some (TEnum e) -> not (enum_alike (S.spec from) into_spec e)
    | Some (TInt | TBool | TString | TState _ | TRef _ | TNamed _ | TSet _ | TMap _) | None -> false
  in
  List.map
    (fun (c : Emap.clause) ->
      let earlier =
        let rec take = function
          | [] -> []
          | c' :: rest -> if c' == c then [] else c' :: take rest
        in
        List.filter (fun (c' : Emap.clause) -> c'.source = c.source) (take clauses)
      in
      let applies st =
        conj env
          (S.in_state from st c.source :: guard c st
          :: List.map (fun c' -> neg env (guard c' st)) earlier)
      in
      let image st =
        let literals, fields =
          List.fold_right
            (fun (f, (source : Ears.Migration_plan.source)) (lits, fs) ->
              match source with
              | Computed e when foreign f -> ((f, e) :: lits, (f, Ears.Migration_plan.Unset) :: fs)
              | Computed e -> (lits, (f, Ears.Migration_plan.Computed (elaborate e)) :: fs)
              | Carried | Host _ | Empty | Unset -> (lits, (f, source) :: fs))
            c.fields ([], [])
        in
        let st', _ =
          S.migrate ~old_spec:from into st ~tag:(fresh_tag env "map") ~target:c.target fields
        in
        List.fold_left
          (fun st' (f, e) -> S.set_field st' f (S.lower into st' [] e))
          (align env.configs st') literals
      in
      { clause = c; applies; image })
    clauses

(* [b] is the image of [a] under the clauses *)
let image_is env ~into clauses a b =
  disj env (List.map (fun c -> conj env [ c.applies a; S.equal into b (c.image a) ]) clauses)

let covered env clauses a = disj env (List.map (fun c -> c.applies a) clauses)
let maps env x y = image_is env ~into:env.n env.forward x y

(* --- Predicates over states, as named parts --- *)

let conj_of sym zs = Z3.Boolean.mk_and (S.context sym) zs
let types sym st = ("the field types", conj_of sym (S.domain_axioms sym st))
let restorable sym st = types sym st :: S.invariants sym st

let creatable sym st =
  ( "the initial declaration",
    conj_of sym (S.initial_declaration sym st :: S.empty_collections sym st) )
  :: restorable sym st

let basis env x =
  S.domain_axioms env.o x
  @ List.filter_map
      (fun (id, z) -> if List.mem id env.basis then Some z else None)
      (S.invariants env.o x)

let all_of env parts = conj env (List.map snd parts)
