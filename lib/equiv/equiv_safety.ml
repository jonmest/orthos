open Ears.Ast
module F = Ears.Finding
module Emap = Ears.Equiv_map
module S = Smt.Symbolic
open Equiv_issue
open Equiv_env
open Equiv_steps

type site_kind =
  | Lookup of Z3.Expr.expr  (** the key is in the map *)
  | Precondition of Z3.Expr.expr  (** the pure function's [requires] holds *)
  | Arith of { operands : Z3.Expr.expr list; result : Z3.Expr.expr }

type site = {
  where : string;
  rule : string option;
  expr : expr;
  pc : Z3.Expr.expr;
  kind : site_kind;
}

let is_partial_map sym name =
  match List.assoc_opt name (S.spec sym).fields with
  | Some (TMap _ as ty) -> not (is_total_map ty)
  | Some (TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ | TSet _) | None -> false

(* The [requires] of the pure function [fn] at the arguments *)
let requires sym st fn args =
  match find_fn fn (S.spec sym) with
  | Some f ->
      let bound = List.combine (List.map fst f.fn_params) args in
      Some (Z3.Boolean.mk_and (S.context sym) (List.map (S.lower sym st bound) f.fn_requires))
  | None -> None

(* The lookups, pure function calls and Int sums and differences an
   expression evaluates, each
   with the condition under which it is evaluated: [and] and [or]
   short-circuit, left to right *)
let rec sites env sym st params ~where ~rule pc e =
  let sub pc e = sites env sym st params ~where ~rule pc e in
  let lower = S.lower sym st params in
  let site kind = { where; rule; expr = e; pc; kind } in
  match e with
  | BinOp (And, l, r) -> sub pc l @ sub (conj env [ pc; lower l ]) r
  | BinOp (Or, l, r) -> sub pc l @ sub (conj env [ pc; neg env (lower l) ]) r
  | BinOp (Implies, l, r) -> sub pc l @ sub (conj env [ pc; lower l ]) r
  | BinOp ((Add | Sub | Mul | Div | Mod), l, r) ->
      sub pc l @ sub pc r @ [ site (Arith { operands = [ lower l; lower r ]; result = lower e }) ]
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte), l, r) | In (l, r) -> sub pc l @ sub pc r
  | Index (m, k) -> (
      sub pc m @ sub pc k
      @
      match m with
      | Var name when (not (List.mem_assoc name params)) && is_partial_map sym name ->
          [ site (Lookup (lower (In (k, m)))) ]
      | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
      | BinOp _ | In _ | Index _ | Not _ | FieldAccess _ | Call _ ->
          [])
  | Not e | FieldAccess (e, _) | Quant (_, _, _, e) -> sub pc e
  | Call (fn, args) ->
      List.concat_map (sub pc) args
      @ Option.fold ~none:[]
          ~some:(fun z -> [ site (Precondition z) ])
          (requires sym st fn (List.map lower args))
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ -> []

(* What [step] evaluates on the event: each rule's guard when the earlier
   ones did not hold, and its updates and command arguments when it fires *)
let step_sites env sym st params event =
  let rules = event_rules (S.spec sym) event in
  let guards = List.map (fun (_, g, _) -> guard_of env sym st params g) rules in
  List.concat
    (List.mapi
       (fun i ((r : rule), g, outcome) ->
         let pre = conj env (List.map (neg env) (List.filteri (fun j _ -> j < i) guards)) in
         let fires = conj env [ pre; List.nth guards i ] in
         let at where pc e = sites env sym st params ~where ~rule:(Some r.id) pc e in
         Option.fold ~none:[] ~some:(at (Printf.sprintf "the guard of %s" r.id) pre) g
         @
         match outcome with
         | Transition { updates; commands; _ } ->
             List.concat_map
               (fun (f, e) -> at (Printf.sprintf "the update of %s in %s" f r.id) fires e)
               updates
             @ List.concat_map
                 (fun c ->
                   List.concat_map
                     (at (Printf.sprintf "the arguments of %s in %s" c.cmd_name r.id) fires)
                     c.cmd_args)
                 commands
         | Reject _ | Ignore _ -> [])
       rules)

(* What [restore] evaluates: every invariant, a state-driven one in its
   state *)
let restore_sites env sym st =
  List.concat_map
    (fun (r : rule) ->
      let at pc e =
        sites env sym st []
          ~where:(Printf.sprintf "invariant %s (which `restore` checks)" r.id)
          ~rule:(Some r.id) pc e
      in
      match r.kind with
      | Ubiquitous { predicate; _ } -> at (truth env) predicate
      | StateDriven { state; predicate; _ } -> at (S.in_state sym st state) predicate
      | StateForbidEmit _ | Temporal _ | EventDriven _ -> [])
    (S.spec sym).rules

(* What [create] evaluates besides the invariants: the initial [where] *)
let create_sites env sym st =
  match (S.spec sym).initial.init_where with
  | Some w ->
      sites env sym st [] ~where:"the initial declaration (which `create` checks)" ~rule:None
        (truth env) w
  | None -> []

let crashes env = function
  | { kind = Lookup holds | Precondition holds; pc; _ } -> Some (conj env [ pc; neg env holds ])
  | { kind = Arith _; _ } -> None

(* OCaml's native Int is 63-bit, Rust's i64: the first bound a generated
   core traps on *)
let max_int_z env = Z3.Arithmetic.Integer.mk_numeral_s env.ctx (string_of_int max_int)
let min_int_z env = Z3.Arithmetic.Integer.mk_numeral_s env.ctx (string_of_int min_int)

let fits env z =
  conj env
    [ Z3.Arithmetic.mk_le env.ctx (min_int_z env) z; Z3.Arithmetic.mk_le env.ctx z (max_int_z env) ]

let overflows env = function
  | { kind = Arith { operands; result }; pc; _ } ->
      Some (conj env (pc :: neg env (fits env result) :: List.map (fits env) operands))
  | { kind = Lookup _ | Precondition _; _ } -> None

(* The new spec's lookups that read a missing key, and calls whose
   [requires] fails, where the old spec's do neither, in a context:
   [witness] reads a model *)
let unsafe_lookups env ~context ~old_crash ~witness new_sites =
  List.iter
    (fun s ->
      match crashes env s with
      | None -> ()
      | Some crash -> (
          match check env ~shown:[] (context @ [ crash; neg env old_crash ]) with
          | Unsat -> ()
          | Gave_up reason -> gave_up env (string_of_expr s.expr) reason
          | Sat model -> (
              let w, state, event = witness model in
              let line = Option.bind s.rule (line_of env.n_written)
              and ids = Option.to_list s.rule in
              match s.kind with
              | Lookup _ | Arith _ ->
                  add env
                    (issue ~side:New ?line ?witness:w ?state ?event F.EquivUnsafeLookup ids
                       "the new spec reads %s in %s where the map holds no such key (the witness), \
                        and the old spec reads no missing key there: generated Rust panics and \
                        OCaml raises on it"
                       (string_of_expr s.expr) s.where)
              | Precondition _ ->
                  add env
                    (issue ~side:New ?line ?witness:w ?state ?event F.EquivUnsafeCall ids
                       "the new spec calls %s in %s with arguments its `requires` refuses (the \
                        witness), and the old spec makes no such call there: the generated core \
                        fails the step with a contract violation"
                       (string_of_expr s.expr) s.where))))
    new_sites

(* Every Int sum or difference a spec computes, as written after
   elaboration *)
let arithmetic_terms (spec : spec) =
  let terms acc e =
    fold_expr
      (fun acc x ->
        match binop_of x with
        | Some (Add | Sub | Mul | Div | Mod) -> string_of_expr x :: acc
        | Some (And | Or | Implies | Eq | Neq | Lt | Lte | Gt | Gte) | None -> acc)
      acc e
  in
  let rule_exprs (r : rule) =
    match r.kind with
    | Ubiquitous { predicate; _ } | StateDriven { predicate; _ } -> [ predicate ]
    | EventDriven { guard; outcome; _ } -> (
        Option.to_list guard
        @
        match outcome with
        | Transition { updates; commands; _ } ->
            List.map snd updates @ List.concat_map (fun c -> c.cmd_args) commands
        | Reject _ | Ignore _ -> [])
    | StateForbidEmit _ | Temporal _ -> []
  in
  List.fold_left terms []
    (List.concat_map rule_exprs spec.rules
    @ Option.to_list spec.initial.init_where
    @ List.filter_map (fun c -> c.config_where) spec.configs)

let new_arithmetic env ~known ~context ~witness new_sites =
  List.iter
    (fun s ->
      match overflows env s with
      | Some overflow when not (List.mem (string_of_expr s.expr) known) ->
          let w, state, event =
            match check env ~shown:[] (context @ [ overflow ]) with
            | Sat model -> witness model
            | Unsat | Gave_up _ -> (None, None, None)
          in
          let how =
            match w with
            | Some _ ->
                "; with the values in the witness it overflows the generated core's checked Int \
                 (63-bit in OCaml, i64 in Rust)"
            | None -> ""
          in
          add env
            (issue ~side:New
               ?line:(Option.bind s.rule (line_of env.n_written))
               ?witness:w ?state ?event F.EquivNewArithmetic (Option.to_list s.rule)
               "the new spec computes %s in %s, which the old spec never computes%s"
               (string_of_expr s.expr) s.where how)
      | Some _ | None -> ())
    new_sites

let runtime_safety env (events : signature list) =
  let known = arithmetic_terms (S.spec env.o) in
  let reported = ref [] in
  (* A site reported once, though several events evaluate it *)
  let once sites =
    List.filter
      (fun s ->
        let key =
          ( s.where,
            string_of_expr s.expr,
            match s.kind with Lookup _ -> 0 | Arith _ -> 1 | Precondition _ -> 2 )
        in
        if List.mem key !reported then false
        else (
          reported := key :: !reported;
          true))
      sites
  in
  List.iter
    (fun (s : signature) ->
      let input = event_input env s in
      let x = fresh env env.o "x" and y = fresh env env.n "y" in
      let context = basis env x @ [ maps env x y; input.well_formed ] in
      let witness model =
        let w = state_witness env.o model x @ params_witness env model input in
        (Some w, status_of w, Some input.event)
      in
      let new_sites = once (step_sites env env.n y input.params input.event) in
      let old_crash =
        disj env (List.filter_map (crashes env) (step_sites env env.o x input.params input.event))
      in
      unsafe_lookups env ~context ~old_crash ~witness new_sites;
      new_arithmetic env ~known ~context ~witness new_sites)
    events;
  (* [restore] and [create] evaluate the invariants and the initial
     declaration on any typed record *)
  let outside ~extra sites_of =
    let y = fresh env env.n "y" in
    let new_sites = once (sites_of env.n y) in
    let old_crash x = disj env (List.filter_map (crashes env) (sites_of env.o x)) in
    let context =
      (snd (types env.n y) :: extra y)
      @ [
          disj env
            (List.map
               (fun c ->
                 let x = c.image y in
                 conj env [ c.applies y; neg env (old_crash x) ])
               env.reverse);
        ]
    in
    let witness model =
      let w = state_witness env.n model y in
      (Some w, status_of w, None)
    in
    unsafe_lookups env ~context ~old_crash:(Z3.Boolean.mk_false env.ctx) ~witness new_sites;
    new_arithmetic env ~known ~context ~witness new_sites
  in
  outside ~extra:(fun _ -> []) (fun sym st -> restore_sites env sym st);
  outside
    ~extra:(fun y ->
      S.in_state env.n y (S.spec env.n).initial.init_state :: S.empty_collections env.n y)
    (fun sym st -> create_sites env sym st);
  (* A configuration value's [where] reads only configuration values *)
  let y = fresh env env.n "y" in
  new_arithmetic env ~known ~context:[]
    ~witness:(fun _ -> (None, None, None))
    (once
       (List.concat_map
          (fun c ->
            Option.fold ~none:[]
              ~some:
                (sites env env.n y []
                   ~where:(Printf.sprintf "the where of configuration value %s" c.config_name)
                   ~rule:None (truth env))
              c.config_where)
          (S.spec env.n).configs))
