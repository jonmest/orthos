open Ears.Ast
open Symbolic_context
open Symbolic_state
open Symbolic_lower

(* The spec's pure functions as uninterpreted functions, each named [fn:f],
   or with the side's prefix when [own f] *)
let with_fns ~own t =
  let fns =
    List.map
      (fun f ->
        let symbol =
          if own f.fn_name then own_symbol t ("fn:" ^ f.fn_name) else "fn:" ^ f.fn_name
        in
        let formals =
          List.map
            (fun (x, ty) -> Z3.Expr.mk_const_s t.ctx (symbol ^ "#" ^ x) (sort_of_ty t ty))
            f.fn_params
        in
        let decl =
          Z3.FuncDecl.mk_func_decl_s t.ctx symbol
            (List.map (fun (_, ty) -> sort_of_ty t ty) f.fn_params)
            (sort_of_ty t f.fn_result)
        in
        let params = List.combine (List.map fst f.fn_params) formals in
        let result = Z3.FuncDecl.apply decl formals in
        let holds ~params es = Z3.Boolean.mk_and t.ctx (List.map (lower t [] params) es) in
        let contract =
          Z3.Boolean.mk_implies t.ctx (holds ~params f.fn_requires)
            (holds ~params:((result_name, result) :: params) f.fn_ensures)
        in
        (f.fn_name, { decl; formals; contract }))
      t.spec.fns
  in
  { t with fns; contract_fns = List.map snd fns }

let create ?imported_specs ?obligations ?temporal ?correlation spec =
  with_fns
    ~own:(fun _ -> false)
    (create_without_fns ?imported_specs ?obligations ?temporal ?correlation spec)

(* A pure function both versions declare with the same signature is one
   function of the pair, so a rule that makes the same call computes the
   same value in both; where the contracts differ, the queries over both
   assume both (an implementation that meets each version's contract), and
   the diff compares the contracts themselves clause by clause. A function
   whose signature changed is each side's own *)
let create_pair ?old_imports ?new_imports ?obligations ?config_changes old_spec new_spec =
  let o, n =
    create_pair_without_fns ?old_imports ?new_imports ?obligations ?config_changes old_spec new_spec
  in
  let alike name =
    match (find_fn name o.spec, find_fn name n.spec) with
    | Some f, Some g ->
        List.length f.fn_params = List.length g.fn_params
        && List.for_all2
             (fun (x, a) (y, b) -> x = y && same_ty o.spec n.spec a b)
             f.fn_params g.fn_params
        && same_ty o.spec n.spec f.fn_result g.fn_result
    | Some _, None | None, Some _ | None, None -> false
  in
  let o = with_fns ~own:(fun name -> not (alike name)) o in
  let n = with_fns ~own:(fun name -> not (alike name)) n in
  let all =
    List.fold_left
      (fun acc f ->
        if
          List.exists
            (fun g -> Z3.FuncDecl.equal g.decl f.decl && Z3.Expr.equal g.contract f.contract)
            acc
        then acc
        else acc @ [ f ])
      [] (o.contract_fns @ n.contract_fns)
  in
  ({ o with contract_fns = all }, { n with contract_fns = all })

(* The contract's instance at every call of a pure function in the
   formulas (in the arguments of calls too): what makes a call's value one
   the contract allows. A call under a quantifier is left alone: its
   arguments are bound there. *)
let imported_state_bounds t alias z =
  match List.assoc_opt alias t.imported_specs with
  | Some imp when imp.states <> [] ->
      Some
        (Z3.Boolean.mk_and t.ctx
           [
             Z3.Arithmetic.mk_ge t.ctx z (int t 0);
             Z3.Arithmetic.mk_lt t.ctx z (int t (List.length imp.states));
           ])
  | _ -> None

(* Find the sub-machine alias (and matching [__keys] array when [arr] is a
   plain state constant) if [arr] is a [__status] array for a [Map<K, SubSpec>]
   field of [t.spec]. *)
let status_array_info t arr =
  let ast = Z3.Expr.ast_of_expr arr in
  if Z3.AST.get_ast_kind ast <> Z3enums.APP_AST then None
  else
    let decl = Z3.Expr.get_func_decl arr in
    match Z3.FuncDecl.get_decl_kind decl with
    | Z3enums.OP_UNINTERPRETED ->
        let sym_name = Z3.Symbol.to_string (Z3.FuncDecl.get_name decl) in
        let base, suffix =
          match String.index_opt sym_name '@' with
          | Some i -> (String.sub sym_name 0 i, String.sub sym_name i (String.length sym_name - i))
          | None -> (sym_name, "")
        in
        let stripped =
          if t.names.prefix <> "" && String.starts_with ~prefix:t.names.prefix base then
            String.sub base (String.length t.names.prefix)
              (String.length base - String.length t.names.prefix)
          else base
        in
        List.find_map
          (fun (fname, ty) ->
            match ty with
            | TMap (kt, TRef alias) when stripped = status_name fname ->
                let keys_sym = t.names.prefix ^ keys_name fname ^ suffix in
                let keys_sort =
                  Z3.Z3Array.mk_sort t.ctx (sort_of_ty t kt) (Z3.Boolean.mk_sort t.ctx)
                in
                Some (alias, Z3.Expr.mk_const_s t.ctx keys_sym keys_sort)
            | TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _ ->
                None)
          t.spec.fields
    | _ -> None

let contracts t formulas =
  let has_ref_maps =
    List.exists
      (fun (_, ty) ->
        match ty with
        | TMap (_, TRef _) -> true
        | TInt | TBool | TString | TState _ | TSet _ | TMap _ | TRef _ | TEnum _ | TNamed _ -> false)
      t.spec.fields
  in
  if t.contract_fns = [] && not has_ref_maps then []
  else
    let seen = Hashtbl.create 64 in
    let instances = ref [] in
    let rec walk z =
      let ast = Z3.Expr.ast_of_expr z in
      let id = Z3.AST.get_id ast in
      if Z3.AST.get_ast_kind ast = Z3enums.APP_AST && not (Hashtbl.mem seen id) then (
        Hashtbl.add seen id ();
        let args = Z3.Expr.get_args z in
        List.iter walk args;
        let decl = Z3.Expr.get_func_decl z in
        (* Pure function contracts *)
        List.iter
          (fun f ->
            if Z3.FuncDecl.equal f.decl decl then
              instances := Z3.Expr.substitute f.contract f.formals args :: !instances)
          t.contract_fns;
        (* LINT-12: quantifier-free bounds for present keys of Map<K, SubSpec>:
           select(m__keys, k) => 0 <= select(m__status, k) < |imported states|. *)
        if
          has_ref_maps
          && Z3.FuncDecl.get_decl_kind decl = Z3enums.OP_SELECT
          && Z3.Sort.equal (Z3.Expr.get_sort z) (Z3.Arithmetic.Integer.mk_sort t.ctx)
        then
          match args with
          | [ arr; key ] -> (
              match status_array_info t arr with
              | Some (alias, keys_arr) -> (
                  match imported_state_bounds t alias z with
                  | Some bound ->
                      let present = Z3.Z3Array.mk_select t.ctx keys_arr key in
                      instances := Z3.Boolean.mk_implies t.ctx present bound :: !instances
                  | None -> ())
              | None -> ())
          | _ -> ())
    in
    List.iter walk formulas;
    List.rev !instances

let with_contracts t formulas = formulas @ contracts t formulas
let add t solver formulas = Z3.Solver.add solver (with_contracts t formulas)

let assert_and_track t solver formula label =
  Z3.Solver.assert_and_track solver formula label;
  Z3.Solver.add solver (contracts t [ formula ])

(* The configuration values satisfy their [where], and in a pair what a
   migration's config change says of this side's value *)
let config_axioms t (state : state) =
  List.filter_map (fun c -> Option.map (lower t state []) c.config_where) t.spec.configs
  @ List.map (fun (_, p) -> lower t state [] p) t.config_changes

(* The value a configuration value has once a migration changed it: one
   constant, the same for every migrated entity *)
let new_config_values t =
  List.filter_map
    (fun (name, _) ->
      Option.map
        (fun c ->
          (name, Z3.Expr.mk_const_s t.ctx ("config:new." ^ name) (sort_of_ty t c.config_ty)))
        (find_config name t.spec))
    t.config_changes

(* The spec's states are the first indices of the numbering, unless it
   is the newer of a pair that dropped or reordered states *)
let in_range t z =
  let count = List.length t.spec.states in
  if List.filteri (fun i _ -> i < count) t.numbering = t.spec.states then
    Z3.Boolean.mk_and t.ctx
      [ Z3.Arithmetic.mk_ge t.ctx z (int t 0); Z3.Arithmetic.mk_lt t.ctx z (int t count) ]
  else
    Z3.Boolean.mk_or t.ctx
      (List.map (fun s -> Z3.Boolean.mk_eq t.ctx z (state_value t s)) t.spec.states)

(* The Int term lies in the range *)
let within_range t { lo; hi } z =
  Z3.Boolean.mk_and t.ctx
    (Option.to_list (Option.map (fun l -> Z3.Arithmetic.mk_ge t.ctx z (int t l)) lo)
    @ Option.to_list (Option.map (fun h -> Z3.Arithmetic.mk_le t.ctx z (int t h)) hi))

(* A value of the type is in its range; [None] for a type without one *)
let typed_value t ty z = Option.map (fun r -> within_range t r z) (range_of ty)

(* What every state satisfies: a state-typed field holds a declared
   state, a field of a range type a value in its range (while the state
   holds it), and the configuration values are in the ranges of their
   types and satisfy their [where]. The range of a field is an
   assumption here because lint proves it of every assignment
   ([range-violation]) and every initial state satisfies it. *)
let domain_axioms t (state : state) =
  List.filter_map
    (fun (name, ty) ->
      match ty with
      | TState _ -> Some (in_range t (term state name))
      | TNamed _ ->
          Option.map
            (fun holds ->
              match exists_in t state name with
              | Some held -> Z3.Boolean.mk_implies t.ctx held holds
              | None -> holds)
            (typed_value t ty (term state name))
      | TInt | TBool | TString | TEnum _ | TSet _ | TMap _ | TRef _ -> None)
    t.spec.fields
  @ List.filter_map (fun c -> typed_value t c.config_ty (term state c.config_name)) t.spec.configs
  @ config_axioms t state

let in_state t state name = Z3.Boolean.mk_eq t.ctx (status state) (state_value t name)

let invariants t state =
  List.filter_map
    (fun (rule : rule) ->
      match rule.kind with
      | Ubiquitous { predicate; _ } -> Some (rule.id, lower t state [] predicate)
      | StateDriven { state = s; predicate; _ } ->
          Some
            (rule.id, Z3.Boolean.mk_implies t.ctx (in_state t state s) (lower t state [] predicate))
      | StateForbidEmit _ | Temporal _ | EventDriven _ -> None)
    t.spec.rules

let initial_declaration t state =
  let init = t.spec.initial in
  Z3.Boolean.mk_and t.ctx
    (in_state t state init.init_state
    :: Option.to_list (Option.map (lower t state []) init.init_where))

(* The field holds no element (a Set) or no key (a partial Map) *)
let empty_field t state (name, ty) =
  let empty name elem_ty =
    Z3.Boolean.mk_eq t.ctx (term state name)
      (Z3.Z3Array.mk_const_array t.ctx (sort_of_ty t elem_ty) (Z3.Boolean.mk_false t.ctx))
  in
  match ty with
  | TSet et -> [ empty name et ]
  | TMap (kt, TRef _) ->
      [
        empty (keys_name name) kt;
        Z3.Boolean.mk_eq t.ctx
          (term state (status_name name))
          (Z3.Z3Array.mk_const_array t.ctx (sort_of_ty t kt) (absent_status t));
      ]
  | TMap (TEnum _, _) -> []
  | TMap (kt, _) -> [ empty (keys_name name) kt ]
  | TInt | TBool | TString | TState _ | TRef _ | TEnum _ | TNamed _ -> []

let empty_collections t state = List.concat_map (empty_field t state) t.spec.fields
