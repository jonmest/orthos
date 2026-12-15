open Ears.Ast

let max_vectors = 32
let diversity_rounds = 6

(* Collect integer literals appearing in a list of expressions, in order. *)
let collect_int_lits acc e = List.rev_append (int_literals e) acc

(* Collect atomic integer comparison pairs from [requires] so we can probe
   their tight boundaries (e.g. [a == b] and [a + 1 == b] for [a <= b]). *)
let rec collect_comparisons acc = function
  | BinOp (((Lt | Lte | Gt | Gte | Neq) as op), l, r) -> (op, l, r) :: acc
  | BinOp ((And | Or | Implies), l, r) -> collect_comparisons (collect_comparisons acc l) r
  | Not e -> collect_comparisons acc e
  | BinOp ((Eq | Add | Sub | Mul | Div | Mod), _, _)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | In _ | Index _ | FieldAccess _ | Call _ ->
      acc

let enum_values_of enums name =
  match List.find_opt (fun (d : enum_decl) -> d.enum_name = name) enums with
  | Some d -> Some d.enum_values
  | None -> None

let index_of x xs =
  let rec go i = function [] -> None | y :: ys -> if x = y then Some i else go (i + 1) ys in
  go 0 xs

(* Lower a pure-fn expression (over Int, Bool, and declared enums) into Z3.
   Returns [None] if any construct outside the pure-fn fragment appears. *)
let lower_expr ctx ~enums ~env =
  let int_s n = Z3.Arithmetic.Integer.mk_numeral_i ctx n in
  let rec go env = function
    | IntLit n -> Some (int_s n)
    | BoolLit b -> Some (Z3.Boolean.mk_val ctx b)
    | Var x -> List.assoc_opt x env
    | EnumLit (e, v) -> (
        match enum_values_of enums e |> fun o -> Option.bind o (index_of v) with
        | Some idx -> Some (int_s idx)
        | None -> None)
    | Not e -> Option.map (Z3.Boolean.mk_not ctx) (go env e)
    | Quant (q, v, e, body) -> (
        match enum_values_of enums e with
        | None -> None
        | Some vals ->
            let bodies = List.mapi (fun idx _ -> go ((v, int_s idx) :: env) body) vals in
            if List.exists Option.is_none bodies then None
            else
              let zs = List.filter_map Fun.id bodies in
              Some (match q with All -> Z3.Boolean.mk_and ctx zs | Any -> Z3.Boolean.mk_or ctx zs))
    | BinOp (op, l, r) -> (
        match (go env l, go env r) with
        | Some zl, Some zr ->
            Some
              (match op with
              | Eq -> Z3.Boolean.mk_eq ctx zl zr
              | Neq -> Z3.Boolean.mk_not ctx (Z3.Boolean.mk_eq ctx zl zr)
              | Lt -> Z3.Arithmetic.mk_lt ctx zl zr
              | Lte -> Z3.Arithmetic.mk_le ctx zl zr
              | Gt -> Z3.Arithmetic.mk_gt ctx zl zr
              | Gte -> Z3.Arithmetic.mk_ge ctx zl zr
              | And -> Z3.Boolean.mk_and ctx [ zl; zr ]
              | Or -> Z3.Boolean.mk_or ctx [ zl; zr ]
              | Implies -> Z3.Boolean.mk_implies ctx zl zr
              | Add -> Z3.Arithmetic.mk_add ctx [ zl; zr ]
              | Sub -> Z3.Arithmetic.mk_sub ctx [ zl; zr ]
              | Mul -> Z3.Arithmetic.mk_mul ctx [ zl; zr ]
              | Div -> Z3.Arithmetic.mk_div ctx zl zr
              | Mod -> Z3.Arithmetic.Integer.mk_mod ctx zl zr)
        | None, _ | _, None -> None)
    | StringLit _ | StateLit _ | QualState _ | In _ | Index _ | FieldAccess _ | Call _ -> None
  in
  go env

let expr_of_model ~enums model ty z =
  match Z3.Model.eval model z true with
  | None -> None
  | Some v -> (
      match erase ty with
      | TInt -> (
          match int_of_string_opt (Z3.Arithmetic.Integer.numeral_to_string v) with
          | Some n -> Some (IntLit n)
          | None -> None)
      | TBool -> (
          match Z3.Boolean.get_bool_value v with
          | Z3enums.L_TRUE -> Some (BoolLit true)
          | Z3enums.L_FALSE -> Some (BoolLit false)
          | Z3enums.L_UNDEF -> None)
      | TEnum e | TRef e -> (
          match
            (enum_values_of enums e, int_of_string_opt (Z3.Arithmetic.Integer.numeral_to_string v))
          with
          | Some vals, Some idx when idx >= 0 && idx < List.length vals ->
              Some (EnumLit (e, List.nth vals idx))
          | _ -> None)
      | TString | TState _ | TSet _ | TMap _ | TNamed _ -> None)

let z3_of_literal ctx ~enums = function
  | IntLit n -> Some (Z3.Arithmetic.Integer.mk_numeral_i ctx n)
  | BoolLit b -> Some (Z3.Boolean.mk_val ctx b)
  | EnumLit (e, v) ->
      Option.bind (enum_values_of enums e) (index_of v)
      |> Option.map (Z3.Arithmetic.Integer.mk_numeral_i ctx)
  | Var _ | StringLit _ | StateLit _ | QualState _ | Quant _ | BinOp _ | Not _ | In _ | Index _
  | FieldAccess _ | Call _ ->
      None

(* One Z3 variable per parameter, with its domain constraint; [None] for a parameter of a type with
   no finite vectors *)
let param_vars ctx ~enums (f : fn_decl) =
  let int_sort = Z3.Arithmetic.Integer.mk_sort ctx in
  let bool_sort = Z3.Boolean.mk_sort ctx in
  let int_s n = Z3.Arithmetic.Integer.mk_numeral_i ctx n in
  List.map
    (fun (x, ty) ->
      match erase ty with
      | TInt -> Some (x, ty, Z3.Expr.mk_const_s ctx x int_sort, [])
      | TBool -> Some (x, ty, Z3.Expr.mk_const_s ctx x bool_sort, [])
      | TEnum e | TRef e -> (
          match enum_values_of enums e with
          | Some vals when vals <> [] ->
              let z = Z3.Expr.mk_const_s ctx x int_sort in
              let dom =
                [
                  Z3.Arithmetic.mk_ge ctx z (int_s 0);
                  Z3.Arithmetic.mk_lt ctx z (int_s (List.length vals));
                ]
              in
              Some (x, ty, z, dom)
          | _ -> None)
      | TString | TState _ | TSet _ | TMap _ | TNamed _ -> None)
    f.fn_params

type param = string * ty * Z3.Expr.expr * Z3.Expr.expr list

(* What the search for argument vectors shares: the solver with the
   function's requires asserted, and the distinct vectors found so far,
   newest first *)
type search = {
  ctx : Z3.context;
  enums : enum_decl list;
  env : (string * Z3.Expr.expr) list;
  params : param list;
  solver : Z3.Solver.solver;
  small_window : Z3.Expr.expr list;
  results : expr list list ref;
  seen : (expr list, unit) Hashtbl.t;
}

let int_numeral s n = Z3.Arithmetic.Integer.mk_numeral_i s.ctx n

let record s tuple =
  if List.length !(s.results) < max_vectors && not (Hashtbl.mem s.seen tuple) then (
    Hashtbl.add s.seen tuple ();
    s.results := tuple :: !(s.results))

let check_with s extra =
  Z3.Solver.push s.solver;
  Z3.Solver.add s.solver extra;
  let found =
    match Z3.Solver.check s.solver [] with
    | Z3.Solver.SATISFIABLE -> (
        match Z3.Solver.get_model s.solver with
        | None -> None
        | Some model ->
            let vals =
              List.map (fun (_, ty, z, _) -> expr_of_model ~enums:s.enums model ty z) s.params
            in
            if List.exists Option.is_none vals then None else Some (List.filter_map Fun.id vals))
    | Z3.Solver.UNSATISFIABLE | Z3.Solver.UNKNOWN -> None
  in
  Z3.Solver.pop s.solver 1;
  found

let probe s extra =
  if List.length !(s.results) < max_vectors then
    match check_with s (s.small_window @ extra) with
    | Some tuple -> record s tuple
    | None -> ( match check_with s extra with Some tuple -> record s tuple | None -> ())

(* Relational comparison boundaries from requires *)
let probe_comparisons s (f : fn_decl) =
  let int_sort = Z3.Arithmetic.Integer.mk_sort s.ctx in
  let comps = List.rev (List.fold_left collect_comparisons [] f.fn_requires) in
  List.iter
    (fun (op, l, r) ->
      match
        (lower_expr s.ctx ~enums:s.enums ~env:s.env l, lower_expr s.ctx ~enums:s.enums ~env:s.env r)
      with
      | Some zl, Some zr -> (
          let is_int_term z = Z3.Sort.equal (Z3.Expr.get_sort z) int_sort in
          if is_int_term zl && is_int_term zr then
            let one = int_numeral s 1 in
            let eq a b = Z3.Boolean.mk_eq s.ctx a b in
            let plus1 a = Z3.Arithmetic.mk_add s.ctx [ a; one ] in
            match op with
            | Lte ->
                probe s [ eq zl zr ];
                probe s [ eq (plus1 zl) zr ]
            | Gte ->
                probe s [ eq zl zr ];
                probe s [ eq zl (plus1 zr) ]
            | Lt -> probe s [ eq (plus1 zl) zr ]
            | Gt -> probe s [ eq zl (plus1 zr) ]
            | Neq ->
                probe s [ eq (plus1 zl) zr ];
                probe s [ eq zl (plus1 zr) ]
            | Eq | And | Or | Implies | Add | Sub | Mul | Div | Mod -> ())
      | None, _ | _, None -> ())
    comps

(* Per-parameter boundary values and Bool/enum coverage *)
let probe_boundaries s (f : fn_decl) =
  let lits =
    List.fold_left collect_int_lits [] (f.fn_requires @ f.fn_ensures)
    |> List.concat_map (fun n -> [ n - 1; n; n + 1 ])
    |> List.append [ 0; 1; -1 ]
    |> List.sort_uniq compare
  in
  List.iter
    (fun (_, ty, z, _) ->
      match erase ty with
      | TInt -> List.iter (fun n -> probe s [ Z3.Boolean.mk_eq s.ctx z (int_numeral s n) ]) lits
      | TBool ->
          probe s [ Z3.Boolean.mk_eq s.ctx z (Z3.Boolean.mk_val s.ctx false) ];
          probe s [ Z3.Boolean.mk_eq s.ctx z (Z3.Boolean.mk_val s.ctx true) ]
      | TEnum e | TRef e -> (
          match enum_values_of s.enums e with
          | Some vals ->
              List.iteri
                (fun idx _ -> probe s [ Z3.Boolean.mk_eq s.ctx z (int_numeral s idx) ])
                vals
          | None -> ())
      | TString | TState _ | TSet _ | TMap _ | TNamed _ -> ())
    s.params

(* Block already-found tuples to get extra variety *)
let diversify s =
  let blocking_clause tuple =
    let eqs =
      List.map2
        (fun (_, _, z, _) lit ->
          Option.map (Z3.Boolean.mk_eq s.ctx z) (z3_of_literal s.ctx ~enums:s.enums lit))
        s.params tuple
    in
    if List.exists Option.is_none eqs then None
    else Some (Z3.Boolean.mk_not s.ctx (Z3.Boolean.mk_and s.ctx (List.filter_map Fun.id eqs)))
  in
  let rec round n =
    if n <= 0 || List.length !(s.results) >= max_vectors then ()
    else
      let blocks = List.filter_map blocking_clause !(s.results) in
      let before = List.length !(s.results) in
      probe s blocks;
      if List.length !(s.results) > before then round (n - 1)
  in
  round diversity_rounds

(* Soft small-magnitude window so solved integers stay readable when
   possible; falls back to unconstrained if the window is unsat. *)
let small_window ctx (params : param list) =
  let int_s n = Z3.Arithmetic.Integer.mk_numeral_i ctx n in
  List.concat_map
    (fun (_, ty, z, _) ->
      match erase ty with
      | TInt ->
          [ Z3.Arithmetic.mk_ge ctx z (int_s (-1000)); Z3.Arithmetic.mk_le ctx z (int_s 1000) ]
      | TBool | TEnum _ | TRef _ | TString | TState _ | TSet _ | TMap _ | TNamed _ -> [])
    params

let synthesize ~enums (f : fn_decl) : expr list list =
  if f.fn_params = [] then []
  else
    let ctx = Z3.mk_context [ ("timeout", "200") ] in
    let params = param_vars ctx ~enums f in
    if List.exists Option.is_none params then []
    else
      let params = List.filter_map Fun.id params in
      let env = List.map (fun (x, _, z, _) -> (x, z)) params in
      let domain_axioms = List.concat_map (fun (_, _, _, d) -> d) params in
      let req_opt = List.map (lower_expr ctx ~enums ~env) f.fn_requires in
      if List.exists Option.is_none req_opt then []
      else
        let reqs = List.filter_map Fun.id req_opt in
        let solver = Z3.Solver.mk_simple_solver ctx in
        Z3.Solver.add solver (domain_axioms @ reqs);
        let s =
          {
            ctx;
            enums;
            env;
            params;
            solver;
            small_window = small_window ctx params;
            results = ref [];
            seen = Hashtbl.create 32;
          }
        in
        (* 1. General valid witness *)
        probe s [];
        if !(s.results) = [] then []
        else (
          probe_comparisons s f;
          probe_boundaries s f;
          diversify s;
          List.rev !(s.results))
