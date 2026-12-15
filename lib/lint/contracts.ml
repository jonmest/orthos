open Ears.Ast
open Ears.Finding
open Smt

(* A pure function's contract is realizable when every argument its
   requires allows has a result its ensures allows: for linear integer
   arithmetic, Booleans and enums, Z3 decides the one quantifier
   alternation *)
let unrealizable_fn sym (f : fn_decl) =
  let ctx = Symbolic.context sym in
  let args =
    List.map
      (fun (x, ty) -> (x, Z3.Expr.mk_fresh_const ctx x (Symbolic.sort_of_ty sym ty)))
      f.fn_params
  in
  let result = Z3.Expr.mk_fresh_const ctx result_name (Symbolic.sort_of_ty sym f.fn_result) in
  let none = Symbolic.fresh_state sym ~tag:"contract" in
  let holds params es = Z3.Boolean.mk_and ctx (List.map (Symbolic.lower sym none params) es) in
  let no_result =
    Z3.Quantifier.expr_of_quantifier
      (Z3.Quantifier.mk_forall_const ctx [ result ]
         (Z3.Boolean.mk_not ctx (holds ((result_name, result) :: args) f.fn_ensures))
         None [] [] None None)
  in
  let solver = Z3.Solver.mk_simple_solver ctx in
  Z3.Solver.add solver [ holds args f.fn_requires; no_result ];
  let line = f.fn_line in
  match Z3.Solver.check solver [] with
  | UNSATISFIABLE -> None
  | UNKNOWN ->
      Some
        (make ~line Error Unknown []
           (Printf.sprintf
              "Z3 returned unknown while checking that the contract of %s can be met: %s" f.fn_name
              (Z3.Solver.get_reason_unknown solver)))
  | SATISFIABLE ->
      let witness =
        Option.map
          (fun model ->
            List.map2
              (fun (x, ty) (_, z) -> (x, Symbolic.read_value sym model ty z))
              f.fn_params args)
          (Z3.Solver.get_model solver)
      in
      Some
        (make ~line ?witness Error UnrealizableContract []
           (Printf.sprintf
              "no result meets the ensures of %s for some arguments its requires allows (witness): \
               no implementation can meet the contract, and every check that assumes it holds \
               vacuously for them; strengthen the requires or weaken the ensures"
              f.fn_name))

let unrealizable sym = List.filter_map (unrealizable_fn sym) (Symbolic.spec sym).fns
