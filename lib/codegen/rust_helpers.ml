open Ears.Ast
open Rust_expr
module Helper = Rust_operators.Helper

(* The helpers an expression needs *)
let helpers_of ~model ~param_tys e =
  let is_set x = is_set_ty (expr_ty ~model ~param_tys x) in
  let needs x =
    match (binop_of x, children x) with
    | Some Add, _ -> [ Helper.Int_add ]
    | Some Sub, _ -> [ Int_sub ]
    | Some Mul, _ -> [ Int_mul ]
    | Some Div, _ -> [ Int_div ]
    | Some Mod, _ -> [ Int_mod ]
    | Some (Eq | Neq), [ l; r ] -> if is_set l || is_set r then [ Set_eq ] else []
    | Some (Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies), _ | None, _ -> []
  in
  List.rev (fold_expr (fun acc x -> List.rev_append (needs x) acc) [] e)

(* The helpers the core needs, in emission order *)
let collect_helpers ~model ~migrations : Helper.t list =
  let used =
    List.concat_map
      (fun (model, param_tys, e) -> helpers_of ~model ~param_tys e)
      (Model_exprs.evaluated ~model ~migrations)
  in
  List.filter (fun h -> List.mem h used) Helper.all

let runtime_helpers helpers =
  let int_doc =
    Layout.when_ (List.exists Helper.is_int_arithmetic helpers) (fun () ->
        Layout.line
          "/// Spec `Int` is unbounded; `i64` is not. Overflow panics rather than wrapping.")
  in
  Layout.concat
    (int_doc
    :: List.map (fun h -> Layout.concat [ Layout.text (Helper.source h); Layout.blank ]) helpers)
