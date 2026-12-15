open Ears.Ast

module Helper = struct
  type t = Int_add | Int_sub | Int_mul | Int_div | Int_mod | Set_eq

  let all = [ Int_add; Int_sub; Int_mul; Int_div; Int_mod; Set_eq ]

  let is_int_arithmetic = function
    | Int_add | Int_sub | Int_mul | Int_div | Int_mod -> true
    | Set_eq -> false

  let name = function
    | Int_add -> "int_add"
    | Int_sub -> "int_sub"
    | Int_mul -> "int_mul"
    | Int_div -> "int_div"
    | Int_mod -> "int_mod"
    | Set_eq -> "set_eq"

  let source = function
    | Int_add -> Runtime.rust_int_add
    | Int_sub -> Runtime.rust_int_sub
    | Int_mul -> Runtime.rust_int_mul
    | Int_div -> Runtime.rust_int_div
    | Int_mod -> Runtime.rust_int_mod
    | Set_eq -> Runtime.rust_set_eq
end

type shape = Checked_arithmetic of Helper.t | Implication | Infix of string * int * int

(* Spec Int is unbounded; i64 is not. Plain `+`/`*` wrap silently in release builds, and `/`
   truncates toward zero while Z3 uses Euclidean division, so arithmetic goes through checked
   Euclidean helpers. *)
let shape = function
  | Add -> Checked_arithmetic Int_add
  | Sub -> Checked_arithmetic Int_sub
  | Mul -> Checked_arithmetic Int_mul
  | Div -> Checked_arithmetic Int_div
  | Mod -> Checked_arithmetic Int_mod
  | Implies -> Implication
  | Or -> Infix ("||", 0, 1)
  | And -> Infix ("&&", 1, 2)
  | Eq -> Infix ("==", 3, 3)
  | Neq -> Infix ("!=", 3, 3)
  | Lt -> Infix ("<", 3, 3)
  | Lte -> Infix ("<=", 3, 3)
  | Gt -> Infix (">", 3, 3)
  | Gte -> Infix (">=", 3, 3)
