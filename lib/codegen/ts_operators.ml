open Ears.Ast

let infix = function
  | Or -> Some ("||", 0, 1)
  | And -> Some ("&&", 1, 2)
  | Eq -> Some ("===", 3, 3)
  | Neq -> Some ("!==", 3, 3)
  | Lt -> Some ("<", 3, 3)
  | Lte -> Some ("<=", 3, 3)
  | Gt -> Some (">", 3, 3)
  | Gte -> Some (">=", 3, 3)
  | Add -> Some ("+", 3, 4)
  | Sub -> Some ("-", 3, 4)
  | Mul -> Some ("*", 4, 5)
  | Implies | Div | Mod -> None

(* JavaScript's [/] and [%] truncate toward zero (and [/] on numbers does
   not even stay an integer), while the proofs use Euclidean division *)
let euclidean = function
  | Div -> Some "intDiv"
  | Mod -> Some "intMod"
  | Or | And | Eq | Neq | Lt | Lte | Gt | Gte | Add | Sub | Mul | Implies -> None

let precedence = function
  | BinOp ((Or | Implies), _, _) -> 0
  | BinOp (And, _, _) -> 1
  | BinOp ((Eq | Neq | Lt | Lte | Gt | Gte), _, _) -> 2
  | BinOp ((Add | Sub), _, _) -> 3
  | BinOp (Mul, _, _) -> 4
  | Not _ -> 5
  | BinOp ((Div | Mod), _, _)
  | Var _ | IntLit _ | BoolLit _ | StringLit _ | StateLit _ | QualState _ | EnumLit _ | Quant _
  | In _ | Index _ | FieldAccess _ | Call _ ->
      6
