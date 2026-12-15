(** The types of expressions, and when two of them mix. *)

type vty =
  | Int
  | Bool
  | String
  | State
  | SubState of string
  | Ref of string
  | Enum of string
  | Named of Ast.named
  | Num
  | Str
  | Set of vty
  | Map of vty * vty
  | Any

val vty_of_ty : Ast.ty -> vty
val string_of_vty : vty -> string
val compatible : vty -> vty -> bool
val erase_vty : vty -> vty
val is_numeric : vty -> bool
val is_named : vty -> bool
val mixing_advice : string
val unify_unit_op : Ast.binop -> vty -> vty -> vty option
