(** Spec expressions as OCaml expressions. *)

open Ears.Ast
open Model.Ir

val to_slot : model:model -> param_tys:(string * ty) list -> ty option -> expr -> string -> string
(** [to_slot ~model ~param_tys ty e s] is the value [s] of expression [e], written to a slot of type
    [ty]: wrapped in its named type's constructor where the slot holds one. *)

val emit_expr_with :
  prefix:string ->
  param_var:(string -> string) ->
  ?param_tys:(string * ty) list ->
  model:model ->
  params:string list ->
  expr ->
  string
(** The expression, reaching the types of the model through [prefix] and a parameter name through
    [param_var]. Raises [Invalid_argument] for a name the model does not declare. *)

val emit_expr : model:model -> ?param_tys:(string * ty) list -> params:string list -> expr -> string
(** [emit_expr_with] in the core itself, where a parameter is a variable of its own name. *)
