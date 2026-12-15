(** Spec expressions as Rust expressions. Expressions are single-line strings; a spec's arithmetic
    goes through the checked helpers of {!Rust_helpers}. *)

val wrap_named : Ears.Ast.named -> string -> string
(** A value of a named type, from a value of its base. *)

val expr_ty :
  model:Model.Ir.model ->
  param_tys:(string * Ears.Ast.ty) list ->
  Ears.Ast.expr ->
  Ears.Ast.ty option
(** The type of an expression that names a field, a parameter, or a collection update. *)

val is_set_ty : Ears.Ast.ty option -> bool

val is_owned : Ears.Ast.ty -> bool
(** Whether a value of the type owns heap data, so reading it from a borrow clones it. *)

val emit_expr_with :
  prefix:string ->
  param_var:(string -> string) ->
  ?param_tys:(string * Ears.Ast.ty) list ->
  model:Model.Ir.model ->
  params:string list ->
  Ears.Ast.expr ->
  string
(** The expression in a context: [prefix] qualifies generated types and [param_var] gives the Rust
    for each name in [params]. Raises [Invalid_argument] for a name or function the model does not
    declare. *)

val emit_expr :
  model:Model.Ir.model ->
  ?param_tys:(string * Ears.Ast.ty) list ->
  params:string list ->
  Ears.Ast.expr ->
  string
(** [emit_expr_with] in the current core: no prefix, parameters are locals of their own name. *)

val owned_value_with :
  prefix:string ->
  param_var:(string -> string) ->
  model:Model.Ir.model ->
  params:string list ->
  ?param_tys:(string * Ears.Ast.ty) list ->
  Ears.Ast.ty option ->
  Ears.Ast.expr ->
  string
(** An owned value of the type from an expression: a String, Set or Map read from a parameter, a
    field or a map is cloned, since the state and the event are borrowed. *)
