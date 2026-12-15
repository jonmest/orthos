(** Spec expressions as TypeScript expressions, over [state] and [event]. *)

val to_slot :
  model:Model.Ir.model ->
  param_tys:(string * Ears.Ast.ty) list ->
  Ears.Ast.ty option ->
  Ears.Ast.expr ->
  string ->
  string
(** [to_slot ~model ~param_tys ty e s]: the value [s] of expression [e], written to a slot of type
    [ty], wrapped in its named type's constructor when the slot needs one. *)

val emit_expr_with :
  mode:Ts_syntax.mode ->
  ?status:string ->
  param_var:(string -> string) ->
  ?param_tys:(string * Ears.Ast.ty) list ->
  model:Model.Ir.model ->
  params:string list ->
  Ears.Ast.expr ->
  string
(** The expression, a name in [params] read as [param_var name]. [status] is the expression that
    reads the status where it must not be [state.tag] (inside the handlers of [step], where a read
    through a function never narrows [state]). Raises [Invalid_argument] for a name or function the
    model does not declare, or a quantifier left after elaboration. *)

val emit_expr_typed :
  mode:Ts_syntax.mode ->
  ?status:string ->
  model:Model.Ir.model ->
  param_tys:(string * Ears.Ast.ty) list ->
  params:string list ->
  Ears.Ast.expr ->
  string
(** [emit_expr_with] over an event's parameters ([event.<param>]) of the given types. *)

val emit_expr :
  mode:Ts_syntax.mode -> model:Model.Ir.model -> params:string list -> Ears.Ast.expr -> string
(** [emit_expr_typed] with no known parameter types. *)
