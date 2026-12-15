type params = (string * Z3.Expr.expr) list

val field_ty : Symbolic_context.t -> string -> Ears.Ast.ty option

val lower_enum_map :
  Symbolic_context.t ->
  Symbolic_state.state ->
  params ->
  Ears.Ast.expr ->
  (string * Ears.Ast.ty * (string * Z3.Expr.expr) list) option

val enum_map_as_array :
  Symbolic_context.t -> string -> Ears.Ast.ty -> (string * Z3.Expr.expr) list -> Z3.Expr.expr

val lower : Symbolic_context.t -> Symbolic_state.state -> params -> Ears.Ast.expr -> Z3.Expr.expr

val update :
  Symbolic_context.t ->
  Symbolic_state.state ->
  params ->
  target:Ears.Ast.target ->
  (string * Ears.Ast.expr) list ->
  Symbolic_state.state
