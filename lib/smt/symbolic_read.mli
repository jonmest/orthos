val size : Z3.context -> Z3.Expr.expr -> Z3.Expr.expr option

val read_value :
  Symbolic_context.t -> Z3.Model.model -> Ears.Ast.ty -> Z3.Expr.expr -> Ears.Finding.value

val read_field :
  Symbolic_context.t ->
  Z3.Model.model ->
  Symbolic_state.state ->
  candidates:Z3.Expr.expr list ->
  string * Ears.Ast.ty ->
  Ears.Finding.value

val holds_field : Symbolic_context.t -> Z3.Model.model -> Symbolic_state.state -> string -> bool

val read_configs :
  Symbolic_context.t -> Z3.Model.model -> Symbolic_state.state -> Ears.Finding.witness

val read_state :
  Symbolic_context.t ->
  Z3.Model.model ->
  Symbolic_state.state ->
  candidates:(string -> Z3.Expr.expr list) ->
  Ears.Finding.witness
