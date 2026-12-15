val value_expr : Symbolic_context.t -> Ears.Ast.ty -> Ears.Finding.value -> Z3.Expr.expr

val constrain_state :
  Symbolic_context.t -> Symbolic_state.state -> Ears.Finding.witness -> Z3.Expr.expr
