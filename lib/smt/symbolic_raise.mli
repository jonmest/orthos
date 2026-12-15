type state_kind = Local | Child of string * string list | Not_a_state

val int_value : Z3.Expr.expr -> int option
val to_expr : Symbolic_context.t -> Symbolic_state.state -> Z3.Expr.expr -> Ears.Ast.expr option
