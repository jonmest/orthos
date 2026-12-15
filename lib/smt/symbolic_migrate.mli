val migrate :
  old_spec:Symbolic_context.t ->
  Symbolic_context.t ->
  Symbolic_state.state ->
  tag:string ->
  target:string ->
  (string * Ears.Migration_plan.source) list ->
  (string * Z3.Expr.expr) list * Z3.Expr.expr list
