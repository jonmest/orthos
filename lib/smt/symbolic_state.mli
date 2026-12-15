type state = (string * Z3.Expr.expr) list

val keys_name : string -> string
val status_name : string -> string
val entry_name : string -> string -> string
val is_field_term : string -> string -> bool
val fresh_state : Symbolic_context.t -> tag:string -> state
val term : state -> string -> Z3.Expr.expr
val field : state -> string -> Z3.Expr.expr
val field_terms : state -> string -> Z3.Expr.expr list
val status : state -> Z3.Expr.expr
val resources : Symbolic_context.t -> string list
val effects : Symbolic_context.t -> string -> Ears.Ast.resource_effect list
val held : state -> string -> Z3.Expr.expr
val set_field : state -> string -> Z3.Expr.expr -> state
val set_held : state -> string -> Z3.Expr.expr -> state
val monitors : Symbolic_context.t -> (string * Ears.Ast.pattern) list
val monitor : state -> string -> Z3.Expr.expr
val set_monitor : state -> string -> Z3.Expr.expr -> state
val correlations : Symbolic_context.t -> Symbolic_context.correlation list

type attempt = { tracked : Z3.Expr.expr; outstanding : Z3.Expr.expr; superseded : Z3.Expr.expr }

val attempt : state -> string -> attempt
val set_attempt : state -> string -> attempt -> state
val terms : state -> Z3.Expr.expr list
val exists_in : Symbolic_context.t -> state -> string -> Z3.Expr.expr option
val equal : Symbolic_context.t -> state -> state -> Z3.Expr.expr
