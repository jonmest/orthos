val create :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?obligations:bool ->
  ?temporal:bool ->
  ?correlation:bool ->
  Ears.Ast.spec ->
  Symbolic_context.t

val create_pair :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  ?obligations:bool ->
  ?config_changes:(string * Ears.Ast.expr * Ears.Ast.expr) list ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  Symbolic_context.t * Symbolic_context.t

val contracts : Symbolic_context.t -> Z3.Expr.expr list -> Z3.Expr.expr list
val with_contracts : Symbolic_context.t -> Z3.Expr.expr list -> Z3.Expr.expr list
val add : Symbolic_context.t -> Z3.Solver.solver -> Z3.Expr.expr list -> unit

val assert_and_track :
  Symbolic_context.t -> Z3.Solver.solver -> Z3.Expr.expr -> Z3.Expr.expr -> unit

val config_axioms : Symbolic_context.t -> Symbolic_state.state -> Z3.Expr.expr list
val new_config_values : Symbolic_context.t -> (string * Z3.Expr.expr) list
val in_range : Symbolic_context.t -> Z3.Expr.expr -> Z3.Expr.expr
val typed_value : Symbolic_context.t -> Ears.Ast.ty -> Z3.Expr.expr -> Z3.Expr.expr option
val domain_axioms : Symbolic_context.t -> Symbolic_state.state -> Z3.Expr.expr list
val in_state : Symbolic_context.t -> Symbolic_state.state -> string -> Z3.Expr.expr
val invariants : Symbolic_context.t -> Symbolic_state.state -> (string * Z3.Expr.expr) list
val initial_declaration : Symbolic_context.t -> Symbolic_state.state -> Z3.Expr.expr

val empty_field :
  Symbolic_context.t -> Symbolic_state.state -> string * Ears.Ast.ty -> Z3.Expr.expr list

val empty_collections : Symbolic_context.t -> Symbolic_state.state -> Z3.Expr.expr list
