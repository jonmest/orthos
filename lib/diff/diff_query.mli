type env = {
  ctx : Z3.context;
  o_orig : Ears.Ast.spec;
  n_orig : Ears.Ast.spec;
  o_sym : Smt.Symbolic.t;
  n_sym : Smt.Symbolic.t;
  o_ts : Smt.Transition_system.t;
  n_ts : Smt.Transition_system.t;
  o_s : Smt.Symbolic.state;
  n_s : Smt.Symbolic.state;
  o_e : Smt.Transition_system.step;
  n_e : Smt.Transition_system.step;
  valid : Z3.Expr.expr list;
  mutable gave_up : string list;
}

val o_spec : env -> Ears.Ast.spec
val n_spec : env -> Ears.Ast.spec
val conj : env -> Z3.Expr.expr list -> Z3.Expr.expr
val disj : env -> Z3.Expr.expr list -> Z3.Expr.expr
val neg : env -> Z3.Expr.expr -> Z3.Expr.expr
val truth : env -> Z3.Expr.expr
val differ : env -> Z3.Expr.expr -> Z3.Expr.expr -> Z3.Expr.expr

type answer = Sat of Z3.Model.model | Unsat

val holds : env -> what:string -> Z3.Expr.expr list -> bool

type side = Old | New

val declared_params : Ears.Ast.spec -> string -> (string * Ears.Ast.ty) list

val witness_of :
  env ->
  what:string ->
  names:string list ->
  ?event:string ->
  Z3.Expr.expr list ->
  Diff_types.witness option

val compare_sets :
  env ->
  what:string ->
  names:string list ->
  ?event:string ->
  context:Z3.Expr.expr list ->
  Z3.Expr.expr ->
  Z3.Expr.expr ->
  Diff_types.comparison
