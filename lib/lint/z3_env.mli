module Ts = Smt.Transition_system

val group_by : ('a -> 'b) -> 'a list -> ('b * 'a list) list
val pairs : 'a list -> ('a * 'a) list

type event_rule = {
  rule : Ears.Ast.rule;
  event : string;
  params : (string * Ears.Ast.ty) list;
  guard : Ears.Ast.expr option;
  outcome : Ears.Ast.outcome;
}

val event_rules : Ears.Ast.spec -> event_rule list

type env = {
  spec : Ears.Ast.spec;
  sym : Smt.Symbolic.t;
  ts : Ts.t;
  ctx : Z3.context;
  s : Smt.Symbolic.state;
  e : Ts.step;
  axioms : Z3.Expr.expr list;
  invariants : (string * Z3.Expr.expr) list;
  bg : Z3.Solver.solver;
  bg_tracked : Z3.Solver.solver;
  depth : int;
  bmc_budget_ms : int;
  imported_specs : (string * Ears.Ast.spec) list;
}

val finding :
  env ->
  ?witness:Ears.Finding.witness ->
  ?counterexample:Ears.Finding.counterexample ->
  ?state:string ->
  ?event:string ->
  ?suggestion:Ears.Finding.suggestion ->
  Ears.Finding.severity ->
  Ears.Finding.kind ->
  string list ->
  string ->
  Ears.Finding.finding

val unknown : env -> Z3.Solver.solver -> string list -> string -> Ears.Finding.finding
val solver : env -> Z3.Solver.solver

val mk_background :
  sym:Smt.Symbolic.t ->
  axioms:Z3.Expr.expr list ->
  invariants:(string * Z3.Expr.expr) list ->
  tracked:bool ->
  Z3.Solver.solver

val background : ?tracked:bool -> env -> Z3.Solver.solver
val with_solver : Z3.Solver.solver -> (Z3.Solver.solver -> 'a) -> 'a
val core : Z3.Solver.solver -> string list
val typed_params : env -> string -> (string * Z3.Expr.expr * Ears.Ast.ty) list

val witness_of :
  env ->
  Z3.Solver.solver ->
  fields:string list ->
  params:(string * Z3.Expr.expr * Ears.Ast.ty) list ->
  (string * Ears.Finding.value) list option

val guard_fields : event_rule -> string list
val guard : env -> event_rule -> Z3.Expr.expr
