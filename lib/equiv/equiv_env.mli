(** The symbolic setting every obligation runs in: both specs over one Z3 context, the map compiled
    to clauses over states, and the issues found so far. *)

type answer = Sat of Z3.Model.model | Unsat | Gave_up of string

type compiled = {
  clause : Ears.Equiv_map.clause;
  applies : Smt.Symbolic.state -> Z3.Expr.expr;
      (** the state is in the clause's source state, its guard holds, and no earlier clause of the
          state applies *)
  image : Smt.Symbolic.state -> Smt.Symbolic.state;
}
(** A clause of [m] or [r] over symbolic states *)

type env = {
  ctx : Z3.context;
  o : Smt.Symbolic.t;
  n : Smt.Symbolic.t;
  o_written : Ears.Ast.spec;
  n_written : Ears.Ast.spec;
  configs : (string * Z3.Expr.expr) list;  (** one term per configuration value, for every state *)
  basis : string list;
  forward : compiled list;
  reverse : compiled list;
  mutable tags : int;
  mutable issues : Equiv_issue.issue list;  (** newest first *)
}

val conj : env -> Z3.Expr.expr list -> Z3.Expr.expr
val disj : env -> Z3.Expr.expr list -> Z3.Expr.expr
val neg : env -> Z3.Expr.expr -> Z3.Expr.expr
val truth : env -> Z3.Expr.expr
val add : env -> Equiv_issue.issue -> unit
val fresh_tag : env -> string -> string

val fresh : env -> Smt.Symbolic.t -> string -> Smt.Symbolic.state
(** A new state that reads the same configuration values as every other. *)

val holds : Z3.Model.model -> Z3.Expr.expr -> bool
val check : env -> shown:Z3.Expr.expr list -> Z3.Expr.expr list -> answer
val gave_up : env -> string -> string -> unit
val shown_terms : Smt.Symbolic.t -> Smt.Symbolic.state -> Z3.Expr.expr list
val state_witness : Smt.Symbolic.t -> Z3.Model.model -> Smt.Symbolic.state -> Ears.Finding.witness
val status_of : Ears.Finding.witness -> string option

val compile :
  env ->
  from:Smt.Symbolic.t ->
  into:Smt.Symbolic.t ->
  written:Ears.Ast.spec ->
  Ears.Equiv_map.clause list ->
  compiled list
(** The clauses of one direction, from [from] (written as [written]) into [into]. *)

val covered : env -> compiled list -> Smt.Symbolic.state -> Z3.Expr.expr
val maps : env -> Smt.Symbolic.state -> Smt.Symbolic.state -> Z3.Expr.expr
val types : Smt.Symbolic.t -> Smt.Symbolic.state -> string * Z3.Expr.expr
val restorable : Smt.Symbolic.t -> Smt.Symbolic.state -> (string * Z3.Expr.expr) list
val creatable : Smt.Symbolic.t -> Smt.Symbolic.state -> (string * Z3.Expr.expr) list
val basis : env -> Smt.Symbolic.state -> Z3.Expr.expr list
val all_of : env -> (string * Z3.Expr.expr) list -> Z3.Expr.expr
