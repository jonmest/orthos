(** Models that depend on nothing but the constraints: no timeouts, and fixed random seeds, so a
    review example is byte-identical on every machine and under any load. *)

val solver : Z3.context -> Z3.Solver.solver
(** A solver with fixed random seeds. *)

val model : Symbolic.t -> Z3.Expr.expr list -> shown:Z3.Expr.expr list -> Z3.Model.model option
(** [model sym constraints ~shown] is a model of [constraints] (and of their {!Symbolic.contracts})
    that makes the [shown] terms small, in order: an Int has the least magnitude (nonnegative before
    negative), a Bool is false, a String is empty if it may be, else the shortest, and among those
    the lexicographically least over a fixed alphabet (digits, then upper case, then lower case,
    then the other printable ASCII characters in code point order). Terms of other sorts are not
    constrained. [None] if the constraints are unsatisfiable or Z3 answers unknown. *)
