(** Obligations 2 and 3: the map relates the initial and the restorable states. *)

val same_accepted :
  Equiv_env.env ->
  what:string ->
  kind:Ears.Finding.kind ->
  accepted_o:(Smt.Symbolic.t -> Smt.Symbolic.state -> (string * Z3.Expr.expr) list) ->
  accepted_n:(Smt.Symbolic.t -> Smt.Symbolic.state -> (string * Z3.Expr.expr) list) ->
  unit

val totality : Equiv_env.env -> unit
