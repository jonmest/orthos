(** Checks of constants, configuration values, predicates and pure functions. *)

val check_constants : Typecheck_env.ctx -> unit
val check_predicates : Typecheck_env.ctx -> unit
val check_fns : Typecheck_env.ctx -> unit
