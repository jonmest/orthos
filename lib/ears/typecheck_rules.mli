(** Checks of one rule against the declarations it refers to. *)

val check_rule : Typecheck_env.ctx -> Ast.rule -> unit
