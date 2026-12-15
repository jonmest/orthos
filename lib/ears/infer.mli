(** The type of an expression; the errors found on the way are reported through the context. *)

val infer : Typecheck_env.ctx -> Typecheck_env.scope -> Ast.expr -> Vty.vty
val expect : Typecheck_env.ctx -> Typecheck_env.scope -> Vty.vty -> string -> Ast.expr -> unit
val check_bool : Typecheck_env.ctx -> Typecheck_env.scope -> string -> Ast.expr -> unit
