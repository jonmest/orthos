(** Warnings for declarations nothing refers to. *)

val expr_vars : Ast.spec -> String.t list -> Ast.expr -> String.t list
val expr_calls : string list -> Ast.expr -> string list
val unused_declarations : Ast.spec -> Finding.finding list
