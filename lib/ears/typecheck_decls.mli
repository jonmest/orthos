(** Checks of the spec's declarations: types, enums, replies, obligations, payloads. *)

val constant_int : Ast.spec -> Ast.expr -> int option
val check_declarations : Typecheck_env.ctx -> unit
val check_rule_ids : Typecheck_env.ctx -> unit

val check_field_roles : Typecheck_env.ctx -> unit
(** A [counter] is an Int field. *)
