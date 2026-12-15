(** Checks of the system's rules. *)

val check_rule :
  Check_ctx.ctx ->
  addressing_of_event:(string -> (string * Ears.Ast.expr) list) ->
  Ears.System_ast.rule ->
  Check_types.rule option

val event_addressing : Check_ctx.ctx -> string -> (string * Ears.Ast.expr) list
