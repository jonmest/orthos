(** The handlers of a system's events: a rule's effects step members of the world atomically. *)

val handler : System_ts_ctx.t -> Ears.System_ast.event -> Ts_handler.t
(** The handler of one system event. *)
