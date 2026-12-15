(** The declarations of a system's module: its imports, and the types of its world, events, commands
    and outcomes. *)

val header : mode:Ts_syntax.mode -> sys:Ears.System_ast.t -> Layout.t
val imports : System_ts_ctx.t -> Layout.t
val section : System_ts_ctx.t -> Layout.t
