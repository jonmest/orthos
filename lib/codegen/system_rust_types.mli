(** The types of a generated system: world, configurations, events, commands and outcomes. *)

val layout : System_rust_ctx.t -> Layout.t
(** The header, imports and all types. *)

val param_type : Ears.System_ast.param -> string
(** The Rust type of an event parameter. *)
