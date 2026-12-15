(** What a system's TypeScript is generated from, and the names it declares. *)

type t = { loaded : System.Load.t; mode : Ts_syntax.mode }

val system : t -> Ears.System_ast.t
val world_ty : t -> string
val event_ty : t -> string
val command_ty : t -> string
val outcome_ty : t -> string

val configs_ty : t -> string
(** The type of the members' configuration, when some member has any. *)

val spec_of : t -> Ears.System_ast.component -> Ears.Ast.spec
(** The spec of a component's members. *)

val config_components : t -> Ears.System_ast.component list
(** The components whose spec declares configuration values. *)

val has_configs : t -> bool

val context_params : t -> (string * string) list
(** [configs], with its type, when some member has configuration values: what the system's functions
    take after the world and the event. *)

val member_config_arg : t -> Ears.System_ast.component -> string
(** The configuration a member's core takes as its last argument. *)
