(** The names and members of the system being generated, shared by its sections. *)

type t = {
  sys : Ears.System_ast.t;
  loaded : System.Load.t;
  world_ty : string;
  event_ty : string;
  cmd_ty : string;
  outcome_ty : string;
  configs_ty : string;
  config_components : Ears.System_ast.component list;  (** the components whose spec has configs *)
  helpers : Rust_operators.Helper.t list ref;
      (** the arithmetic helpers the handlers call, recorded while they are generated *)
}

val of_loaded : System.Load.t -> t
val has_configs : t -> bool

val member : t -> Ears.System_ast.component -> Ears.Ast.spec * string
(** The spec a component runs and the module of its core. *)

val member_config_arg : Ears.System_ast.component -> Ears.Ast.spec -> string
(** The argument passing a member its configuration, empty when its spec has none. *)

val handler_name : string -> string
(** The function handling an event. *)

val expr_context : t -> ev_params:(string * Ears.System_ast.param) list -> System_rust_expr.context
