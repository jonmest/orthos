(** System expressions as TypeScript: over the [world] of components and the system [event]. *)

val ts_ty : mode:Ts_syntax.mode -> Ears.Ast.ty -> string
(** The type of a spec type in a system's world: every name is a string, a map is keyed by strings.
*)

val default_value : mode:Ts_syntax.mode -> Ears.Ast.spec -> string -> Ears.Ast.ty -> string
(** [default_value spec field ty]: the value a created member of [spec] starts with for [field]: the
    one its initial condition pins, else a default of the type. *)

val key_expr : emit:(Ears.Ast.expr -> string) -> Ears.Ast.expr -> string
(** A key of a population as the record holding it is indexed: a string stays, anything else is
    converted. *)

type context = {
  sys : Ears.System_ast.t;
  loaded : System.Load.t;
  mode : Ts_syntax.mode;
  ev_params : (string * Ears.Ast.ty) list;  (** the parameters of the event being handled *)
  members : (string * string) list;  (** the variables bound to a member, with its population *)
  member_keys : (string * string) list;
      (** the variables bound to a member whose key is known, with the expression of the key: such a
          variable used as a key (an index, a membership test) stands for it *)
}

val emit_expr :
  ?member_keys:(string * string) list ->
  context ->
  bound_vars:(string * string) list ->
  members:(string * string) list ->
  Ears.Ast.expr ->
  string
(** [emit_expr ctx ~bound_vars ~members e]: [e] over the world and the event, a name in [bound_vars]
    being the TypeScript expression that stands for it, and one in [members] a member of that
    population, whose key is the expression [member_keys] gives, if any. Predicates of member specs
    are inlined from the spec of the member they are called on. *)
