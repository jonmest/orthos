(** The vocabulary of a system's product: the components' fields, ghost terms and enums as one
    spec's declarations, named so that they cannot clash. A component [c]'s field [f] is [c.f]; a
    population's member has the ghost fields [c#present] and [c#key]; a member's states are the enum
    named by its spec's import alias. *)

type component = {
  decl : Ears.System_ast.component;
  spec : Ears.Ast.spec;
  copy_of : string option;
      (** for a second instance of a population, the population: see {!with_copies} *)
}

type t = {
  system : Ears.System_ast.t;
  components : component list;
  base : Ears.Ast.spec;
      (** the declarations of the product (enums, fields, configuration values, predicates and
          events), with no rules *)
  reserved : (string * string list) list;
      (** per component, the member events only system rules send *)
}

val field : string -> string -> string
val present : string -> string
val key : string -> string

val own_event : string -> string -> string
(** [c.E]: the product event of a member's own event [E]. *)

val predicate : string -> string -> string
(** [c.p]: a member's predicate in the product. *)

val state_enum : component -> string
(** The enum of the component's states. *)

val name : component -> string

val origin : component -> string
(** The population a component is an instance of: its own name, or the one it is a copy of. *)

val copy_name : string -> string
(** The name of a population's second instance. *)

val instance_name : string -> int -> string
(** The [i]th instance of a population: [remotes], [remotes'], [remotes'3], ... *)

val instance_param : pop:string -> inst:string -> string -> string
(** The name of a per-member param's value for an instance of [pop]. *)

val find : t -> string -> component option

val component : t -> string -> component
(** The component of a name the checks resolved. Raises [Invalid_argument] otherwise. *)

val is_population : component -> bool

val parent : t -> component -> (component * string) option
(** The parent population and the member's field naming its key. *)

val lineage : t -> string -> string list
(** The component and its ancestors, nearest first. *)

val key_ty : component -> Ears.Ast.ty option

val ty_of : component -> Ears.Ast.ty -> Ears.Ast.ty
(** A member type as a product type. *)

val rename : component -> env:(string * Ears.Ast.expr) list -> Ears.Ast.expr -> Ears.Ast.expr
(** A member's expression in the product: elaborated, its fields and configuration values qualified
    with the component, its states and enum values the product's. [env] gives a value to a name
    first: an event's params, or the fields a creation sets. *)

val fields : component -> (string * Ears.Ast.ty) list
(** The component's fields in the product: [c#present] and [c#key] for a member, then its spec's
    fields as [c.f]. *)

val in_state : component -> string -> Ears.Ast.expr
(** [c.status == S]. *)

val field_scope_of : t -> string -> (component * string list) option
(** For a product field [c.f] that exists only in some states of [c], the component and those
    states. *)

val own_events : t -> component -> Ears.Ast.signature list
(** The member's events no system rule sends, which each member handles on its own. *)

val make : Load.t -> t

type extra = {
  of_pop : string;
  index : int;  (** 2 and up: its name is {!instance_name} *)
  parent : string option;  (** the instance of the parent population it is a child of *)
}
(** One more instance of a population. Without a [parent], a child population's instance is a child
    of the parent population's first instance. *)

val with_instances : t -> extra list -> t
(** The product with more instances: each a component of its own, with its own fields, predicates
    and own events, the population's configuration, and a param value of its own for each system
    event param that holds one value per member of its population ({!instance_param}). *)

val with_copies : t -> string list -> t
(** {!with_instances}: a second instance of each of these populations, for properties of two
    members, named {!copy_name}, whose parent is the parent's second instance when that is copied
    too. *)
