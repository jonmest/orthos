(** How many instances a component has *)
type kind =
  | One  (** exactly one, in a valid initial state of its spec from the start *)
  | Many of { key : Ast.ty; parent : parent option }
      (** any number, created by system rules and keyed by [key] *)

and parent = { parent_pop : string; via : string }
(** [on points via point]: each member is a child of the instance of [parent_pop] whose key its
    field [via] holds *)

type component = {
  name : string;  (** how rules name it: [host], [remotes] *)
  spec_alias : string;  (** the import alias of its spec *)
  kind : kind;
  comp_line : int;
}

type param = { param_name : string; param_ty : Ast.ty; per : string option }
(** A system event's param; [per = Some P] holds one value per instance of population [P] *)

type event = { ev_name : string; ev_params : param list; ev_line : int }

type step_call = { call_event : string; args : Ast.expr list }
(** A member event a system rule steps a target with, and its arguments *)

(** The instance a [step] addresses *)
type target =
  | Singleton of string  (** [step host with ...] *)
  | Instance of string * Ast.expr  (** [step points[at] with ...] *)

type action =
  | Create of {
      pop : string;
      key : Ast.expr;
      on : Ast.expr option;  (** the parent's key, for a population with a parent *)
      values : (string * Ast.expr) list;  (** [with f = e, ...] *)
      then_step : step_call option;  (** [and step it with E(...)] *)
    }
      (** [create P[k] [on k'] [with ...] [and step it with ...]]: a new member, in a valid initial
          state of its spec with these values, then stepped with the event *)
  | Step of { target : target; call : step_call }
  | Step_every of { var : string; pop : string; on : Ast.expr option; call : step_call }
      (** [step every m in P [on k] with E(...)]: every member of [P] (the children of the parent
          with key [k]), the arguments reading [m] *)

type outcome = Effects of action list | Reject of string | Ignore of string

type rule = {
  id : string;
  event : string;
  params : string list;  (** as written in [When E(...) occurs] *)
  guard : Ast.expr option;
  outcome : outcome;
  line : int;
}

(** What an invariant is about *)
type head =
  | Members of {
      var : string;
      other : string option;
          (** [n] in [Every m, n in P]: the property relates two distinct members *)
      pop : string;
    }  (** [Every m in P shall have ...] *)
  | Whole  (** [The system shall have ...]: the singletons and the populations as a whole *)

type invariant = { inv_id : string; head : head; predicate : Ast.expr; inv_line : int }
type aggregate_kind = Count | Sum

type aggregate = {
  agg_kind : aggregate_kind;
  agg_var : string;
  agg_pop : string;
  agg_on : Ast.expr option;  (** the parent whose children are counted *)
  agg_body : Ast.expr;  (** the condition of a count, the summed term of a sum *)
}
(** [count(m in P [on k] where phi)] or [sum(m in P [on k], e)], written only in invariants *)

type t = {
  name : string;
  imports : Ast.import_decl list;  (** member specs and definitions files *)
  components : component list;  (** in declaration order *)
  events : event list;
  rules : rule list;
  invariants : invariant list;
}

val method_name : string -> string
(** The name a method call [x.p(...)] is encoded under. No predicate name starts with a dot. *)

val method_of : string -> string option

val aggregate : aggregate -> Ast.expr
(** The expression an aggregate is encoded as: a call no predicate can be named. *)

val aggregate_of : Ast.expr -> aggregate option

val aggregates : Ast.expr -> aggregate list
(** The aggregates an expression holds, outermost first. *)

val per_params : event -> (string * string) list
(** The event's params that hold one value per member, each with its population. *)

val has_per_params : t -> bool

val uses_as_key : string -> Ast.expr -> bool
(** [uses_as_key x e]: [e] indexes a collection by the member [x] is bound to, or tests its
    membership, both of which mean the member's key. *)

val find_component : t -> string -> component option
val find_event : t -> string -> event option
val is_population : component -> bool
val parent_of : component -> parent option

val effects_of : rule -> action list
(** The targets a rule's effects step or create, in order *)

val changes_state : rule -> bool

val string_of_expr : Ast.expr -> string
(** Source syntax of a system expression, for messages: the forms only system files write are
    rendered as written, the rest as in specs *)
