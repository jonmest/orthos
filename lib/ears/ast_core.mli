type ty =
  | TInt
  | TBool
  | TString
  | TState of string
  | TSet of ty
  | TMap of ty * ty  (** total when the key is an enum: it holds every key *)
  | TRef of string  (** a sub-machine imported under this alias *)
  | TEnum of string  (** a declared enum; the parser resolves names to it *)
  | TNamed of named
      (** a declared type ([type Percent = Int in 0..100]); the parser resolves names to it, so
          every use carries the declaration *)

and named = {
  named_name : string;
  named_base : ty;  (** Int or String, once type-checked *)
  named_range : range option;  (** [in lo..hi], only on an Int: both bounds included *)
}
(** A named type: nominal, so that two named types never mix, and with an optional range of the
    values it admits. Its values are its base's. *)

and range = { lo : int option; hi : int option }
(** An interval of Ints; an absent bound is unbounded on that side *)

val string_of_range : range -> string
val string_of_ty : ty -> string

val describe_named : named -> string
(** What a value of a named type must be, for messages and generated errors: ["Percent (0..100)"],
    or just the name without a range *)

val string_of_named : named -> string
(** The declaration of a named type, as spec text *)

val range_of : ty -> range option
(** The range a value of the type must lie in, if it has one *)

val within : range -> int -> bool

val range_contains : range -> range -> bool
(** The range admits every value of the other: it is no narrower *)

val erase : ty -> ty
(** The type with every named type replaced by its base: how a value of it is represented (in Z3, in
    traces, in persisted records) *)

type binop = Eq | Neq | Lt | Lte | Gt | Gte | And | Or | Implies | Add | Sub | Mul | Div | Mod
type quantifier = All | Any

type expr =
  | Var of string
  | IntLit of int
  | BoolLit of bool
  | StringLit of string
  | StateLit of string
  | QualState of string * string  (** [Alias::State]: a sub-machine's state *)
  | EnumLit of string * string  (** [Enum::Value] *)
  | Quant of quantifier * string * string * expr
      (** [all v: Enum (body)] or [any v: Enum (body)] *)
  | BinOp of binop * expr * expr
  | Not of expr
  | In of expr * expr
  | Index of expr * expr
  | FieldAccess of expr * string
  | Call of string * expr list

val string_of_binop : binop -> string

val precedence : expr -> int
(** How tightly an expression binds, as the parser reads it: [implies] binds loosest, then [or],
    [and], [not], comparisons and [in], [+] and [-], and atoms tightest *)

val make_record_lit : string -> (string * expr) list -> expr
val decode_record_lit : expr -> (string * (string * expr) list) option

val children : expr -> expr list
(** The expressions an expression is made of, left to right: the operands, the arguments, the
    quantifier's body. A walk that treats every node alike needs only this, not a match of its own.
*)

val fold_expr : ('a -> expr -> 'a) -> 'a -> expr -> 'a
(** Visit every node, parent before children, left to right. *)

val exists_expr : (expr -> bool) -> expr -> bool
(** Some node satisfies the predicate. *)

val var_name : expr -> string option
val int_literal : expr -> int option
val call_of : expr -> (string * expr list) option

val binop_of : expr -> binop option
(** One node's variable, literal, call or operator, if it is one: what a walk over {!fold_expr}
    looks for, without a match of its own. *)

val string_of_expr : expr -> string
(** Source syntax, for messages: parses back to the same expression, with parentheses only where
    precedence needs them (and around the operand of [not], for readability) *)

type import_decl = { import_path : string; import_alias : string }
type command_emit = { cmd_name : string; cmd_args : expr list }

(** Where a transition leaves the status *)
type target =
  | Goto of string  (** [transition to S] or [stay in S]: the status becomes S *)
  | Stay  (** [stay]: the status is unchanged, whatever it is *)

(** What an event-driven rule does when its guard holds. [Reject] and [Ignore] leave the state
    unchanged and emit nothing; their reason says why, so that a deliberately unhandled input is
    never a silent no-op. *)
type outcome =
  | Transition of { target : target; updates : (string * expr) list; commands : command_emit list }
  | Reject of string  (** reason: the input is invalid *)
  | Ignore of string  (** reason: the input is harmless and dropped *)

(** What a step can do, as a temporal rule names it. Each also holds, or not, at the start of a
    lifecycle: the initial state enters its state, and accepts and emits nothing. *)
type occurrence =
  | Enters of string  (** the status changes to this state *)
  | Accepts of string  (** a transition rule for this event fires (not a reject or ignore) *)
  | Emits of string  (** the step emits this command *)

(** A temporal rule: a safety pattern of Dwyer, Avrunin and Corbett's catalogue, over the steps of
    one lifecycle. Each list is a disjunction: one of its occurrences is enough. *)
type pattern =
  | Absence of { after : occurrence list; never : occurrence list; until : occurrence list }
      (** [After P, the system shall never Q.], or with [until R] ([... shall not Q until R.]): once
          P has occurred, no later step does Q, until a step does R; the step that does R is outside
          the scope. [until] is empty for the unscoped form. *)
  | Precedence of { occurs : occurrence list; only_after : occurrence list }
      (** [The system shall Q only after P.]: a step does Q only when P occurred before it, or in
          the same step *)

type rule_kind =
  | Ubiquitous of { entity : string; predicate : expr }
  | StateDriven of { state : string; entity : string; predicate : expr }
  | StateForbidEmit of { state : string; entity : string; commands : string list }
  | Temporal of pattern
  | EventDriven of {
      event : string;
      params : (string * ty option) list;
      guard : expr option;
      otherwise : bool;
      outcome : outcome;
    }

type rule = { id : string; kind : rule_kind; line : int; critical : bool }
(** [line] is the 1-based source line of the rule's ID tag. [critical] is set by [@critical] after
    the ID ([[INV-01] @critical Every ...]): the safety rule must be proved for every reachable
    state, so evidence that is only bounded is a lint error instead of a note. Only safety rules can
    be critical; the parser refuses it on an event rule. *)

type signature = { sig_name : string; sig_params : (string * ty) list; sig_line : int }
(** A declared event (params) or command (payload fields) *)

type reply_decl = {
  request : string;  (** the command *)
  reply_events : string list;  (** in declaration order *)
  correlation : string option;  (** [correlated by k]: the entity field [k] *)
  reply_line : int;  (** 1-based source line of the command declaration *)
}
(** The events that answer a command: [Cmd(...) replies E1 | E2] in the commands block. While a
    reply is outstanding, every reply event must be handled (by a transition, a stay or an explicit
    ignore) in every state the machine can be in; lint checks it.

    With [correlated by k], [k] is a field of the entity that names the current attempt (a
    generation, a request id): the command carries it in its payload field [k], and each reply
    carries it back as its first param. Every emission of the command is a new attempt, and the
    replies of an earlier one may still arrive after it; lint checks that the command carries the
    field's new value and that no reply of a superseded attempt is ever applied ({!Correlation}). *)

(** What a command does to a resource the entity must give back before its lifecycle ends (a stock
    reservation, a lock, a hold on funds): [Cmd(...) acquires r] takes one unit of [r], [releases r]
    gives one back, and [releases all r] gives back every unit held. Lint counts the units held with
    a ghost counter per resource (never in generated code) and reports a terminal state reached with
    a unit still held. *)
type resource_effect = Acquire of string | Release of string | Release_all of string

val resource_of_effect : resource_effect -> string

type obligation_decl = {
  effect_command : string;
  effects : resource_effect list;  (** in declaration order *)
  effect_line : int;  (** 1-based source line of the command declaration *)
}
(** The resource effects a command declares, after its payload (and replies) in the commands block
*)

(** What a command means for crash consistency. The shell executes a step's commands in emit order
    and may crash between any two. [Cmd persists] durably saves the entity's state when it is
    executed; until then a crash leaves the entity at its last saved state. [Cmd irreversible] has
    an effect the outside world keeps and that must not happen twice (moving money, shipping goods):
    emitted before the state is saved, a crash and a redelivery of the event repeat it. *)
type command_role = Persists | Irreversible

(** What an Int field of the entity is (FIND-07), after its type:
    [refunded: Int money at most captured]. A role is sugar: [money] and the bounds are invariants,
    [counter] a check that no transition lowers the field. *)
type field_role =
  | Money  (** never negative *)
  | Counter  (** never decreases *)
  | At_most of string  (** never above this field, constant or config value *)
  | At_least of string  (** never below it *)

type field_role_decl = { role_field : string; role : field_role; role_line : int }

val field_role_id : field_role_decl -> string
(** The ID of a role's rule: the field and the role, ["refunded:at-most:captured"]. *)

val field_role_predicate : field_role_decl -> expr option
(** The invariant a role means: [f >= 0], [f <= g], [f >= g]; [None] for [counter]. *)

type predicate = {
  pred_name : string;
  pred_params : (string * ty) list;
  pred_body : expr;
  pred_line : int;  (** 1-based source line of the definition *)
}
(** A named predicate: [define name(param: Type, ...) = body]. It is Bool, not recursive (a body
    calls only predicates defined before it), and calls to it are inlined before any check
    ({!Elaborate}); it exists so that a condition that recurs is written, and reviewed, once. *)

type const_decl = {
  const_name : string;
  const_ty : ty;
  const_value : expr;
  const_line : int;  (** 1-based source line of the declaration *)
}
(** A named constant: [const NAME: Type = value]. Its value is a closed expression (literals and
    constants declared before it), and every use is replaced by the value before any check
    ({!Elaborate}): a constant is a name for a number, not a variable. *)

type config_decl = {
  config_name : string;
  config_ty : ty;
  config_where : expr option;
  config_line : int;  (** 1-based source line of the declaration *)
}
(** A configuration value: [config NAME: Type where predicate]. It is fixed when the system is
    deployed and unknown to the spec: the checks treat it as a symbolic value that satisfies
    [config_where] and never changes, so that what they prove holds for every allowed value; the
    generated core receives it from the shell and never persists it. *)

type fn_decl = {
  fn_name : string;
  fn_params : (string * ty) list;
  fn_result : ty;
  fn_requires : expr list;  (** over the params, in source order *)
  fn_ensures : expr list;  (** over the params and [result], in source order *)
  fn_line : int;  (** 1-based source line of the declaration *)
}
(** A pure function the host implements, behind a contract:
    [pure fn name(param: Type, ...) -> Type requires P ensures Q]. The spec never computes it: rules
    and invariants call it, the checks treat each call as a value constrained only by [fn_ensures]
    (once [fn_requires] is shown to hold where it is called), so what they prove holds for every
    implementation that meets the contract, and the generated core takes the implementation from the
    shell and checks the contract at every call. Each clause is one condition: [requires a and b] is
    two clauses, so that a violation, and a change, names the one it is about. In the [ensures]
    clauses, [result] is the value the call returns. *)

val result_name : string
(** The name an [ensures] clause reads the returned value under *)

val conditional : string
(** [Call (conditional, [c; a; b])] is [a] when [c] holds, else [b]. No source can write it: the
    proofs of a system's aggregates build it, and the solver lowering reads it. *)

val conjuncts : expr -> expr list
(** The conditions of a [requires] or [ensures]: its top-level conjuncts *)

type definitions = {
  def_consts : const_decl list;  (** in declaration order *)
  def_predicates : predicate list;  (** in definition order *)
}
(** A definitions file: [definitions { const ...  define ... }]. It holds constants and named
    predicates that several specs share, and no entity: its predicates read only their params, its
    constants and the predicates defined before them. A spec imports it under an alias and uses its
    names qualified ([compat::fits(...)], [compat::MAX]); linking ({!Link}) copies them into the
    spec under those names. *)

val qualify : string -> string -> string
(** The name [alias::name] of a declaration linked from a definitions file *)

val is_linked : string -> bool

type initial = {
  init_state : string;
  init_where : expr option;
  init_line : int;  (** 1-based source line of the declaration *)
}
(** The initial-state declaration: [initial <State> where <predicate>]. Every assignment of field
    values that satisfies [init_where] and the invariants that apply in [init_state] is a valid
    initial state; Set and Map fields start empty. *)

type terminal = {
  terminal_states : string list;
  terminal_line : int;  (** 1-based source line of the declaration *)
}
(** The terminal declaration: [terminal <State>, ...]. A terminal state is where a lifecycle ends:
    no transition may fire in it. Lint reports a reachable state that is not terminal and in which
    no transition can fire (a deadlock). Without the declaration no state is terminal. *)

val initial_id : string
(** The ID that findings and generated validators use for the initial declaration. Rule IDs are
    upper case, so it never clashes with one. *)

val is_total_map : ty -> bool
(** A Map keyed by an enum is total: it holds a value for every key *)

val starts_empty : ty -> bool
(** Set fields and partial Map fields start empty, so they are not constructor inputs; a total map
    is, like a scalar field *)

val is_shown_in_full : ty -> bool
(** A value a witness shows in full: a scalar or a total map. A solver model gives a Set or a
    partial Map only at the keys some step wrote. *)

val state_field : string
(** The state field is not declared in the entity block: the parser adds it as the first field, so
    rules can test [status == State]. *)

type enum_decl = {
  enum_name : string;
  enum_values : string list;  (** in declaration order *)
  enum_line : int;  (** 1-based source line of the declaration *)
}
(** An enum declaration: [enum Slot { A, B, C }]. Its values are written [Slot::A]. *)

type type_decl = {
  type_named : named;
  type_line : int;  (** 1-based source line of the declaration *)
}
(** A type declaration: [type Percent = Int in 0..100] or [type OrderId = String]. A named type is
    nominal: its values do not mix with another named type's, nor with plain values of its base
    (literals aside). A range is an assumption on every input of the type and an obligation on every
    value the rules make of it. *)

type record_decl = {
  record_name : string;
  record_fields : (string * ty) list;  (** in declaration order *)
  record_line : int;  (** 1-based source line of the declaration *)
}
(** A record declaration: [record Build { id: String, contract: Int, sdk: Int }]. Desugared to flat
    scalar fields by {!Elaborate.spec} so the solver and all backends see ordinary decidable fields
    (F-22). *)

type spec = {
  imports : import_decl list;
      (** the specs imported as sub-machines; before linking ({!Link}), also the definitions files
      *)
  uses : import_decl list;
      (** the definitions files imported, once linked: their constants and predicates are in
          [consts] and [predicates] *)
  domain : string;
  version : int;
      (** [version N] in the domain block, 1 when absent: the version persisted records carry,
          bumped when the spec changes *)
  enums : enum_decl list;
  types : type_decl list;  (** in declaration order *)
  records : record_decl list;  (** in declaration order *)
  consts : const_decl list;
      (** the spec's constants, in declaration order, after those linked from the definitions files
          it imports (named [alias::NAME]) *)
  configs : config_decl list;  (** in declaration order *)
  entity_name : string;
  states : string list;
  payloads : (string * (string * ty) list) list;
      (** the fields a state declares in the states block ([Authorized { auth_code: String }]), for
          each state that declares some, in declaration order. A field in a state's payload exists
          only while the entity is in that state; [fields] also lists it (once, at its first
          declaration), so that the checks treat it as an ordinary field that is meaningful only in
          its states. *)
  initial : initial;
  terminal : terminal option;
  fields : (string * ty) list;
  events : signature list;
  commands : signature list;
  replies : reply_decl list;  (** the commands that declare replies, in order *)
  obligations : obligation_decl list;  (** the commands that declare resource effects, in order *)
  at_least_once : string list;
      (** the events marked [at-least-once], which may be delivered twice in a row: every rule for
          them must be idempotent *)
  timeout_events : string list;  (** the events marked [timeout] (ASYNC-02) *)
  waits_indefinitely : string list;  (** states explicitly marked [waits indefinitely] (ASYNC-02) *)
  roles : (string * command_role) list;
      (** the commands declared [persists] or [irreversible], in order *)
  field_labels : (string * string list) list;
      (** information-flow labels on entity/payload fields (TYPE-02) *)
  field_roles : field_role_decl list;
      (** the roles of entity fields, in order (FIND-07); [money] and the bounds are also among
          [rules], as the invariants they mean *)
  event_param_labels : (string * (string * string list) list) list;
      (** information-flow labels on event parameters, keyed by event name (TYPE-02) *)
  external_commands : (string * string list) list;
      (** commands marked [external] and the labels they declare [allows] (TYPE-02) *)
  predicates : predicate list;
      (** in definition order, after those linked from the definitions files it imports (named
          [alias::name]) *)
  fns : fn_decl list;  (** the pure functions the host implements, in declaration order *)
  rules : rule list;
}

(** A parsed source file: a spec, or a definitions file *)
type source = Spec of spec | Definitions of definitions

val find_record : string -> spec -> record_decl option
val find_const : string -> spec -> const_decl option
val find_config : string -> spec -> config_decl option
val is_config : spec -> string -> bool
val has_configs : spec -> bool
val find_fn : string -> spec -> fn_decl option
val is_fn : spec -> string -> bool
val has_fns : spec -> bool

val fn_calls_in : is_fn:(string -> bool) -> expr list -> expr -> expr list
(** The calls of pure functions in an expression, innermost (the ones its arguments make) first,
    each once, in first-occurrence order after [acc] *)

val fn_calls : spec -> expr -> expr list

val fns_called : spec -> expr list -> string list
(** The names of the pure functions an expression calls, each once *)
