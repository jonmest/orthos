(** Symbolic states of a spec and the lowering of spec expressions to Z3. Every Z3-based check
    builds its queries from these: the static checks over one symbolic state, and the transition
    system over many. *)

type t
(** A spec, its imported specs and the Z3 context its terms live in. *)

val create :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?obligations:bool ->
  ?temporal:bool ->
  ?correlation:bool ->
  Ears.Ast.spec ->
  t
(** With [obligations], every state also counts the units it holds of each resource the spec's
    commands acquire or release ({!resources}); with [temporal], it also keeps a monitor for each
    temporal rule ({!monitors}); with [correlation], it also tracks an attempt of each correlated
    command ({!correlations}). All are ghost state, for the obligation, temporal and stale-reply
    checks, which no other check and no generated code sees. *)

val create_pair :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  ?obligations:bool ->
  ?config_changes:(string * Ears.Ast.expr * Ears.Ast.expr) list ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  t * t
(** Two versions of a spec in one Z3 context, over a shared vocabulary, so that one query can
    compare them. A state has one index in both (the old spec's states first, then the states only
    the new one has). A field, or an event's param, that both declare with the same type is one
    constant in both states (or steps) made with the same tag; one that only one declares, or that
    the two type differently, is that spec's own constant, named with the prefix ["old."] or
    ["new."]. So is each step's event choice. An enum declared alike in both is one sort; otherwise
    each spec has its own. Nothing is matched by anything but its name: a renamed field is a removed
    one and an added one. With [obligations], the states of both count the units held of each
    resource of the new spec, by the effects the new spec declares for a command (the old spec's for
    a command the new one lacks): what an old entity's history holds, in the new version's terms. A
    configuration value both declare alike is one constant, unless [config_changes] lists it as
    [(name, before, after)]: then each side has its own, and the old one also satisfies [before] and
    the new one [after] (predicates over it, in each spec's terms), and a migrated state holds
    {!new_config_values}. *)

val context : t -> Z3.context
val spec : t -> Ears.Ast.spec

val shares_field : t -> string -> bool
(** The field is one constant with the other spec of a pair (always, for a spec on its own). *)

val own_symbol : t -> string -> string
(** The Z3 name of a constant of the spec's own: qualified with its prefix in a pair. *)

val param_symbol : t -> event:string -> string -> string
(** The Z3 name of an event param, ["Event#param"]: shared, or the spec's own (see {!create_pair}).
*)

type state
(** A valuation of every field as Z3 terms: fresh constants, or terms over another state (such as
    the state after a rule fires). A Map field also carries which keys it holds, and a sub-machine
    Map each child's status. *)

val fresh_state : t -> tag:string -> state
(** Fresh constants for every field, named ["field@tag"] (just ["field"] for the empty tag). *)

val field : state -> string -> Z3.Expr.expr

val set_field : state -> string -> Z3.Expr.expr -> state
(** The state with the term of a scalar field (or a configuration value) replaced. *)

val field_terms : state -> string -> Z3.Expr.expr list
(** Every term of a field: its value, and a Map's keys and child statuses. *)

val status : state -> Z3.Expr.expr

val resources : t -> string list
(** The resources whose held units a state counts: the spec's, when created with [obligations],
    otherwise none. *)

val effects : t -> string -> Ears.Ast.resource_effect list
(** What a command does to the counted resources: the effects its spec declares (see {!create_pair}
    for a pair). *)

val held : state -> string -> Z3.Expr.expr
(** How many units of a resource the state holds (an Int). *)

val set_held : state -> string -> Z3.Expr.expr -> state

val monitors : t -> (string * Ears.Ast.pattern) list
(** The temporal rules whose monitor a state keeps, by ID: the spec's, when created with [temporal],
    otherwise none. *)

val monitor : state -> string -> Z3.Expr.expr
(** The monitor of a temporal rule (a Bool; see {!Transition_system.post} for what it records). *)

val set_monitor : state -> string -> Z3.Expr.expr -> state

type correlation = {
  command : string;
  key : string;
  key_ty : Ears.Ast.ty;
  key_position : int;
  answers : (string * string option) list;
}
(** A command whose replies are correlated ([replies A | B correlated by k]): the key field, its
    type and position in the command's payload, and each reply with the param that carries the key
    back ([None]: the reply carries none). *)

val correlations : t -> correlation list
(** The correlated commands whose attempts a state tracks: the spec's, when created with
    [correlation], otherwise none. *)

type attempt = { tracked : Z3.Expr.expr; outstanding : Z3.Expr.expr; superseded : Z3.Expr.expr }
(** One attempt of a correlated command a state tracks, chosen by the solver (a prophecy): the key
    it [tracked] is a constant no step changes; [outstanding] once the command was emitted with that
    key and no reply that could answer it has been applied since; [superseded] once, while it was
    outstanding, the command was emitted again. See {!Transition_system.post}. *)

val attempt : state -> string -> attempt
val set_attempt : state -> string -> attempt -> state

val read_configs : t -> Z3.Model.model -> state -> Ears.Finding.witness
(** The value of each configuration value in the model, in declaration order. Every state holds
    them, and no step changes them. *)

val terms : state -> Z3.Expr.expr list
(** Every term of the state, auxiliary ones included, in a fixed order: the arguments of a relation
    over states. *)

val equal : t -> state -> state -> Z3.Expr.expr
(** The two states agree on every term, except that a field of a state's payload is compared only
    while the first state is in a state that declares it: elsewhere its constant means nothing. *)

val exists_in : t -> state -> string -> Z3.Expr.expr option
(** For a payload field, the condition under which the state holds it (its status is one of the
    states that declare it); [None] for the status and the entity's fields, which every state holds.
*)

val holds_field : t -> Z3.Model.model -> state -> string -> bool
(** The model's state holds the field ({!exists_in}). *)

type params = (string * Z3.Expr.expr) list
(** Event params bound to terms; they shadow fields of the same name. *)

val lower : t -> state -> params -> Ears.Ast.expr -> Z3.Expr.expr
(** The value of a spec expression in a state. *)

(** {1 Pure functions}

    A call of a pure function lowers to the application of an uninterpreted function: the same
    arguments give the same value (the function is pure), and nothing else is known of it until its
    contract is instantiated at the call. Every formula a solver gets must come with {!contracts} of
    it; {!add} and {!assert_and_track} do that. With them a proof holds for every implementation
    that meets the contracts, and stays quantifier-free: one instance per call. *)

val contracts : t -> Z3.Expr.expr list -> Z3.Expr.expr list
(** The contract ([requires => ensures]) instantiated at every call of a pure function in the
    formulas, outside quantifiers. None for a spec without pure functions. *)

val with_contracts : t -> Z3.Expr.expr list -> Z3.Expr.expr list
(** The formulas and their {!contracts}. *)

val add : t -> Z3.Solver.solver -> Z3.Expr.expr list -> unit
(** [Z3.Solver.add] of the formulas and their {!contracts}. *)

val assert_and_track : t -> Z3.Solver.solver -> Z3.Expr.expr -> Z3.Expr.expr -> unit
(** [Z3.Solver.assert_and_track], and the formula's {!contracts} added untracked, so that an unsat
    core names only the tracked formulas. *)

val update :
  t -> state -> params -> target:Ears.Ast.target -> (string * Ears.Ast.expr) list -> state
(** The state after a transition to [target] with these field updates, which all read the pre-state,
    as in the generated code. *)

val state_value : t -> string -> Z3.Expr.expr
val in_state : t -> state -> string -> Z3.Expr.expr

val domain_axioms : t -> state -> Z3.Expr.expr list
(** State-typed fields hold a declared state; fields of a range type (while the state holds them)
    and configuration values hold values in their ranges; configuration values satisfy their
    [where]. *)

val typed_value : t -> Ears.Ast.ty -> Z3.Expr.expr -> Z3.Expr.expr option
(** A value (an Int term) of the type lies in its range; [None] for a type without one. *)

val in_range : t -> Z3.Expr.expr -> Z3.Expr.expr
(** A state-typed value (such as an event param) holds a declared state. *)

val sort_of_ty : t -> Ears.Ast.ty -> Z3.Sort.sort

val enum_values : t -> string -> Z3.Expr.expr list
(** Every value of a declared enum, in declaration order. *)

val invariants : t -> state -> (string * Z3.Expr.expr) list
(** Every invariant (ubiquitous or state-driven) with its rule ID, in rule order; a state-driven one
    holds vacuously outside its state. *)

val initial_declaration : t -> state -> Z3.Expr.expr
(** The initial state and the [where] predicate. *)

val empty_collections : t -> state -> Z3.Expr.expr list
(** Set fields and Map fields not keyed by an enum are empty, and so hold no child status. A total
    map (keyed by an enum) is unconstrained, like a scalar field. *)

val to_expr : t -> state -> Z3.Expr.expr -> Ears.Ast.expr option
(** The spec expression a term over the state denotes, when there is one: the term reads only fields
    (a Map's keys and child statuses included) and uses only operations the spec language has, or
    [mod] and [div], which become calls to functions of those names (which no spec declares, so type
    checking rejects them). A state index compared with a numeral reads as the state it names. *)

val size : Z3.context -> Z3.Expr.expr -> Z3.Expr.expr option
(** What a model should make small for a term, so that witnesses stay readable: an Int's magnitude,
    a Bool as 0 or 1, a String's length. [None] for other sorts (collections have no size). *)

(** {1 Migration} *)

val new_config_values : t -> (string * Z3.Expr.expr) list
(** For the new side of a pair, each configuration value a migration changes, with the one constant
    that is its new value: what every migrated state holds, and what the name denotes in the
    migration's expressions. None for a spec on its own. *)

val migrate :
  old_spec:t ->
  t ->
  state ->
  tag:string ->
  target:string ->
  (string * Ears.Migration_plan.source) list ->
  state * Z3.Expr.expr list
(** [migrate ~old_spec t state ~tag ~target fields] is the state of [t]'s spec that a migration
    clause makes of [state], a state of [old_spec] (the other of a pair, {!create_pair}): its status
    is [target], and each field gets its value from [fields] (every field of [t]'s spec but the
    status, with elaborated expressions), with the constraints on the fresh constants (tagged [tag])
    it needs. A carried field, or one computed as another old field read whole, reuses the old
    state's terms (a Map's keys and child statuses included); a computed field is its expression
    over [state] (a computed Map's keys are unconstrained); a [host] field is a fresh constant
    constrained by its predicate, in which the field's name denotes the constant; an empty one is a
    fresh empty collection; an unset one is unconstrained. *)

(** {1 Reading models} *)

val read_value : t -> Z3.Model.model -> Ears.Ast.ty -> Z3.Expr.expr -> Ears.Finding.value
(** A value of the given type in a model, typed for findings. *)

val read_field :
  t ->
  Z3.Model.model ->
  state ->
  candidates:Z3.Expr.expr list ->
  string * Ears.Ast.ty ->
  Ears.Finding.value
(** A field's value. A Set or a partial Map is read at its [candidates] keys; a total map at every
    key. *)

val read_state :
  t -> Z3.Model.model -> state -> candidates:(string -> Z3.Expr.expr list) -> Ears.Finding.witness
(** Every field the state holds, in declaration order: a payload field only in its states. A Set or
    Map field is read at its [candidates] keys: the keys any step could have written to it. *)

(** {1 Concrete states} *)

val value_expr : t -> Ears.Ast.ty -> Ears.Finding.value -> Z3.Expr.expr
(** A concrete value of type [ty] as a Z3 term. *)

val constrain_state : t -> state -> Ears.Finding.witness -> Z3.Expr.expr
(** Assert that [state] equals the given concrete field values (a payload field the witness lacks is
    left unconstrained). Sets and maps are pinned at every key via constant arrays and stores, so
    the state has a unique model. *)
