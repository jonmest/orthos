(** TypeScript codegen: the pure core ([orthos gen --target ts]).

    The core exports discriminated unions for the state, events, and commands, and
    [step(state, event)], a small router over one focused [handle<Event>] handler per event. It
    returns a [<Domain>StepResult]: [transitioned] (with the rule, next state, and commands),
    [rejected] or [ignored] (with the rule and its reason, state unchanged), or [unhandled] (state
    unchanged) for inputs no rule mentions. The status is also exported as [<Domain>Status], and
    each rule's guard carries a readable summary beside its [@satisfies] tag.

    A sub-machine value is its status: for each imported spec the core exports [<Alias>Status], the
    union of the imported spec's state names. An enum is a union of its value names, and a map keyed
    by an enum a [Readonly<Record<Enum, V>>] that holds every key.

    [create(init)] builds the initial state from a [<Domain>Init] object of field values and returns
    [{ ok: true, state }], or [{ ok: false, violations }] with the IDs of the initial predicate
    (["initial"]) and the invariants the values violate. *)

val generate :
  ?migrations:Migration_chain.hop list ->
  ?use_number:bool ->
  ?use_camel:bool ->
  Model.Ir.model ->
  string

val generate_modular :
  ?migrations:Migration_chain.hop list ->
  ?use_number:bool ->
  ?use_camel:bool ->
  Model.Ir.model ->
  (string * string) list
