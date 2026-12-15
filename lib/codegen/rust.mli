(** Rust codegen: the pure core ([orthos gen --target rust]).

    [step(&state, event)] returns a [<Domain>Outcome] enum: [Transitioned] (rule, next state,
    commands), [Rejected] or [Ignored] (rule and reason, state unchanged), or [Unhandled] for inputs
    no rule mentions. Every variant carries the state, also available as [outcome.state()]. Spec
    [Int] is [i64] with checked arithmetic that panics on overflow. A sub-machine value is its
    status: an enum [<Alias>Status] of the imported spec's states. An enum is a Rust enum with
    [ALL], its values in order, and a map keyed by it a [<Enum>Map<V>], a fixed array indexed by the
    enum with [put] and [from_fn].

    [create(<Domain>Init { .. })] builds the initial state and returns [Ok(state)], or [Err] with
    the IDs of the initial predicate (["initial"]) and the invariants the field values violate. It
    is generated only for a model with an initial declaration. *)

val generate : ?migrations:Migration_chain.hop list -> Model.Ir.model -> string
(** Raises [Invalid_argument] for a name the model does not declare. *)
