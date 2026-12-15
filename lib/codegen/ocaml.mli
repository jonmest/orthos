(** OCaml codegen: the pure core ([orthos gen --target ocaml]).

    [step state event] returns an [outcome]: [Transitioned] (rule, next state, commands), [Rejected]
    or [Ignored] (rule and reason, state unchanged), or [Unhandled] for inputs no rule mentions.
    Every variant carries the state, also available as [state_of_outcome]. Spec [Int] is native
    [int] with checked arithmetic that raises [Int_overflow]. A sub-machine value is its status:
    [<Alias>_status.t], a variant of the imported spec's states. An enum [E] is a module [E] with
    the variant [E.t] and [E.all]; a map keyed by it is ['v E.map], a record with a field per value,
    read with [E.get] and written with [E.put].

    [create ~field ...] takes the initial field values as labelled arguments ([create ()] when there
    are none) and returns [Ok state], or [Error] with the IDs of the initial predicate (["initial"])
    and the invariants they violate. It is generated only for a model with an initial declaration.
*)

val generate : ?migrations:Migration_chain.hop list -> Model.Ir.model -> string
(** Raises [Invalid_argument] for a name the model does not declare. *)

val generate_mli : ?migrations:Migration_chain.hop list -> Model.Ir.model -> string
(** Interface ([.mli]) companion to [generate], keeping [state] abstract. *)
