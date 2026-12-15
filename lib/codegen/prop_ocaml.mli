(** Dependency-free OCaml property-based test generator ([orthos gen --target ocaml-test], CORE-05).
    Verifies determinism, pure-function contracts, non-transition immutability, and
    [encode]/[restore] invariant preservation across seeded random event sequences. *)

val generate : ?core_module:string -> Model.Ir.model -> string
