(** Dependency-free Rust property-based test generator ([orthos gen --target rust-test], CORE-05).
    Verifies determinism, command boundaries, pure-function contracts, non-transition immutability,
    and [encode]/[restore] invariant preservation across seeded random event sequences. *)

val generate : ?core_crate:string -> Model.Ir.model -> string
