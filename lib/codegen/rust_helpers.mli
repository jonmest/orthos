(** The runtime helpers a generated core needs, emitted only when its spec uses them. *)

module Helper = Rust_operators.Helper

val collect_helpers : model:Model.Ir.model -> migrations:Migration_chain.hop list -> Helper.t list
(** The helpers the core needs, in emission order. *)

val runtime_helpers : Helper.t list -> Layout.t
