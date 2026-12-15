(** The interface ([.mli]) of a generated core. *)

val generate : ?migrations:Migration_chain.hop list -> Model.Ir.model -> Layout.t
