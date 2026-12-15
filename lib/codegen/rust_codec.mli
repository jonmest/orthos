(** Persistence: [SPEC], the raw record types, [encode] and [restore], with the migrations of older
    versions. *)

val layout :
  model:Model.Ir.model -> migrations:Migration_chain.hop list -> Model.Ir.identity -> Layout.t
