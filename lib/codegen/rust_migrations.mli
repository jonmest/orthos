(** Migrating persisted records of older spec versions: their frozen types, the host the migrations
    ask, one step per hop, and [migrate_from_v<n>]. *)

val layout : model:Model.Ir.model -> migrations:Migration_chain.hop list -> Layout.t
