(** Migrations: frozen versions, the hops between them, and [migrateFromV<n>]. *)

type chain = {
  model : Model.Ir.model;  (** the core's own model *)
  mode : Ts_syntax.mode;
  hops : Migration_chain.hop list;  (** the hops, with the named types of frozen versions erased *)
  host_methods : Migration_chain.host_method list;
}

val chain :
  mode:Ts_syntax.mode -> model:Model.Ir.model -> migrations:Migration_chain.hop list -> chain

val has_host : chain -> bool
(** Whether some hop needs a [MigrationHost]. *)

val uses_host : chain -> Migration_chain.hop list -> bool
(** Whether one of the hops needs a [MigrationHost]. *)

val tail : chain -> int -> Migration_chain.hop list
(** The hops from the given one on. *)

val section : chain -> Layout.t
(** The frozen versions and their parsers, [MigrationHost], the step of every hop, and
    [migrateFromV<n>] for every old version. *)
