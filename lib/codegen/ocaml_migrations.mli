(** Migrating persisted records of older versions of a spec: a frozen module per version, the
    host-computed values, a function per hop and [migrate_from_v<n>] per version. *)

open Model.Ir

val tail_uses_host : Migration_chain.hop list -> int -> bool
(** Whether the hops of the chain from the given index on need a [Migration_host.t]. *)

val host_type : migrations:Migration_chain.hop list -> Layout.t
(** [type t] of [Migration_host]: a function per host-computed value. *)

val migrations : model:model -> migrations:Migration_chain.hop list -> Layout.t
(** Everything the chain adds to the core, ahead of [restore]. *)
