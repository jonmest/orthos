(** Persistence: the record a state is stored as, [encode] and [restore]. *)

open Model.Ir

val codec : model:model -> migrations:Migration_chain.hop list -> identity -> Layout.t
(** [Spec], the raw record types, [encode] and [restore], with the frozen versions and migrations
    the chain adds. *)
