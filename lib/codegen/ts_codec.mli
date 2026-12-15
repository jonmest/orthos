(** Persistence and parsing: [encode], [restore], [parseEvent] and the validators they use. *)

val types : model:Model.Ir.model -> Model.Ir.identity -> Layout.t
(** [SPEC], [Persisted] and [RestoreResult]. *)

val section :
  mode:Ts_syntax.mode -> migrations:Migration_chain.hop list -> model:Model.Ir.model -> Layout.t
(** [parseEvent]; for a spec with an identity [encode], the migrations and [restore]; then the
    validators the model uses. Without the {!Ts_helpers} it calls. *)
