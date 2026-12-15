(** The error vocabulary shared by [create] and [restore], and the check of the invariants. *)

val restore_error_type : has_migrations:bool -> model:Model.Ir.model -> Layout.t
(** [RestoreError]. *)

val invariant_errors_fn : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** [invariantErrors]: the invariants a state violates, in rule order. *)
