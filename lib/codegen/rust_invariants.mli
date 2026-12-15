(** The errors of [create] and [restore], the invariant check they share, and [create]. *)

val errors_layout : has_migrations:bool -> Model.Ir.model -> Layout.t
(** [RestoreError] and [invariant_errors]. *)

val create_layout : Model.Ir.model -> Ears.Ast.initial -> Layout.t
(** The initial-state input struct and [create]. *)
