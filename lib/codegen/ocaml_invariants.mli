(** The errors of [create] and [restore], the invariant check they share, and [create]. *)

open Ears.Ast
open Model.Ir

val restore_error_type : has_migrations:bool -> model:model -> Layout.t
(** [type restore_error], whose constructors depend on whether the core migrates records and calls
    pure functions. *)

val errors : has_migrations:bool -> model:model -> Layout.t
(** [restore_error] and [invariant_errors], which lists the invariants a state violates in rule
    order. *)

val create : model:model -> initial -> Layout.t
(** [create]: the initial state from labelled field values, checked against the initial declaration
    and the invariants. *)
