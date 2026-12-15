(** The outcome of a step, and the audit record built from it. *)

open Model.Ir

val outcome_type : model:model -> Layout.t
(** [type outcome], with a variant for a broken contract where the spec has pure functions. *)

val outcome : model:model -> Layout.t
(** [outcome], [state_of_outcome], the audit record type and [to_audit_record]. *)
