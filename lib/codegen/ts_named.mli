(** Named types: branded types whose [of] checks a range. *)

val named_types : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** The declarations of the model's named types. *)
