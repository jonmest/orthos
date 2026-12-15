(** [step], a router over one focused handler per event. *)

val step_section : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** The handlers of the model's events and [step]. *)
