(** [step]: a router over one handler per event, each evaluating its rules in order. *)

val layout : model:Model.Ir.model -> Layout.t
