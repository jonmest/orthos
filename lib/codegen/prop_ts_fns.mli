(** The standalone contract test of the shell's pure functions. *)

val section : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** [verifyFunctions] and its runtime, for a model with pure functions; nothing for one without. *)
