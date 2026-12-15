(** The stateful tests: the core's properties over random runs, and the conformance of a shell. *)

val section : model:Model.Ir.model -> Layout.t
(** The test options, [runCorePropertyTests], the shell adapter and [verifyShellConformance]. *)
