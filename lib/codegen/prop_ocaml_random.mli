(** Random events for the generated property tests. *)

open Model.Ir

val random_event : model:model -> Layout.t
(** [random_event rng], which picks an event of the model and random values for its parameters. *)
