(** The random events the property tests feed to [step]. *)

val random_event : Model.Ir.model -> Layout.t
(** [random_event], which draws an event of the model with random parameters from an [Rng]. *)
