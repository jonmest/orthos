(** Configuration values: checked once by [configure], then carried in a type nothing else builds.
*)

val types : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** The configuration types and [ConfigureResult]. *)

val configure_fn : mode:Ts_syntax.mode -> model:Model.Ir.model -> Layout.t
(** [configure], which checks each value's [where]. *)
