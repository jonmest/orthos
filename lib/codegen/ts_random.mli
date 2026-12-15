(** Random values for the generated simulations and tests. *)

val random_enum : model:Model.Ir.model -> rng:string -> string -> string
(** A TS expression for a random value of the enum, drawn with [rng()]. *)

type flavor = {
  function_name : string;  (** the generated function, [pickEvent] *)
  list_name : string;  (** the local that holds the candidates *)
  random_string : string;  (** a TS expression for a random String *)
  random_number : string;  (** a TS expression for a random whole [number], used as an Int *)
}

val event_fn : mode:Ts_syntax.mode -> model:Model.Ir.model -> flavor -> Layout.t
(** A function [(rng, state) => event] that picks one of the model's events with random parameters.
*)
