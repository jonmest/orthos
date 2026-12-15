(** The events a core handles and the checked parser of raw events. *)

open Model.Ir

val event_params : string * Model.Ir.event_rule list -> (string * Ears.Ast.ty) list
(** The parameters of an event, from the rules that handle it. *)

val event_type : model:model -> Layout.t
(** [type event], a constructor per event with its parameters. *)

val events : model:model -> Layout.t
(** [event], [event_name], the raw event and error types and [parse_event]. *)
