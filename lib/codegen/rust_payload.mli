(** Spec states that carry fields: the payload enum and the expressions that read it. *)

val payload_enum : Model.Ir.model -> string
(** The enum of a spec's statuses with the fields each holds. *)

val status_of : model:Model.Ir.model -> string -> string
(** The status of the state expression (a struct or a reference to one). *)

val payload_variant :
  prefix:string -> model:Model.Ir.model -> string -> (string * string) list -> string
(** A variant of the payload enum for a state, with the given field expressions. *)

val payload_match :
  prefix:string ->
  model:Model.Ir.model ->
  state:string ->
  string ->
  some:(string -> string) ->
  none:string ->
  string
(** A match on the payload of [state] that gives [some f] (over the bound reference [f]) in the
    states that hold the field, and [none] in the others. *)

val payload_read : prefix:string -> model:Model.Ir.model -> state:string -> string -> string
(** The value of a payload field of [state], owned. *)
