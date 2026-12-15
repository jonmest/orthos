(** Reading and building the payload of a state, as OCaml expressions. A spec whose states carry
    fields of their own stores them in a [Payload.t] variant; otherwise the state is a plain record
    with a [status] field. *)

open Model.Ir

val status_of : prefix:string -> model:model -> string -> string
(** The status of the state expression: with payloads the payload's constructor, read through the
    [status] getter of the module ([prefix]). *)

val payload_variant : prefix:string -> model:model -> string -> (string * string) list -> string
(** [payload_variant ~prefix ~model st values] is a constructor of the payload of state [st] with
    the given field expressions. *)

val payload_read : prefix:string -> model:model -> state:string -> string -> string
(** The value of a payload field of the state expression; the type checker guarantees it is read
    only in a state that holds it. *)

val payload_match :
  prefix:string ->
  model:model ->
  state:string ->
  string ->
  some:(string -> string) ->
  none:string ->
  string
(** A match on the payload of the state expression that gives [some f] in the states that hold field
    [f] and [none] in the others, every constructor named. *)
