(** Parsers of persisted records and events: which parser reads each type, and the reader of a
    persisted state. *)

val clean_local : mode:Ts_syntax.mode -> reserved:string list -> string -> string
(** The local variable that holds a field, kept apart from the [reserved] names. *)

val prop_assign : field:string -> local:string -> string
(** [field] as an object property read from the local, shorthand when they have the same name. *)

val event_parser : model:Model.Ir.model -> Ears.Ast.ty -> string
(** The parser of an event parameter of the type. *)

val parse_state :
  mode:Ts_syntax.mode -> fn_name:string -> state_type:string -> model:Model.Ir.model -> Layout.t
(** A function that reads a persisted state of the model from a record. *)
