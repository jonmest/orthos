(** Parsing one raw event value into a typed value. *)

val parse_event_value :
  model:Model.Ir.model -> depth:int -> Ears.Ast.ty -> string -> string -> string
(** [parse_event_value ~model ~depth ty v path] is an expression of type [Option<T>] for [v] (a
    [&RawValue]) at [path] (a [String] expression), pushing [EventError]s to [errors]. [depth] names
    the bound variables of nested collections apart. Its lines after the first are indented relative
    to the line it is spliced into. *)
