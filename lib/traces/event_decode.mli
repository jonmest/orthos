(** Reading event records (JSON objects from audit logs and the live monitor) against a spec. Shared
    by [Batch_verify] and [Monitor]. *)

val assoc_first : string list -> (string * 'a) list -> 'a option
(** The value of the first of [keys] present in the object. *)

val string_field : string list -> (string * Yojson.Safe.t) list -> string option
val int_field : string list -> (string * Yojson.Safe.t) list -> int option
val string_list_field : string list -> (string * Yojson.Safe.t) list -> string list option

val decode_value : Ears.Ast.ty -> Yojson.Safe.t -> Trace.value option
(** [None] when the JSON does not have the shape the type asks for. *)

val default_value : Ears.Ast.spec -> Ears.Ast.ty -> Trace.value
(** What a field takes when the record omits it. *)

val waiting_states_of : Ears.Ast.spec -> string list
(** States that a rule enters while emitting a command some reply answers. *)

val status_of_state : (string * Trace.value) list -> string
(** The lifecycle status held in a decoded state, [""] when absent. *)

val initial_state : Ears.Ast.spec -> (string * Yojson.Safe.t) list -> (string * Trace.value) list
(** An entity's state before its first record: the record's [initial] object (status in [from] or
    [status]), the spec's initial state and default values for what it omits. *)

val params : Ears.Ast.spec -> string -> (string * Yojson.Safe.t) list -> (string * Trace.value) list
(** The event's params from the record's [params] (or [args], [payload]) object. A param the record
    omits takes its default value; one that does not decode is left out. *)
