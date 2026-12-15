val ( let* ) : ('a, 'b) result -> ('a -> ('c, 'b) result) -> ('c, 'b) result
val map_results_s : ('a -> ('b, 'c) result) -> 'a list -> ('b list, 'c) result

val decode_value :
  Ears.Ast.spec -> Ears.Ast.ty -> Yojson.Basic.t -> (Trace_types.value, string) result
(** A JSON value of a type, as the spec declares it: an enum value as a string or an ITF
    constructor, a set as a list, a map as an object. *)

val decode_key : Ears.Ast.ty -> string -> (Trace_types.value, string) result
(** A map key, which JSON always writes as a string. *)

val decode_state_json :
  Ears.Ast.spec -> int -> Yojson.Basic.t -> (Trace_types.trace_state, string) result

val parse_itf_states : Ears.Ast.spec -> string -> (Trace_types.trace_state list, string) result
