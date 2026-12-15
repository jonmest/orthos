(** The data types of a core: statuses, enums, named types, the state struct and its payload. *)

val status_enum_decl : string -> string list -> Layout.t
(** An enum of states with [name] and [from_name]. *)

val enum_decl : Ears.Ast.enum_decl -> Layout.t
(** A spec enum, with its [ALL] values and the array-backed map keyed by it. *)

val payload_enum_decl : Model.Ir.model -> Layout.t
(** The status with the fields that exist only in it. *)

val layout : Model.Ir.model -> Layout.t
(** Everything above for the current spec, its named types, and the opaque state struct. *)
