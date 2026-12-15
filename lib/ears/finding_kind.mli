open Finding_types

val string_of_kind : kind -> string
(** The stable kebab-case name used in text and JSON output. *)

val all_kinds : kind list
(** Every kind, for tools that list or look kinds up by name. *)

val kind_of_string : string -> kind option
(** The kind whose {!string_of_kind} is the given name. *)
