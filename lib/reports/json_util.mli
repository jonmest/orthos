(** Small helpers shared by the JSON documents of the generators. *)

val string_list : string list -> [> `List of [> `String of string ] list ]
(** A JSON array of strings. *)
