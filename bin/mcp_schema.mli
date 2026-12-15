(** Building the JSON schemas of tool arguments. *)

val spec_properties : (string * Yojson.Safe.t) list
(** [spec_path], [spec_source] and [name]: how a tool is given a spec. *)

val version_properties : (string * Yojson.Safe.t) list
(** [spec_properties] twice, prefixed [old_] and [new_], for tools that take two versions of a spec.
*)

val string_property : string -> Yojson.Safe.t
val bool_property : string -> Yojson.Safe.t
val schema : ?required:string list -> (string * Yojson.Safe.t) list -> Yojson.Safe.t
val depth_property : string * Yojson.Safe.t
val timeout_property : string * Yojson.Safe.t
