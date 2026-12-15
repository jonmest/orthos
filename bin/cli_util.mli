(** File helpers shared by the commands. *)

val ( let* ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
(** [Result.bind], for [let*]. *)

val read_file : string -> string
val write_file : string -> string -> unit

val plural : int -> string -> string
(** [plural 2 "error"] is ["2 errors"]. *)

val output_document : string option -> what:string -> string -> int

val print_json : Yojson.Safe.t -> unit
(** Print a JSON document, indented, on stdout. *)

val only_with : mode:string -> (string * bool) list -> string option
(** [only_with ~mode:"--check" [("--base", true)]] is the usage error for flags given that only
    [mode] accepts, or [None] when none of them is given. *)

val run_unless_misused :
  string option list -> (unit -> int) -> [> `Error of bool * string | `Ok of int ]
(** The first usage error, for [Cmdliner.Term.ret], or the command's exit code. *)
