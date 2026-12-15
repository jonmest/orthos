(** Reading a tool's arguments, and turning them into command-line arguments. Problems with the
    arguments are [Error] messages shown to the agent. *)

val default_timeout_seconds : int
val ( let* ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
val string_arg : Yojson.Safe.t -> string -> (string option, string) result
val int_arg : Yojson.Safe.t -> string -> (int option, string) result
val bool_arg : Yojson.Safe.t -> string -> (bool option, string) result
val strings_arg : Yojson.Safe.t -> string -> (string list, string) result
val required : string -> 'a option -> ('a, string) result

val require_string : Yojson.Safe.t -> string -> (string, string) result
(** A required string argument. *)

val with_spec :
  ?prefix:string ->
  Yojson.Safe.t ->
  (scrub:(string -> string) -> string -> ('a, string) result) ->
  ('a, string) result
(** Run [f] on the spec's path, with [scrub] hiding the temporary directory from any text of the
    output. The spec is given by the arguments [<prefix>spec_path] or [<prefix>spec_source] (and
    [<prefix>name]). *)

val make_dir : string -> (unit, string) result
val timeout_of : Yojson.Safe.t -> (int, string) result

val proof_budget_args : timeout:int -> lints:int -> string list
(** Unbounded proofs get at most half of the wall-clock limit, shared by the [lints] lint runs of
    the command, so that a short limit ends the run with bounded evidence rather than killing it. *)

val depth_args : int option -> string list
val to_tool_result : (Mcp.result, string) result -> Mcp.result
