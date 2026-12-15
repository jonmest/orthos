(** A Model Context Protocol server over stdio: JSON-RPC 2.0, one message per line. It implements
    the stable core of protocol version {!protocol_version}: [initialize],
    [notifications/initialized], [ping], [tools/list] and [tools/call]. Any other request is
    answered with a JSON-RPC error; a malformed message is never fatal. *)

val protocol_version : string

type result = { content : string list; structured : Yojson.Safe.t option; is_error : bool }
(** What a tool produced: text blocks for the model to read, the same information as structured data
    when there is some, and whether the call failed (a tool failure is a result the model can act
    on, not a protocol error). *)

type tool = {
  name : string;
  description : string;
  input_schema : Yojson.Safe.t;  (** a JSON Schema object *)
  call : Yojson.Safe.t -> result;  (** the call's [arguments] object *)
}

val ok : ?structured:Yojson.Safe.t -> string list -> result
val failure : string -> result

val handle :
  server_name:string -> server_version:string -> tool list -> Yojson.Safe.t -> Yojson.Safe.t option
(** The response to one parsed message, or [None] for a notification. *)

val serve :
  server_name:string -> server_version:string -> tool list -> in_channel -> out_channel -> unit
(** Serve requests read line by line from the input until it ends. *)
