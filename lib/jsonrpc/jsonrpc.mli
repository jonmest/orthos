(** The part of JSON-RPC 2.0 that the MCP and LSP servers share: message shapes and error replies.
    How messages are framed on the wire differs (MCP: one JSON text per line; LSP: [Content-Length]
    headers), so framing lives with each server. *)

(** Standard error codes. *)

val parse_error : int
val invalid_request : int
val method_not_found : int
val invalid_params : int
val internal_error : int

val response : Yojson.Safe.t -> Yojson.Safe.t -> Yojson.Safe.t
(** [response id result] *)

val error_response : Yojson.Safe.t -> int -> string -> Yojson.Safe.t
(** [error_response id code message]; use [`Null] when the id is unknown. *)

val notification : string -> Yojson.Safe.t -> Yojson.Safe.t
(** A message from the server that expects no answer. *)

(** What one parsed message is. *)
type incoming =
  | Request of { id : Yojson.Safe.t; meth : string; params : Yojson.Safe.t }
      (** [id] is a string or an integer; [params] defaults to [{}]. *)
  | Notification of { meth : string; params : Yojson.Safe.t }  (** never answered, whatever it is *)
  | Reply of Yojson.Safe.t
      (** an answer to a request of ours (an [id] and no [method]); the payload is the id *)
  | Invalid of Yojson.Safe.t  (** not a valid message; the payload is the error reply to send *)

val classify : Yojson.Safe.t -> incoming

val parse_text : string -> (Yojson.Safe.t, Yojson.Safe.t) result
(** Parse JSON text; the error is the reply to send for malformed JSON. *)
