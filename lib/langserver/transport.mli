(** LSP framing: each message is a [Content-Length: n] header block, a blank line, and [n] bytes of
    JSON. Unlike MCP's one-message-per-line framing, reading needs a buffer, and waiting for input
    needs a timeout so that the server can act on idle time (debouncing). *)

type reader

val reader : Unix.file_descr -> reader

type event =
  | Frame of string  (** the body of a complete message *)
  | Bad_frame of string
      (** a header block that cannot be used (no or invalid [Content-Length]); the reader has
          skipped ahead to the next header block it can find *)
  | Idle  (** the timeout passed with no complete message *)
  | Closed  (** the input ended *)

val next : reader -> timeout:float option -> event
(** The next message. [timeout] is in seconds; without one this waits. *)

val write : out_channel -> Yojson.Safe.t -> unit
(** Write one message and flush. *)
