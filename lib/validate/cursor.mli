(** A position in a token array, shared by the three step parsers. Each parser instantiates {!Make}
    with its own token type. Every [expect] that does not find what it expects raises
    {!Lex.Parse_error}, which the parser's entry point turns into an [Error]. *)

(** What the cursor needs to know about a parser's tokens. *)
module type TOKEN = sig
  type t

  val eof : t
  (** The token past the end. *)

  val to_string : t -> string
  (** The token as an error message names it. *)

  val ident : t -> string option
  (** The name, when the token is an identifier. *)

  val str : t -> string option
  (** The contents, when the token is a string literal. *)
end

module Make (T : TOKEN) : sig
  type t

  val of_tokens : T.t array -> t
  (** A cursor on the first token. *)

  val cur : t -> T.t
  (** The current token, or [T.eof] past the end. *)

  val peek : t -> int -> T.t
  (** The token that many places after the current one, without moving. *)

  val next : t -> unit
  (** Moves past the current token. *)

  val expect : t -> T.t -> unit
  (** Consumes exactly this token. *)

  val expect_ident : t -> string
  (** Consumes an identifier and returns its name. *)

  val expect_kw : t -> string -> unit
  (** Consumes the identifier with this name. *)

  val expect_str : t -> string
  (** Consumes a string literal and returns its contents. *)

  val skip_balanced : t -> T.t -> T.t -> unit
  (** Consumes the opening token, then everything up to and including its matching closing token. *)
end
