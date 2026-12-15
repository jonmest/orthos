(** Scanners shared by the step parsers. Each takes the source and a position and returns the
    position after what it consumed. *)

exception Parse_error of string
(** A step parser met source it does not accept. Raised inside a parser only; {!parse} turns it into
    an [Error]. *)

val fail : ('a, unit, string, 'b) format4 -> 'a
(** Raises {!Parse_error} with the formatted message. *)

val parse : (unit -> 'a) -> ('a, string) result
(** Runs a parser, with {!Parse_error} as [Error]. *)

val find : string -> string -> int option
(** The position of the first occurrence of the needle (second argument) in the source. *)

val is_digit : char -> bool

val span : string -> int -> (char -> bool) -> string * int
(** The longest run of characters satisfying the predicate, and the position after it. *)

val skip_line_comment : string -> int -> int
(** From just after [//] to the end of the line (the newline is not consumed). *)

val skip_block_comment : string -> int -> int
(** From just after [/*] to just after [*/], or the end of the source when unterminated. *)

val read_string : string -> int -> (string * int) option
(** From just after the opening quote: the unescaped contents and the position after the closing
    quote; [None] when the string is not terminated. *)

val is_space : char -> bool

(** What a tokenizer's scan does at one position: consume without a token, produce a token and the
    position after it, or produce the final token and stop. *)
type 'tok lexed = Skip of int | Token of 'tok * int | Last of 'tok

val punctuation : (string * 'tok) list -> (string * 'tok) list
(** Orders a punctuation table so that {!match_punct} prefers the longest spelling. *)

val match_punct : (string * 'tok) list -> string -> int -> ('tok * int) option
(** The token whose spelling starts at the position, and the position after it. *)

val tokenize : eof:'tok -> string -> int -> (int -> 'tok lexed) -> 'tok array
(** Runs [scan] from [start] until the source ends or it returns [Last], then appends [eof]. *)
