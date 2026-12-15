(** Source text as the editor sees it: lines, and positions whose columns are counted in UTF-16 code
    units (the LSP default) rather than bytes. *)

val lines : string -> string array
(** The lines of a text, without their [\n] or [\r\n]. *)

val utf16_col : string -> int -> int
(** The UTF-16 column of a byte column of a line. *)

val utf16_length : string -> int
(** The length of a line in UTF-16 code units. *)

val byte_col : string -> int -> int
(** The byte column of a UTF-16 column of a line (clamped to its end). *)

val apply_change : string -> start:int * int -> stop:int * int -> string -> string
(** Replace the text between two (line, UTF-16 column) positions. *)
