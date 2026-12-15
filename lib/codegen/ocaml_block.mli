(** Multi-line OCaml expressions as text: the first line starts wherever the enclosing expression
    puts it, and the others sit at columns fixed relative to the column the expression's block
    starts at. The readers of raw values nest such blocks, each deeper than the one around it. *)

val block : string list -> string
(** The rows joined into one text. *)

val row : string -> ('a, unit, string, string) format4 -> 'a
(** [row indentation fmt ...] is a row of a block, indented by the given blanks. *)

val nested : string -> string
(** A block shifted to sit inside an enclosing block: every row but the first moves right by the
    step of the nesting. *)
