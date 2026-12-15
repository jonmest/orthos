(** Layout of generated source code.

    A layout is a sequence of lines whose indentation is decided when it is rendered, so emitters
    describe structure ("this block is nested in that one") instead of counting spaces and writing
    newlines by hand. Every line rendered ends in a newline; an empty line carries no indentation.
*)

type t

val empty : t
(** Renders as nothing. *)

val line : string -> t
(** One line. [s] must not contain a newline. *)

val linef : ('a, unit, string, t) format4 -> 'a
(** [line] with a format string. *)

val blank : t
(** An empty line. *)

val text : string -> t
(** Verbatim text, one line per newline-separated part, each indented like a [line]. A trailing
    newline ends the last line and adds no empty line, so a file's contents can be given as is. *)

val concat : t list -> t
(** The layouts one after another. *)

val indent : ?by:int -> t -> t
(** Nested [by] spaces (default 4) deeper than the surrounding layout. *)

val when_ : bool -> (unit -> t) -> t
(** [when_ c f] is [f ()] if [c], else [empty]. *)

val fit : ?measure:int -> flat:string -> t -> t
(** [fit ~flat broken] is the single line [flat] if it fits the width at its indentation, and
    [broken] otherwise. [measure] is how many columns of [flat] count against the width (default all
    of it), for a line whose width rule covers only part of it. *)

val wrap : prefix:string -> suffix:string -> t -> t
(** [wrap ~prefix ~suffix t] is [t] with [prefix] before its first line and [suffix] after its last.
    The other lines are indented by the width of [prefix], so the block stays aligned under it:
    [wrap ~prefix:"(" ~suffix:")"] puts a block in parentheses. Blank lines of [t] stay blank; an
    empty [t] renders nothing, not even [prefix] and [suffix]. A [fit] inside is measured where its
    line ends up, after the indentation of [prefix]. *)

val render : ?width:int -> t -> string
(** The text of the layout, at indentation 0. [width] (default 100) is the column limit [fit]
    measures against. *)
