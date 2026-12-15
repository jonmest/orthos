(** The declarations of a [.orthos] document, found by a small scanner that works on text that does
    not parse, and what the cursor is on. *)

type kind =
  | State
  | Event
  | Command
  | Field
  | Entity
  | Enum
  | Enum_value of string  (** of this enum *)
  | Named_type  (** a [type] *)
  | Predicate  (** a [define] *)
  | Function  (** a [pure fn], with its contract *)
  | Const  (** a [const] *)
  | Config  (** a [config] *)
  | Rule
  | Import  (** the alias of an [import] *)

type symbol = {
  name : string;
  kind : kind;
  line : int;  (** 0-based line of the name *)
  col : int;  (** byte column of the name *)
  end_line : int;  (** last line of the declaration (a rule runs several) *)
  decl : string;
      (** the declaration as written, whitespace collapsed; a rule's text keeps its line breaks *)
}

type t

val of_text : string -> t
val symbols : t -> symbol list
val lines : t -> string array

val find : t -> string -> symbol list
(** The declarations (not rules, not enum values) with this name. *)

val find_rule : t -> string -> symbol option

val import_path : t -> string -> string option
(** The path, as written, of the [import] that declares this alias. *)

val import_line : t -> string -> int option
(** 1-based line of the [import] that declares this alias. *)

val kind_label : kind -> string

(** What a position names. *)
type target =
  | Declared of symbol list
  | Rule_id of symbol
  | Finding_kind of Ears.Finding.kind
  | Qualified of { alias : string; name : string }
      (** [alias::name]: a state of an imported spec, or a constant or predicate of an imported
          definitions file, declared in that file *)

val resolve : t -> line:int -> col:int -> target option
(** The target at a 0-based line and byte column. *)
