(** Rust syntax shared by the generated cores and systems: naming, types, literals and the
    width-dependent shapes of [if] headers and struct literals. *)

val clean_rust_local : reserved:string list -> string -> string
(** [name] with [_] appended until it is neither a Rust keyword nor in [reserved]. *)

val field_assign : field:string -> local:string -> string
(** A struct field initialiser: [field] alone when the local has its name, else [field: local]. *)

val status_enum : string -> string
(** The enum of a sub-machine's states in the importing core, for its alias. *)

val total_map : string -> string
(** The array-backed map type keyed by an enum. *)

val rust_ty_in : prefix:string -> Ears.Ast.ty -> string
(** The Rust type of a spec type; [prefix] qualifies the generated types (a module path). *)

val rust_ty : Ears.Ast.ty -> string
(** [rust_ty_in] with no prefix. *)

val string_lit : string -> string
(** A Rust string literal: UTF-8 is kept as is, control characters are escaped. *)

val named_type : Ears.Ast.ty -> string option
(** The generated type whose [name] and [from_name] convert a state, enum or sub-machine value. *)

(** {1 Layout} *)

type if_wrapping =
  | Operators  (** a long condition breaks before its top-level [&&] and [||] *)
  | Operators_and_negated_group
      (** as [Operators], and a long negated group [!(a && b)] breaks inside the group *)

val if_header : ?wrapping:if_wrapping -> string -> Layout.t
(** [if <cond> {], wrapped over several lines when it exceeds the width. [wrapping] defaults to
    [Operators_and_negated_group]. *)

val brace_lit : ?prefix:string -> ?suffix:string -> string -> string list -> Layout.t
(** A struct or variant literal [head { f1, f2 }], with one field per line when it exceeds the
    width. [prefix] and [suffix] are text around it that count towards the width. *)

val braces : ?footer:string -> string -> Layout.t -> Layout.t
(** A header, the body nested below it, and a closing line ([}] unless [footer] says otherwise). The
    header may span lines. *)

val if_else : string -> Layout.t -> Layout.t -> Layout.t
(** [if cond { then } else { else }] with the branches nested. *)

val docs : string list -> Layout.t
(** [///] documentation lines. *)

val textf : ('a, unit, string, Layout.t) format4 -> 'a
(** [Layout.text] of a formatted string: a fixed block of Rust with holes for names. *)

val blank_separated : Layout.t list -> Layout.t
(** The items with a blank line between each. *)

val tuple : string list -> string
(** A Rust tuple expression or pattern; a single element is not wrapped. *)

val fragment : Layout.t -> string
(** The text of a layout without its final newline, to splice into a line of another layout: the
    lines after the first keep their indentation relative to it. *)
