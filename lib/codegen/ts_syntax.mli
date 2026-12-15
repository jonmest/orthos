(** The vocabulary of generated TypeScript: types, literals and names of spec values, and the shapes
    that wrap when they do not fit a line. *)

(** {1 Modes}

    How Int and field names are written is chosen once per generation and passed to the emitters
    that need it. *)

type int_repr =
  | Bigint  (** Int is [bigint]: unbounded, as in the spec (the default) *)
  | Number  (** Int is [number] (--ts-number) *)

type mode = {
  numbers : int_repr;
  camel_case : bool;  (** --ts-camel-case: spec names become [lowerCamelCase] properties *)
}

val mode_of_flags : use_number:bool -> camel:bool -> mode
(** The mode of the [--ts-number] and [--ts-camel-case] flags. *)

(** {1 Types and literals} *)

val status_type : string -> string
(** [<Alias>Status], the type of a sub-machine value: a union of the imported spec's state names. *)

val ts_ty_in : mode:mode -> prefix:string -> Ears.Ast.ty -> string
(** The TypeScript type of a spec type, its declared names qualified by [prefix] (["V1."] in the
    namespace of a frozen version). *)

val ts_ty : mode:mode -> Ears.Ast.ty -> string
(** [ts_ty_in] without a prefix. *)

val ts_field : mode:mode -> string -> string
(** The property name of a spec field or parameter; see [Names.ts_property]. *)

val string_lit : string -> string
(** A TypeScript string literal. *)

val int_lit : mode:mode -> int -> string
(** An Int literal: [5n], or [5] with --ts-number; a negative one is parenthesised. *)

val int_of_number : mode:mode -> string -> string
(** The Int a TypeScript expression of type [number] stands for: [BigInt(e)], or [e] with
    --ts-number. *)

(** {1 Statements} *)

val if_head : string -> Layout.t
(** [if (cond) {], over several lines (one per top-level [&&]/[||] operand) when it does not fit. *)

val block : Layout.t -> Layout.t -> Layout.t
(** [block head body]: [head] (ending in [{]), [body] two columns in, and [}]. *)

val push_error_if : cond:string -> item:string -> Layout.t
(** [if (cond) { errors.push(item); }] *)

val push_error_unless : expr:string -> item:string -> Layout.t
(** [if (!(expr)) { errors.push(item); }] *)

(** {1 Objects}

    The width rule of the one-line form is the generator's long-standing one: it counts only part of
    the line, as each function says. *)

val object_lit : ?prefix:string -> ?suffix:string -> string list -> Layout.t
(** [prefix{ a, b }suffix] on one line when the braces alone fit the width at the line's
    indentation, else one field per line. *)

val object_type : ?extra:int -> ?prefix:string -> ?suffix:string -> string list -> Layout.t
(** [prefix{ a; b }suffix] for an object type, on one line when [prefix], the braces and [extra]
    more columns fit the width, else one field per line. When wrapped, the fields and the closing
    brace are indented by the width of [prefix]. *)

(** {1 Unions} *)

type variant = suffix:string -> Layout.t
(** A variant of a union, which ends its line(s) with [suffix] ([";"] for the last). *)

val variant : string -> variant
(** A variant on one line. *)

val object_variant : string list -> variant
(** A variant that is an object type with one field per line. *)

val union_type : string -> variant list -> Layout.t
(** [export type name =] and its variants. *)

val parameters : string list -> Layout.t
(** The parameters of a function, one per line. *)
