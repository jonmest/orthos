(** Identifier conventions of the code generation targets. Spec names are written in whatever case
    the spec author chose; each target has its own convention and reserved words. *)

val snake_case : string -> string
(** {!Ears.Case.snake_case}. *)

val lower_camel : string -> string
(** {!Ears.Case.lower_camel}. *)

val upper_camel : string -> string
(** {!Ears.Case.upper_camel}. *)

(** {1 Rust} *)

val rust_keywords : string list
(** Rust's strict keywords, which a generated identifier must not be. *)

val rust_ident : string -> string
(** The snake-case form of [name], with [_] appended where that is a Rust keyword. *)

(** {1 OCaml} *)

val ocaml_keywords : string list
(** OCaml's keywords, which a generated identifier must not be. *)

(** {1 TypeScript} *)

val ts_string_lit : string -> string
(** A TypeScript string literal for the string: JSON syntax, which TypeScript accepts (OCaml's [%S]
    escapes non-ASCII bytes as decimal [\ddd], which it does not). *)

val ts_property : camel:bool -> string -> string
(** The property name of a spec field or parameter in generated TypeScript: [lower_camel] of it when
    [camel], and [tag_] for [tag], which is the discriminant of the generated unions. *)
