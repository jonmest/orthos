(** Names and types of the generated OCaml: how a spec's identifiers and types are written. *)

open Ears.Ast

val status_module : string -> string
(** The module of a sub-machine alias's states ([payment] is [Payment_status]): a sub-machine value
    is its status, a variant of the imported spec's states declared in a submodule so that its
    constructors do not clash with the core's own [status]. *)

val map_field : string -> string
(** The field of an enum's map record that holds a value, escaped where it is an OCaml keyword. *)

val handler_field : string -> string
(** The field of the command handler record for a command, in snake case. *)

val config_field : string -> string
(** A configuration value is a field of the [config] record, in snake case. *)

val ocaml_ty_in : prefix:string -> ty -> string
(** The OCaml type of a spec type, with every module it names reached through [prefix] (such as
    ["V1."] inside a frozen version's types). *)

val ocaml_ty : ty -> string

val raw_ty : ty -> string
(** The raw form of a value, what a shell's storage layer fills in without knowing the spec: states,
    enum values and sub-machine statuses are names, Maps are lists of pairs. *)

val naming : ty -> (string * string) option
(** The functions that name a value and read a name back, for the types that are named. *)

val named_maker : named -> string
(** The function of a named type's module that makes a value from its base. *)

val wrap_named : named -> string -> string
(** A value of a named type from the expression of a value of its base: checked for a range type,
    which lint's [range-violation] check proves never fails. *)

val named_value : named -> string -> (string -> string) -> string
(** [named_value n base bad] is an expression of type [N.t option] for [base], an expression of type
    [B option] (a value of the base of named type [N]): a value the type refuses is reported with
    [bad], given the description of the type. *)
