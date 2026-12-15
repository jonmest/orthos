(** Named types (LANG-03) and range types (LANG-02) in generated code, shared by the targets. A
    value of a named type is its own type in every target (a branded type, a newtype, a private
    type), so the generated code converts at the seams: it wraps a value written to a slot of a
    named type (a field, a command argument, a collection's element, key or value) unless the value
    already has that type, and the targets whose operators need it read a named value as its base.
*)

open Ears.Ast
open Model.Ir

val ty_of : model:model -> param_tys:(string * ty) list -> expr -> ty option
(** The declared type of an expression that has one: a param, a field, a configuration value, or a
    Map lookup. *)

val of_expr : model:model -> param_tys:(string * ty) list -> expr -> named option
(** The named type of the expression's value, if it has one. *)

val needs_wrap : model:model -> param_tys:(string * ty) list -> ty -> expr -> named option
(** The named type a value written to a slot of type [ty] must be wrapped into: [None] when the slot
    has no named type or the value already has the slot's. *)

val element_ty : model:model -> param_tys:(string * ty) list -> expr -> ty option
(** The element type of a Set, or the key type of a Map. *)

val value_ty : model:model -> param_tys:(string * ty) list -> expr -> ty option
(** The value type of a Map. *)

val erase_model : model -> model
(** The model with every named type erased to its base and no type declarations: how a frozen older
    version is read before migration. *)

val in_range : lo_le:(int -> string) -> le_hi:(int -> string) -> named -> string option
(** The range test of a value of the type, as a conjunction of the target expressions [lo_le lo] and
    [le_hi hi]; [None] for a type without a range. *)
