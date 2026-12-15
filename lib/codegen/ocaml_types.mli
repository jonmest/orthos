(** The types of a core: statuses, enums, named types and the state record. Each function writes the
    same declarations for the current version of a spec and, inside a frozen version module, for an
    older one. *)

open Ears.Ast
open Model.Ir

val naming : name:string -> of_name:string -> string list -> Layout.t
(** The function that names a value of a variant, as persisted, and the one that reads a name back.
*)

val status_type : string list -> Layout.t
(** [type status] with its naming functions. *)

val sub_and_enum_modules : model:model -> Layout.t
(** A module per sub-machine status, and per enum with its map record. *)

val named_sig : tail:string -> named -> Layout.t
(** The signature of a named type's module, ending with [end] followed by [tail]. *)

val named_types : model:model -> Layout.t
(** The module of every named type of the model. *)

val payload_body : model:model -> Layout.t
(** [type t] of the payload: a constructor per status with its fields. *)

val payload_module : model:model -> Layout.t
(** [module Payload]. *)

val status_of_payload : model:model -> Layout.t
(** [status], the constructor of the payload as a status. *)

val record_fields : model -> (string * ty) list
(** The fields of the state record besides its status or payload. *)

val state_record : model:model -> Layout.t
(** [type state]. *)

val state_section : model:model -> Layout.t
(** The state record with its payload and its read-only getters. *)
