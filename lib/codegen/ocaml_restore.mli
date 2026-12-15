(** Reading a persisted record back: the parser of a raw state, which reports every error in it. *)

open Model.Ir

val parse_raw_body : model:model -> Layout.t
(** The body of a function [raw_state -> report -> state option]: every field read from the raw
    record, or reported as missing or ill-typed. *)

val raw_fields : model:model -> Layout.t
(** The fields of the record of a persisted state as storage holds it: every field optional, states
    and enum values by name, Maps as lists of pairs. *)

val raw_module : model:model -> Layout.t
(** [module Raw], the type of that record. *)

val spec_module : name:string -> version:int -> hash:string -> Layout.t
(** [module Spec], what a persisted record carries to say which spec it belongs to. *)
