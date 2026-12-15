(** The diff of two versions of a system file ([orthos diff old.system new.system]): which
    components, member specs, events, rules and invariants changed, and whether the change weakens
    the system. Each invariant of the old system is settled on the new one: it is weakened when it
    held before (proved, or model-checked) and the new system reaches a state that breaks it, shown
    with the path, or cannot state it any more. A member spec that changed is named; [orthos diff]
    on its two versions says what it does differently. *)

(** How an invariant of an old system fares on a new one. *)
type kept =
  | Holds of Ears.Finding.level
  | Broken of Ears.Finding.counterexample  (** a path of the new system that breaks it *)
  | Unstatable of string  (** it does not type-check on the new system: why *)
  | Unchecked of string  (** the new system has errors, or lint did not settle it *)

val settle :
  depth:int ->
  timeout_ms:int ->
  budget_ms:int ->
  old_system:System.Load.t ->
  System.Load.t ->
  (Ears.System_ast.invariant * kept) list
(** Each invariant of [old_system], settled on the new system in place of its own. *)

type t

val build : depth:int -> timeout_ms:int -> budget_ms:int -> old_file:string -> new_file:string -> t

val loaded : t -> bool
(** Whether both systems loaded: their files parse and their member specs check. *)

val weakened : t -> string list
(** The IDs of the old invariants the change weakens, in order. *)

val to_markdown : t -> string

val version : int
(** The JSON document's schema version. *)

val to_json : t -> Yojson.Safe.t
