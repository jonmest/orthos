(** The review of a system file ([orthos doc --as review file.system]): its components, findings,
    invariants with their evidence, rules by event and what each event does to each component. *)

type t

val build : depth:int -> timeout_ms:int -> budget_ms:int -> string -> t
(** Load, check and lint the system file. The review is built even when the system has errors, which
    it lists; what lint could not settle then says so. *)

val findings : t -> Ears.Finding.finding list
val to_markdown : t -> string

val version : int
(** The JSON document's schema version. *)

val to_json : t -> Yojson.Safe.t
