(** Locked rules and invariants of a system file ([orthos lock file.system],
    [orthos lock --check file.system]): parts of the system a human owns, which no change may
    remove, change or break without a visible human override.

    The lock records the locked IDs and a snapshot of every file the system reads: the system file,
    its member specs and definitions files, and the files they import. A locked invariant is judged
    by what it means: its locked version is settled on the current system, so rewriting or
    strengthening it is not a violation, and neither is a member spec change that keeps it. It is
    violated when it is removed, when the system reaches a state that breaks it (with the path) or
    when it can no longer be stated. A locked system rule must stay as written. *)

type t

val system : t -> string
(** The system file name the lock applies to (without its directory). *)

val locked : t -> string list
(** The locked IDs, in the system's order: rules, then invariants. *)

val ids : Ears.System_ast.t -> string list
(** Every rule and invariant ID of a system. *)

val invariant_ids : Ears.System_ast.t -> string list

val create : system_file:string -> System.Load.t -> string list -> (t, string) result
(** Lock these IDs of the loaded system, snapshotting the files it reads. Fails naming the IDs the
    system has no rule or invariant for. *)

val to_string : t -> string
(** The lock file's content: the locked IDs, each with its text, and the snapshot. *)

val of_string : string -> (t, string) result

val check :
  depth:int ->
  timeout_ms:int ->
  budget_ms:int ->
  t ->
  System.Load.t ->
  (Ears.Finding.finding list, string) result
(** A [LockedRuleViolation] error for each locked part the current system removed, changed (a rule)
    or broke (an invariant, with the path), and an [Unknown] error for one that could not be
    checked. An error when the snapshot does not load. *)
