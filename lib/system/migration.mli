(** [orthos migrate check m.migrate --system s.system]: a migration of a member spec keeps the
    system's invariants for the members already stored. Every invariant of the system, of one member
    and of two, and every parent link, is settled on the products of the system with the old version
    of the spec (whose paths are what the stored members went through), over the values the
    migration gives each member: the clause of its state whose guard holds sets its new state and
    fields, a host value is any value its [host ensures] allows, an unset or empty one any value. A
    violation is a path of the old system to a state whose members migrate to one that breaks the
    invariant ([migration-invariant-violation]). *)

type result = { findings : Ears.Finding.finding list; evidence : Ears.Finding.evidence list }

val check :
  ?depth:int ->
  ?timeout_ms:int ->
  ?budget_ms:int ->
  ?require_proof:bool ->
  Load.t ->
  Ears.Migration_plan.t ->
  result
(** The system as loaded must import the migration's new version. Each finding's line is in the
    system file. A bounded one is a warning, an error with [require_proof]. *)
