(** M5, safe continuation: migrated entities are not reachable from the new spec's initial states,
    so lint's proofs about the new spec do not cover them. This check runs the new version's engines
    again from the migrated entities instead ({!Transition_system.with_init}).

    The initial states are the image of the migration: every state some clause makes of an old
    entity, where the old entity satisfies the old invariants and, when Spacer proved some of the
    other checks, their certificates (inductive invariants of the old version, so true of every
    entity old code can produce), and where the migrated state satisfies the new invariants (the
    generated [restore] refuses any other, and M3 reports it). The new spec's own initial states are
    lint's concern: the states reachable from the union of the two are those reachable from each, so
    lint on the new spec and this check together cover them.

    From there, as lint does for the new spec:

    - every invariant and forbidden emission of the new spec, and the obligation to release each
      resource before the lifecycle ends (TYPE-01), are settled by bounded model checking and Spacer
      ({!Safety}): a path that breaks one is a [migration-reaches-violation] error;
    - a reachable non-terminal state where nothing can happen any more is a [migration-deadlock]
      warning, unless the new version's own entities get stuck there too (lint reports that).

    Bounded model checking starts from what the clauses make of the old entities the old spec
    reaches within the depth, so every path it finds is one old code can take: a finding's
    counterexample is the old spec's path to the old entity, a [migrate] step by its clause (the
    first rule ID), and the new version's path from there; its witness is the old entity. Spacer
    proves from every old entity that satisfies the old invariants and the certificates, which
    include all reachable ones.

    Held resources at migration time: the units an entity holds are counted along the old version's
    paths with the effects the new spec declares for each command (see {!Map}), so a migrated entity
    holds exactly what its history acquired and did not release, in the new version's terms; a
    resource the old version's commands never acquire is not held. {!Migration} checks on the old
    version's paths that no clause ends a lifecycle while a unit is held (a leak at migration time);
    its proof's certificate bounds what the old entities here hold. Without one, they may hold any
    number of units, which is sound but may report a leak no old entity can cause. *)

(** What the old entities were assumed to satisfy. *)
type origin =
  | Old_invariants  (** the old spec's invariants *)
  | Old_certificate  (** those and the certificates Spacer found for the other checks *)

type result = {
  findings : Ears.Finding.finding list;
  evidence : (Ears.Finding.subject * Ears.Finding.level) list;
      (** per safety rule of the new spec, then per resource *)
  origin : origin;
}

val check :
  Map.t ->
  certificates:Smt.Chc.certificate list ->
  depth:int ->
  timeout_ms:int ->
  budget:Smt.Safety.budget ->
  require_proof:bool ->
  result
(** [certificates] are the old version's (each inductive on its own); with [require_proof], a
    bounded rule is an error, and so is a bounded [@critical] rule of the new spec without it. *)
