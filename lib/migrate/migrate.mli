(** The checks of a migration ([orthos migrate check]), in one Z3 context with both versions of the
    spec ({!Map}).

    Each check is a safety property of the old version's transition system: a predicate [bad] over
    one old state, which must hold in no state the old spec can reach. Each is settled as lint
    settles a safety rule, with its evidence level:

    + {e proved (inductive)}: no state that satisfies every old invariant is bad;
    + otherwise bounded model checking searches the old spec's paths: one that reaches a bad state
      makes the finding {e violated}, with that path, which old code can actually produce;
    + otherwise Spacer tries to prove that no reachable state is bad ({e proved (spacer)}), or finds
      a longer path (violated);
    + otherwise it is {e bounded} by the depth.

    The checks:

    - M1 totality, per old state: every entity in it is matched by a clause
      ([migration-unmapped-state], an error). A state may stay unmapped only when it is proved
      unreachable (a note says so): a bounded search is not enough, since stored entities may lie
      beyond any depth, so a bounded one stays an error.
    - M2 overlap and dead clauses: two clauses of one old state that match the same entity
      ([migration-overlap], a warning; a note when only unreachable entities do), and an explicit
      clause that applies to no entity ([migration-dead-clause], a warning, also when it is proved
      to apply to no reachable one).
    - M3 preservation, per clause and invariant of the new spec that applies in its target: the
      state the clause makes satisfies it, assuming only the [host ensures] predicates of its host
      values ([migration-invariant-violation]: an error when violated, a warning when bounded, an
      error then too with [require_proof]).
    - M5 safe continuation ({!Continuation}): from the migrated entities, the new version keeps its
      safety rules and obligations and does not get stuck, assuming of the old entities their
      invariants and every certificate Spacer found for M1-M3.

    Every [host ensures] value is also listed as a [migration-host-assumption] note. *)

(** What a level of evidence is about: the totality of an old state, or a clause preserving an
    invariant of the new spec. *)
type subject =
  | Totality of string  (** the old state *)
  | Preservation of { state : string; clause : string; rule : string }
  | Continuation of Ears.Finding.subject
      (** a safety rule or obligation of the new spec, for the states reachable from migrated
          entities ({!Continuation}) *)

type evidence = { subject : subject; level : Ears.Finding.level }

val describe_level : Ears.Finding.level -> string
(** ["proved (inductive)"], ["proved (spacer)"], ["bounded (depth 8)"], ["violated"]. *)

module Continuation = Continuation

type result = {
  findings : Ears.Finding.finding list;
  evidence : evidence list;
  continued_from : Continuation.origin;  (** what M5 assumed of the old entities *)
}

val check :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?proof_timeout_ms:int ->
  ?proof_budget_ms:int ->
  ?require_proof:bool ->
  Ears.Migration_plan.t ->
  result
(** Run the checks on a resolved plan whose specs are type-correct and which has no resolution
    errors (missing fields are allowed: they take any value). [old_imports] and [new_imports] map
    import aliases to the imported specs. [depth], [proof_timeout_ms] and [proof_budget_ms] are
    lint's (the budget is for all the checks together); with [require_proof], a bounded check is an
    error. *)
