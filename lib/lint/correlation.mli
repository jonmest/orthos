(** Correlated replies: a command that declares [replies A | B correlated by k] starts a new attempt
    each time it is emitted, names it by the entity field [k] (a generation, a request id), and gets
    the key back in each reply's first param. A reply to an earlier attempt can still arrive after a
    retry, a rollback or a re-entry has emitted the command again; it must never be applied to the
    later attempt.

    - [correlation-mismatch] (one-step, then a path): a rule emits the command with a key other than
      the value [k] has after the step (an emit argument reads the pre-state), so every reply looks
      stale.
    - [stale-reply] (a safety property): on a copy of the transition system whose states track one
      attempt per correlated command, chosen by the solver (ghost terms, see {!Smt.Symbolic.create};
      no other check and no generated code sees them), no step applies a reply that answers an
      attempt superseded by a later emission: one carrying its key, or, for a reply that carries no
      key, any reply. Settled like every safety property ({!Smt.Safety.settle}): bounded model
      checking finds a shortest path (emit, emit again, apply the old reply), and Spacer proves that
      none exists or finds a longer one. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
(** One [correlation-mismatch] candidate per emission of a correlated command that can carry a key
    other than the field's new value. *)

type result = {
  findings : Ears.Finding.finding list;
  evidence : Ears.Finding.evidence list;  (** per correlated command, in declaration order *)
}

val check :
  imported_specs:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  budget_ms:int ->
  Ears.Ast.spec ->
  result
(** [stale-reply] errors with their paths, and a note per reply Spacer could not settle.
    [proof_timeout_ms] per reply (0: no Spacer), within [budget_ms] for all of them. *)
