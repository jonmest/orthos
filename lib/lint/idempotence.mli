(** Duplicate delivery: an event marked [at-least-once] can arrive twice in a row with the same
    params (a redelivered webhook or queue message). Handling the duplicate right after the original
    must change nothing: it is rejected, ignored, unhandled, or handled by a rule that leaves every
    field as it is and emits no command. A duplicate that fires a rule which changes the state or
    emits a command again (a second lock, a second charge) is a [non-idempotent] error.

    For each transition rule [R] of such an event (a reject or ignore changes nothing, so its
    duplicate does not either) and each transition rule [R2] of the event, the one-step check asks
    whether [R] can fire from a state that satisfies the invariants and [R2] then fire on the same
    input from [R]'s post-state with an effect. Bounded model checking then searches for a path
    whose last two steps are the original (by [R]) and the duplicate (by [R2]): the finding is
    reported with that path, or drops one severity level when no path within the depth has them.
    Only immediate duplicates are checked; a duplicate that arrives after other events is not. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
