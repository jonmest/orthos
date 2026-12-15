(** Crash consistency: the shell executes a step's commands in emit order and can crash between any
    two. A command declared [persists] saves the entity's state when it runs; until then a crash
    leaves the entity at its last saved state, and the event that triggered the step is delivered
    again (by the transport for an [at-least-once] event, by the sender's retry otherwise).
    Replaying it from the same state fires the same rule, so every command the rule emitted before
    the state was saved runs a second time. For a command declared [irreversible] (a transfer of
    money, a shipment) that is a bug.

    For each transition rule that emits an irreversible command before its first [persists] command,
    or emits none, an [effect-before-persist] finding names the rule, the commands and their
    positions: an error when the event is [at-least-once], a warning otherwise. Bounded model
    checking searches for a path whose last step fires the rule: the finding is reported with that
    path, or drops one severity level when no path within the depth fires it. A rule that can never
    fire is a dead transition and is not reported here. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
