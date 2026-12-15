(** M6 and M7: the inputs in flight when a migration runs.

    M6, in-flight replies. When the migration runs, an old entity may be waiting for the reply to a
    command old code emitted ({!Lint.Replies.waiting} on the old spec). The reply then arrives at
    the migrated entity, so for every command with declared replies that old code can leave
    outstanding, and each of its replies:

    - a [migration-reply-mismatch] error when the new spec declares the reply event with other
      params, or not at all: the other side answers under the old contract. Its counterexample is a
      path of the old spec that emits the command.
    - a [migration-unhandled-reply] error when the reply is rejected, or left unhandled, in the new
      version where the migrated entity receives it: right after the migration, or later, with no
      reply in between. Bounded model checking searches the paths that go through the migration: the
      old spec's path that emits the command and reaches the old entity with no reply since, a
      [migrate] step by the clause, then the new version's path to the reply. When no path within
      the depth exists, but a migrated entity that satisfies the invariants receives the reply so
      right after the migration, the finding is a warning, as lint's {!Lint.Replies} findings drop a
      level.

    M7, mixed-version events. During a rollout, old and new code handle the events of the same
    entities side by side. For every other event the old version handles:

    - a [migration-event-mismatch] error when the new spec declares it with other params, or not at
      all: senders on the old contract keep sending it. Its counterexample is a path of the old spec
      that accepts it.
    - otherwise, for each clause, a [migration-event-changed] note per pair of handlings that differ
      between an old entity the clause applies to and the entity it migrates to, for the same event
      and params, compared like [orthos diff]'s cells: a transition, a rejection, an ignore, or
      unhandled; two transitions are the same when the clauses migrate the old target state to the
      new one (the first clause that matches the state after the old step). The witness is the old
      entity and the event's params. *)

val check : Map.t -> depth:int -> Ears.Finding.finding list
