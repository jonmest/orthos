(** Obligations: a resource a command acquires ([Cmd(...) acquires r]) must be released
    ([releases r], one unit, or [releases all r]) before the lifecycle ends.

    The check runs on a copy of the transition system whose states also count the units held of each
    resource (ghost counters, see {!Symbolic.create}; no other check and no generated code sees
    them). Every count starts at 0; a rule's commands update it in order. The property, per
    resource: no reachable terminal state holds a unit.

    - Bounded model checking looks, per resource and per rule that can end the lifecycle (a
      transition into a terminal state, or a [stay]), for a shortest path on which that rule enters
      a terminal state with a unit held: a [leaked-obligation] error with the path. A rule that
      releases one unit when none is held is a [release-without-acquire] warning with its path.
    - A resource no path within the depth leaks goes to Spacer, as the safety rules do: proved for
      every reachable state, refuted by a longer path (replayed by bounded model checking as an
      error), or left bounded with a note.

    Nothing is checked without terminal states (type checking warns). *)

type result = {
  findings : Ears.Finding.finding list;
  evidence : Ears.Finding.evidence list;  (** per resource, in first-occurrence order *)
}

val check :
  imported_specs:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  budget_ms:int ->
  Ears.Ast.spec ->
  result
(** [proof_timeout_ms] per resource (0: no Spacer), within [budget_ms] for all of them. *)
