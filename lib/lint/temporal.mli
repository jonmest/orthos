(** Temporal rules: safety patterns over the steps of one lifecycle, written as sentences
    ({!Ears.Ast.pattern}):

    - absence after a trigger, [After P, the system shall never Q.], and its scoped form
      [After P, the system shall not Q until R.];
    - precedence, [The system shall Q only after P.] (which also says that something must happen
      before a state is reached: an existence before it).

    Each rule compiles to a monitor: a ghost Bool every state of a copy of the transition system
    keeps (see {!Smt.Symbolic.create}; no other check and no generated code sees it), recording
    whether an absence's scope is open, or whether a precedence's required occurrence happened. A
    bad step is one that breaks the rule given its monitor ({!Smt.Transition_system.violates}), so
    each rule is an ordinary safety property, settled like every other ({!Smt.Safety.settle}):
    bounded model checking finds a shortest path that breaks it (a [temporal-violation] error with
    the path), and Spacer proves it for every reachable state or finds a longer path.

    Unbounded liveness ("eventually") is not a temporal rule: it needs fairness assumptions that a
    safety check cannot make. *)

type result = {
  findings : Ears.Finding.finding list;
  evidence : Ears.Finding.evidence list;  (** per temporal rule, in rule order *)
}

val check :
  imported_specs:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  budget_ms:int ->
  Ears.Ast.spec ->
  result
(** [proof_timeout_ms] per rule (0: no Spacer), within [budget_ms] for all of them. *)
