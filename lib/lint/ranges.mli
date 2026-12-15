(** Range types: a value of a range type ([type Percent = Int in 0..100]) lies in its range. Every
    input of the type is assumed to (an event param, which the generated [parseEvent] checks; a
    configuration value, which [configure] checks; a stored field, which [create] and [restore]
    check), so each value a rule makes of the type is a proof obligation: every update of a field of
    a range type, and every command argument of one.

    For each, a [range-violation] finding names the rule and the slot (["pct"], ["Refund(amount)"])
    when a state that satisfies the invariants and the ranges lets the rule fire with a value
    outside the range. Bounded model checking searches for a path whose last step does: the finding
    is an error with that path, or drops to a warning when no path within the depth does. Once no
    obligation is broken, the ranges are inductive: every check may assume them of every state
    ({!Smt.Symbolic.domain_axioms}). *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
