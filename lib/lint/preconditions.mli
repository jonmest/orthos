(** Preconditions of pure functions: every call a rule or an invariant makes satisfies the
    [requires] of the function it calls. The checks assume a function's [ensures] only where its
    [requires] holds, and the generated core fails the step with a contract violation where it does
    not, so a call that can break it is an [fn-precondition] error.

    A call is made where the generated code makes it: in a rule's guard when the rule's event
    arrives and no earlier rule of the event fires, in its updates and command arguments when it
    fires, in an invariant where the invariant applies; inside an expression, in the right operand
    of [and] (or [or]) only when the left one holds (does not). For each call and each [requires]
    clause, the one-step check asks whether a state that satisfies the invariants makes the call
    with arguments that break the clause; bounded model checking then searches for a path to such a
    step (or state), and the finding drops one severity level when none exists within the depth. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
