(** The contracts of pure functions can be met: for every argument a function's [requires] allows,
    some result satisfies its [ensures]. Lint assumes the [ensures] of every call, so a contract
    that cannot be met would make the checks that rely on it hold vacuously. *)

val unrealizable : Smt.Symbolic.t -> Ears.Finding.finding list
(** An [unrealizable-contract] error for each pure function of the spec whose [ensures] admits no
    result for some arguments its [requires] allows, with those arguments as the witness. *)
