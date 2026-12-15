(** Standalone SMT-LIB2 proof obligation export for inductive certificates.

    Given a transition system, a safety property, and an inductive invariant ({!Chc.certificate}),
    emits self-contained SMT-LIB2 files for the three induction conditions (initiation, per-branch
    consecution, and safety). Each file expects [unsat] and can be checked independently by any
    SMT-LIB2 solver (such as [cvc5] or [z3]) without Spacer or CHC. *)

type obligation = { name : string; smt2 : string }

val export_certificate :
  Transition_system.t ->
  rule_id:string ->
  assumed:(Symbolic.state -> Z3.Expr.expr list) ->
  Chc.bad ->
  Chc.certificate ->
  obligation list
(** [export_certificate ts ~rule_id ~assumed bad cert] emits the standalone SMT-LIB2 obligations
    certifying that [cert] (conjoined with [assumed] and the domain axioms) holds initially, is
    preserved by every state-changing branch of [ts], and excludes [bad]. *)

val check_with_solver : solver:string -> string -> (unit, string) result
(** [check_with_solver ~solver smt2] runs an external SMT-LIB2 solver binary (e.g. ["cvc5"] or
    ["z3"]) on [smt2] via a temporary [.smt2] file and returns [Ok ()] iff the solver exits 0 and
    outputs ["unsat"]. *)
