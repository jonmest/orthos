(** Field roles (FIND-07) that are not invariants: a [counter] field never decreases. [money] and
    the bounds ([at most g], [at least g]) are invariants the parser adds to the rules (named after
    the field and the role, [refunded:money]), checked like every other.

    A counter's property is that no transition lowers it, a safety property of steps settled like a
    temporal rule's ({!Smt.Safety.settle}): bounded model checking finds a shortest path whose last
    step lowers the field (a [counter-decreases] error with the path), and Spacer, with inferred
    lemmas when it cannot, proves that no reachable step does. *)

type result = {
  findings : Ears.Finding.finding list;
  evidence : Ears.Finding.evidence list;  (** per counter, as the rule [f:counter] *)
}

val check :
  imported_specs:(string * Ears.Ast.spec) list ->
  depth:int ->
  proof_timeout_ms:int ->
  budget_ms:int ->
  Ears.Ast.spec ->
  result
(** [spec] is elaborated. [proof_timeout_ms] per counter (0: no Spacer), within [budget_ms]. *)
