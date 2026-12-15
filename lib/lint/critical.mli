(** The evidence floor of [@critical] safety rules.

    A rule marked [@critical] ([[INV-01] @critical Every ...]) must be proved for every reachable
    state. Lint normally reports a rule it only model-checked as a note, so a refactoring that turns
    a proof into a bounded check passes; for a critical rule it is an error instead. *)

val check : Ears.Ast.spec -> Ears.Finding.evidence list -> Ears.Finding.finding list
(** The findings about the spec's critical rules, given the evidence lint established for its safety
    rules:

    - a [critical-unproved] error for each critical rule that is only bounded (model-checked to a
      depth, or checked one step), or that has no evidence at all;
    - a [critical-assumes-contract] warning for each critical rule that is proved only assuming the
      contracts of pure functions the host implements ({!Ears.Ast.contracts_assumed}).

    A violated critical rule gets nothing more: its violation is already an error. *)

val critical_ids : Ears.Ast.spec -> string list
(** The IDs of the spec's critical rules, in rule order. *)
