(** Trust-point FMEA: the blast radius of one broken host calculation.

    Lint takes the contract of every pure function on trust: its checks hold for every
    implementation that meets the contracts. This analysis asks what is left when exactly one
    implementation does not. For each pure function with an [ensures], it drops that [ensures] alone
    (the function's result becomes any value of its type, every other contract stays), and re-checks
    the spec's invariants and forbidden emissions the way lint does ({!Smt.Safety.settle}): bounded
    model checking first, then a proof from the stated invariants that are still inductive without
    the contract ({!Z3_check.inductive_basis}), then Spacer within a time budget.

    Only the rules whose evidence can depend on the contract are re-checked
    ({!Ears.Ast.contracts_assumed}); the others hold independently of it by construction. *)

(** What happens to one safety rule when one function breaks its contract. *)
type impact =
  | Breaks of { path : Ears.Finding.counterexample; deeper : bool }
      (** a path from a valid initial state violates the rule once the function may return anything;
          [deeper]: longer than the depth searched, found by Spacer *)
  | Holds_proved  (** proved for every reachable state without the contract *)
  | Holds_bounded of { depth : int; reason : string }
      (** no path of up to [depth] steps violates it without the contract, and no proof was found,
          for [reason] *)
  | Independent
      (** the rule reads nothing the function's result flows into: its evidence does not rely on the
          contract *)
  | Already_violated
      (** lint finds the rule violated with every contract kept: the function cannot be blamed for
          it *)

type row = { fn : string; impacts : (string * impact) list }
(** One pure function's row of the impact table: each invariant and forbidden emission of the spec,
    in rule order. *)

val default_depth : int
(** The depth paths are searched to by default. *)

val default_timeout_ms : int
(** The default time Spacer gets per rule, in milliseconds. *)

val default_budget_ms : int
(** The default time all the proofs of one analysis get together, in milliseconds, so review stays
    interactive on large specs. *)

val analyze :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?timeout_ms:int ->
  ?budget_ms:int ->
  violated:string list ->
  Ears.Ast.spec ->
  row list
(** One row per pure function of the spec that declares an [ensures], in declaration order (none for
    a spec without one). [violated] are the rules lint already found violated. The spec is
    type-correct; it is elaborated here. *)

val breaks : impact -> bool
(** The impact breaks the rule. *)

val holds : impact -> bool
(** The rule still holds (proved, bounded or independent). *)
