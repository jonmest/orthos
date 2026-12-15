(** Where two versions of a spec first behave differently: a shortest path of the spec to a step
    that the other version takes another way. The versions share their declarations and differ only
    in their event rules' guards and outcomes, as a mutant does ({!Mutate}), so they share their
    states and the path up to that step is a path of both.

    A step is taken another way when it ends in another state, emits other commands (or the same
    ones with other payloads), or has another kind of outcome: a transition, a reject (with its
    reason), an ignore, or no rule at all. Which rule fires does not count: two rules that do the
    same thing are the same behaviour. *)

type behaviour = {
  outcome : Ears.Finding.step_outcome;
  commands : Ears.Finding.emitted list;
  state : Ears.Finding.witness;  (** the state after the step *)
}

type result =
  | Differs of {
      path : Ears.Finding.counterexample;
          (** a shortest path; its last step is the one the versions take differently, as the spec
              takes it *)
      other : behaviour;  (** what the other version does in that step *)
    }
  | Same_within of int
      (** no path of up to this many steps tells them apart (the search depth, or less if the budget
          ran out) *)
  | Same  (** proved: no reachable step is taken differently *)
  | Gave_up of string  (** Z3 returned unknown, with its reason *)

val first_difference :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?budget_ms:int ->
  ?proof_timeout_ms:int ->
  depth:int ->
  Ears.Ast.spec ->
  other:Ears.Ast.spec ->
  result
(** [first_difference ~depth spec ~other]: [spec] must be type-correct and [other] must handle the
    same events ({!Smt.Transition_system.with_rules}). Bounded model checking searches up to [depth]
    steps within [budget_ms] (default 2 s); when it finds no difference, a proof that there is none
    gets [proof_timeout_ms] (default 1 s; 0: none): the spec's invariants and unreachable states
    that are inductive together ({!Lemmas}), then Spacer. *)
