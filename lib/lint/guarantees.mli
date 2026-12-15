(** Unstated guarantees: facts that hold in every reachable state of a spec but that no rule states.
    A reader (or a caller, or the next change) may rely on them without knowing that nothing
    enforces them, so each is shown as an invariant ready to paste: stating it makes the guarantee
    checked from then on, and [orthos diff] reports a change that breaks one
    ([unstated-guarantee-lost]).

    Candidates come from a cheap set of templates over the declared fields, with the constants the
    spec mentions: bounds of an Int field ([f >= k], [f <= k], also against an Int configuration
    value), a field's value in a state ([While in S, f == k], a Bool or enum value), bounds in a
    state, and equalities and orderings between Int fields, everywhere and in a state. Those that
    hold in every valid initial state and that every transition preserves, assuming the others and
    the stated invariants (the largest such set, Houdini-style: plain SMT, no search), are proved
    for all reachable states. Spacer adds the lemmas of the proofs of stated invariants that are not
    inductive.

    A fact is kept only if it is proved, is not implied by the field types and the stated invariants
    (and the other facts kept), and is not about a state no path reaches. Ranked by usefulness:
    relations between fields first, then a field's value or bounds in a state, then bounds
    everywhere; facts about fields no rule ever writes come after the others. *)

type family = Facts.family =
  | Sum  (** three Int fields: [f + g == h], [f + g <= h] *)
  | Relation  (** two Int fields: [f <= g], [f < g], [f == g] *)
  | State_value  (** a field's value in a state *)
  | State_bound  (** an Int field's bound in a state *)
  | Bound  (** an Int field's bound everywhere *)
  | Proof  (** a lemma of a Spacer proof of a stated invariant *)

type t = Facts.t = {
  state : string option;  (** [Some S]: the fact holds while in [S] *)
  predicate : Ears.Ast.expr;  (** over the fields, in spec syntax *)
  family : family;
}

val string_of_family : family -> string

val rule_text : Ears.Ast.spec -> id:string -> t -> string
(** The fact as an invariant, [[ID] Every E shall have P.] or [[ID] While in S, E shall have P.] *)

val as_rule : Ears.Ast.spec -> id:string -> line:int -> t -> Ears.Ast.rule
(** The fact as an invariant of the spec, with the given ID and line. *)

val holds : Smt.Symbolic.t -> Smt.Symbolic.state -> t -> Z3.Expr.expr
(** The fact over a state of the spec's symbolic encoding: [P], or [status == S => P]. *)

val find :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?budget_ms:int ->
  ?proof_timeout_ms:int ->
  ?observed:Observed.observation list ->
  Ears.Ast.spec ->
  t list
(** The spec's unstated guarantees, most useful first, for a type-correct spec. [observed] states
    (of a production log) add the facts that held in all of them to the candidates
    ({!Observed.candidates}). [budget_ms] bounds the whole search (default 5 s; the facts proved
    when it runs out are none: a partial search proves nothing); [proof_timeout_ms] is Spacer's time
    per stated invariant (0: no Spacer). *)

val fits : ?imported_specs:(string * Ears.Ast.spec) list -> Ears.Ast.spec -> t -> bool
(** The fact type-checks as an invariant of the spec. *)

val broken :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?budget_ms:int ->
  Ears.Ast.spec ->
  ('a * t) list ->
  (('a * t) * Ears.Finding.counterexample) list
(** The facts (with a label each) that no longer hold in the spec, each with a shortest path to a
    state that breaks it: facts that fit the spec, that its stated invariants do not imply (a broken
    invariant is lint's to report), and that a path of up to [depth] steps breaks, searched within
    [budget_ms]. *)

val written : Ears.Ast.spec -> string list
(** The fields some transition rule sets, with repeats. *)

val stated : Ears.Ast.spec -> (string * t) list
(** The stated invariants of the spec as facts (elaborated), with their rule IDs, in rule order. *)
