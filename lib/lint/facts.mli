(** Candidate facts about a spec's fields, from a cheap set of templates: bounds of an Int field
    (against the constants and Int configuration values the spec mentions), a field's value or bound
    in a state, and equalities and orderings between Int fields. Unproved: {!Guarantees} proves them
    with {!Smt.Houdini} and shows the useful ones, and a strengthening pass tries them as lemmas
    ({!Lemmas}). *)

type family =
  | Sum  (** three Int fields: [f + g == h], [f + g <= h] *)
  | Relation  (** two Int fields: [f <= g], [f < g], [f == g] *)
  | State_value  (** a field's value in a state *)
  | State_bound  (** an Int field's bound in a state *)
  | Bound  (** an Int field's bound everywhere *)
  | Proof  (** a lemma of a Spacer proof of a stated invariant *)

type t = {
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

val stated : Ears.Ast.spec -> (string * t) list
(** The spec's own invariants, by rule ID, as facts (elaborated). *)

val written : Ears.Ast.spec -> string list
(** The fields some rule updates. *)

val templates : Ears.Ast.spec -> (t * int) list
(** The template facts of an (elaborated) spec, each with its score: higher is more useful. *)

val lemma_candidates : Smt.Symbolic.t -> (Smt.Symbolic.state -> Z3.Expr.expr) list
(** The template facts of the symbolic encoding's spec, as candidate lemmas over a state. *)
