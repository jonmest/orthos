(** The generic product: the singletons, one member of each population (with its parent) and the
    system's and the members' own rules, as an ordinary spec the engines check. A property proved on
    it holds for any number of members of a system that passes {!Check}. *)

val conj : Ears.Ast.expr list -> Ears.Ast.expr
val implies : Ears.Ast.expr -> Ears.Ast.expr -> Ears.Ast.expr

val transition : (string * Ears.Ast.expr) list -> Ears.Ast.outcome
(** A step that stays in its state with these updates. *)

val spec : Check.checked -> Ears.Ast.spec

val spec_of : Product.t -> Check.rule list list -> Ears.Ast.spec
(** The same construction over any product, with the system rules in groups: each group's rules for
    an event are selected in order, independently of the other groups', as the rules of one event
    addressing different instances are. A copied population's second instance has another key than
    the first. *)

type choice = {
  label : string option;  (** the member rules taken, as [comp:ID] *)
  condition : Ears.Ast.expr list;
  updates : (string * Ears.Ast.expr) list;
}
(** One way a system rule's target can take its step: the member rule that fires, when it fires, and
    what it changes, over the product's names. *)

val choices : Product.t -> Check.target -> choice list
(** The ways the target can take its step, in the order of the member's rules: at most one holds in
    a state, and none when the member refuses the step. *)

(** What lint settles: a system invariant, that a member's parent link names its parent, that a
    member never reaches a state with no rule for an event a [step every] broadcasts, or that a
    creation's values give a valid initial member. *)
type property =
  | Invariant of Check.invariant
  | Parent_link of { child : string; parent : string; via : string }
  | Broadcast_handled of {
      rule : Ears.System_ast.rule;  (** the system rule with the [step every] *)
      comp : string;
      event : string;
      state : string;  (** a state of [comp]'s spec where no rule for [event] can fire *)
    }
  | Creation_accepted of { rule : Ears.System_ast.rule; comp : string }
      (** the member [rule] creates in [comp] passes its spec's initial conditions and range types
          whenever the rule is selected, so its [create] does not refuse the step *)

val property_id : property -> string
(** The invariant's ID, [child.via], or the broadcasting or creating rule's ID. *)

val holds : Product.t -> property -> Ears.Ast.expr
(** The property over the product: it holds of the member when it exists. *)

val properties : Check.checked -> property list
(** What the one-member product settles: everything but the invariants of two members ({!Pair}) and
    caps ({!Cap}). *)

val is_guarantee : property -> bool
(** Whether proving the property is evidence for a rule: an invariant or a parent link. A broadcast
    check only reports a reachable gap. *)

val lemmas : Product.t -> Ears.Ast.expr list
(** Candidate lemmas for the inductive proof: each member's own invariants while it exists, that a
    member not created yet is in its initial state, that a member's parent exists, and that two
    instances of one population have different keys. *)
