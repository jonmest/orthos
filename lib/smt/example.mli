(** One concrete example of an event rule firing, for the review document
    ([orthos doc --as review]): a model of the rule's guard that a reader can check by hand. *)

(** Where the example's pre-state comes from. *)
type origin =
  | Reached of int
      (** a valid initial state followed by this many steps (the last of which is the example's
          step), the shortest path bounded model checking finds *)
  | Satisfies_invariants
      (** a state that only satisfies the invariants (and the declared states): no path to it was
          found within the search depth, so it may be unreachable. Sets and partial Maps are left
          out of [pre]. *)

type t = {
  origin : origin;
  pre : Ears.Finding.witness;  (** every field before the step *)
  step : Ears.Finding.step;
      (** the event with its params, the rule that handled it, the commands emitted and every field
          after it *)
}

val for_rules : Transition_system.t -> depth:int -> string list -> (string * t option) list
(** [for_rules ts ~depth ids] is one example for each event rule ID, in order: [None] for a rule
    that cannot fire. A rule that a path of up to [depth] steps from a valid initial state reaches
    gets the end of that path; the others get a state that satisfies the invariants. Examples are
    deterministic and small: among the models, Ints are as close to 0 as possible, Bools false and
    Strings empty, else shortest and lexicographically least ({!Minimal.model}), field by field in
    declaration order, the pre-state first. No timeout or random seed affects the result. Only the
    fields the rule reads ({!reads}) and its params are minimised; the others are whatever the
    solver chose. *)

val reads : Ears.Ast.spec -> string -> string list
(** The entity fields (other than the state) that a transition rule reads in its guard, updates or
    command arguments, or writes, in declaration order: the part of an example's pre-state that
    matters to the rule. *)
