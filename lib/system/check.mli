(** Type and shape checks of a loaded system: names and types, the shape conditions S1 to S6 that
    make a proof on one member a proof for any number of members, and member features outside v1.
    Each problem is a finding with the rule's ID and line; a shape finding names the condition
    broken and why the proof needs it. *)

(** What a system rule does to one component. *)
type target =
  | Created of {
      comp : string;
      values : (string * Ears.Ast.expr) list;
      step : (string * Ears.Ast.expr list) option;
    }
  | Stepped of { comp : string; event : string; args : Ears.Ast.expr list }
  | Stepped_every of { comp : string; event : string; args : Ears.Ast.expr list }

type rule = {
  source : Ears.System_ast.rule;
  selection : Ears.Ast.expr list;  (** the guard's conjuncts without [all] *)
  acceptance : (string * Ears.Ast.expr) list;
      (** the [all m in P (...)] conjuncts, each with [P], for the tracked member *)
  selectable : bool;
      (** whether the rule takes part in selection (a reject or ignore with [any] does not: its
          [any] is the complement of a step's [all]) *)
  addressing : (string * Ears.Ast.expr) list;  (** population, key addressed *)
  targets : target list;
}
(** A system rule, over the product's names. *)

type accumulator = {
  acc : string;  (** the ghost field that holds the aggregate's value in a proof *)
  counted : string;  (** the population counted or summed over *)
  per_parent : bool;  (** over the children of the invariant's member, else over every member *)
  condition : Ears.Ast.expr;  (** over the tracked member of [counted]: whether it counts *)
  value : Ears.Ast.expr;  (** over the same: what it adds, 1 for a count *)
}
(** An aggregate ([count] or [sum]) an invariant compares with something else than a small constant,
    proved through a ghost accumulator. Its terms read only the counted member (S7). *)

(** What an invariant says, and so how it is settled. *)
type shape =
  | One  (** of every member *)
  | Two  (** of every two distinct members *)
  | Cap of { bound : int; per_parent : bool }
      (** [count(m in P where phi) <= bound]: no [bound + 1] distinct members (children of one
          parent, when [per_parent]) all satisfy [phi] *)
  | Aggregate of accumulator list
      (** of one member, or of the system as a whole, comparing aggregates, each read through its
          accumulator *)

type invariant = {
  inv : Ears.System_ast.invariant;
  pop : string;
      (** the population quantified over, or counted by a cap or by a whole system's aggregate *)
  shape : shape;
  holds : Ears.Ast.expr;
      (** over the product: for [One], of the tracked member of [pop]; for [Two], of it and a second
          one, over {!Product.with_copies} of [pop] and its ancestors; for a [Cap], [phi] of the
          tracked member of [pop] (and of the parent the invariant is about); for an [Aggregate], of
          the tracked member of [pop] (nothing of it for [The system shall have]) and the
          accumulators *)
}

type checked = { product : Product.t; rules : rule list; invariants : invariant list }

val check : Load.t -> checked option * Ears.Finding.finding list
(** The checked system, when there is no error, and every finding. *)
