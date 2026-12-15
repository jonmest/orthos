(** Caps ([count(m in P [on p] where phi) <= c]), settled on products with [c + 1] instances of [P].
    A cap holds exactly when no [c + 1] distinct members all satisfy [phi], a property of [c + 1]
    members, so it is settled as invariants of two members are ({!Pair}): on one product per way the
    members' parent chains can coincide, level by level. Proved on every layout, it holds for any
    number of members; violated on one, the path is a real one with [c + 1] members. *)

type layout = {
  pop : string;
  levels : (string * int list list) list;
      (** for [pop] and each ancestor, nearest first, the members (numbered from 1) whose chains
          share its instance: one block per instance, the block of member 1 first *)
}

val layouts : Product.t -> pop:string -> members:int -> per_parent:bool -> layout list
(** Every layout of that many members of the population: their own instances distinct, and above,
    each way of merging chains that a level up stay merged. With [per_parent], all of them are
    children of one parent: one layout. *)

type t = {
  layout : layout;
  product : Product.t;
  spec : Ears.Ast.spec;
  members : string list;  (** the instances of the counted population, member 1 first *)
}

val make : ?anonymous:Anonymous.t -> Check.checked -> layout -> t
(** The product with the layout's instances and its spec, as {!Pair.make}: with [anonymous], also
    the members' anonymous siblings and the accumulators. *)

val goal : t -> Check.invariant -> Ears.Ast.expr
(** The cap over the product: not every member exists and satisfies the condition. *)
