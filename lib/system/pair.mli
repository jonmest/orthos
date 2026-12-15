(** Invariants of two members ([Every m, n in P shall have ...]), settled on products with two
    instances of [P]. The two members' parent chains share their ancestors from some level up, so
    there is one product per level: one where they share every ancestor, through one where they
    share none. Each is an ordinary spec, built from the checked system by renaming what a rule says
    about "the" member to each instance it can be. Under the shape conditions, a property of two
    members proved on every layout holds for any number of members, as a property of one member
    proved on the generic product does. *)

type layout = {
  pop : string;
  copied : string list;  (** [pop] and the ancestors the two members do not share, nearest first *)
  shared : string list;  (** the ancestors they share *)
}

val layouts : Product.t -> string -> layout list
(** Every layout of two members of the population, from sharing every ancestor to sharing none. *)

type t = { layout : layout; product : Product.t; spec : Ears.Ast.spec }

val make : ?anonymous:Anonymous.t -> Check.checked -> layout -> t
(** The product with the second instances, and its spec: the generic product's construction with
    each system rule once per choice of the instances it addresses, its [all m in P] conditions on
    every instance, and its [step every] on every instance in scope. With [anonymous], the members'
    anonymous siblings too ({!Anonymous.build}). *)

val goal : t -> Check.invariant -> Ears.Ast.expr
(** The invariant over the product: it holds of the two members when both exist. *)
