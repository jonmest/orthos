(** Members the proof does not track, for what a member and its siblings share. A rule may step a
    member together with its ancestor or a singleton (a counter kept on the parent), and an
    invariant may compare aggregates ([count], [sum]) with anything. Both make a member's siblings
    matter, so a product gets anonymous instances: between two of its steps, an anonymous member
    takes any state the facts proved of every member of its population allow. Each aggregate is a
    ghost accumulator that every step changes by the change of the one member it steps (S6, S7).

    Under the shape conditions this over-approximates every run of the system: the facts hold of
    every member by induction on the run, since the product proves them of its tracked member while
    assuming them of the anonymous ones. A proof is a proof for any number of members; a violation
    whose path gives an anonymous member a state is a candidate, confirmed on products of real
    members only. *)

type fact = {
  pop : string;
  id : string;  (** the property's ID, or [pop:ID] for an invariant of the member's spec *)
  holds : Ears.Ast.expr;  (** of the tracked member of [pop], over the generic product *)
}

type t = {
  pops : string list;  (** the populations with anonymous members *)
  facts : fact list;  (** what an anonymous member satisfies *)
  accumulators : Check.accumulator list;
}

val none : t
val is_none : t -> bool

val plan : Check.checked -> t
(** The populations a rule steps a member of with shared state, and those an aggregate counts, with
    no facts yet. *)

val candidates : Check.checked -> t -> fact list
(** The facts to try: the one-member invariants and parent links of the populations with anonymous
    members and of their ancestors, and their specs' own invariants. Each is assumed of anonymous
    members only once proved of the tracked one, with the same assumptions. *)

val build : t -> Check.checked -> Product.t -> Product.t * Ears.Ast.spec
(** The product with the anonymous instances, and its spec: the rules over every instance, each
    anonymous member's step to any state ([P'11#havoc]), and the accumulators. *)

val uses_anonymous : Ears.Finding.counterexample -> bool
(** Whether a path gives an anonymous member a state: then it is a candidate, not a witness. *)
