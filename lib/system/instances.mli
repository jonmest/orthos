(** Reading a system's rules over a product with several instances of a population: what a rule says
    about "the" member of a population, renamed to each instance it can be. {!Pair} builds the
    products of two members with it; trace replay one instance per member a trace records. *)

type renaming = (string * string) list
(** For each population, the instance meant. *)

val rename : per:(string * string) list -> renaming -> Ears.Ast.expr -> Ears.Ast.expr
(** An expression over the instances of the renaming. [per] gives, for each per-member param, its
    population: the instance's value is a param of its own ({!Product.instance_param}). *)

val instances : Product.t -> string -> string list
(** The instances of a population, first the population's own component. *)

val chain : Product.t -> string -> renaming
(** An instance and its ancestors, each as the instance of its population. *)

val instantiate : Product.t -> pop:string -> Ears.Ast.expr -> Ears.Ast.expr list
(** A property of one member of [pop] over the generic product, as one property per instance of
    [pop] in this product, each read in that instance's context. *)

val groups : Product.t -> Check.rule list -> Check.rule list list
(** The system rules over the product, for {!Generic.spec_of}: for each event, its rules once per
    choice of the instances they address that agrees with the parents, with each [all m in P]
    condition on every instance of [P] and each [step every] on every instance in scope. *)
