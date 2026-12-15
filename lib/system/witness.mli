(** A path of a product, as a path of the system: each instance named by its population and key
    ([points["E"].status]), whichever instance of the population it is in the product, the ghost
    terms left out, a field that exists only in some states shown only there, a param that holds one
    value per member as a map from each existing member's key, and each member's rule in a step
    named with its key when the path has two members of a population. *)

val render : Product.t -> Ears.Finding.counterexample -> Ears.Finding.counterexample

val members : Product.t -> Ears.Finding.counterexample -> (string * int) list
(** How many members of each population exist at the end of the path. *)
