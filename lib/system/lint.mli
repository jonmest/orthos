(** Settling a checked system's invariants on the generic product (on {!Pair}'s products for two
    members, on {!Cap}'s for a cap): inductively, then by bounded model checking, then with Spacer.
    A violation is a path of the system, with the members of each population it names, by key. *)

type result = {
  findings : Ears.Finding.finding list;
      (** an error with a path for each violated property; a note for each one only model-checked to
          the depth *)
  evidence : Ears.Finding.evidence list;
  populations : (string * string list) list;
      (** per property ID, the populations "for any number of" refers to *)
}

val lint : ?depth:int -> ?timeout_ms:int -> ?budget_ms:int -> Check.checked -> result
(** [depth], [timeout_ms] (per property) and [budget_ms] (for all of them) default to the same
    values as [orthos lint], so [gen] and the language server settle a system the way [lint] does.
*)

(** How a property was settled on one product. *)
type verdict =
  | Proved of Ears.Finding.proof_method
  | Violated of Ears.Finding.counterexample  (** a path of the product *)
  | Bounded of string  (** model-checked to the depth only, and why it is not proved *)

val settle_on :
  depth:int ->
  timeout_ms:int ->
  budget_ms:int ->
  Ears.Ast.spec ->
  ('a * Ears.Ast.expr) list ->
  Ears.Ast.expr list ->
  ('a * verdict) list
(** Each goal, a state predicate over the spec, settled: inductive with the candidate lemmas that
    are, else by bounded model checking and Spacer, all within [budget_ms]. *)

val combine : ('a * verdict) list -> 'a * verdict
(** One verdict for a property settled on several products (the layouts of two members, or of a
    cap's members): violated on one, else open on one, else proved on all. The list is not empty. *)
