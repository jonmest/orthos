(** The state map of [orthos diff --require equivalent], resolved against the old spec and the
    rewritten one: a function [m] from the old spec's states (and their fields) to the new spec's,
    and a reverse witness [r] from the new spec's states back to the old ones, with [m (r y) = y] to
    be proved. Without a map file, the map is the identity.

    A map file ({!Equiv_ast}) uses the clause syntax of migration files. Identity is implicit and by
    name only: an old state without a clause that the new spec also declares maps to itself, and a
    field both specs declare with the same type, held in both states, is carried over. A new state
    without a reverse clause maps back to the one old state whose clauses target it; a state several
    old states merge into needs a reverse clause, which names the old state it stands for.
    Everything else is explicit: a field a clause cannot carry must be set. Unlike a migration, an
    equivalence map computes every value: no [host] values, no config changes, no field left empty,
    and the two specs may have the same version. *)

type clause = {
  id : string;  (** the item's ID, or an implicit one ({!implicit_id}) *)
  implicit : bool;
  source : string;  (** a state of the spec the clause maps from *)
  guard : Ast.expr option;  (** over that spec's fields, as written *)
  target : string;  (** a state of the spec it maps to *)
  fields : (string * Migration_plan.source) list;
      (** each field of the spec mapped to that [target] holds, in declaration order: [Carried] or
          [Computed] *)
  line : int option;  (** of an explicit clause, in the map file *)
}
(** A clause of [m] (from an old state to a new one) or of [r] (from a new state to an old one). *)

type t = {
  forward : clause list;  (** by old state in declaration order, then file order *)
  reverse : clause list;  (** by new state in declaration order, then file order *)
  touched : string list;
      (** the fields some clause sets or drops: where the map is not the identity on fields, so the
          specs may declare them differently *)
}

val implicit_id : direction:[ `Forward | `Reverse ] -> string -> string
(** ["EQ-=State"] for the implicit clause of [m] from a state, ["EQ-<State"] for the implicit clause
    of [r]. Rule IDs cannot contain [=] or [<], so they never clash with one. *)

val resolve :
  ?old_imports:(string * Ast.spec) list ->
  ?new_imports:(string * Ast.spec) list ->
  old_spec:Ast.spec ->
  new_spec:Ast.spec ->
  Equiv_ast.t option ->
  t * Finding.finding list
(** The map and its static findings: [equiv-map-invalid] for an old state with no clause and no
    namesake, a new state no clause maps to, a merged state without a reverse clause, a field left
    without a value, a [host] value, a config change or a state-typed field next to a renamed state;
    and, as for a migration, [unknown-name], [type-mismatch], [invalid-update], [field-out-of-state]
    and [duplicate-rule-id]. [None] is the identity map. The specs are type-correct; the imports map
    each spec's import aliases to the imported specs. *)

val state_image : t -> string -> string option
(** The new state every clause of the old state maps to, when there is one: what a state name in a
    rule that [equiv] compares as written becomes. *)
