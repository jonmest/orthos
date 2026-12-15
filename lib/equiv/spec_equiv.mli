(** [orthos diff --require equivalent]: a proof that two specs generate cores that behave the same
    on every state they can hold, or a concrete witness where they differ.

    The map [m] from the old spec's states to the new spec's, and the reverse witness [r], come from
    an equivalence map ({!Ears.Equiv_map}; the identity without one). The basis [A] is the field
    types and the largest inductive subset of the old spec's stated invariants
    ({!Lint.Z3_check.inductive_basis}): an inductive invariant that holds in every record the old
    [restore] accepts, so in every state the old core can hold. Five obligations, each a
    quantifier-free query over symbolic configuration values:

    + {b Declarations}: the same domain and entity, configuration values (names, types, and [where]
      up to equivalence), events and commands with their params, roles, replies, correlation and
      resource effects, [at-least-once], imports, terminal states up to [m], and fields where the
      map does not set them; and, as written (up to the state names [m] gives), the temporal and
      [shall not emit] rules, which equiv does not prove.
    + {b Initial states}: [m] takes every state the old [create] accepts to one the new [create]
      accepts, and [r] takes every state the new one accepts to one the old one accepts, which [m]
      takes back.
    + {b Restorable states}: the same, for the records [restore] accepts (the types and every stated
      invariant); [m] is defined on all of [A].
    + {b Steps}: from every state in [A], for every event and params, both [step]s give the same
      outcome (transitioned, rejected, ignored or unhandled), the same reject or ignore reason, the
      same commands in the same order with the same arguments, and next states that [m] relates (the
      state a [PersistState] carries is the next state).
    + {b Runtime safety}: the new spec reads no Map key it may not hold where the old one read none
      (guards are evaluated left to right, [and] and [or] short-circuit, and a rule's guard only
      when earlier rules of its event did not match), and computes no Int sum or difference the old
      one does not have.

    Together they make [m] a bisimulation between everything the two generated cores can hold. The
    rule a step reports may differ (rules merge). Decided only when both specs are type-correct; the
    checks after a declaration mismatch are skipped. *)

(** The file a finding's line refers to: a spec, or the map file. *)
type side = Old | New | Map_file

type issue = { side : side; finding : Ears.Finding.finding }

type t = {
  issues : issue list;
      (** errors (each obligation that fails, with a witness), in obligation order, after the map's
          static findings *)
  basis : string list;  (** the old spec's invariants [A] rests on, in rule order *)
  excluded : string list;  (** the old spec's stated invariants left out of [A]: not inductive *)
  skipped : bool;  (** the semantic obligations did not run (a declaration or the map is wrong) *)
}

val equivalent : t -> bool
(** No error: the specs are equivalent under the map. *)

val check :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  ?map:Ears.Equiv_ast.t ->
  Ears.Ast.spec ->
  Ears.Ast.spec ->
  t
(** Check the obligations; [map] is the map file, already parsed ([None]: the identity). *)

module Refine = Refine

module Simplify : sig
  type kind = Simplify.kind = Drop_conjunct | Group_states | Merge_rules | Merge_states

  type suggestion = Simplify.suggestion = {
    id : string;
    kind : kind;
    rule_ids : string list;
    states : string list;
    description : string;
    before_text : string;
    after_text : string;
    basis : string list;
  }

  type state_distinction = Simplify.state_distinction = {
    state_a : string;
    state_b : string;
    reason : string;
  }

  type report = Simplify.report = {
    domain : string;
    suggestions : suggestion list;
    state_distinctions : state_distinction list;
    applied : string list;
  }

  val string_of_kind : kind -> string

  val analyze :
    ?imported_specs:(string * Ears.Ast.spec) list ->
    ?locked_rules:string list ->
    Ears.Ast.spec ->
    report

  val apply_safe :
    ?imported_specs:(string * Ears.Ast.spec) list ->
    ?locked_rules:string list ->
    ?bump:bool ->
    source:string ->
    Ears.Ast.spec ->
    (string * suggestion list, string) result

  val to_text : report -> string
  val to_json : report -> Yojson.Safe.t
end
