(** A migration plan in Z3: both versions of the spec in one context ({!Symbolic.create_pair}),
    their transition systems, and what each clause does to an old entity, as terms over its state.
    Every check of a migration builds its queries from these. *)

type t

val create :
  ?old_imports:(string * Ears.Ast.spec) list ->
  ?new_imports:(string * Ears.Ast.spec) list ->
  Ears.Migration_plan.t ->
  t
(** The plan must have no resolution errors (missing fields are allowed: they take any value).
    [old_imports] and [new_imports] map import aliases to the imported specs. *)

val plan : t -> Ears.Migration_plan.t
val context : t -> Z3.context

(** The old and the new spec, elaborated, and their transition systems. When the new spec's commands
    acquire or release resources, the states of both count the units held of each, by the effects
    the new spec declares for each command (the old spec's for a command the new one no longer has):
    a migrated entity holds what its history under the old version acquired and did not release, in
    the new version's terms. *)

val old_sym : t -> Smt.Symbolic.t
val new_sym : t -> Smt.Symbolic.t
val old_ts : t -> Smt.Transition_system.t
val new_ts : t -> Smt.Transition_system.t

val valid : Smt.Symbolic.t -> Smt.Symbolic.state -> Z3.Expr.expr list
(** The state-typed fields hold declared states and every invariant of the state's spec holds. *)

(** {1 Clauses} *)

val guard : t -> Smt.Symbolic.state -> Ears.Migration_plan.clause -> Z3.Expr.expr
(** The clause's guard over an old state (true without one). *)

val fires : t -> Smt.Symbolic.state -> Ears.Migration_plan.clause -> Z3.Expr.expr
(** The clause applies to the old state: it is in the clause's state, the guard holds and no earlier
    clause's guard for that state does. *)

val migrated :
  t ->
  Smt.Symbolic.state ->
  tag:string ->
  Ears.Migration_plan.clause ->
  Smt.Symbolic.state * Z3.Expr.expr list
(** The new state the clause makes of the old one ({!Smt.Symbolic.migrate}), with the [host ensures]
    predicates its fresh constants (tagged [tag]) satisfy. Units of held resources carry over. *)

val image :
  t ->
  ?clauses:Ears.Migration_plan.clause list ->
  assumed:(Smt.Symbolic.state -> Z3.Expr.expr list) ->
  tag:string ->
  origin:Smt.Symbolic.state ->
  Smt.Symbolic.state ->
  Z3.Expr.expr
(** [image t ~origin s]: [s] is what one of [clauses] (default: all) makes of the old state
    [origin], which satisfies the old spec's invariants and [assumed]; fresh constants are tagged by
    [origin]'s tag in [tag]. *)

val mapped_status : t -> Smt.Symbolic.state -> Z3.Expr.expr
(** The index of the new state an old state migrates to, or [-1] when no clause applies (an Int over
    the state). *)

val clause_in : t -> Z3.Model.model -> Smt.Symbolic.state -> Ears.Migration_plan.clause option
(** The clause that applies to the old state in the model. *)

(** {1 Witnesses} *)

val read_old : t -> Z3.Model.model -> Smt.Symbolic.state -> Ears.Finding.witness
(** The old state's fields that are shown in full (not collections that start empty), in declaration
    order. *)

val read_new :
  t -> Z3.Model.model -> Ears.Migration_plan.clause -> Smt.Symbolic.state -> Ears.Finding.witness
(** What the clause makes of it, as ["new status"], ["new c"] for each configuration value the
    migration changes, and ["new f"] for each field that is not carried over and shown in full. *)

(** {1 Continuing from migrated entities} *)

type origin = {
  clause : Ears.Migration_plan.clause option;
  fields : Ears.Finding.witness;
  path : Ears.Finding.counterexample;
}
(** An old entity a path of the new version starts from, once migrated: the clause that applies to
    it, its fields, and the old spec's path to it. *)

type continuation = {
  searched : Smt.Transition_system.t;
  proved : Smt.Transition_system.t;
  origin : Z3.Model.model -> origin;
}
(** The new version's transition system from migrated entities ({!Transition_system.with_init}),
    twice:
    - [searched], for bounded model checking: from what [clauses] (default: all) make of the old
      entities the old spec reaches within [depth] steps, so every path found starts from an entity
      old code produces, and [origin] reads it and the old path to it from the path's model;
    - [proved], for Spacer: from what they make of the old entities that satisfy the old invariants
      and [assumed] (such as inductive invariants of the old version), which include every reachable
      one. Each initial state also satisfies [admitted]. With [since = (trigger, between)],
      [searched] starts only from old entities whose path has a step where [trigger] holds and
      [between] in every step after it (such as an entity waiting for a reply to a command it
      emitted). *)

val continue_from :
  t ->
  ?clauses:Ears.Migration_plan.clause list ->
  ?since:
    (Smt.Symbolic.state -> Smt.Transition_system.step -> Z3.Expr.expr)
    * (Smt.Symbolic.state -> Smt.Transition_system.step -> Z3.Expr.expr) ->
  depth:int ->
  assumed:(Smt.Symbolic.state -> Z3.Expr.expr list) ->
  admitted:(Smt.Symbolic.state -> Z3.Expr.expr list) ->
  unit ->
  continuation

val through :
  Ears.Finding.counterexample ->
  Ears.Migration_plan.clause ->
  Ears.Finding.counterexample ->
  Ears.Finding.counterexample
(** One path through the migration: the old path, then a step [migrate] that the clause takes from
    the old path's last state to the new path's initial state, then the new path's steps. *)

val one_step :
  t ->
  [ `Old | `New ] ->
  ?assumed:(Smt.Symbolic.state -> Z3.Expr.expr list) ->
  depth:int ->
  unit ->
  Smt.Triage.context
(** Lint's one-step context of a version ({!Smt.Triage.context}): its transition system, a symbolic
    state and step, and solvers holding the state's validity (and [assumed]). *)
