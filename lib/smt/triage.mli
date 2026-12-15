(** Candidate findings of one-step checks, and how bounded model checking settles them. Every lint
    check that reports a finding over any state satisfying the invariants hands it over as a
    {!candidate}; {!Z3_check} searches paths for all of them at once. *)

(** What bounded model checking searches for: a path that exhibits a candidate finding (by its
    index), one that reaches a state, one that ends stuck in a state, or one that shows a vacuity
    candidate is not vacuous (by its index). *)
type probe = Candidate of int | Reach of string | Stuck of string | Vacuity of int

type triage = {
  target : probe -> probe Bmc.target;
  fields : string list;  (** the pre-state fields of the reached witness *)
  reached : string;  (** the message when a path exhibits the finding *)
  unreached : int -> string;  (** the message when no path within the searched depth does *)
}
(** How bounded model checking settles a finding of a one-step check, whose witness is any state
    satisfying the invariants. [target] finds the last step of a path from a valid initial state
    that exhibits the finding: if one exists, the finding is real and reported with the path; if
    none exists within the depth, it only concerns states not reached within the depth and drops one
    severity level. *)

type candidate = { finding : Ears.Finding.finding; triage : triage option }
(** A finding, and how paths settle it ([None]: it stands as it is). *)

val settled : Ears.Finding.finding -> candidate
(** A finding paths do not change. *)

val at_step :
  (Symbolic.state -> Transition_system.step -> Z3.Expr.expr) -> probe -> probe Bmc.target
(** A step target: the condition on the pre-state and the step. *)

val steps : int -> string
(** ["1 step"], ["8 steps"]. *)

type context = {
  ts : Transition_system.t;
  s : Symbolic.state;  (** the symbolic pre-state of one-step checks *)
  e : Transition_system.step;  (** the symbolic step of one-step checks *)
  background : unit -> Z3.Solver.solver;
      (** a fresh solver holding the domain axioms and invariants over [s] *)
  event_fields : string -> string list;  (** the pre-state fields a witness for an event shows *)
  witness : Z3.Solver.solver -> fields:string list -> event:string -> Ears.Finding.witness option;
      (** the witness a satisfiable solver's model gives *)
}
(** What a one-step check needs from lint: the transition system, its symbolic pre-state and step,
    and how to make solvers and witnesses. *)
