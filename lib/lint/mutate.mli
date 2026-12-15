(** Spec mutation testing (BEH-07): mutates [EventDriven] rules (guard conjuncts, comparisons,
    updates, emitted commands) and reruns lint (and optional scenarios) to measure how strongly
    invariants and scenarios constrain the spec, and turns each mutant they miss into a question
    with a path (FIND-01). *)

type mutant = { rule_id : string; description : string; spec : Ears.Ast.spec }

(** What became of a mutant. One that no check kills is a property the author has not stated: its
    path is a question (is the spec's step right, or the mutant's?), unless no path tells the two
    apart, which makes the mutant equivalent to the spec there and not a gap. *)
type status =
  | Killed of string  (** by a lint finding kind, or the [extra_kill] reason *)
  | Survived of { path : Ears.Finding.counterexample; other : Distinguish.behaviour }
      (** a shortest path whose last step the mutant takes differently ({!Distinguish}) *)
  | Equivalent of { proved : bool; depth : int }
      (** no path tells the mutant from the spec: proved for every path, or none of up to [depth]
          steps *)
  | Unsettled of string  (** not killed, and Z3 gave up looking for a difference *)

type result_entry = { rule_id : string; description : string; status : status }

type report = {
  domain : string;
  total : int;
  killed : int;
  survived : int;  (** [Survived] and [Unsettled] *)
  equivalent : int;
  entries : result_entry list;
}

val generate :
  ?imported_specs:(string * Ears.Ast.spec) list -> ?max_mutants:int -> Ears.Ast.spec -> mutant list
(** Single-edit mutants of [spec]'s event rules that still type-check: a guard conjunct dropped or a
    comparison flipped; another target; an update dropped, one more, or with a sum for a difference
    (or the other way); a command dropped; a reject for an ignore (or the other way); the rule
    dropped, or tried before the previous rule for its event. At most [max_mutants] (default 60),
    spread over the rules. Invariants and temporal rules are not mutated: changing a property does
    not change behaviour, so no check could kill it ([redundant-invariant] reports one that is not
    needed). *)

val run :
  ?imported_specs:(string * Ears.Ast.spec) list ->
  ?depth:int ->
  ?max_mutants:int ->
  ?extra_kill:(Ears.Ast.spec -> string option) ->
  Ears.Ast.spec ->
  report
(** Run mutation testing on [spec]. [extra_kill] (e.g. running scenarios) returns [Some reason] if
    it kills the mutant. *)

val kill_rate : report -> float
(** Killed, as a percentage of the mutants that are not equivalent (100 when there are none). *)

val question : Ears.Finding.counterexample -> Distinguish.behaviour -> string * string
(** What the spec and the mutant do at the last step of a survivor's path, in words. *)

val to_text : report -> string
(** The score, then each survivor as a question: its path, and what the spec and the mutant do at
    the last step. *)
