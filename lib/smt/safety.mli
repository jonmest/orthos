(** Settling safety properties of a transition system the way lint settles its rules, for checks
    whose properties are not the spec's own rules (such as those of a migration): bounded model
    checking first, which finds a shortest path to a bad state, then Spacer for an unbounded proof
    of what no path within the depth reaches, replaying a longer path Spacer finds with bounded
    model checking.

    A property's one-step check (is it inductive?) is the caller's: only properties that are not
    settle here. *)

type budget
(** Time for all the unbounded proofs of one run together. *)

val budget : int -> budget
(** A budget of this many milliseconds, from now. *)

val left : budget -> int
(** Milliseconds left; 0 once it is spent. *)

type 'w verdict =
  | Proved of { certificate : Chc.certificate; by : Ears.Finding.proof_method }
      (** no reachable state is bad: by Spacer (checked), or by the [candidates] and [known]
          certificates that are inductive together ([Strengthened]) *)
  | Violated of {
      path : Ears.Finding.counterexample;
          (** a shortest path from a valid initial state to a bad state; for a bad step, its last
              step is the bad one *)
      reading : 'w;  (** what [read] made of the model of the path *)
      deeper : bool;  (** longer than the depth: Spacer found it *)
    }
  | Bounded of string
      (** no path within the depth reaches a bad state, and Spacer did not settle it, for this
          reason (it gave up, it was off, or the budget ran out) *)

val settle :
  Transition_system.t ->
  depth:int ->
  timeout_ms:int ->
  budget:budget ->
  ?known:Chc.certificate list ->
  ?proofs:Transition_system.t ->
  ?candidates:(Symbolic.state -> Z3.Expr.expr) list ->
  read:('a -> Z3.Model.model -> Symbolic.state -> 'w) ->
  ('a * Chc.bad) list ->
  ('a * 'w verdict) list
(** Each property's verdict, in order. Bounded model checking searches all of them at once up to
    [depth] (0: not at all); Spacer then gets up to [timeout_ms] for each one left (0: no Spacer),
    within the [budget]. [known] are certificates (or lemmas) that are inductive on their own, and
    every proof found is added to them for the next. Spacer proves in [proofs] (default: the same
    system), the same transitions from initial states that include the system's: a proof there holds
    here, and a path it finds is replayed here. [candidates] are lemmas to try first: those
    inductive together ({!Houdini}, over [proofs], within the budget) join [known], so a property
    they and [known] already rule out is proved without Spacer, which also helps when Spacer cannot
    run (pure functions). [read] is {!Bmc.search_reading}'s. *)

val level : depth:int -> 'w verdict -> Ears.Finding.level
(** The evidence level of a verdict: proved (by Spacer or strengthened), violated, or bounded by
    [depth]. *)

val bound : int -> string
(** ["model-checked to depth 8"], or ["not model-checked"] for depth 0. *)
