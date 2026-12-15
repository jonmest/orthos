(** Bounded model checking: search the paths of a transition system from its valid initial states
    for states (or steps) where a condition holds, up to a depth. The search unrolls one step at a
    time on one incremental solver, so each target is reached by a shortest path. *)

(** What to look for, under an ID of the caller's choosing: a reachable state where the condition
    holds, a reachable state and an event taken from it, such a step that is the first to break a
    property, or a step in a context given by the steps before it. *)
type 'a target =
  | At_state of 'a * (Symbolic.state -> Z3.Expr.expr)
  | At_step of 'a * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
  | First_break of
      'a
      * (Symbolic.state -> Z3.Expr.expr)
      * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
      (** [First_break (id, kept, breaks)]: a step where [breaks] holds, on a path where [kept] held
          in every state up to and including the step's pre-state; the step that first breaks a
          property *)
  | After of 'a * after
      (** a step where [goal] holds, on a path where an earlier step [trigger]ed and every step
          strictly between the two holds [between]: for example a reply that arrives while its
          request is outstanding *)
  | Twice of
      'a
      * (Symbolic.state ->
        Transition_system.step ->
        Symbolic.state ->
        Transition_system.step ->
        Z3.Expr.expr)
      (** [Twice (id, holds)]: two consecutive steps, [holds s e s' e'] of the state [s] before the
          first step [e] and the state [s'] it leads to, where the second step [e'] is taken: for
          example an input delivered again right after it was handled *)
  | Reordered of 'a * after * string
      (** [Reordered (id, after, second)]: a step as for [After], followed by the event [second]
          with the params the step holds for it, and those two events in the other order from the
          same state: for example two replies that both arrive *)
  | From_start of
      'a
      * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
      * (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
      (** [From_start (id, between, goal)]: a step where [goal] holds, on a path where every earlier
          step holds [between]: for example a reply that arrives at an entity that was already
          waiting for it in the initial state (a migrated one) *)

and after = {
  trigger : Symbolic.state -> Transition_system.step -> Z3.Expr.expr;
  between : Symbolic.state -> Transition_system.step -> Z3.Expr.expr;
  goal : Symbolic.state -> Transition_system.step -> Z3.Expr.expr;
}

type outcome =
  | Reached of Ears.Finding.counterexample
      (** a shortest path to the state; for a step target, its last step is the event taken there *)
  | Reached_reordered of {
      path : Ears.Finding.counterexample;  (** a shortest path to the state, then the two events *)
      other_order : Ears.Finding.counterexample;
          (** the two events in the other order, from the state before them *)
    }  (** for a [Reordered] target *)
  | Unreached  (** not within the depth: no claim beyond it *)
  | Gave_up of string  (** Z3 returned unknown, with its reason *)

val default_depth : int
(** The default number of steps searched. *)

type 'a bounded = { outcomes : ('a * outcome) list; completed_depth : int }
(** Outcome of a time-budgeted search: each target's outcome, and the deepest step completely
    searched (equals [depth] unless the budget ran out first). *)

val search : Transition_system.t -> depth:int -> 'a target list -> ('a * outcome) list
(** Each target's outcome, in order. A state target is checked in states 0 to [depth], a step target
    on steps 1 to [depth] ([Twice] on steps 2 to [depth]; the second event of [Reordered] may be
    step [depth + 1]). *)

val search_bounded :
  ?budget_ms:int -> Transition_system.t -> depth:int -> 'a target list -> 'a bounded
(** {!search} with an optional wall-clock budget in milliseconds ([budget_ms <= 0] or [None]
    disables it). If the budget runs out at depth [n], targets reached at earlier depths keep their
    paths, still-open targets are [Unreached], and [completed_depth] records the deepest step
    completely checked. *)

val search_reading_bounded :
  ?budget_ms:int ->
  Transition_system.t ->
  depth:int ->
  read:('a -> Z3.Model.model -> Symbolic.state -> 'w) ->
  'a target list ->
  ('a * outcome * 'w option) list * int
(** {!search_reading} with {!search_bounded}'s budget, and the deepest step completely searched. *)

val search_reading :
  Transition_system.t ->
  depth:int ->
  read:('a -> Z3.Model.model -> Symbolic.state -> 'w) ->
  'a target list ->
  ('a * outcome * 'w option) list
(** {!search}, also reading each reached target's model with [read]: the target's ID, the model and
    the state its condition was checked in (the last state of a state target's path, the pre-state
    of a step target's last step). Terms the target's condition (or the system's initial predicate)
    introduced, such as fresh constants with a fixed tag, can be evaluated there. [None] when the
    target was not reached. *)
