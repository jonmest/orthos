(** A spec as a symbolic transition system: an initial predicate over a state and a transition
    relation between a state, a step (the event and its params) and the next state, with exactly the
    semantics of the generated [step] function:

    - an event's rules are tried in rule order and the first whose guard holds fires (so a rule
      fires when its guard holds and no earlier rule's guard for the event does);
    - a transition moves to its target state with simultaneous updates that read the pre-state, and
      emits its commands in order, with arguments read in the pre-state;
    - a reject or ignore rule, and an event no guard matches, leave the state unchanged and emit
      nothing.

    Invariants are part of the initial predicate only: every valid initial state satisfies them, and
    whether later states do is what the engines built on this check (bounded model checking, and
    unbounded proofs over the same [init] and [trans]). *)

type t

val create : Symbolic.t -> t
val symbolic : t -> Symbolic.t

val events : t -> string list
(** The events the generated [step] accepts (those some rule handles), in the order it tries them.
*)

(** {1 Steps} *)

type step
(** One step's input: which event, and a term for every param of every event (only the chosen
    event's are meaningful). *)

val fresh_step : t -> tag:string -> step
(** Fresh constants, named ["event@tag"] and ["Event#param@tag"]. *)

val params_of : step -> string -> Symbolic.params
(** The step's params for an event. *)

val event_is : t -> step -> string -> Z3.Expr.expr

val as_event : t -> step -> string -> step
(** The step's terms, choosing the (handled) event instead: the event with the params the step holds
    for it, unconstrained unless the step chooses it too. *)

val same_input : t -> step -> step -> string -> Z3.Expr.expr
(** Both steps choose the event, with the same params: one input delivered twice. *)

val well_formed : t -> step -> Z3.Expr.expr
(** The step chooses a handled event, and state-typed params hold declared states. *)

(** {1 Rules}

    Rules are named by ID; the ID must be an event rule's. *)

val guard : t -> Symbolic.state -> step -> string -> Z3.Expr.expr
(** The rule's guard, with the step's params for its event. *)

val fires : t -> Symbolic.state -> step -> string -> Z3.Expr.expr
(** The step's event is the rule's and the rule is the first of that event's rules whose guard
    holds. *)

val tried : t -> Symbolic.state -> step -> string -> Z3.Expr.expr
(** The step's event is the rule's and no earlier rule of the event has a guard that holds: the
    generated [step] evaluates the rule's guard. *)

val unhandled : t -> Symbolic.state -> step -> Z3.Expr.expr
(** No rule of the step's event has a guard that holds. *)

val post : t -> Symbolic.state -> step -> string -> Symbolic.state
(** The state after the rule fires (unchanged for a reject or ignore). When the states count held
    resources ({!Symbolic.create}), the rule's commands update the counts in order: a command that
    acquires a resource adds a unit, one that releases it removes one (never going below none), and
    one that releases all of it leaves none. *)

(** When the states keep temporal monitors ({!Symbolic.create}), [post] also updates each: an
    absence's records that its scope is open (its trigger occurred, in this step or before, and
    nothing that ends the scope occurred since), a precedence's that its required occurrence
    occurred. At the start of a lifecycle, the initial state counts as entering its state. *)

val occurs : t -> Symbolic.state -> step -> Ears.Ast.occurrence list -> Z3.Expr.expr
(** A transition fires in the step and does one of the occurrences, as a temporal rule counts them
    (a reject or ignore does nothing). *)

val violates : t -> Symbolic.state -> step -> string -> Z3.Expr.expr
(** The step breaks the temporal rule (by ID; the states must keep its monitor): a transition fires
    that does what an absence forbids while its scope is open (and does not end the scope), or what
    a precedence allows only after an occurrence that did not occur before or in the step. *)

(** When the states track attempts of correlated commands ({!Symbolic.create}), [post] also updates
    each: a transition that applies a reply that could answer the tracked attempt (one carrying its
    key, or one carrying no key) settles it; one that emits the command with the tracked key makes
    it outstanding; one that emits the command while it stays outstanding supersedes it. A reject or
    ignore changes nothing, so a reply it drops leaves the attempt outstanding (an
    over-approximation: it never hides a stale reply). *)

val applies_stale : t -> Symbolic.state -> step -> command:string -> reply:string -> Z3.Expr.expr
(** The step applies a stale reply: it is [reply] to [command], carrying the key of the tracked
    attempt (any reply, when [reply] carries no key), the attempt is outstanding and superseded, and
    a transition fires. The states must track [command]'s attempts. *)

val held_before : t -> Symbolic.state -> string -> position:int -> string -> Z3.Expr.expr
(** The units of a resource held just before the rule's command at [position] (0-based in its
    command list) is emitted. *)

val stuck : t -> Symbolic.state -> Z3.Expr.expr
(** No event and params make a transition fire: whatever comes in is rejected, ignored or unhandled,
    so the state never changes again. Quantifies over each event's params. *)

(** How a state can deadlock, judged over the states some assumptions admit: whatever comes in, some
    transition can fire; a sink, where no transition can ever fire, so reaching it is a deadlock; or
    only some field values leave no transition enabled, so paths must show they are reached. *)
type exits = Always_some | Sink | Not_always

val exits : t -> Z3.Solver.solver -> Symbolic.state -> step -> string -> exits
(** [exits t solver s e name]: [solver] holds the assumptions over [s] (it gains the constraint that
    [s] is in state [name]), and [e] is a step. *)

val stuck_in : t -> string -> Symbolic.state -> Z3.Expr.expr
(** The state is in [name] and {!stuck}. *)

type branch = { rule : Ears.Ast.rule option; fires : Z3.Expr.expr; post : Symbolic.state }
(** One way a step can go: a rule (or no rule: unhandled), when it fires and the state after it.
    Exactly one branch fires for a well-formed step. *)

val branches : t -> Symbolic.state -> step -> branch list

val changes_state : branch -> bool
(** The branch is a transition rule: a reject, an ignore or an unhandled event leaves the state as
    it is. *)

val moves : t -> field:string -> down:bool -> Symbolic.state -> step -> Z3.Expr.expr
(** The step lowers the Int field ([down]), or raises it. *)

(** {1 Emitted commands} *)

type emission = {
  rule_id : string;
  command : string;
  position : int;
  args : Z3.Expr.expr list;
  emitted : Z3.Expr.expr;
}
(** A command a rule emits, at its position in the rule's command list, with its arguments read in
    the pre-state; [emitted] holds when the rule fires. *)

val emissions : t -> Symbolic.state -> step -> emission list
(** Every command any rule can emit in the step. *)

val emits : t -> Symbolic.state -> step -> string -> Z3.Expr.expr
(** The step emits the command (at any position). *)

val emits_in : t -> Symbolic.state -> step -> state:string -> string list -> Z3.Expr.expr
(** The state is in [state] and the step emits one of the commands: what a forbidden emission
    ([While in S, ... shall not emit ...]) rules out. *)

(** {1 The system} *)

val init : t -> Symbolic.state -> Z3.Expr.expr
(** The state is a valid initial state: the declared state and [where] predicate, empty collections,
    the invariants (which hold in every valid initial state), and no resource held; or, for a system
    made by {!with_init}, what its predicate says. *)

val with_init : t -> (Symbolic.state -> Z3.Expr.expr) -> t
(** The same transitions from other initial states: those the predicate admits (which may introduce
    constants of its own, such as the old entity a migrated state was made from: the engines read
    them as existential). Bounded model checking and Spacer then search and prove from these states.
*)

val with_rules : t -> Ears.Ast.spec -> t
(** The same states, events and initial states, stepped by the event rules of another spec: one with
    the same declarations whose rules handle the same events, such as a mutant. A step chooses an
    event as in [t]. Raises [Invalid_argument] if its rules handle other events. *)

val trans : t -> Symbolic.state -> step -> Symbolic.state -> Z3.Expr.expr
(** [trans t s e s'] holds when the generated [step], given [s] and the well-formed event [e],
    returns [s']. *)

(** {1 Reading paths} *)

val read_path :
  t ->
  Z3.Model.model ->
  states:Symbolic.state list ->
  steps:step list ->
  Ears.Finding.counterexample
(** The path a model of [init s0 /\ trans s0 e0 s1 /\ ...] describes; [states] has one more element
    than [steps]. *)
