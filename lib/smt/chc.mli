(** Unbounded safety proofs: a transition system as constrained Horn clauses, solved by Z3's Spacer
    engine.

    One relation [reach] over a state's {!Symbolic.terms} holds in every reachable state:

    - [init(s) => reach(s)];
    - for every branch that changes the state,
      [reach(s) /\ well_formed(e) /\ fires(s, e) => reach(post(s, e))];
    - the query: is [reach(s) /\ bad(s)] (or a bad step from [s]) satisfiable?

    Spacer either refutes the query with an inductive invariant (a certificate), finds a derivation
    (a path to a bad state), or gives up. A certificate counts only once an ordinary SMT check
    confirms it independently: it holds in every valid initial state, every branch preserves it, and
    it excludes the bad states. *)

(** What must never happen in a reachable state. *)
type bad =
  | Bad_state of (Symbolic.state -> Z3.Expr.expr)
  | Bad_step of (Symbolic.state -> Transition_system.step -> Z3.Expr.expr)
      (** a well-formed step from the state *)

type certificate
(** An inductive invariant that excludes the bad states, as a conjunction of lemmas over any state.
*)

val lemmas : certificate -> Symbolic.state -> Z3.Expr.expr list
(** The certificate's lemmas over a state, in a fixed order. *)

type outcome =
  | Proved of certificate  (** checked: no reachable state is bad *)
  | Reachable of int
      (** a path of this many steps from a valid initial state reaches a bad state (or the pre-state
          of a bad step) *)
  | Unknown of string  (** Spacer gave up, with the reason *)

val default_timeout_ms : int
(** The default time per property, in milliseconds. *)

val default_budget_ms : int
(** The default time for proving all of a spec's or system's properties, in milliseconds: the one
    default shared by [lint], [gen] and the language server. *)

val prove : Transition_system.t -> timeout_ms:int -> ?known:certificate list -> bad -> outcome
(** [known] are certificates of other properties, or other lemmas that are inductive on their own
    (each, so their conjunction is too): when their conjunction already excludes the bad states, it
    is the certificate, and Spacer does not run. *)

val by_lemmas :
  Transition_system.t -> timeout_ms:int -> certificate list -> bad -> certificate option
(** The certificates' conjunction, when it already excludes the bad states (each must be inductive
    on its own, as {!prove}'s [known]). No Spacer. *)

val of_lemmas : Transition_system.t -> (Symbolic.state -> Z3.Expr.expr list) -> certificate
(** Lemmas over any state as a certificate, such as invariants that are inductive together.
    Unchecked: only for lemmas known to be inductive. *)

val minimize :
  Transition_system.t ->
  timeout_ms:int ->
  inductive:(Symbolic.state -> Z3.Expr.expr list) ->
  goal:(Symbolic.state -> Z3.Expr.expr list) ->
  bad ->
  certificate ->
  certificate option
(** Fewer of the certificate's lemmas that still prove the property, given [inductive] (lemmas known
    to be inductive on their own, such as the spec's inductive invariants) and keeping [goal]
    inductive too (such as the rule being proved): those that exclude the bad states, and those
    preserving them (and [goal]) needs, transitively; then without the ones that [inductive], [goal]
    and the others imply. Checked; [None] when the result does not check, and the caller can still
    use the whole certificate. All of its solver calls together take at most about [timeout_ms]. *)
