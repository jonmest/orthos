(** The largest inductive subset of candidate lemmas (Houdini, Flanagan and Leino 2001): the
    candidates that hold in every valid initial state and that every transition preserves, given all
    of them. Plain SMT, no search, so it works where Spacer does not, such as with pure functions
    (their contracts are instantiated at each call). Every lemma kept holds in every reachable
    state. *)

exception Out_of_time

val inductive_subset :
  Transition_system.t ->
  deadline:float ->
  ('k * (Symbolic.state -> Z3.Expr.expr)) list ->
  ('k * (Symbolic.state -> Z3.Expr.expr)) list
(** The candidates kept, in their order. [deadline] is a [Unix.gettimeofday] time; raises
    {!Out_of_time} once it passes, or when Z3 gives up. *)

val certificate :
  Transition_system.t ->
  timeout_ms:int ->
  (Symbolic.state -> Z3.Expr.expr) list ->
  Chc.certificate option
(** The candidates {!inductive_subset} keeps within [timeout_ms], as a certificate (inductive on its
    own); [None] when it keeps none, or runs out of time. *)
