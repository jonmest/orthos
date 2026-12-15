(** Request/reply completeness: a command that declares its replies ([Cmd(...) replies A | B])
    leaves the machine waiting for one of them. In every state the machine can be in while a reply
    is outstanding, each reply must be handled by a transition, [stay] or an explicit ignore;
    rejecting it, or leaving it unhandled, strands the machine.

    The states a reply can arrive in (the waiting states) are computed from the transition relation,
    over-approximately: the state a rule emitting the command leads to, and every state reachable
    from there by transitions on events that are not replies to the command, where a transition
    counts as possible in a state when its guard can hold there under the invariants. Each finding
    is a candidate for bounded model checking, which searches for a path that emits the command and
    then receives the reply in that state with no reply in between: the finding is reported with
    that path, or drops one severity level when no path within the depth exists. Every reply event
    answers every outstanding request: correlating a reply with one emission is not modelled. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
(** For each command with declared replies, each waiting state and each reply: an [unhandled-reply]
    error when the reply can be rejected or left unhandled there, naming the rejecting and emitting
    rules. A reply no rule handles at all is one error per command and reply. And for each command
    and non-terminal waiting state, an [ignored-reply] note listing the replies that only ignore
    rules handle there (a terminal state may not move, so ignoring a late reply is all it can do).
*)

val waiting : Smt.Triage.context -> Ears.Ast.reply_decl -> (string * Ears.Ast.rule list) list
(** The states a reply to the command can be outstanding in (see above), in declaration order, each
    with the rules that emit the command and lead there. *)

val since_emitted :
  Smt.Triage.context ->
  emitters:Ears.Ast.rule list ->
  replies:string list ->
  (Smt.Symbolic.state -> Smt.Transition_system.step -> Z3.Expr.expr) ->
  Smt.Bmc.after
(** The context of a step taken while a reply is outstanding: one of the [emitters] fired earlier,
    and none of the [replies] arrived since; [goal] is the step's own condition. *)
