(** Timer races (ASYNC-02): a timer and the reply it guards both arrive.

    A timer is an event marked [timeout], or named [TimerFired]. Time is not modelled: the
    transition system enables a timer whenever a rule handles it, like any other event, so it can
    fire early (a slow network, a pause) while a reply is in flight, and nothing stops the reply
    from arriving after it. Nor does anything cancel the timer when the reply comes first. In a
    waiting state ({!Replies.waiting}) where both a timer and a reply to the request are handled by
    transitions, there are two races:

    - a late reply: a transition on the timer ends the wait (it leaves the state without sending the
      request again), and the reply then arrives;
    - a stale timer: a transition on the reply ends the wait, and the timer then fires.

    Either is a bug when the late event, which delivered on time in the waiting state would fire one
    of its handlers there, fires a handler written for the waiting state again after the wait ended:
    both outcomes take effect (a shipment after the timeout refunded, a refund after the order
    shipped, a second grant), and the message names the [irreversible] commands that handler emits.
    Late events are compared with the same params as on time, so a timer or reply carrying a
    generation that the guards check ([g == gen]) is only late when it answers the attempt the wait
    was for. A stale timer that no rule handles is reported too; a late reply that no rule handles
    is an [unhandled-reply] ({!Replies}), not reported again here.

    Each finding is a candidate for bounded model checking, which searches for a path that emits the
    request, reaches the waiting state with no reply in between and then delivers the two events in
    the racing order: the finding is reported with that path and the on-time order from the same
    state, or drops one severity level when no path within the depth exists. Invariant violations
    and leaked obligations on such paths are found by the safety and obligation checks, which
    explore the same unrestricted timers. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
(** For each command with declared replies, each waiting state, each handled timer and each handled
    reply: a [timer-race] error when the late reply fires a handler of the waiting state again after
    a timer transition ended the wait, a [timer-race] error when the stale timer does so after a
    reply transition, and a [timer-race] warning when no rule handles the stale timer there. *)
