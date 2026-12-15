(** Order dependence between the replies to one command. A command that declares several replies
    ([Cmd(...) replies A | B]) expects one of them. When they come through an asynchronous channel
    (both are marked [at-least-once]: webhooks, a queue), which redelivers and does not keep order,
    both can arrive (a late capture after a decline, a retried request answered twice), in either
    order. A reply on a synchronous channel (an RPC result) is the only one, and is not checked.

    Two replies are order-dependent in a waiting state ({!Replies.waiting}) when, from the same
    state with the same params, handling [A] then [B] ends in another state or emits other commands
    (as a multiset) than [B] then [A]. That is a bug when it happens by accident: in one order a
    transition handles the first reply and no rule matches the second, which the generated [step]
    then drops as unhandled. A second reply handled by any rule, a [reject] or an [ignore] included,
    is a decision the spec made, and is not reported.

    For each command with two or more such replies, each waiting state and each ordered pair of
    them, an [order-dependent] finding when the first reply's transition can be followed by the
    second, dropped, with a different outcome in the other order. Bounded model checking searches
    for a path that emits the command, reaches the state with no reply in between and then delivers
    both replies: the finding is an error with that path and the other order from the same state, or
    a warning when no path within the depth exists. *)

val candidates : Smt.Triage.context -> Smt.Triage.candidate list
