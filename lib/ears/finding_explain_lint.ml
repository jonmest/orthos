open Finding_types

let contradiction : explanation =
  {
    name = "contradiction";
    meaning =
      "The static rules (invariants) cannot all hold at once: no state satisfies them. The rule \
       IDs form the unsat core.";
    fix =
      "Decide which requirement is wrong with the human. Do not delete or weaken an invariant to \
       make the contradiction disappear; if an existing or locked rule is in the core, report the \
       conflict instead of editing it.";
  }

let no_initial_state : explanation =
  {
    name = "no-initial-state";
    meaning =
      "No field values satisfy the initial where predicate together with the invariants that apply \
       in the initial state.";
    fix =
      "Relax the initial predicate, or fix the conflicting invariant's scope. The listed rule IDs \
       are the unsat core. Do not drop an invariant just to admit an initial state.";
  }

let dead_transition : explanation =
  {
    name = "dead-transition";
    meaning = "A rule's guard can never hold (given the invariants), so the rule can never fire.";
    fix =
      "Correct the guard if it is a mistake, or remove the rule if the behaviour is truly \
       impossible. If an invariant makes it impossible, check that the invariant is intended.";
  }

let forbidden_emit : explanation =
  {
    name = "forbidden-emit";
    meaning =
      "A rule can emit a command that a 'shall not emit' rule forbids in that state; the witness \
       is a state and event where it does.";
    fix =
      "Strengthen the transition's guard or remove the command from its emit list. Never delete \
       the prohibition to silence the finding.";
  }

let invariant_violation : explanation =
  {
    name = "invariant-violation";
    meaning =
      "A transition can leave a state that breaks an invariant. With a counterexample it is a path \
       from a valid initial state; without one it concerns states not reached within the search \
       depth (a warning: the invariant is not inductive).";
    fix =
      "Fix the transition (its updates) or strengthen its guard so it cannot break the invariant. \
       If no counterexample is reached, consider a stronger auxiliary invariant, or raise depth. \
       Never delete or weaken the invariant to silence the finding.";
  }

let redundant_invariant : explanation =
  {
    name = "redundant-invariant";
    meaning = "An invariant is implied by the other invariants, so it constrains nothing new.";
    fix =
      "Keep it if it documents an intent a reviewer wants stated; otherwise ask the human before \
       removing it. Never remove an invariant on your own.";
  }

let overlapping_guards : explanation =
  {
    name = "overlapping-guards";
    meaning =
      "Two rules for the same event can both apply to the same input, so the outcome would depend \
       on rule order. The witness is such an input.";
    fix =
      "Make the guards disjoint by adding the distinguishing condition to one of them. Do not rely \
       on rule order.";
  }

let coverage_gap : explanation =
  {
    name = "coverage-gap";
    meaning =
      "Some state and input has no rule: the event would be unhandled there. The witness (and \
       state/event) is an uncovered case. A note means only unreached states are uncovered.";
    fix =
      "Decide what should happen and add a rule: a transition or stay, shall reject with \
       \"reason\" for invalid input, or shall ignore because \"reason\" for harmless input. Never \
       add an ignore without a real reason.";
  }

let unreachable_state : explanation =
  {
    name = "unreachable-state";
    meaning =
      "No path of up to the search depth from a valid initial state reaches this declared state.";
    fix =
      "Add the missing transition into the state, or remove the state if it is dead. If it is \
       reachable only by a longer path, raise depth.";
  }

let deadlock : explanation =
  {
    name = "deadlock";
    meaning =
      "A reachable non-terminal state where no event can make a transition fire: everything is \
       rejected, ignored or unhandled from there on.";
    fix =
      "Add a transition out of the state, or declare it terminal if the lifecycle really ends \
       there. The counterexample is the path that gets stuck.";
  }

let terminal_exit : explanation =
  {
    name = "terminal-exit";
    meaning =
      "A rule can change the state or a field while in a declared terminal state, which must be \
       final.";
    fix =
      "Restrict the rule so it does not fire in the terminal state, or use shall stay with only \
       commands. If the state should not be terminal, change the terminal declaration only with \
       the human's agreement.";
  }

let suggested_invariant : explanation =
  {
    name = "suggested-invariant";
    meaning =
      "A note, not a problem: Spacer proved the safety rule holds in every reachable state, and \
       found an inductive invariant that implies it.";
    fix =
      "Optionally add the suggested invariant as a rule, so the proof becomes a local one-step \
       check and stays fast. Skip it if the note says the language cannot state it.";
  }

let unhandled_reply : explanation =
  {
    name = "unhandled-reply";
    meaning =
      "A reply that a command declares can arrive in a state where the request is still \
       outstanding, and a rule rejects it there or no rule matches; the machine then keeps waiting \
       for a reply that has already come.";
    fix =
      "Handle the reply in that state with a transition (for example to a failure state) or shall \
       stay, or with shall ignore because if dropping it is intended. Do not tighten the reply's \
       guard with input validation the sender cannot act on.";
  }

let ignored_reply : explanation =
  {
    name = "ignored-reply";
    meaning =
      "A note, not a problem: in a non-terminal state where a request is outstanding, its replies \
       are only ever ignored, so the request goes unanswered there.";
    fix =
      "Confirm the ignore is intended (a cancelled or superseded request, for example); otherwise \
       handle the reply with a transition.";
  }

let missing_timeout : explanation =
  {
    name = "missing-timeout";
    meaning =
      "A waiting state entered by emitting a command with replies has no timeout event handler \
       (TimerFired or an event marked timeout), so an unanswered external request can leave the \
       entity stuck indefinitely.";
    fix =
      "Add a TimerFired (or `timeout`-marked) event transition out of this state, or declare \
       `waits indefinitely <State>` in the domain block if waiting forever is intended.";
  }

let unsound_set_status : explanation =
  {
    name = "unsound-set-status";
    meaning =
      "A rule forces a sub-machine into a state with set_status, but the child's invariants for \
       that state constrain the child's own fields, and a sub-machine value holds only its status, \
       so the parent cannot establish them.";
    fix =
      "Create the child in its initial state and let it advance through its own events, or, if the \
       parent only observes the child, record what it observes in a field of its own (a Set of \
       keys, for example).";
  }

let leaked_obligation : explanation =
  {
    name = "leaked-obligation";
    meaning =
      "A path from a valid initial state ends in a terminal state while a resource a command \
       acquired (`acquires r`) is still held: nothing released it (`releases r`, `releases all r`) \
       on the way. The counterexample is the path; the first rule ID entered the terminal state, \
       the others acquired the resource on it.";
    fix =
      "Release the resource on that path, usually by emitting the releasing command in the rule \
       that cancels or completes (a compensation step), or declare that a command which uses the \
       resource up (shipping reserved stock, for example) releases it. Never drop the `acquires` \
       declaration to silence the finding.";
  }

let release_without_acquire : explanation =
  {
    name = "release-without-acquire";
    meaning =
      "A rule emits a command that releases one unit of a resource (`releases r`) on a path where \
       none is held: it gives back something the entity never took, or took and already gave back.";
    fix =
      "Emit the release only on paths that acquired the resource, by narrowing the rule's guard or \
       moving the command. If the command gives back whatever is held, declare it `releases all \
       r`.";
  }

let non_idempotent : explanation =
  {
    name = "non-idempotent";
    meaning =
      "An event marked `at-least-once` can be delivered twice in a row with the same params, and \
       the duplicate is not harmless: a rule handles it again and changes the state or emits \
       commands a second time (a second lock, a second charge). The counterexample's last two \
       steps are the original and the duplicate.";
    fix =
      "Make the duplicate a no-op: narrow the guard so the rule cannot fire on its own post-state \
       (for example `not (sku in reserved_skus)`), and handle the repeat with `shall ignore \
       because \"duplicate delivery\"`. Remove `at-least-once` only if the shell really \
       deduplicates the event.";
  }

let effect_before_persist : explanation =
  {
    name = "effect-before-persist";
    meaning =
      "A rule emits an `irreversible` command before the command that `persists` the state, or \
       emits no such command. The shell executes commands in order and can crash between any two: \
       after a crash right after the effect, the entity is still at its last saved state, so the \
       event, delivered again, fires the same rule from the same state and the effect happens a \
       second time (a second transfer, a second refund). The counterexample's last step is the \
       rule firing. It is an error when the event is `at-least-once` (the transport redelivers it \
       after a crash) and a warning otherwise (the next delivery of the same event repeats it).";
    fix =
      "Emit the `persists` command before every irreversible command, so that a crash after the \
       effect finds the new state saved and the redelivery is a duplicate (which `non-idempotent` \
       checks). Commands emitted after the state is saved are lost if the shell crashes before \
       running them, unless it dispatches them from an outbox saved with the state and retries \
       them, so give the receiver an idempotency key. Never drop `irreversible` to silence the \
       finding.";
  }

let order_dependent : explanation =
  {
    name = "order-dependent";
    meaning =
      "Two replies to one command can both arrive while it is outstanding (a late capture after a \
       decline, a duplicate verdict), and the outcome depends on which comes first: in one order \
       the first reply moves the state and the second then finds no rule, so it is dropped, and \
       the other order ends in a different state or emits different commands. The counterexample \
       ends with the two replies in that order; the other order, from the same state with the same \
       params, follows it.";
    fix =
      "Say what happens when the dropped reply arrives late, in the state the first one leads to: \
       a transition or `stay` that compensates (for example refund a capture that arrives after a \
       decline), or `ignore because` or `reject with` when dropping it is intended. Then both \
       orders are deliberate.";
  }

let temporal_violation : explanation =
  {
    name = "temporal-violation";
    meaning =
      "A path from a valid initial state breaks a temporal rule: its last step does what an \
       absence rule forbids once its trigger has occurred (`After P, the system shall never Q`, or \
       `shall not Q until R` before R), or what a precedence rule allows only after an occurrence \
       that has not happened yet (`The system shall Q only after P`). The counterexample is the \
       path; the first rule ID is the temporal rule, the second the rule that fired in its last \
       step.";
    fix =
      "Make the rule that fired unable to do that on such a path: narrow its guard to states that \
       only come before the trigger (an absence) or only after the required occurrence (a \
       precedence), often a state or a field the path sets. Weaken the temporal rule only with the \
       human's agreement.";
  }

let stale_reply : explanation =
  {
    name = "stale-reply";
    meaning =
      "A command declares `replies A | B correlated by k`: every emission is a new attempt, and a \
       reply to an earlier attempt may still arrive after the command was emitted again (after a \
       retry, a rollback or a re-entry). The counterexample emits the command, emits it again \
       while the first attempt is unanswered, and then a rule applies a reply that answers the \
       first attempt to the second: it carries the first attempt's key, or no key at all, so it \
       cannot be told apart. The first rule ID applied it, the others emitted the command.";
    fix =
      "Give the reply the key as its first param (`E(g: Int)`), apply it only when the key is \
       current (`g == k` in the guard of every rule that acts on it), and ignore it otherwise \
       (`shall ignore because \"a stale reply\"`). If the two attempts carried the same key, give \
       every emission a new one (`set k = k + 1 and emit Cmd(k + 1)`). Never drop `correlated by` \
       to silence the finding.";
  }

let timer_race : explanation =
  {
    name = "timer-race";
    meaning =
      "A timer (TimerFired, or an event marked `timeout`) guards a request with replies, and \
       nothing makes the timer and the reply exclusive: the timer can fire early (a slow network, \
       a pause) while the reply is in flight, and the reply can still arrive after it; or the \
       reply can arrive just before the timer fires, which then fires stale. An error when the \
       second event fires again the handler written for the waiting state (a ship after the \
       timeout refunded, a refund after the order shipped, a second grant), so both outcomes take \
       effect; a warning when no rule handles a stale timer. The counterexample ends with the two \
       events in the racing order; the on-time order, from the same state with the same params, \
       follows it. A late reply no rule handles after the timeout is an `unhandled-reply`.";
    fix =
      "Confine the waiting state's handlers to it (`if status == Waiting`), and give the late \
       event a rule of its own in the state the first one leads to: `ignore because \"a stale \
       timer\"`, `ignore because \"a reply after the timeout\"`, or a transition that compensates \
       (refund a charge that lands after the timeout). If the timer is retried, give it a \
       generation param and guard it like a correlated reply.";
  }

let correlation_mismatch : explanation =
  {
    name = "correlation-mismatch";
    meaning =
      "A rule emits a command whose replies are correlated by a field k with a key other than the \
       value k has after the step (for example `set gen = gen + 1 and emit Load(gen)`: emit \
       arguments read the pre-state). Its replies carry that key back, so a rule that checks `g == \
       k` ignores every one of them as stale and the entity waits forever. The witness, or the \
       counterexample's last step, is such an emission.";
    fix =
      "Emit the key's new value: `set gen = gen + 1 and emit Load(gen + 1)`. If the rule should \
       not start a new attempt, do not change the key in it.";
  }

let range_violation : explanation =
  {
    name = "range-violation";
    meaning =
      "A rule sets a field of a range type (`type Percent = Int in 0..100`), or passes a command \
       argument of one, a value outside the range. Lint assumes the range of every input (event \
       params, configuration values) and of every stored field, so this is where a value leaves \
       it. With a counterexample, the path's last step makes the value; as a warning, only states \
       not reached within the depth do (the witness is such a state). The generated code refuses \
       to build the value, so the step would fail at run time.";
    fix =
      "Guard the rule so that the value stays in the range (for example `pct + step <= 100` in the \
       guard), clamp it with two rules, or widen the type's range if the value is legitimate. Do \
       not change the field to a plain Int to silence the finding.";
  }

let vacuous_rule : explanation =
  {
    name = "vacuous-rule";
    meaning =
      "A warning: a transition rule's guard can hold under the invariants, but Spacer proved that \
       it holds in no reachable state, so the rule never fires on any path. The message names the \
       inductive invariant that rules the guard out, which explains why (there is no path to \
       show). Reject and ignore rules are never reported: refusing an input that cannot arrive is \
       a deliberate safety net. Rules that can only fire in states already reported \
       `unreachable-state` are not reported again.";
    fix =
      "Decide with the human whether the rule should ever fire. If it should, the invariant shown \
       says what blocks it: fix the guard, or the rules that should lead to such a state. If it is \
       a deliberate safety net, make it a `reject with` or an `ignore because`, or remove it.";
  }

let counter_decreases : explanation =
  {
    name = "counter-decreases";
    meaning =
      "An error: a field declared a `counter` (`attempts: Int counter`) goes down on the last step \
       of the counterexample shown, a path from a valid initial state. A counter never decreases: \
       retries, versions and sequence numbers that go back let an old request or reply pass for a \
       new one. With no path within the depth, Spacer proves that no reachable step lowers it.";
    fix =
      "Fix the update in the rule named, so that the field only stays or grows. If the field may \
       legitimately go down (a reset), it is not a counter: drop the role, and state what does \
       hold as an invariant.";
  }

let vacuous_invariant : explanation =
  {
    name = "vacuous-invariant";
    meaning =
      "A warning: an invariant that constrains nothing. Either it reads `not A or C` (for example \
       `status != S or C`) and its antecedent A holds in no reachable state (proved by Spacer), so \
       C is never actually required; or the field types and configuration bounds alone imply it, \
       so it is always true. An invariant that other invariants imply is a `redundant-invariant` \
       instead, which names them.";
    fix =
      "If A should be reachable, the rules that should lead there are wrong: fix them. If A is \
       meant to be impossible, say so directly with the invariant `not A`, which is stronger and \
       checked. A tautology states nothing: write what was meant, or remove it with the human's \
       agreement.";
  }

let vacuous_temporal : explanation =
  {
    name = "vacuous-temporal";
    meaning =
      "A warning: a temporal rule's trigger never occurs, so the rule is satisfied vacuously and \
       protects nothing. For `After P, ...` no reachable step does P (and the initial state is not \
       P); for `The system shall Q only after P`, no step does Q. Spacer proved it. Triggers that \
       only enter states already reported `unreachable-state` are not reported again.";
    fix =
      "Check the names first: a trigger naming the wrong state, event or command is the usual \
       cause. If the trigger should happen, fix the rules that should do it. If the rule guards \
       against a future change on purpose, keep it and say so in a comment.";
  }

let redundant_rule : explanation =
  {
    name = "redundant-rule";
    meaning =
      "A warning: two rules for one event overlap, but every input the first named rule matches, \
       the second matches too, with the same outcome (the same target, field updates and commands, \
       or the same reject or ignore reason). Which rule fires makes no difference, so this is \
       reported instead of `overlapping-guards`; the first named rule adds nothing.";
    fix =
      "Delete the redundant rule, or narrow it if it was meant to do something the other rule does \
       not.";
  }

let unstated_guarantee_lost : explanation =
  {
    name = "unstated-guarantee-lost";
    meaning =
      "A warning from `orthos diff`: a fact held in every reachable state of the old spec (proved, \
       whether an invariant stated it or only `orthos harden --only questions` found it), and the \
       new spec breaks it on the path shown. The new spec does not state the fact, so no other \
       check notices: code and people relying on it break silently.";
    fix =
      "If the change is intended, confirm it with the human. If not, fix the rule that fires in \
       the path's last step. To keep the fact from now on, add it as an invariant: the finding \
       shows it in spec syntax.";
  }

let fn_precondition : explanation =
  {
    name = "fn-precondition";
    meaning =
      "A rule (its guard, an update or a command argument) or an invariant calls a pure function \
       with arguments its `requires` does not allow. The generated core checks the contract at \
       every call, so on such a path the step fails with a contract violation instead of moving \
       the entity; and the checks assume the function's `ensures` only where its `requires` holds. \
       The finding names the function and the clause; the counterexample is a path to the call, \
       its last step the one that makes it (for an invariant, the state it is evaluated in). A \
       call in the right operand of `and` or `or` is made only when the left operand lets it be, \
       as in the generated code.";
    fix =
      "Call the function only where its contract allows it: add the missing condition to the \
       rule's guard before the call (`if period_days > 0 and refund(...) > 0`), or keep the fields \
       in range with an invariant the rules preserve. Weaken the `requires` only if the \
       implementation really accepts those arguments.";
  }

let unrealizable_contract : explanation =
  {
    name = "unrealizable-contract";
    meaning =
      "A pure function's `ensures` admits no result for some arguments its `requires` allows (the \
       witness): no implementation can meet the contract there. Lint assumes the `ensures` of \
       every call, so a call with such arguments would make every check that relies on it hold \
       vacuously; the generated core rejects every result the function returns for them.";
    fix =
      "Make the contract satisfiable: add the missing condition to the `requires` (`0 <= paid` \
       when the result must lie between 0 and paid), or weaken the `ensures` to what an \
       implementation can guarantee for every argument it accepts.";
  }

let non_inductive_invariant : explanation =
  {
    name = "non-inductive-invariant";
    meaning =
      "A warning: the stated invariants are not inductive. Generated `restore` accepts every \
       record that satisfies the field types and the stated invariants, and from the record in the \
       witness one step (the event and params shown, firing the second rule ID) breaks the \
       invariant named first. Paths from `create` may never reach such a record (the message says \
       whether Spacer proved that, or how deep paths were searched), so only records written \
       outside `step` hit it: a hand-written row, a bug elsewhere, an old version. It also limits \
       `orthos diff --require equivalent`, whose proofs rest only on the inductive part of the \
       invariants.";
    fix =
      "Add the strengthening the message shows (Spacer's inductive invariant, ready to paste as a \
       rule) so that `restore` refuses such records, or strengthen the invariants yourself until \
       every step preserves them. Do not weaken the invariant to silence the warning.";
  }

let critical_unproved : explanation =
  {
    name = "critical-unproved";
    meaning =
      "An error: the rule is marked `@critical`, so it must be proved for every reachable state, \
       but lint only model-checked it to a depth (or checked one step from valid states). No path \
       within that depth breaks it, yet a longer one might: without the mark, a refactoring that \
       turns a proof into a bounded check would pass CI silently. The notes for the same rule say \
       why Spacer did not prove it (it gave up, or the proof budget ran out).";
    fix =
      "Give the prover what it needs: state the inductive invariant the proof is missing (a \
       `non-inductive-invariant` warning may show it), simplify the rule's arithmetic, or raise \
       `--proof-timeout` / `--proof-budget`. Remove `@critical` only if the rule really does not \
       need a proof.";
  }

let critical_assumes_contract : explanation =
  {
    name = "critical-assumes-contract";
    meaning =
      "A warning: the rule is marked `@critical` and is proved, but only assuming the `ensures` of \
       the pure functions the message names. Their implementations live in the host language, so \
       the proof holds only for implementations that meet those contracts; lint cannot check that.";
    fix =
      "Cover each named function with the generated property tests and trace replay (`orthos \
       trace` reports `trace-contract-violation`), or move the decision the rule depends on out of \
       the host function into the spec so the proof no longer needs the contract.";
  }

let unknown : explanation =
  {
    name = "z3-unknown";
    meaning =
      "Z3 gave up (resource limit or undecidable fragment); this is not a verdict on the spec.";
    fix =
      "Simplify the offending guard or invariant (fewer interacting Int operations), or lower \
       depth. Re-run before concluding anything.";
  }
