# Read and Fix `orthos lint` Findings

`orthos lint` is your primary feedback loop while writing or editing a `.orthos` spec. Every finding gives you:

- a **severity** (`error`, `warning`, or `note` — only errors fail the command with exit code 1),
- a **kind** in brackets (like `[overlapping-guards]`),
- the **rule IDs** involved and file/line location,
- a concrete **witness** (field and parameter values that trigger the problem), and often a **counterexample** (the shortest sequence of events from a valid initial state).

---

## Run `orthos lint`

```bash
orthos lint payment.orthos
```

Useful flags when tuning checks:

- `--depth N` (default `8`): how many steps from valid starting states Orthos searches for counterexamples. Use `--depth 0` to run fast one-step checks only.
- `--proof-timeout S` (default `3`): seconds per safety rule for full-reachability proofs. `0` disables them.
- `--proof-budget S` (default `10`): total seconds across all safety rules for full-reachability proofs.
- `--format json`: emit one structured JSON report on stdout (ideal for scripts and AI agents).

---

## How to fix the most common findings

### `overlapping-guards` (two rules match the same input)

**What it means:** Two rules for the same event can both match the witness input. Generated code picks the first matching rule in file order, which makes behavior fragile if rules are reordered.

**How to fix:** Make the guards mutually exclusive by adding the distinguishing condition to one of them:

```text
// Before (overlaps when amount == 100 and kyc_verified == false):
[R-01] When Fund(deposit_amount) occurs, if status == Created and deposit_amount == amount, ...
[R-02] When Fund(deposit_amount) occurs, if status == Created and not kyc_verified, ...

// After (disjoint):
[R-01] When Fund(deposit_amount) occurs, if status == Created and kyc_verified and deposit_amount == amount, ...
[R-02] When Fund(deposit_amount) occurs, if status == Created and not kyc_verified, ...
```

### `coverage-gap` (unhandled input)

**What it means:** In some state, an event with the witness parameters matches no rule, so `step` will return `unhandled`.

- If a path from a valid initial state reaches that state, it is a **warning**.
- If no path within `--depth` reaches that state, it drops to a **note** (notes never fail a run).

**How to fix:** Decide what the system should do for that case and add a rule:

- A normal transition or `shall stay`,
- `the system shall reject with "clear reason"` for invalid caller input, or
- `the system shall ignore because "clear reason"` for harmless inputs like duplicates or stale webhooks.

### `invariant-violation` or `forbidden-emit`

**What it means:** A transition rule can leave the entity in a state that breaks a `shall have` rule, or emits a command forbidden by a `shall not emit` rule.

- With a **counterexample**: it is an **error** — a real sequence of events from a valid start state triggers the bug.
- Without a counterexample (**warning**): the transition can only break the rule starting from a state that was not reached within `--depth`.

**How to fix:**

1. Fix the transition's `set` updates or tighten its `if` guard so it cannot break the rule.
2. If the finding is a warning from an unreachable state, add a state invariant (`While in S, ...`) that rules out that impossible state — or check if `suggested-invariant` already gives you the exact rule to add.
3. **Never delete or weaken a safety rule** just to silence a finding.

### `deadlock` and `terminal-exit`

- **`deadlock`:** A reachable non-terminal state has no event/parameter combination that can fire a transition — the entity is stuck forever.
  - **Fix:** Add an outgoing transition, or list the state in `terminal ...` if the lifecycle truly ends there.
- **`terminal-exit`:** A rule changes `status` or mutates a field while in a `terminal` state.
  - **Fix:** Exclude the terminal state from the rule's guard (or use `shall stay` with no field updates if it only needs to emit a command like `Ack`).

### `unreachable-state`

**What it means:** No path within `--depth` steps reaches this declared state.

**How to fix:** Add a transition into the state, remove it if obsolete, or raise `--depth` if reaching it genuinely requires more than 8 steps.

### `non-idempotent` (duplicate delivery bug)

**What it means:** An `at-least-once` event delivered twice in a row with the same parameters changes state or emits commands a second time.

**How to fix:** Guard the transition with a condition its own update makes false (e.g., `not (sku in reserved_skus)` when adding `sku`), and add a matching `shall ignore because "duplicate delivery"` rule.

### `effect-before-persist` (crash-ordering bug)

**What it means:** A rule emits an `irreversible` command before its first `persists` command (or emits no `persists` command at all).

**How to fix:** Put the `persists` command first in the `and emit ...` list. Make sure your shell persists the state (and, if needed, enqueues follow-up commands in an outbox) before executing irreversible side effects.

### `unhandled-reply` and `order-dependent`

- **`unhandled-reply`:** A reply to an in-flight command can arrive in a waiting state where it is rejected or unhandled, leaving the workflow stuck waiting.
  - **Fix:** Handle the reply with a transition (e.g., to a failure/cancelled state), `stay`, or `shall ignore because "..."`.
- **`order-dependent`:** Two `at-least-once` replies to the same command can both arrive; in one order the second reply is dropped silently, producing a different outcome than the other order.
  - **Fix:** Add an explicit rule for the late reply in the state the first reply transitions to (either compensating, such as refunding a late capture, or explicitly ignoring it).

### `timer-race`

A timer guards a request (`Ship(...) replies Delivered | ShipFailed`, with `When TimerFired occurs, if status == Shipping, ...`). Time is not modelled, so the timer can fire early while the reply is in flight, and nothing cancels it when the reply comes first.

- **Late reply:** the counterexample fires the timer, which ends the wait, and the reply then arrives and fires the handler written for the waiting state again (a shipment recorded after the timeout refunded).
- **Stale timer:** the reply ends the wait, and the timer then fires the timeout handler again (a refund after the order shipped). A stale timer that no rule handles is a warning.
  - **Fix:** confine the waiting state's handlers to it (`if status == Shipping`), and give the late event a rule of its own where the first one leads: `ignore because "a stale timer"`, `ignore because "a reply after the timeout"`, or a compensating transition (recall a shipment that lands after the refund). A timer shared between waits takes the wait's generation (`TimerFired(g)`, `g == gen`).

### `stale-reply` and `correlation-mismatch`

These come from a command declared `replies A | B correlated by gen` (see [Correlated replies](../reference/spec-language.md#correlated-replies)).

- **`stale-reply`:** The counterexample emits the command, emits it again (a retry, a rollback, a re-entry) while the first attempt is unanswered, and then a rule applies a reply that answers the first attempt to the second one.
  - **Fix:** Give the reply the key as its first param (`Loaded(g: Int)`), add `g == gen` to every rule that acts on it, and ignore it otherwise (`shall ignore because "a stale reply"`). If the message says both attempts carried the same key, give each new attempt a new one (`set gen = gen + 1 and emit Load(gen + 1)`).
- **`correlation-mismatch`:** A rule emits the command with the key's old value: emit arguments read the state before the step, so `set gen = gen + 1 and emit Load(gen)` sends the previous generation and every reply looks stale.
  - **Fix:** Emit `Load(gen + 1)`.

### `leaked-obligation` and `release-without-acquire`

- **`leaked-obligation`:** A path reaches a `terminal` state while still holding a resource acquired via `acquires r`.
  - **Fix:** Emit the releasing command (`releases r` or `releases all r`) along that cancellation/completion path.
- **`release-without-acquire`:** A rule emits `releases r` when zero units of `r` are held.
  - **Fix:** Narrow the guard so it only fires when `r` was acquired, or mark the command `releases all r` if it is an idempotent cleanup.

### `temporal-violation`

- **`temporal-violation`:** The counterexample's last step breaks a temporal rule: it does something an absence rule (`After P, the system shall never Q.`) forbids once P happened, or something a precedence rule (`The system shall Q only after P.`) allows only once P happened. The first rule ID is the temporal rule; the second is the rule that fired in the last step.
  - **Fix:** Narrow the guard of the rule that fired so it cannot fire on such a path. A state or field the path sets on the way (for example a state only reachable through P) usually tells the two situations apart. Do not weaken the temporal rule without the owner's agreement.

### `suggested-invariant` (note)

**What it means:** Not an error! Orthos proved your safety rule holds for all reachable states using its deeper reachability prover, and extracted the exact extra invariant that makes the proof instantaneous on every future run.

**How to fix:** Optionally copy the suggested rule into your spec to make future `orthos lint` runs faster and locally checkable.
