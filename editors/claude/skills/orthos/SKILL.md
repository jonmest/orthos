---
name: orthos
description: Use when writing, changing or reviewing an Orthos spec (a .orthos file), or when asked to generate a verified core from one. Teaches the loop - draft the spec, lint it, fix findings by rule ID without weakening invariants, show the human the review, then generate the core and write only the shell around it.
---

# Working with Orthos specs

Orthos checks an EARS state-machine spec (`*.orthos`) with Z3 and bounded model
checking, then generates a pure core (state and event types, a `step` function)
from it. The spec is what a human signs off on. The generated core is never
edited by hand.

You reach Orthos either through its MCP tools (`orthos_lint`, `orthos_review`,
`orthos_diff`, `orthos_equiv`, `orthos_refine`, `orthos_simplify`, `orthos_mutate`, `orthos_report`, `orthos_questions`, `orthos_check_locks`, `orthos_migrate_check`, `orthos_gen`, `orthos_verify`, `orthos_explain`) or through the CLI with
`--format json`. They return the same report. If neither is available, run
`orthos lint FILE --format json`.

## The loop

1. **Draft or modify the spec.** Start from the human's requirements. Give every
   rule a stable ID (`[POL-01]`). When changing an existing spec, change as
   little as you can and keep every existing rule ID.
   Before the per-entity rules, write down what must never happen across the
   whole system: a seat sold twice, more refunded than was paid, a charge
   with nothing to show for it. State each one as an invariant, in a
   `.system` file when it relates two entities or counts them (see
   "Invariants across entities"). A guarantee that only tests cover is not
   proved, locked or diffed, so a later change can break it unnoticed.
2. **Lint.** Run `orthos_lint` (or `orthos lint FILE --format json`) after every
   edit. Work on errors first, then warnings. Notes never fail a run.
3. **Fix each finding from its evidence.** Every finding has a `kind`, the
   `rules` involved, a `line`, a `witness` (concrete values that show the
   problem) and often a `counterexample` (the path of events from a valid
   initial state). Call `orthos_explain` with the `kind` for what it means and
   how it is typically fixed. Change the spec so the witness no longer
   happens, then lint again. Repeat until `ok` is true and no warning is left
   that you cannot justify.
   A clean lint says the rules agree with each other, not that they say
   everything: ask the questions next (see "Questions and unstated
   guarantees").
4. **Show the human the review.** Run `orthos_review` (or `orthos doc --as review FILE`)
   and present the document: the findings that remain, the evidence level of
   each safety rule, an example for every rule, and the state x event table.
   The human signs off on the spec's intent here. Do not generate before that.
   Name the system-wide guarantees from step 1 and the invariant that states
   each; say plainly which ones the spec does not state.
   When you changed a spec the human already signed off on, also run
   `orthos_diff` (or `orthos diff OLD NEW`) between the two versions and show
   it: it lists the behaviour that changed, each with a witness.
5. **Generate the core.** Run `orthos_gen` (or
   `orthos gen FILE --target ts -o OUT`). It refuses a spec with errors.
   In a TypeScript project, match its conventions with the command's flags:
   `--ts-number` (`number` instead of `bigint`), `--ts-camel-case`, and
   `--out-dir DIR` (the parsing and persistence code in its own `codec.ts`).
   Exclude the generated files from the project's formatter.
6. **Write only the shell.** The shell reads input, builds events, calls
   `step`, executes the commands `step` returns, and stores the new state. It
   makes no business decisions. If behaviour is wrong, change the spec and
   regenerate; never patch the generated files.
7. **Verify real runs.** Replay a trace of the shell with `orthos_verify` (or
   `orthos verify FILE --trace TRACE`). A failing trace means the shell is
   wrong.

## Certifying a hand refactor

When you simplify a spec without meaning to change what it does (drop a
condition an invariant already guarantees, merge rules with the same outcome
with `or`, rename or merge states), keep the old version and run
`orthos_equiv` (or `orthos diff --require equivalent OLD NEW [--map FILE.equiv]`). `equivalent:
true` is a proof that the generated cores behave the same on every state the
old core can hold; say which invariants it rests on (`basis`). Otherwise each
`equiv-*` finding shows a state and event where the results differ: undo
that part of the refactor, and never call it behaviour-preserving. Renamed
or merged states need a map file (`equivalence Domain`, then
`[ID] Old -> New.`, and `[ID] reverse New -> Old.` for a merged state).
Keep conjuncts that guard a Map lookup before it (`k in m and m[k]`): equiv
refuses the reverse order, which crashes the generated core.

## Rules for fixing findings

- Never delete or weaken an invariant, a forbidden-emit rule or an existing rule
  to make a finding go away. Fix the transition, or strengthen its guard. If
  the requirement itself seems wrong, stop and ask the human; say which rule
  and show the witness. `orthos_diff` of your fix reports `weakened` safety
  rules: if it lists any, undo that part of the fix or ask the human.
- Never touch a rule the human locked or told you not to change. If a finding
  is caused by one, stop and ask the human: report the conflict, name the rule
  and show the witness, and do not edit it.
- Locked rules are listed in the spec's lock file (`<spec>.lock.json` next to
  it; `orthos doc --as review` marks them with a lock). When a spec has one, run
  `orthos_check_locks` (or `orthos lock --check FILE --format json`) after every
  edit, next to lint. A `locked-rule-violation` error means a locked rule was
  removed, weakened or changed in behaviour: restore the rule exactly. Never
  edit the lock file or the snapshot of the spec inside it, never run
  `orthos lock`, and never recreate a missing or broken lock file; only a human
  may lock, unlock or accept a change to a locked rule.
- Never renumber or reuse rule IDs. A new rule gets a fresh ID.
- `ignore` needs a real reason a reviewer can judge ("duplicate delivery is
  harmless"), not a restatement of the rule. Choose `reject` for invalid input
  and `ignore` for harmless input.
- Do not raise or lower `depth` to hide a finding. A clean run says how strong
  its evidence is (`proved` for all reachable states, or `bounded` to a depth);
  report that honestly.
- Each finding kind has a standard remedy:
  - `coverage-gap`: some state and input has no rule. Decide the behaviour and
    add a transition, a `reject` or an `ignore`.
  - `overlapping-guards`: two rules can both apply. Make the guards disjoint.
  - `invariant-violation`: a transition can break an invariant. Fix the
    transition or strengthen its guard.
  - `forbidden-emit`: a rule can emit a command that is forbidden in that
    state. Fix the rule, keep the prohibition.
  - `deadlock`: a reachable state has no way out. Add a transition, or declare
    the state terminal if the lifecycle ends there.
  - `dead-transition`, `unreachable-state`: a rule or state can never be
    used. Fix the guard or add the missing path.
  - `contradiction`, `no-initial-state`: the listed rule IDs are an unsat core.
    Ask which requirement is wrong.
  - `leaked-obligation`: a path ends the lifecycle with a resource still held.
    Emit a releasing command on that path (usually in the rule that cancels or
    compensates). Never drop the `acquires` declaration.
  - `non-idempotent`: a duplicate of an `at-least-once` event changes something
    again. Add a condition to the rule's guard that its own updates make false,
    and handle the repeat with `ignore because`.
  - `effect-before-persist`: a rule emits an `irreversible` command before the
    `persists` command, so a crash and a redelivery repeat the effect. Emit the
    `persists` command first. Never drop `irreversible`.
  - `order-dependent`: two `at-least-once` replies to one command can both
    arrive, and in one order the second is dropped. Add a rule for the late
    reply in the state the first one leads to (compensate, or `ignore
    because` / `reject with` if dropping it is intended).
  - `stale-reply`: the command was emitted twice, and a reply to the first
    attempt is applied to the second. Give the reply the key as its first
    param, require `g == k` in every rule that acts on it and ignore it
    otherwise; give each new attempt a new key. Never drop `correlated by`.
  - `timer-race`: a timer and a reply to the request it guards both arrive
    (an early timer then the late reply, or the reply then a stale timer),
    and the second fires the waiting state's handler again. Confine that
    handler to the waiting state and add a rule for the late event where
    the first one leads (`ignore because "a stale timer"`, or compensate).
  - `correlation-mismatch`: a rule emits a correlated command with the key's
    old value (`set gen = gen + 1 and emit Load(gen)`). Emit `gen + 1`.
  - `temporal-violation`: the path's last step does what a temporal rule
    forbids at that point. Narrow the guard of the rule that fired so it
    cannot fire there (a state or field the path sets usually tells the two
    situations apart). Never weaken the temporal rule.
  - `critical-unproved`: a `@critical` rule is only model-checked. Add the
    inductive invariant the proof needs (a `non-inductive-invariant` warning
    or a `suggested-invariant` note may show it), or simplify its arithmetic.
    Never remove `@critical` without asking.

## Language cheat sheet

A spec is one `domain` block followed by rules. `//` starts a comment. Every
rule is `[ID] ...` and ends with a period.

The domain block declares, in this order: enums, `const` and `config`
declarations, `entity` (typed fields), `states`,
`initial` (with an optional `where` predicate over fields), an optional
`terminal` list, `events` (with typed params), `commands` (with typed
payloads), then any `define` predicates and `pure fn` declarations. The state is the implicit field
`status`; it holds one of the declared states. Field types are `Int`, `Bool`,
`String`, an enum, `Set<T>` and `Map<K, V>`.

A command that is a request declares the events that answer it:
`commands { Charge(amount: Int) replies Captured | Declined }`. Lint then
requires every reply to be handled (by a transition, `stay` or `ignore
because`) in each state the machine can be in while the reply is
outstanding; rejecting it there is an `unhandled-reply` error.

A request that can be sent again before its answer arrives (retry,
rollback, re-entry) names each attempt by a field and declares it:
`Load(gen: Int) replies Loaded | Failed correlated by gen`. The command
carries the field's new value (`set gen = gen + 1 and emit Load(gen + 1)`;
otherwise `correlation-mismatch`), each reply carries it back as its first
param (`Loaded(g: Int)`), and every rule that applies a reply checks
`g == gen` and ignores it otherwise. Lint reports a reply to an earlier
attempt that is applied to a later one (`stale-reply`, with the path), and
proves that none is when it cannot happen.

```ears
domain Loader {
  entity Loader { gen: Int }
  states { Idle, Loading, Ready }
  initial Idle where gen == 0
  terminal Ready
  events { Open, Reload, Loaded(g: Int) }
  commands { Load(gen: Int) replies Loaded correlated by gen }
}

[LD-01] Every Loader shall have gen >= 0.
[LD-02] When Open occurs,
        if status == Idle,
        the system shall transition to Loading
        and set gen = gen + 1
        and emit Load(gen + 1).
[LD-03] When Open occurs,
        if status != Idle,
        the system shall ignore because "already open".
[LD-04] When Reload occurs,
        if status == Loading,
        the system shall stay
        and set gen = gen + 1
        and emit Load(gen + 1).
[LD-05] When Reload occurs,
        if status != Loading,
        the system shall ignore because "nothing is loading".
[LD-06] When Loaded(g) occurs,
        if status == Loading and g == gen,
        the system shall transition to Ready.
[LD-07] When Loaded(g) occurs,
        if status != Loading or g != gen,
        the system shall ignore because "a stale or late load".
```

A command that takes something the entity must give back (a lock, a
reservation, a hold on funds) declares it, and so do the commands that give
it back: `Lock(seat: String) acquires seat_lock`, then `releases seat_lock`
(one unit) or `releases all seat_lock` (every unit held); several resources
are joined with `and`. Lint proves that no terminal state is reached with a
unit still held (`leaked-obligation`, with the path). An event the outside
world may deliver twice is marked `at-least-once` in the events block; lint
then requires that a duplicate delivered right after it changes nothing and
emits nothing (`non-idempotent`, with the path).

```ears
domain Booking {
  entity Booking { seats: Set<String> }
  states { Holding, Confirmed, Cancelled }
  initial Holding
  terminal Confirmed, Cancelled
  events { HoldSeat(seat: String) at-least-once, Confirm, Cancel }
  commands {
    LockSeat(seat: String) acquires seat_lock,
    Book(seats: Set<String>) releases all seat_lock,
    UnlockSeats(seats: Set<String>) releases all seat_lock
  }
}

[BKG-10] When HoldSeat(seat) occurs,
         if status == Holding and not (seat in seats),
         the system shall stay
         and set seats = add(seats, seat)
         and emit LockSeat(seat).
[BKG-11] When HoldSeat(seat) occurs,
         if status != Holding or seat in seats,
         the system shall ignore because "the seat is held already, or the booking is settled: a redelivered hold".
[BKG-12] When Confirm occurs,
         if status == Holding,
         the system shall transition to Confirmed
         and emit Book(seats).
[BKG-13] When Cancel occurs,
         if status == Holding,
         the system shall transition to Cancelled
         and emit UnlockSeats(seats).
```

A command's role for crash consistency comes right after its payload: the
command that saves the state is `persists`, and one whose effect must not
happen twice (moving money) is `irreversible`. The shell runs commands in
order and can crash between two, so lint requires the `persists` command
before every irreversible one (`effect-before-persist`). When the replies to
a command are all `at-least-once` (webhooks), both can arrive; lint requires
a rule for each reply arriving after its sibling (`order-dependent`).

```ears
domain Payout {
  entity Payout { amount: Int }
  states { Pending, Charging, Paid, Failed }
  initial Pending where amount > 0
  terminal Paid, Failed
  events { Approve, Captured at-least-once, Declined at-least-once }
  commands {
    Save persists,
    Charge(amount: Int) replies Captured | Declined,
    PayOut(amount: Int) irreversible
  }
}

[PO-01] When Approve occurs,
        if status == Pending,
        the system shall transition to Charging
        and emit Save, Charge(amount).
[PO-02] When Captured occurs,
        if status == Charging,
        the system shall transition to Paid
        and emit Save, PayOut(amount).
[PO-03] When Declined occurs,
        if status == Charging,
        the system shall transition to Failed
        and emit Save.
[PO-04] When Declined occurs,
        if status == Paid,
        the system shall ignore because "a decline after the capture is stale".
[PO-05] When Captured occurs,
        if status == Failed,
        the system shall reject with "a capture after a decline is refunded by the provider".
```

```ears
domain Ticket {
  entity Ticket { priority: Int, escalated: Bool }
  states { Open, Assigned, Closed }
  initial Open where priority >= 1 and not escalated
  terminal Closed
  events { Assign, Escalate(level: Int), Close, Reopen }
  commands { Notify(level: Int), PersistState }
}

[TKT-01] Every Ticket shall have priority >= 1 and priority <= 5.
[TKT-02] While in Open, a Ticket shall have not escalated.
[TKT-03] While in Closed, a Ticket shall not emit Notify.
[TKT-04] After Escalate, the system shall never enter Open.
[TKT-05] The system shall enter Closed only after Assign.

[TKT-10] When Assign occurs,
         if status == Open,
         the system shall transition to Assigned
         and emit PersistState.
[TKT-11] When Assign occurs,
         if status != Open,
         the system shall ignore because "assigning twice changes nothing".
[TKT-12] When Escalate(level) occurs,
         if status == Assigned and level >= 1 and level <= 5,
         the system shall stay
         and set escalated = true, priority = level
         and emit Notify(level), PersistState.
[TKT-13] When Escalate(level) occurs,
         if status != Assigned or level < 1 or level > 5,
         the system shall reject with "only an assigned ticket escalates, to a level of 1 to 5".
[TKT-14] When Close occurs,
         if status == Assigned,
         the system shall transition to Closed
         and emit PersistState.
[TKT-15] When Close occurs,
         if status != Assigned,
         the system shall reject with "only an assigned ticket can be closed".
[TKT-16] When Reopen occurs,
         if status == Closed,
         the system shall reject with "a closed ticket stays closed".
[TKT-17] When Reopen occurs,
         if status != Closed,
         the system shall ignore because "the ticket is already open".
```

Rule forms:

- **Invariant, every state:** `[ID] Every Entity shall have <predicate>.`
- **Invariant, one state:** `[ID] While in State, Entity shall have <predicate>.`
- **Forbidden command:** `[ID] While in State, Entity shall not emit A, B.`
- **Temporal rules** (about the order of steps in one lifecycle):
  - `[ID] After P, the system shall never Q.`: once P happened, no later
    step does Q.
  - `[ID] After P, the system shall not Q until R.`: the same, until a step
    does R.
  - `[ID] The system shall Q only after P.`: a step does Q only if P
    happened before it or in the same step. "Before reaching a terminal
    state, emit X" is `The system shall enter Done or Failed only after X is emitted.`
  - P and R name a state (`Closed`) or an event (`Assign`) bare, or a command
    as `Notify is emitted`; Q is `enter S`, `accept E` (a transition rule for
    E fires) or `emit C`. Join alternatives with `or`: `enter A or B or emit C`.
  - Only safety: there is no "eventually". A violation is a
    `temporal-violation` error with the path; otherwise lint proves the rule.
- **Critical safety rule:** `[ID] @critical Every Entity shall have <predicate>.`
  (any safety rule form): lint must prove it; only model-checked is a
  `critical-unproved` error. Never drop `@critical` to pass lint: state the
  invariant the proof is missing instead.
- **Event rule:** `[ID] When Event(params) occurs, if <guard>, the system shall <outcome>.`
  A param is bare (`When Escalate(level) occurs`) if the events block declares its type.
  The `if <guard>,` clause is optional.
- **Outcomes:**
  - `transition to S`, or `stay in S`: go to `S`.
  - `stay`: keep the state, whichever it is. Use it for one rule that covers
    several states; a `stay in S` rule would move every state to `S`.
  - Either may be followed by `and set f = expr, g = expr` and then
    `and emit A, B(arg)`, or by `and emit ...` alone.
  - `reject with "reason"`: invalid input. Changes nothing, emits nothing.
  - `ignore because "reason"`: harmless input, such as a duplicate. Changes
    nothing, emits nothing. Both require a reason, and `reject` and `ignore`
    cannot set fields or emit.
- **Expressions:** `==  !=  <  <=  >  >=  +  -  and  or  not`, parentheses, `Int`,
  `Bool` (`true`, `false`) and `String` literals. A state is compared as
  `status == Open`; a state of an imported spec is `alias::State`. Expressions
  on the right of `set` and in `emit` arguments are Int arithmetic or values only
  (`+` and `-`).

A guard that recurs is a named predicate, an enum is a closed set of values
written `Enum::Value`, and `all v: Enum (...)` or `any v: Enum (...)` quantify
over an enum's values. A `Map` keyed by an enum holds every key and is updated
with `set m = put(m, key, value)`.

```ears
domain Router {
  enum Slot { Primary, Secondary }
  entity Router { active: Slot, load: Map<Slot, Int>, limit: Int }
  states { Idle, Serving }
  initial Idle where limit > 0 and all s: Slot (load[s] == 0)
  events { Switch(slot: Slot), Record(slot: Slot, amount: Int), Retire }
  commands { Route(slot: Slot) }
  define has_room(s: Slot) = load[s] < limit
}

[RTR-01] Every Router shall have limit > 0.
[RTR-10] When Switch(slot) occurs,
         if has_room(slot),
         the system shall transition to Serving
         and set active = slot
         and emit Route(slot).
[RTR-11] When Switch(slot) occurs,
         if not has_room(slot),
         the system shall reject with "the slot is full".
[RTR-12] When Record(slot, amount) occurs,
         if amount > 0 and slot == active,
         the system shall stay
         and set load = put(load, slot, load[slot] + 1).
[RTR-13] When Record(slot, amount) occurs,
         if amount <= 0 or slot != active,
         the system shall ignore because "nothing to record on an inactive slot".
[RTR-14] When Retire occurs,
         if status == Serving,
         the system shall transition to Idle.
[RTR-15] When Retire occurs,
         if status == Idle,
         the system shall ignore because "the router is already idle".
```

A field that means something only in some states is declared in them, not in
the entity: `states { Pending, Authorized { auth_code: String } }`. A rule
reads it only where the state is pinned (`While in S`, or a top-level
`status == S` in the guard), else `field-out-of-state`. Entering a state
sets each of its fields or carries it from the same field of the state left
(else `missing-state-field`); `stay` keeps them; leaving drops them.

```ears
domain Payment {
  entity Payment { amount: Int }
  states {
    Pending,
    Authorized { auth_code: String },
    Captured { auth_code: String, capture_id: String }
  }
  initial Pending where amount > 0
  terminal Captured
  events { Authorize(code: String), Capture(id: String), Void }
  commands { Charge(code: String) }
}

[PAY-01] Every Payment shall have amount > 0.
[PAY-02] While in Captured, Payment shall have capture_id != "".
[PAY-10] When Authorize(code) occurs,
         if status == Pending and code != "",
         the system shall transition to Authorized
         and set auth_code = code.
[PAY-11] When Authorize(code) occurs,
         if status == Pending and code == "",
         the system shall reject with "an authorization needs a code".
[PAY-12] When Capture(id) occurs,
         if status == Authorized and id != "",
         the system shall transition to Captured
         and set capture_id = id
         and emit Charge(auth_code).
[PAY-13] When Capture(id) occurs,
         if status == Authorized and id == "",
         the system shall reject with "a capture needs an ID".
[PAY-14] When Void occurs,
         if status == Authorized,
         the system shall transition to Pending.
```

A named value is a `const` (`const MAX_MS: Int = 600000`), inlined
everywhere. A value the deployment chooses (a floor, a limit) is a `config`:
no rule sets it, lint proves each rule for every value its `where` allows,
and the generated core takes it from `configure` as the last argument of
`create`, `restore` and `step`. Bound it fully: without `floor_ms <= MAX_MS`
below, lint finds the deployment whose floor no canary can meet (`deadlock`,
with `config: floor_ms = 600001`).

```ears
domain Rollout {
  const MAX_MS: Int = 600000
  config floor_ms: Int where floor_ms >= 0 and floor_ms <= MAX_MS
  entity Rollout { min_ms: Int }
  states { Dark, Canary }
  initial Dark where min_ms == 0
  events { Start(min: Int), Stop }
  commands { }
}

[RO-01] While in Canary, Rollout shall have min_ms >= floor_ms and min_ms >= 0.
[RO-10] When Start(min) occurs,
        if status == Dark and min >= floor_ms and min <= MAX_MS,
        the system shall transition to Canary
        and set min_ms = min.
[RO-11] When Start(min) occurs,
        if status == Dark and (min < floor_ms or min > MAX_MS),
        the system shall reject with "outside the canary window".
[RO-12] When Start(min) occurs,
        if status == Canary,
        the system shall ignore because "a canary runs already".
[RO-13] When Stop occurs,
        if status == Canary,
        the system shall transition to Dark
        and set min_ms = 0.
[RO-14] When Stop occurs,
        if status == Dark,
        the system shall ignore because "no canary runs".
```

A value with a meaning gets a type of its own, declared in the domain
block: `type OrderId = String` (a named type) or `type Percent = Int in
0..100` (a range type: `lo..hi`, `lo..` or `..hi`, literal bounds). Named
types never mix with each other or with a plain `String`/`Int` (literals
do): passing a `UserId` where an `OrderId` is expected is `type-mismatch`.
Lint assumes the range of every param, config value and stored field, so
`pct >= 0` needs no invariant, and proves every update and command argument
stays in range, else `range-violation` with the path: guard the rule (below,
without `pct + by <= 100` the bump overflows). A range type is scalar only:
not a `Set` element or a `Map` key or value. There is no conversion between
types; declare the slot with the type instead.

An Int entity field can declare what it is with roles after its type,
instead of hand-written invariants: `refunded: Int money at most captured,
attempts: Int counter`. `money` is never negative, `at most g` / `at least g`
bound it by a field, constant or config value (each an invariant with the ID
`refunded:money`, `refunded:at-most:captured`), and `counter` never decreases
(`counter-decreases` with the path that lowers it). Prefer a role over the
equivalent invariant: it says why the property holds.

```ears
domain Meter {
  type Percent = Int in 0..100
  type OrderId = String
  entity Meter { pct: Percent, order: OrderId }
  states { Idle, Active }
  initial Idle where pct == 0
  events { Open(order: OrderId), Bump(by: Percent) }
  commands { Report(order: OrderId, pct: Percent) }
}

[MTR-10] When Open(order) occurs,
         if status == Idle,
         the system shall transition to Active
         and set order = order.
[MTR-11] When Open(order) occurs,
         if status == Active,
         the system shall ignore because "the meter is open already".
[MTR-12] When Bump(by) occurs,
         if status == Active and pct + by <= 100,
         the system shall stay
         and set pct = pct + by
         and emit Report(order, pct + by).
[MTR-13] When Bump(by) occurs,
         if status == Active and pct + by > 100,
         the system shall reject with "over 100 percent".
[MTR-14] When Bump(by) occurs,
         if status == Idle,
         the system shall reject with "the meter is not open".
```

A calculation (a proration, a fee, a rounding rule) is not lifecycle: keep it
out of the rules as a `pure fn` with a contract, implemented by the host. Lint
treats each call as a value its `ensures` constrains wherever its `requires`
holds, so what it proves holds for every implementation that meets the
contract (`SUB-01 assuming refund's contract`). A call whose arguments can
break the `requires` is an error (`fn-precondition`); guard it
(`if period_days > 0 and refund(...) > 0`). State what the rules need in the
`ensures`, not the formula: SUB-01 below needs only `result <= paid`. The
generated core takes the implementation as a parameter (a TS interface, a
Rust trait, an OCaml module) and checks the contract at every call.
`orthos doc --as review` adds a trust-point impact table: for each function, the safety
rules that break (with a path) when its implementation violates the `ensures`
while every other contract holds, and those that hold independently. Test the
host implementations the most rules hang on hardest.

```ears
domain Subscription {
  entity Subscription { paid: Int, period_days: Int, used_days: Int, refunded: Int }
  states { Active, Cancelled, Closed }
  initial Active where paid > 0 and period_days > 0 and used_days == 0 and refunded == 0
  terminal Closed
  events { UseDay, Cancel, Settle }
  commands { PersistState persists, PayOut(amount: Int) irreversible }

  // The share of [paid] to give back after [used_days] of [period_days]
  pure fn refund(paid: Int, used_days: Int, period_days: Int) -> Int
    requires 0 <= paid and period_days > 0 and 0 <= used_days and used_days <= period_days
    ensures 0 <= result and result <= paid
}

// Never refund more than was paid, nor a negative amount
[SUB-01] Every Subscription shall have 0 <= refunded and refunded <= paid.
[SUB-02] Every Subscription shall have period_days > 0 and 0 <= used_days and used_days <= period_days.

[SUB-03] When UseDay occurs, if status == Active and used_days < period_days,
         the system shall stay and set used_days = used_days + 1.
[SUB-04] When UseDay occurs, if status == Active and used_days == period_days,
         the system shall reject with "the period is used up".
[SUB-05] When Cancel occurs, if status == Active,
         the system shall transition to Cancelled.
[SUB-06] When Settle occurs, if status == Cancelled,
         the system shall transition to Closed
         and set refunded = refund(paid, used_days, period_days)
         and emit PersistState, PayOut(refund(paid, used_days, period_days)).
```

Predicates and constants that several specs share live in a definitions
file, a file with only a `definitions { const ... define ... }` block. A
spec imports it like a sub-machine and calls its names qualified:
`import "./compat.orthos" as compat`, then `compat::fits(c, lo, hi)`. Its
predicates read only their params, its constants and earlier predicates.
Lint the file itself with `orthos lint compat.orthos`.

Also available: `import "other.orthos" as alias` before `domain` (it needs a file
path, not inline source). When unsure of a construct, copy the form from `examples/` or the README
language reference and lint it. Do not invent syntax.

### Invariants across entities

Invariants across entities (one host, many remotes) go in a `.system` file
over the unchanged member specs, never in a member spec. Lint it with
`orthos lint file.system`; it proves each invariant for any number of
members or shows a path with one member. A `system-shape` error names the
condition broken (S1 to S6): fix the rule's shape (address the instance with
`on k`, step each component once, put `all` only in a guard that changes
state), do not drop the invariant.

```text
one  hub:     Hub
many groups:  Group by String
many items:   Item by String on groups via group

[S-30] When Close occurs,
       if all i in items (i.seen <= hub.level),
       the system shall step hub with Close
       and step every i in items with HubClosed.

[S-90] Every i in items shall have i.closed == (hub.status == Hub::Closed).
```

A member event that no system rule sends is the member's own: each member
handles it alone, so an invariant that relies on a broadcast breaks if the
event is missing from the system rules.

Properties of two members, and counts, are system invariants too. Prove
them here instead of enforcing them by hand in the shell:

```text
[S-91] Every a, b in items shall have
       not (a.status == Item::Claimed and b.status == Item::Claimed and a.slot == b.slot).
[S-92] The system shall have count(i in items where i.status == Item::Claimed) <= 3.
[S-93] Every g in groups shall have g.total == sum(i in items on g, i.amount).
```

`count` and `sum` read only the counted member and appear only in
invariants; a rule that needs a count keeps a counter on the parent, and an
invariant such as `S-93` proves it right. A system rule may step a member
together with its parent or a singleton in one atomic step.

Generate a system's core (TypeScript or Rust) with one file per member spec
and one for the system, in the same directory:

```bash
orthos gen item.orthos --target ts -o out/item.ts      # each member spec
orthos gen app.system --target ts -o out/app.ts        # the system module
```

The system module exports the world type, the event type and an atomic
`step(world, event)`: it routes each system event to its members, applies
every acceptance condition, and either changes all of them or none. The
shell then only stores the world and runs the commands it returns.

## Questions and unstated guarantees

Lint checks the rules you wrote. `orthos_questions` (or
`orthos harden --only questions FILE --format json`) finds what the spec allows that
nobody wrote down. Run it once lint is clean, and again after each change.

- **Questions** are yes/no, answered by the solver: after a terminal
  state, can a command be emitted? Can a command be emitted twice for one
  entity? Can a state be entered again, or reached from another? Can a
  field decrease? A `yes` comes with the shortest `counterexample`. A `no`
  is `proved`, or only `bounded`. The surprising answers come first:
  a `yes` after a terminal state, a duplicate `irreversible` command, a
  way back out of a state whose name sounds final.
- **You cannot answer them; the human can.** Show each `yes` with its
  path and ask whether it is intended. Never decide this yourself.
  - **Wrong:** paste its `suggested_rule` (a temporal rule with a fresh ID)
    into the spec and lint. Lint now reports that rule broken by the same
    path. Fix the transitions until it holds; never delete the new rule to
    make the finding go away.
  - **Intended:** record it with `accept` (the question `key`, with
    `spec_path`), or `orthos harden --only questions FILE --accept KEY`. That writes
    `FILE.questions.json` next to the spec, and the question is not asked
    again while its answer stays the same. Commit that file with the spec.
    Never accept an answer the human did not confirm.
- **Marked states.** For states that end a phase without being terminal
  (`Cancelled` with a way back), pass `after` (`--after STATE`). They then
  get the same questions as a terminal state.
- **Unstated guarantees** (`guarantees`) are facts proved true in every
  reachable state that no rule states. Each is an invariant ready to paste.
  Ask the human which ones callers rely on, and paste those. Lint then keeps
  them true. `orthos diff` reports `unstated-guarantee-lost` when a change
  breaks one, stated or not, with a path.
- A fresh ID collides with nothing. When you paste several suggestions,
  keep the IDs the report gave them.

For example, a ticket that could be charged again after it was cancelled
and reopened. The human said that was wrong, so the suggested rule went in
(T-05), and lint held the transitions to it until Pay checked `paid`:

```ears
domain Ticket {
  entity Ticket { paid: Bool }
  states { Open, Paid, Cancelled }
  initial Open where not paid
  events { Pay, Cancel, Reopen }
  commands { Save persists, Charge irreversible }
}

[T-01] When Pay occurs, if status == Open and not paid,
       the system shall transition to Paid and set paid = true and emit Save, Charge.
[T-02] When Pay occurs, if status == Open and paid,
       the system shall reject with "already paid".
[T-03] When Cancel occurs, if status == Open or status == Paid,
       the system shall transition to Cancelled and emit Save.
[T-04] When Reopen occurs, if status == Cancelled,
       the system shall transition to Open and emit Save.
[T-05] After Charge is emitted, the system shall never emit Charge.
```

`orthos doc --as review FILE --questions` adds both lists to the review document.

## Changing a deployed spec

Stored entities were written by the deployed version. Before changing its
states or fields:

1. The human freezes the deployed version (`orthos version freeze spec.orthos`
   writes `versions/spec@N.orthos`). Never edit a frozen snapshot.
2. Bump `version N` (the first line of the domain block) in the spec, then
   change it.
3. Draft a migration file with `orthos diff versions/spec@1.orthos spec.orthos --emit-migration file.migrate`
   (or write one next to the spec), then check it with `orthos_migrate_check` (or
   `orthos migrate check file.migrate --format json`):

```migrate
migration Shipment
  from "versions/shipment@1.orthos"
  to   "shipment.orthos"

[MIG-01] DeliveryFailed where delivery_attempts < 3  -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-03] set return_reason = "".
[MIG-04] drop field legacy_note.
```

States and fields with the same name (and type) carry over implicitly
(`MIG-=State`). A removed field needs `drop field`, a new non-collection field
needs `set`, and a state the new spec lacks needs clauses whose guards cover
every value. Fix a `migration-invariant-violation` by splitting the clause with
guards, never by weakening the new invariant. `host ensures P` is a value the
shell computes; it is a trust point, so prefer an expression.

Changing a `config` value is a migration too: stored entities reached under
the old value may break an invariant under the new one, and `restore` refuses
them. Say so with a `config` item; with no other change, migrate from the
frozen current version to the spec itself (same version). Clauses read the new
value, so they can repair what the change invalidates:

```migrate
migration Canary
  from "versions/canary@1.orthos"
  to   "canary.orthos"

[CFG-01] config floor_ms from 1000 to 5000.
[MIG-01] Canary where min_ms < floor_ms -> Canary and set min_ms = floor_ms.
[MIG-02] Canary where min_ms >= floor_ms -> Canary.
```

Without `[MIG-01]`, `migrate check` reports `migration-invariant-violation`
with the old path (`config: floor_ms = 1000`) and `new floor_ms = 5000`.

Each check reports lint's evidence. A finding with a counterexample is
violated: old code produces that entity, so fix the migration. A bounded one
(a warning, no path) concerns entities no path within the depth reaches; a
stronger invariant of the old spec, or more `--proof-timeout`, may prove them
unreachable. Values a state's clauses leave uncovered must be proved
unreachable to stay unmapped: bounded is not enough. CI runs with
`--require-proof`.

A `migration-reaches-violation` or `migration-deadlock` is about what the new
version does with migrated entities: its counterexample is the old path, a
`migrate` step, then the new path. Fix it by migrating such entities to a
state the new version handles safely, or by fixing the new rule that goes
wrong; never by weakening the broken rule.

A `migration-reply-mismatch` or `migration-event-mismatch` means the new
version changed an event's signature while old senders, or replies owed to
waiting entities, still use the old one: keep the old event as it was and add
a new one for the new data. A `migration-unhandled-reply` means a reply owed
at migration time is rejected where the migrated entity receives it: handle
it in the clause's target state. `migration-event-changed` notes list how the
rollout changes an event's outcome; confirm with the human that each change
is intended.

4. Pass `--migration file.migrate` to:
   - `orthos diff old.orthos new.orthos --migration file.migrate` (adds an "In-flight entities" section; without `--migration`, removed v1 states warn with `migration-unmapped-state`);
   - `orthos doc --as review spec.orthos --migration file.migrate` (adds a Migration section with clauses, evidence levels, and host trust points);
   - `orthos lock --check spec.orthos --migration file.migrate` (cross-references migration findings against locked v2 rules and M3 against `locked-rule-strengthened`);
   - `orthos gen spec.orthos --migration file.migrate --target <ts|rust|ocaml>` (generates frozen `V1` types, `migrateFromV1`, `MigrationHost` when `host` is used, and a chaining `restore`);
   - `orthos verify --migration file.migrate --trace t.itf.json` (verifies traces carrying `#meta.version` across the migration step, reporting `trace-illegal-migration` on mismatch).

## Reading a lint report

`ok` is true when there are no errors. `summary` counts errors, warnings and
notes. `evidence` lists each invariant and forbidden-emit rule as `proved` (holds
in every reachable state), `bounded` with a `depth` (no violation within that many
steps), or `violated`; `obligations` does the same for each resource. A `note` records what a bounded search could not settle;
treat it as information, not as a request for a fix. A `z3-unknown` error is
the solver giving up: simplify the offending condition and re-run before
concluding anything.
