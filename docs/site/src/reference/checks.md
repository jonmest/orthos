# Checks, Findings, and Evidence

Every problem Orthos reports is a **finding** with a severity, a stable kebab-case `kind`, rule IDs, location, and (where applicable) a concrete witness and counterexample path.

## Severities

| Severity | Fails the command? | Meaning |
| --- | --- | --- |
| `error` | Yes (exit code `1`) | A real bug, contradiction, or unreachable/unsafe contract that must be fixed. |
| `warning` | No (exit code `0`) | A likely oversight (such as a coverage gap in a reachable state, or a rule that is only checked to `--depth`). |
| `note` | No (exit code `0`) | Informational context (such as a suggested invariant, an intentional reply ignore, or an unreached coverage gap). |

---

## Evidence levels

For every safety rule (`shall have` invariant, `shall not emit` prohibition or temporal rule), every resource obligation (`acquires` / `releases`) and every correlated command (`replies ... correlated by k`: no stale reply is applied), `orthos lint` and `orthos migrate check` report the strongest evidence established:

| Evidence level | What it means in practice |
| --- | --- |
| **Proved (inductive)** | Guaranteed for **all reachable states and all event sequences of any length**. Verified directly in one step: every valid start state satisfies the rules, and every transition preserves them. |
| **Proved (by Spacer)** | Guaranteed for **all reachable states and all event sequences of any length**, proved by Z3's Spacer reachability engine and double-checked independently. |
| **Proved (with inferred lemmas)** (`strengthened`) | Guaranteed for **all reachable states and all event sequences of any length**, proved in one step together with lemmas Orthos inferred and checked: the invariants, bounds of and relations between number fields, states never entered, and what a temporal rule's monitor allows. Used when Spacer cannot settle the rule, for example because it does not take a pure function's calls. |
| **Model-checked to depth *k*** (`bounded`) | No violation was found on any path of up to `k` steps from any valid initial state (default `k = 8`), but no unbounded proof completed within the time budget. |
| **Violated** | A concrete sequence of events from a valid initial state breaks the rule (shown as a counterexample). |

A spec with `config` values is checked for every configuration its `where` clauses allow: a proof holds for all of them, and a counterexample starts with the configuration it picked (`config: floor_ms = 0`).

A rule whose evidence relies on a pure function's contract says so: `SUB-01 assuming refund's contract` in the text output, `"assumes": ["refund"]` in the JSON evidence entry, and `orthos doc --as review` lists each function as a trust point with the rules that rely on it. The rule holds for every implementation that meets the contract; the generated core checks the contract at every call. A counterexample shows the calls its steps make and the results the solver picked: `2. Settle -> SUB-06: refund(1, 0, 20538) = 15921; status = Closed, ...`.

---

## Finding catalog

### Parsing and loading

| Kind | Meaning |
| --- | --- |
| `syntax-error` | The `.orthos` or `.migrate` file failed to parse. |
| `import-not-found` | An `import` path or migration `from`/`to` file does not exist. |
| `invalid-ir` | `orthos gen` could not compile the model: the target cannot express a construct, or the `--migration` chain is broken. |

### Type and declaration checks

| Kind | Meaning |
| --- | --- |
| `unknown-name` | A rule or expression references an undeclared field, parameter, state, event, command, resource, enum, constant or qualified name (`compat::fits`), or a name it may not read: a `const` value reads only earlier constants, a `config`'s `where` only constants and configuration values, a predicate of a definitions file only its params, the file's constants and earlier predicates. |
| `unknown-type` | A field or parameter uses an undeclared type. |
| `type-mismatch` | An expression's type does not match what its operator or position expects. |
| `signature-mismatch` | An event, command, or predicate is called with the wrong number or types of arguments. |
| `invalid-update` | A `set` clause targets an unknown field or assigns a value of the wrong type. |
| `duplicate-declaration` | Two fields, states, events, commands, enums, predicates, constants, configuration values, or parameters share a name. |
| `duplicate-rule-id` | Two rules share the same `[ID]`. |
| `missing-reason` | A `shall reject` or `shall ignore` rule is missing its reason string. |
| `invalid-initial` | The `initial` declaration names an unknown state or a non-Boolean `where` predicate. |
| `field-out-of-state` | A field declared in a state's payload is read or set where the state is not pinned to one that declares it: an `Every` invariant, a rule whose guard has no top-level `status == S`, or an update that leads to a state without the field. |
| `missing-state-field` | A rule enters a state without a value for a field of its payload: the rule does not set it, and the state its guard pins has no field of that name to carry over. |
| `unused` | Warning: a declared predicate, predicate parameter, constant, configuration value, pure function, or resource (without `terminal` states) is unused. |

### Spec verification (`orthos lint`)

| Kind | Default severity | Meaning |
| --- | --- | --- |
| `contradiction` | `error` | Static invariants cannot all hold at the same time; lists the minimal conflicting rules. |
| `no-initial-state` | `error` | No field values satisfy `initial ... where` together with the invariants of the initial state. |
| `dead-transition` | `warning` | A rule's guard can never hold under the invariants, so it can never fire. |
| `invariant-violation` | `error` (reached) / `warning` (unreached) | A transition can leave a state that breaks a `shall have` invariant. |
| `forbidden-emit` | `error` (reached) / `warning` (unreached) | A transition can emit a command forbidden by a `shall not emit` rule. |
| `redundant-invariant` | `warning` | An invariant is already implied by the other invariants. |
| `overlapping-guards` | `error` (reached) / `warning` (unreached) | Two rules for the same event can both match the same input. |
| `coverage-gap` | `warning` (reached) / `note` (unreached) | Some `(state, event)` input matches no rule and will return `unhandled`. |
| `unreachable-state` | `warning` | No path within `--depth` steps reaches this declared state. |
| `deadlock` | `error` | A reachable non-terminal state has no event/input that can fire any transition. |
| `terminal-exit` | `error` | A rule can change `status` or mutate a field while in a `terminal` state. |
| `suggested-invariant` | `note` | Spacer proved a safety rule and found an extra invariant you can optionally add to make the proof one-step. |
| `unhandled-reply` | `error` (reached) / `warning` (unreached) | A declared command `replies` event can arrive in a waiting state where it is rejected or unhandled. |
| `ignored-reply` | `note` | In a non-terminal waiting state, a command's reply is only ever ignored. |
| `unsound-set-status` | `error` | `set_status` forces a sub-machine into a state whose invariants constrain the child's own fields. |
| `leaked-obligation` | `error` | A path reaches a `terminal` state while still holding a resource acquired with `acquires`. |
| `release-without-acquire` | `warning` | A rule emits `releases r` along a path where zero units of `r` are held. |
| `non-idempotent` | `error` (reached) / `warning` (unreached) | An `at-least-once` event delivered twice in a row mutates state or emits commands a second time. |
| `effect-before-persist` | `error` (`at-least-once`) / `warning` (otherwise) | A rule emits an `irreversible` command before its first `persists` command (or emits no `persists` command). |
| `order-dependent` | `error` (reached) / `warning` (unreached) | Two `at-least-once` replies to one command produce different outcomes when swapped because the late reply is unhandled. |
| `stale-reply` | `error` | A command declared `replies ... correlated by k` was emitted, emitted again while the first attempt was unanswered, and a rule then applied a reply that answers the first attempt (it carries its key, or no key) to the second; with the path. |
| `timer-race` | `error` (reached) / `warning` (unreached); a stale timer no rule handles: `warning` / `note` | A timer (`TimerFired` or a `timeout` event) and a reply to the request it guards both arrive: the timer fires early and the reply arrives late, or the reply arrives and the timer fires stale, and the second event fires the waiting state's handler again, so both outcomes take effect (the message names its `irreversible` commands); with the path and the on-time order. |
| `correlation-mismatch` | `error` (reached) / `warning` (unreached) | A rule emits a correlated command with a key other than the value `k` has after the step (for example `set gen = gen + 1 and emit Load(gen)`), so every reply looks stale. |
| `range-violation` | `error` (reached) / `warning` (unreached) | A rule can give a field of a range type a value outside its range (`set pct = pct + by` with `pct: Percent`), or pass one as a command argument to a range-typed payload param; with the path. |
| `fn-precondition` | `error` (reached) / `warning` (unreached) | A rule (its guard, an update or a command argument) or an invariant calls a pure function with arguments its `requires` does not allow; one finding per clause, with the path to the call. The right operand of `and` (`or`) is made only when the left one holds (fails). |
| `unrealizable-contract` | `error` | A pure function's `ensures` admits no result for some arguments its `requires` allows (the witness): no implementation can meet it, and every check that assumes it would hold vacuously. |
| `temporal-violation` | `error` | A path breaks a temporal rule: a step does what an `After P, ... shall never Q` (or `shall not Q until R`) rule forbids once P happened, or what a `shall Q only after P` rule allows only after P. |
| `counter-decreases` | `error` | A step lowers a field declared a `counter` (`attempts: Int counter`), with the path whose last step does it, as the role's rule `attempts:counter`. With no path, Spacer (or inferred lemmas) proves that no reachable step lowers it. |
| `vacuous-rule` | `warning` | A transition rule's guard holds in no reachable state, proved by Spacer with the invariant that rules it out. Never reported for reject/ignore rules (safety nets) or for rules confined to states already reported as `unreachable-state`. |
| `vacuous-invariant` | `warning` | An invariant holds only vacuously: its antecedent (`not A or C`, or `While in S`) holds in no reachable state (proved), or the field types and configuration alone imply it. An invariant implied by *other* invariants is `redundant-invariant` instead. |
| `vacuous-temporal` | `warning` | A temporal rule's trigger (`After P`, or the `only after` event) never happens on any reachable path (proved), so the rule never applies. |
| `redundant-rule` | `warning` | Every input one rule matches, another rule matches too, with the same outcome (same target, updates and emitted commands, or the same reject/ignore reason). Replaces `overlapping-guards` for such pairs. |
| `non-inductive-invariant` | `warning` | An invariant is not inductive: generated `restore` accepts a record (types and every stated invariant hold) from which one step breaks it; with the record and the event. States reachable from `create` may all be safe (the message says what Spacer or bounded search found), so only records written outside `step` hit it. When Spacer found the strengthening that makes it inductive, the warning carries it as a rule to paste. `orthos diff --require equivalent` rests only on the inductive invariants. |
| `critical-unproved` | `error` | A safety rule marked `@critical` is only bounded: model-checked to a depth, or checked one step from valid states, but not proved for every reachable state (Spacer gave up, or the proof budget ran out). Like `--require-proof`, but for that rule alone and always on, so a refactoring cannot quietly downgrade it. |
| `critical-assumes-contract` | `warning` | A safety rule marked `@critical` is proved, but only assuming the `ensures` of pure functions the host implements: the proof holds only for implementations that meet those contracts. |
| `z3-unknown` | `error` (exit `2`) | The solver hit a resource limit or undecidable fragment; not a verdict on the spec. |

### Trace replay (`orthos verify`)

| Kind | Meaning |
| --- | --- |
| `invalid-trace` | The trace is not valid ITF JSON or does not match the spec's fields. |
| `trace-unknown-state` | A state in the trace has an undeclared `status`. |
| `trace-not-initial` | State `0` is not a valid initial state, or its configuration (`config`) violates a `where`. |
| `trace-invariant-violation` | A trace state breaks a `shall have` invariant. |
| `trace-forbidden-emit` | A step emitted a command forbidden in that state. |
| `trace-illegal-transition` | State `i` → `i+1` matches no rule in the spec. |
| `trace-int-overflow` | A trace integer exceeded 63-bit signed range during replay. |
| `trace-missing-key` | A guard or update read a Map key absent from the trace state. |
| `trace-contract-violation` | A call the trace records (a state's `calls`) breaks its pure function's contract: a `requires` clause, an `ensures` clause, or another result for the same arguments. |
| `trace-missing-call` | A step calls a pure function with arguments for which the trace records no call, so its result is unknown. |
| `trace-torn-broadcast` | A step of a system trace fires a rule with a `step every`, and a member it changes is unchanged in the next recorded state: the broadcast was not atomic. |

### Locked rules (`orthos lock --check`)

| Kind | Meaning |
| --- | --- |
| `locked-rule-violation` | A locked rule was removed, weakened, or changed in behavior. |
| `locked-rule-strengthened` | Note: a locked safety rule now forbids strictly more than when it was locked (allowed). |
| `lock-file-error` | The lock file is missing, corrupt, mismatched, or edited inconsistently (exit `2`). |

### Spec diff (`orthos diff`)

| Kind | Meaning |
| --- | --- |
| `unstated-guarantee-lost` | A fact that held in every reachable state of the old spec (a stated invariant, or an unstated guarantee found within a small budget) is broken by a path of the new spec; with the path. Facts the new invariants imply are left to lint. |

### Spec equivalence (`orthos diff --require equivalent`)

Every finding is an `error`; any of them makes the specs not equivalent (exit `1`). Spec equivalence compares two specs; it is not translation validation, which compares generated code with its spec.

| Kind | Meaning |
| --- | --- |
| `equiv-map-invalid` | The equivalence map is wrong: an unknown state or field, a `host` value, a clause that does not typecheck, an old state no clause maps, a new state several old states merge into without a `reverse` clause, a reverse clause the map does not take back, or an old state the core can hold that no clause covers. |
| `equiv-declaration-mismatch` | The specs declare something differently: the domain, entity, a configuration value (type or `where`, compared by meaning), a pure function (signature or contract, as written), an event, a command (params, `persists`, `replies`, `correlated by`, `acquires`/`releases`), an import, a field, a terminal state, the `at-least-once` events, or a rule equiv does not prove and requires to stay as written (temporal rules, `shall not emit`). |
| `equiv-initial-mismatch` | One spec's `create` accepts a state the other refuses (the initial declaration or an invariant differs); with the state. |
| `equiv-restore-mismatch` | One spec's `restore` accepts a record the other refuses (an invariant was weakened or strengthened); with the record. |
| `equiv-step-mismatch` | An event in a state the old core can hold gives different results: outcome, reject or ignore reason, commands or their order or arguments, or next state (through the map); with the state, the params and both results. |
| `equiv-unsafe-lookup` | The new spec reads a Map key that may be missing where the old one reads none (for example `m[k] and k in m` for `k in m and m[k]`): generated Rust panics and OCaml raises; with the state. |
| `equiv-unsafe-call` | The new spec calls a pure function with arguments its `requires` refuses where the old one makes no such call (for example `refund(x) > 0 and x > 0` for `x > 0 and refund(x) > 0`): the generated core fails the step with a contract violation; with the state. |
| `equiv-new-arithmetic` | The new spec computes an Int sum or difference the old one never computes, which the generated core's checked arithmetic can trap on; with an overflowing witness when there is one. |

### Questions (`orthos harden --only questions`)

`orthos harden --only questions` reports no findings. It asks yes/no questions about what the spec allows, generated from its structure:

- after each terminal (or `--after`) state, can each command be emitted, or each other state be entered;
- can each command be emitted twice for one entity, and again before the state changes;
- can each state be entered again after it was left, and from each state, can each other state be reached;
- can each `Int` field decrease or increase.

Each is answered with a shortest path (yes) or a Spacer proof (no; otherwise "no within N steps"). Questions the spec already decides (a stricter temporal rule, a forbidden emission in a terminal state, the `terminal` declaration, a rule written for that move, an unreachable state, a field no rule writes, a command that `persists`) are not asked. The surprising answers come first. Each yes carries the temporal rule that forbids it, which lint then reports broken by the same path. Answers confirmed as intended are recorded in `<spec>.questions.json` (`--accept KEY`) and not asked again while they stay the same.

**Noise policy for vacuity.** Vacuity findings are warnings and are reported only when Spacer proves them; a bounded search alone never reports one. Reject and ignore rules are never `vacuous-rule`, because they are safety nets that may well never fire. Nothing confined to a state already reported as `unreachable-state` is reported again.

### Spec migrations (`orthos migrate check`)

| Kind | Meaning |
| --- | --- |
| `migration-version-mismatch` | Frozen snapshot hash mismatch, different domain, or `to` version is not newer than `from` (the same spec is allowed when the migration only changes configuration). |
| `migration-missing-field` | A new field (non-Set, non-partial-Map) is not set by some clause or global `set`. |
| `migration-undropped-field` | A removed or re-typed old field is not explicitly listed in `drop field`. |
| `migration-resurrects-terminal` | A clause maps an old `terminal` state to a non-terminal state in the new spec. |
| `migration-unmapped-state` | Some old state or field values match no migration clause (note only if proved unreachable). |
| `migration-overlap` | Two clauses for the same old state match the same entity. |
| `migration-dead-clause` | A clause can never match any valid/reachable old entity (or is shadowed by earlier clauses). |
| `migration-invariant-violation` | A migrated entity breaks an invariant of the new spec in its target state, under the new configuration values when the migration changes them (`config c from A to B`). |
| `migration-range-violation` | A clause, or the identity of an unmapped state, carries or computes a value outside the range of the field's new type (a field that was `Int` and is now `Percent`): the generated `restore` would refuse the migrated entity. Map the values that do not fit with a clause, or keep the wider range. |
| `migration-host-assumption` | Note: records each `host ensures P` trust point in the migration. |
| `migration-reaches-violation` | Starting from a migrated entity, the new spec can violate an invariant, forbidden emission, or resource obligation. |
| `migration-deadlock` | Starting from a migrated entity, the new spec can reach a deadlock state. |
| `migration-reply-mismatch` | An in-flight reply from the old version has a different signature (or is missing) in the new version. |
| `migration-unhandled-reply` | An in-flight reply from the old version is rejected or unhandled after migration. |
| `migration-event-mismatch` | An event the old version accepts has a different signature (or is missing) in the new version during rolling deploys. |
| `migration-event-changed` | Note: an event with the same signature is handled differently before vs. after migration. |

### System files (`orthos lint file.system`)

| Kind | Meaning |
| --- | --- |
| `system-shape` | The system breaks a shape condition (S1 locality, S3 conjunctive coordination, S4 fixed parents, S5 scoped broadcasts, S6 atomicity, S7 aggregates follow one member) that the proof for any number of members relies on, or a member spec uses a feature outside v1 (sub-machines, `State`-typed fields). The message names the condition and why it matters. |
| `system-invariant-violation` | A path of the system, with one member of each population it names, breaks a system invariant or a parent link. As a note: the invariant is model-checked to the depth but not proved. |
| `create-not-initial` | A rule creates a member, in a reachable situation, with values (its own, plus the defaults of the fields it leaves out) that the member spec's initial state refuses: its `initial ... where`, an invariant of the initial state, or a range type. The member's `create` refuses them, so the whole step is rejected. The path ends in that creation. |
| `broadcast-unhandled` | A rule steps every member of a population with an event (`step every`), and a member can reach a state where its spec has no rule for that event, so the atomic step is refused while it stays there. The path brings a member to that state. As a note: no path reaches the state within the depth, but it is not proved unreachable. |
