# Spec Language (`.orthos`)

An Orthos specification file (`.orthos`) has three parts: optional **imports**, one **domain block**, and a list of **rules**. Line comments start with `//`.

---

## Imports (sub-machines)

Import another spec at the top of the file to track child entity statuses in a `Map`:

```text
import "./shipment.orthos" as Shipment
```

- Declare a map field with the alias as value type: `shipments: Map<String, Shipment>`.
- Read a child's status with `shipments[id]->status == Shipment::InTransit`.
- Update a child's status with `set_status(shipments, id, Shipment::PendingLabel)`.
- Only the child's status is stored in the parent. Setting a child to a state whose invariants constrain the child's own fields is rejected (`unsound-set-status`), except for creating the child in its declared `initial` state.

---

## Definitions files (shared predicates and constants)

A file whose only content is a `definitions` block holds constants and predicates that several specs share:

```text
// compat.orthos
definitions {
  const MIN_MAJOR: Int = 1
  define in_window(v: Int, lo: Int, hi: Int) = lo <= v and v <= hi
  define fits(c: Int, lo: Int, hi: Int) = c >= MIN_MAJOR and in_window(c, lo, hi)
}
```

A spec imports it with the same `import` line as a sub-machine and uses its names qualified by the alias:

```text
import "./compat.orthos" as compat

domain Canary {
  ...
}

[CAN-02] While in Canary, Build shall have compat::fits(contract, host_lo, host_hi).
```

- Only `const` and `define` declarations. A definitions file imports nothing and declares no enums.
- Its predicates are closed: they read only their params, the file's constants and the predicates defined before them (so none is recursive). `orthos lint compat.orthos` type-checks it.
- The definitions are inlined wherever the spec's own are: lint and every code generation target. They are part of the spec hash, so changing a shared definition changes the hash of every spec that imports it (`orthos gen --check` reports its cores stale), and `orthos diff` lists the changed `define`/`const` under its qualified name with the rules whose behaviour it changes.
- `orthos gen` refuses a definitions file: it has no code of its own.

---

## Domain block

```text
domain OrderSaga {
  version 1
  enum Priority { Standard, Express }
  type Cents = Int in 0..
  type CustomerId = String
  type Sku = String
  const MAX_ITEMS: Int = 50
  config max_subtotal_cents: Cents where max_subtotal_cents > 0
  entity Order {
    customer_id: CustomerId,
    subtotal_cents: Cents,
    reserved_skus: Set<Sku>,
    priority: Priority,
    limits: Map<Priority, Int>,
    shipments: Map<String, Shipment>
  }
  states { Draft, Processing, Completed, Cancelled }
  initial Draft where customer_id == "" and subtotal_cents == 0
  terminal Completed, Cancelled
  events {
    Submit(cust_id: CustomerId, amount: Cents),
    ReserveSku(sku: Sku) at-least-once,
    Cancel
  }
  commands {
    PersistState persists,
    ChargeCard(amount: Cents) irreversible replies PaymentCaptured | PaymentDeclined,
    ReserveStock acquires stock,
    ReleaseStock releases stock,
    ReleaseAllLocks releases all sku_lock
  }
  define valid_amount(a: Cents) = a > 0 and a <= max_subtotal_cents
}
```

### Declarations inside `domain`

| Declaration | Required | Details |
| --- | --- | --- |
| `version N` | No | Positive integer version as the first line of the domain block. Defaults to `1`. |
| `enum Name { A, B, ... }` | No | Closed set of named values (PascalCase). Referenced as `Name::A`. Compares with `==` and `!=` only. |
| `type Name = Base [in lo..hi]` | No | A named type over `Int` or `String`, optionally with a range for `Int` (see [Named and range types](#named-and-range-types)). Declared with the enums, constants and configuration values, before the entity. |
| `const NAME: Type = expr` | No | A named constant (Int, Bool, String or an enum), after `version` with the enums. Its value is a closed expression over literals and earlier constants. Inlined everywhere: guards, invariants, updates, generated code. |
| `config name: Type [where expr]` | No | A configuration value: fixed for a deployment, the same for every entity, never stored (see [Configuration](#configuration)). Scalar types only; the `where` reads constants and configuration values. |
| `entity Name { field: Type, ... }` | Yes | Entity fields. The state field `status` is implicit and should not be declared here. |
| `states { S1, S2, ... }` | Yes | All declared lifecycle states. A state may declare fields that exist only in it: `S2 { f: Type, ... }` (see [State-scoped fields](#state-scoped-fields)). |
| `initial State [where expr]` | Yes | Starting state and optional predicate over entity fields. Sets and partial Maps start empty; total Maps (keyed by an enum) are inputs to `create`. |
| `terminal S1, S2, ...` | No | Final states. No rule may change `status` or mutate fields in a terminal state. Required for deadlock and resource-obligation checks. |
| `events { ... }` | Yes | Comma-separated events: `Name`, `Name(p: Type, ...)`, optionally followed by `at-least-once`. |
| `commands { ... }` | Yes | Comma-separated commands: `Name` or `Name(p: Type, ...)`, optionally followed by a role (`persists` or `irreversible`), `replies Ev1 \| Ev2` (optionally `correlated by field`, see [Correlated replies](#correlated-replies)), and resource clauses (`acquires r`, `releases r`, `releases all r`, joined with `and`). `PersistState` with no payload automatically carries the next state in generated code. |
| `define name(p: Type, ...) = bool_expr` | No | Named Boolean predicates at the end of the domain block. Non-recursive (may call predicates defined above them). |
| `pure fn name(p: Type, ...) -> Type [requires expr] [ensures expr]` | No | A calculation the host implements, known to the spec only by its contract (see [Pure functions](#pure-functions)). At the end of the domain block, with the `define`s. |

---

### Configuration

A `config` declares a value that the deployment chooses, such as a floor or a limit:

```text
config floor_ms: Int where floor_ms >= 0

[CAN-01] While in Canary, Build shall have min_ms >= floor_ms.
[CAN-03] When Start(min) occurs, if status == Dark and min >= floor_ms,
         the system shall transition to Canary and set min_ms = min.
```

- Rules read it like a field. No rule can set it.
- Lint treats it as one symbolic value per run, frozen across every step, constrained by its `where`: a proved rule holds for **every** value the `where` allows. A counterexample names the value it picked (`config: floor_ms = 0`). Without the `where` above, a rule that needs `floor_ms >= 0` is violated.
- The generated core takes it as a parameter: `configure` checks each `where` once and returns a configuration that `create`, `restore` and `step` take as their last argument. `encode` does not store it, and `restore` re-checks the invariants under the configuration it is given (see [Generated code](generated-code.md#configuration)).
- A trace (`orthos verify`) records it in a `config` variable; its `where` must hold.
- Changing the value a deployment uses can leave stored entities that break an invariant under the new value (raising `floor_ms` leaves canaries started below it), and `restore` refuses them. Check the change as a migration with a `config` item (see [Configuration changes](#configuration-changes)).
- Generated cores migrate only from versions without configuration values.

### Pure functions

A calculation such as a proration, a fee or a rounding rule is not part of the lifecycle. Declare it as a pure function with a contract, and implement it in the host:

```text
// The share of paid to give back after used_days of period_days
pure fn refund(paid: Int, used_days: Int, period_days: Int) -> Int
  requires 0 <= paid and period_days > 0 and 0 <= used_days and used_days <= period_days
  ensures 0 <= result and result <= paid

[SUB-01] Every Subscription shall have 0 <= refunded and refunded <= paid.
[SUB-06] When Settle occurs, if status == Cancelled,
         the system shall transition to Closed
         and set refunded = refund(paid, used_days, period_days)
         and emit PersistState, PayOut(refund(paid, used_days, period_days)).
```

- Params are `Int`, `Bool` or enums; the result is an `Int`, a `Bool` or an enum. `fn` is not a keyword, so it stays usable as a name.
- `requires` reads the params, `ensures` the params and `result`; both may read constants. Neither may read a field or call a pure function. Each top-level `and` conjunct is a clause of its own, which findings, violations and diffs name. Both are optional (`true`).
- Guards, updates, command arguments and invariants call it like a built-in: `refund(paid, used_days, period_days)`. The initial declaration may call it too.
- Lint does not know the body. Each call is a value of the result type, constrained by the `ensures` wherever the `requires` holds at its arguments, and two calls with the same arguments have the same value. What lint proves holds for **every** implementation that meets the contract, and the evidence says so: `SUB-01 assuming refund's contract`. Above, SUB-01 is proved from `result <= paid` alone. Drop that clause and lint reports SUB-01 violated, on a path whose last step shows the call and the result the solver picked (`refund(1, 0, 20538) = 15921`).
- A call whose arguments can break the `requires` is an error (`fn-precondition`), with the path to it. The right operand of `and` (`or`) is evaluated only when the left one holds (fails), as in the generated code, so `if period_days > 0 and refund(...) > 0` guards the call.
- A contract whose `ensures` admits no result for some arguments its `requires` allows is an error (`unrealizable-contract`): every proof that relied on it would hold vacuously.
- The generated core takes the implementation as a parameter and checks the contract at every call (see [Generated code](generated-code.md#pure-functions)). A trace records the calls a step makes (see `orthos verify`), and `orthos diff` compares contracts clause by clause.
- The checks stay decidable: each call is a fresh value under the contract's instance at its arguments, with no quantifier.

### Correlated replies

A request that can be sent again before its earlier answer arrives (after a retry, a rollback, a kill and restart) names each attempt by a field of the entity, a generation or a request id, and declares it:

```text
entity Instance { gen: Int, ... }
events { Loaded(g: Int), LoadFailed(g: Int, transient: Bool), Rollback }
commands { Load(gen: Int) replies Loaded | LoadFailed correlated by gen }

[I-02] When Rollback occurs, if status == Loading,
       the system shall stay and set gen = gen + 1 and emit Load(gen + 1).
[I-03] When Loaded(g) occurs, if status == Loading and g == gen,
       the system shall transition to Ready.
[I-04] When Loaded(g) occurs, if status != Loading or g != gen,
       the system shall ignore because "a stale or late load".
```

- The key (`gen`) is a field every state holds: an `Int`, `String`, `Bool` or enum. The command carries it in a payload field of the same name and type, and each reply carries it back as its **first** param, of the same type (`g` above). A reply whose first param is missing or of another type carries no key.
- Every emission of the command is a new attempt; a reply to an earlier one may still arrive after the command was emitted again. Lint checks that no such reply is ever applied (`stale-reply`): a rule that applies a reply carrying an earlier attempt's key, or a reply that carries no key, after the command was emitted again with that attempt unanswered, is an error with the path (emit, emit again, apply the old reply). It is a safety property: proved for every reachable state, or refuted with a path, like a safety rule, and listed in the evidence as `correlation Load`.
- Two attempts with the same key cannot be told apart, so each emission while an attempt is unanswered needs a new key. An attempt counts as answered once a rule applies one of its replies; a retry after that may reuse the key.
- The command carries the key's value after the step (`correlation-mismatch` otherwise): emit arguments read the state before the step, so `set gen = gen + 1 and emit Load(gen)` sends the old generation, and every reply to it looks stale.
- A rule that ignores or rejects a stale reply is the intended handling, so the `ignored-reply` note in states that have moved on is expected.
- Generated code is unchanged: the checks prove that rules only apply current replies, so the core needs no extra guard.

### State-scoped fields

A field that means something only in some states belongs to them. The `entity` block holds the fields every state has; a state lists its own fields in braces:

```text
domain Payment {
  entity Payment { amount: Int }
  states {
    Pending,
    Authorized { auth_code: String },
    Captured { auth_code: String, capture_id: String }
  }
  initial Pending
  terminal Captured
  events { Authorize(code: String), Capture(id: String), Void }
  commands { }
}

[PAY-01] When Authorize(code) occurs, if status == Pending and code != "",
         the system shall transition to Authorized and set auth_code = code.
[PAY-02] When Capture(id) occurs, if status == Authorized and id != "",
         the system shall transition to Captured and set capture_id = id.
[PAY-03] When Void occurs, if status == Authorized,
         the system shall transition to Pending.
```

- **Reads.** A rule reads a state's field only where the state is pinned: under `While in S`, or in a rule whose guard has a top-level `status == S` conjunct. Anywhere else the read is a `field-out-of-state` error.
- **Entering a state.** Each field of the state entered is set by the rule, or carried over from the field of the same name in the state it leaves (as `auth_code` from `Authorized` to `Captured` above). A field neither set nor carried is a `missing-state-field` error.
- **Staying and leaving.** `stay` keeps the payload, and `set` may update it. Leaving a state drops its fields (`Void` above forgets `auth_code`).
- **Declarations.** A name declared in several states has one type there, and does not clash with an entity field. State fields are `Int`, `Bool`, `String` or an enum.

The checks treat a state field as a field that holds nothing outside its states: witnesses and counterexamples show it only in them. The generated types are a TypeScript discriminated union, a Rust `enum` with a variant per state, and an OCaml `Payload.t` with inline records (see [Generated code](generated-code.md)). Persisted records hold a state's fields only in that state; a migration sets or carries every field of the state it maps to. A spec without state fields generates exactly what it did before.

## Types

| Type | Meaning | Operations |
| --- | --- | --- |
| `Int` | Unbounded mathematical integer | `+`, `-`, `==`, `!=`, `<`, `<=`, `>`, `>=` |
| `Bool` | Boolean (`true`, `false`) | `and`, `or`, `not`, `==`, `!=` |
| `String` | UTF-8 string literal (`"..."`) | `==`, `!=` |
| `Enum` | Declared `enum` type (`Slot::Primary`) | `==`, `!=`, `all v: Enum (...)`, `any v: Enum (...)` |
| `Set<T>` | Finite set of elements | `elem in s`, `add(s, elem)`, `remove(s, elem)` |
| `Map<K, V>` | Partial map (keyed by `Int`, `String`, etc.) | `k in m`, `m[k]`, `put(m, k, v)` |
| `Map<Enum, V>` | **Total map** (every enum value is always present) | `m[k]`, `put(m, k, v)` (`in` is not allowed — every key exists) |
| `Map<K, Alias>` | Sub-machine status map | `k in m`, `m[k]->status`, `set_status(m, k, Alias::State)` |
| `Name` | Declared named type (`type Name = ...`) | Those of its base, with values of the same type and literals |

### Named and range types

```text
type OrderId = String
type UserId = String
type Percent = Int in 0..100
type Count = Int in 0..
type Delta = Int in ..10
```

A **named type** gives a base type (`Int` or `String`) a name. Named types are nominal: an `OrderId` and a `UserId` are both strings, but they never mix. Assigning one to the other, comparing them, or passing one as a command argument declared with the other is a `type-mismatch` error. A plain `String` or `Int` value, such as a field declared `String`, does not mix with a named type either. Literals and constants are the exception: they take any type of their base (`order != ""`, `pct <= 100`). Arithmetic keeps the type: `pct + by` is a `Percent` when both operands are, and mixing `Percent` with `Count` in arithmetic is an error.

There is no conversion between named types. Values enter the system through fields, event params, configuration values and command payloads, which are declared with their type, so a conversion has nothing to convert. Strings have no operations, so a string value never needs to change type.

A **range type** adds inclusive integer bounds to an `Int` base: `lo..hi`, `lo..` (no upper bound) or `..hi` (no lower bound). The bounds are integer literals. A range type is the type of a scalar slot: a field, an event param, a command payload param, a configuration value or a constant. It cannot be the element of a `Set` or a key or value of a `Map`, because lint bounds each value of a range type and cannot bound every element; use `Int` or a named type without a range there.

What each check does with a range:

- **Inputs are assumed in range.** Lint assumes the range of every event param, configuration value and stored field, so a proof can use it: `pct >= 0` needs no invariant when `pct` is a `Percent`.
- **Outputs are proved in range.** Every update of a range-typed field and every command argument to a range-typed payload param is a proof obligation. A rule that can produce a value outside the range is a `range-violation` error, with the path that leads there.
- **Generated code checks at the boundary.** `parseEvent`, `create`, `configure` and `restore` refuse a value outside its range with a `bad-field` error that names the type and its range (`Percent (0..100)`). The step function takes the typed value, so it never receives one out of range (see [Generated code](generated-code.md#named-and-range-types)).
- **Diff and migrations.** `orthos diff` reports a changed type declaration and every range that narrows, widens or moves; widening the range of a stored field weakens the proofs that assumed it. A migration that carries a field into a narrower range must prove that every stored value fits, or map the values that do not with a clause (`migration-range-violation`).

### Field roles

```text
entity Capture {
  captured: Int money,
  refunded: Int money at most captured,
  attempts: Int counter
}
```

A **field role** says what an `Int` entity field is, after its type. Each role is sugar for a property that is checked like any rule, under a rule ID made of the field and the role:

| Role | Means | Rule ID |
| --- | --- | --- |
| `money` | never negative: `f >= 0` | `refunded:money` |
| `at most g` | never above `g` (a field, constant or configuration value): `f <= g` | `refunded:at-most:captured` |
| `at least g` | never below `g`: `f >= g` | `fee:at-least:min_fee` |
| `counter` | never decreases: no step lowers it | `attempts:counter` |

A field takes several roles, in any order. `money` and the bounds are ordinary invariants: lint proves them or reports an `invariant-violation` with a path, generated code checks them, and trace replay and the monitor see them. They are never reported as `redundant-invariant`, because a role declares what the field is. A `counter` is a property of steps rather than states. Lint reports a step that lowers it as `counter-decreases`, with the path, or proves that none does. `orthos harden --only questions` does not ask whether a counter can decrease or increase.

The role words are not keywords: `money` and `counter` remain usable as names. Roles are only for entity fields. `counter` needs an `Int` field (or a named `Int` type); `money` and the bounds report a non-`Int` field through their invariant.

### Finite quantifiers over enums

- `all v: Enum (condition)` — true if `condition` holds for every value of `Enum`.
- `any v: Enum (condition)` — true if `condition` holds for at least one value of `Enum`.

Quantifiers are only supported over declared enums (they expand finitely before checking and codegen).

---

## Rules

Every rule starts with a unique stable ID in square brackets `[ID]` and ends with a period `.`.

### 1. Ubiquitous invariant (holds in every state)

```text
[PAY-01] Every Payment shall have amount > 0.
```

### 2. State-driven invariant (holds while in a specific state)

```text
[ESC-05] While in Released, Escrow shall have kyc_verified and (not dispute_open).
```

### 3. Forbidden side effect

```text
[ESC-07] While in Created, an Escrow shall not emit TransferToSeller, RefundBuyer.
```

(The article `a` / `an` before the entity name is optional.)

### 4. Event transition rule

```text
[ESC-12] When Release(approval_code) occurs,
         if status == Funded and kyc_verified and (not dispute_open) and approval_code > 0,
         the system shall transition to Released
         and emit PersistState, TransferToSeller, EmitAuditLog.
```

Event rule forms:

- **Move to a state:** `the system shall transition to NextState`
- **Stay in a named state:** `the system shall stay in SameState`
- **Stay in whichever state the entity is currently in:** `the system shall stay`
- **Update fields (optional):** `and set field1 = expr1, field2 = expr2` (updates are evaluated simultaneously against the pre-state)
- **Emit commands (optional):** `and emit Cmd1(arg), Cmd2` (emitted in order)
- **Reject invalid input:** `the system shall reject with "reason".` (no state change, no commands)
- **Ignore harmless input:** `the system shall ignore because "reason".` (no state change, no commands)

Event parameter types in `When Event(p: Type)` may be written out or omitted (when omitted, they are taken from the `events` block). Zero-argument events may be written `When Cancel occurs,` or `When Cancel() occurs,`.

### 5. Temporal rules

Invariants and forbidden emissions talk about one state. Temporal rules talk about the **order of steps** in one entity's lifecycle: what may happen once something else has happened, and what may happen only after something else. They are safety patterns from the Dwyer, Avrunin and Corbett specification-pattern catalogue, written as sentences:

```text
[ESC-30] After Refunded, the system shall never emit TransferToSeller.
[DSP-01] After DisputeOpened, the system shall not emit PayoutSeller until DisputeResolved.
[ORD-40] The system shall enter Shipped only after PaymentCaptured.
[AUD-01] The system shall enter Closed or Cancelled only after AuditLog is emitted.
```

| Form | Pattern | Meaning |
| --- | --- | --- |
| `After P, the system shall never Q.` | Absence, after P | Once P has happened, no later step does Q. |
| `After P, the system shall not Q until R.` | Absence, after P until R | Once P has happened, no later step does Q until a step does R. The step that does R may do Q; after it the scope is closed until P happens again. |
| `The system shall Q only after P.` | Precedence | A step does Q only if P happened in an earlier step or in the same step. With Q the terminal states, this is "before the lifecycle ends, P must have happened" (existence before a state). |

The occurrences P, Q and R are what a step can do:

| Written as | In `After` / `until` / `only after` | After `shall never`, `shall not`, `shall` | Happens when |
| --- | --- | --- | --- |
| a state | `Refunded` | `enter Refunded` | a step changes the status to the state (the initial state counts as entering its state) |
| an event | `DisputeOpened` | `accept DisputeOpened` | a transition rule for the event fires (a rejected, ignored or unhandled event does not count) |
| a command | `ChargeCard is emitted` | `emit ChargeCard` | a step emits the command |

A bare name is a state when the spec declares a state by that name, otherwise an event. Alternatives are joined with `or`, and a verb carries over to the names after it: `enter Captured or Refunded or emit ChargeCard`.

"After P" counts the steps that follow the one where P happened: a step that enters `Refunded` and emits `TransferToSeller` at once does not break `[ESC-30]`, exactly as `While in S, ... shall not emit` judges a step by the state it starts in. "Only after P" accepts P in the same step.

`orthos lint` checks each temporal rule like any other safety rule: bounded model checking reports a `temporal-violation` with the shortest path that breaks it, and Spacer proves it for paths of any length (evidence level `proved`) or finds a longer path. Internally each rule becomes a monitor, a hidden Boolean in the checked model (has P happened? is the scope open?), and generated code never contains it.

Only safety is expressible. There is no "eventually" (unbounded liveness, such as "every charge is eventually captured or declined"): it holds only under fairness assumptions about the environment that the checks cannot make, so it is deliberately out of the language. Neither is a bounded response ("within N steps"): every event the environment sends counts as a step, so a deadline in steps says nothing about the system until time is an explicit event.

### Critical rules (`@critical`)

A safety rule (an invariant, a forbidden emission or a temporal rule) can be marked `@critical` right after its ID:

```text
[ESC-01] @critical Every Escrow shall have released <= deposited.
[ESC-30] @critical After Refunded, the system shall never emit TransferToSeller.
```

`orthos lint` then requires a proof of it for every reachable state. A rule it only model-checks to a depth (Spacer gave up, or the proof budget ran out) is a `critical-unproved` error, and lint exits `1`; an unmarked rule in that case is only a note. It is `--require-proof` for the rules that matter most, always on, so a refactoring cannot silently downgrade them from proved to bounded. A critical rule proved only assuming the contracts of pure functions is a `critical-assumes-contract` warning: the host implements them, so the proof holds only for implementations that meet them. `orthos migrate check` requires a proof of a critical rule of the new version for migrated entities too, and `orthos doc --as review` and `orthos doc --as assurance` mark critical rules. An event rule cannot be `@critical`: it has no evidence level.

---

## Migration files (`.migrate`)

A `.migrate` file maps stored entities from a frozen old spec version to a new spec version:

```text
migration Shipment
  from "versions/shipment@1.orthos"
  to   "shipment.orthos"

[MIG-01] DeliveryFailed where delivery_attempts < 3 -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-03] set return_reason = "".
[MIG-04] drop field legacy_note.
[MIG-05] set risk_score = host ensures risk_score >= 0 and risk_score <= 100.
```

- Paths in `from` and `to` are resolved relative to the `.migrate` file.
- Unlisted states that still exist in `to` map to themselves implicitly (`MIG-=State`).
- Unchanged fields with matching name and type carry over automatically.
- Removed or re-typed fields must be listed with `drop field ...`.
- New scalar or total-map fields must be set via a clause `and set ...` or a global `set ...`. New `Set` and partial `Map` fields start empty.

### Configuration changes

A migration can change a configuration value, alone or with a new version:

```text
migration Canary
  from "versions/canary@1.orthos"
  to   "canary.orthos"

[CFG-01] config floor_ms from 1000 to 5000.
[MIG-01] Canary where min_ms < floor_ms -> Canary and set min_ms = floor_ms.
[MIG-02] Canary where min_ms >= floor_ms -> Canary.
```

- `[ID] config NAME from OLD to NEW.` says the stored entities were reached under a value `OLD` allows and the migrated ones run under a value `NEW` allows. Each side is a literal (`5000` reads `floor_ms == 5000`) or a predicate over the value and constants (`floor_ms >= 5000 and floor_ms <= 9000`), on top of the spec's own `where`.
- Without a `config` item a value is the same on both sides, so a migration never changes it silently.
- `orthos migrate check` checks every entity the old spec reaches under the old value against the invariants under the new one: a `migration-invariant-violation` shows the old path (`config: floor_ms = 1000`) and the new value (`new floor_ms = 5000`), or the evidence proves that none breaks.
- In the clauses' guards and sets, the name is the **new** value, so a clause can say what happens to the entities the change invalidates, such as raising them to the new floor.
- A migration that only changes configuration names the same spec twice: `from` the frozen snapshot of the current version, `to` the spec, with the same version. Any other change of the spec still needs a version bump.
- Generated cores reject migrations from versions with configuration values, so a configuration change is checked, not compiled. A trace of one (`orthos verify --migration`) needs a version bump to mark the migration step; its old and new `config` must satisfy the two sides, and the clauses read the new value.

---

## System files (`.system`)

A `.system` file composes unchanged member specs into one system and states
invariants that span entities, such as "every remote's copy of the platform
equals the host's". `orthos lint file.system` proves each one **for any
number of members** or shows a path with one member of each population that
breaks it.

```text
system Shop

import "./hub.orthos"   as Hub
import "./group.orthos" as Group
import "./item.orthos"  as Item

one  hub:    Hub                                // a singleton
many groups: Group by String                    // keyed by a String
many items:  Item by String on groups via group // each item on the group its `group` field names

events {
  MakeGroup(g: String),
  AddItem(id: String, g: String),
  Close,
  Reopen,
  Freeze(g: String)
}

[S-10] When MakeGroup(g) occurs, the system shall create groups[g].

[S-20] When AddItem(id, g) occurs,
       if g in groups and hub.status == Hub::Open,
       the system shall create items[id] on g with closed = false
       and step it with Join(g).

[S-30] When Close occurs,
       if all i in items (i.seen <= hub.level),
       the system shall step hub with Close
       and step every i in items with HubClosed.

[S-31] When Close occurs,
       if any i in items (i.seen > hub.level),
       the system shall reject with "an item is ahead of the hub".

[S-32] When Reopen occurs,
       the system shall step hub with Reopen
       and step every i in items with HubOpened.

[S-40] When Freeze(g) occurs,
       if g in groups,
       the system shall step groups[g] with Freeze(hub.level)
       and step every i in items on g with Seen(hub.level).

[S-90] Every i in items shall have i.closed == (hub.status == Hub::Closed).
[S-91] Every i in items shall have groups[i.group].size >= 0.
```

- **Components.** `one c: Alias` is a singleton; `many c: Alias by T` is a
  population keyed by `T`; `on p via f` makes it a child of population `p`,
  its member's field `f` naming the parent's key. Lint proves the parent
  link itself (`items.group`): a member's `f` always names an existing
  parent.
- **Reading state.** `c.f` is a singleton's field, `P[k].f` a member's,
  `m.f` and `m.pred(args)` a bound member's field or `define` predicate,
  `k in P` whether a member exists, `Alias::State` a member state. Statuses
  compare as `c.status == Alias::State`.
- **System rules** are EARS event rules whose effects step members, all in
  one atomic step: `create P[k] [on k'] [with f = e, ...] [and step it with
  E(args)]`, `step c with E(args)`, `step P[k] with E(args)`, `step every m
  in P [on k] with E(args)`, or `reject with "..."` / `ignore because
  "..."`. A rule is selected by the first guard (without its `all`
  conjuncts) that holds; the step happens only if the `all` conjuncts hold
  and every member stepped accepts its event (its spec transitions or
  ignores). If any refuses, nothing changes. `create` refuses when the key
  exists or the parent does not.
- **Per-member params.** `Stage(level: Int, per groups (cap: Int))` gives an
  event one `cap` per group, read as `cap[g]` for a group `g` the rule is
  about, or `cap[i.group]` for an item `i`.
- **Own events.** A member's events that no system rule sends are its own:
  each member handles them alone (`items[k].Seen(...)` in a path). An event
  a system rule sends is reserved to the system. Without `S-32` above,
  `Reopen` would be the hub's own event, and lint would show `S-90` broken
  by a path that closes the hub and reopens it alone.
- **Invariants** are `Every m in P shall have <predicate>` over one member,
  its ancestors (`groups[m.group]`), singletons and constants.
- **Invariants of two members** are `Every m, n in P shall have <predicate>`,
  for every two distinct members, each read with its own ancestors:

  ```
  [C-90] Every a, b in workers shall have
         not (a.status == Worker::Leading and b.status == Worker::Leading).
  ```

  This is how a property such as "at most one leader" or "two remotes on one
  point see the same window" is stated. A rule enforces it with an acceptance
  condition: `if id in workers and all w in workers (w.status !=
  Worker::Leading)`.
- **Caps** count members: `count(m in P where <condition>) <= c`, with `c`
  a constant up to 3, stated for the whole system or for the children of one
  parent:

  ```
  [C-80] The system shall have count(w in workers where w.status == Worker::Leading) <= 1.
  [C-81] Every t in teams shall have
         count(w in workers on t where w.status == Worker::Leading) <= 1.
  ```

  The condition reads the counted member, its ancestors, singletons and, in
  the second form, the parent (`t`). `< c` and `== 0` work too.
- **Counts and sums** in general: `count(m in P [on p] where φ)` and
  `sum(m in P [on p] [where φ], e)` may appear anywhere in an invariant, with
  any bound, compared with the parent's fields or with each other:

  ```
  [PS-90] Every p in payments shall have
          p.refunded == sum(r in refunds on p, r.amount).
  [PS-93] Every p in payments shall have
          count(r in refunds on p where r.status == Refund::Issued) <= 10.
  ```

  The body (`φ` and `e`) reads only the counted member (S7). `count` and
  `sum` appear only in invariants, never inside another aggregate: a rule
  that needs a count keeps a counter on the parent, and an invariant such as
  `PS-90` proves that counter right. `The system shall have` takes a
  predicate over aggregates, singletons and constants.
- **Shared state.** A rule about one member may also step its ancestor or a
  singleton, in the same atomic step (`create refunds[r] on p ... and step
  payments[p] with Refunded(amount)`): this is how a parent keeps the
  counter an invariant checks.

### Shape conditions

A proof on a product with one member of each population is a proof for any
number of members only when the system has the following shape. Each
violation is a `system-shape` error naming the condition:

| Condition | What it requires | Why the proof needs it |
| --- | --- | --- |
| S1 (locality) | a rule or invariant reads only the member it is about, its ancestors, singletons, the event's params and the instances the rule addresses | two members never read each other, so one stands for all |
| S3 (conjunctive coordination) | `all m in P (...)` only as a top-level conjunct of a guard that changes state, `any` only in a rule that rejects or ignores, neither in an invariant (name two members instead: `Every m, n in P`, or count them: `count(m in P where ...) <= c`) | each member's veto is checked on its own |
| S4 (fixed parents) | the parent link is set by `create ... on k` and no member rule changes it | a member never moves between parents |
| S5 (scoped broadcasts) | a rule addressed to one instance steps it and its own children (`step every ... on k`), and the rules of one event address the same instances | an unaddressed member is untouched by an addressed step |
| S6 (atomicity) | each component is stepped at most once per rule | one step per member per system step |
| S7 (aggregates follow one member) | the body of a `count` or `sum` reads only the counted member, no `step every` changes a field it reads, and aggregates appear only in invariants, not nested | a running total follows each member's own steps |
| outside v1 | member specs without sub-machines or `State`-typed fields | not yet supported |

### Evidence

`orthos lint` builds the product (the singletons, one member of each
population with its parent, and the rules), and settles each invariant with
the usual engines: inductive, then bounded model checking, then Spacer.
Proved reads `proved for any number of items`; a violation is a
`system-invariant-violation` with a path that creates one member (`items["a"]`).

An invariant of two members is settled the same way on products with two
members of the population. There is one product for each way their parents can
coincide: on one parent, on two, and so on up the chain of ancestors. The same
shape conditions make a proof on each of these products a proof for any number
of members. A violation is a path with two members, and each step names the
member it is about by its key (`C-30 (workers["a"]:W-11)`). The members'
proved one-member invariants serve as lemmas.

A cap `count(m in P where φ) <= c` holds exactly when no `c + 1` distinct
members all satisfy `φ`, a property of `c + 1` members. It is settled the
same way, on one product per way the chains of `c + 1` members can coincide
level by level (for one parent level and three members, five products; for a
cap per parent, one). Proved on all of them, it holds for any number of
members; a violation is a path with `c + 1` members that all satisfy `φ`.

Any other count or sum (a cap above 3, a `sum`, an aggregate compared with
a field) is settled with a running total: a ghost field on the parent (or
the system) that each rule updates by the change in the contributions of the
members it steps, and an invariant over that total. The members the product
does not track are covered by an anonymous sibling of each tracked member,
which may take any state the population's proved one-member invariants and
parent links allow, at any step. Those facts are themselves proved under the
same assumption, round after round, until they stop changing, so a proof is a
proof for any number of members. A violation whose path moves an anonymous
member is confirmed on products with up to 3 real members of the counted
population; when none of them breaks the invariant, the verdict is a note
(model-checked, not proved) instead of an error: "with the members it does
not track in any state their proved invariants allow, a path breaks it, but
none with up to 3 real members of X does".

A `create P[k] on k' with f = e, ...` starts the member with the rule's
values; a field it leaves out takes the value the member's initial predicate
pins (`f == 0`), else its type's zero. The parent link is not set by the
creation: the member's own rule sets it, in the step that follows (`and step
it with Join(k')`), and lint proves it names the parent. A creation whose
values the member's initial state refuses is a `create-not-initial` error
with the path to it, because the member's `create` would reject the step.

Every `step every m in P with E` is checked the same way for coverage: each
state of P's spec with no rule for `E` (not even an ignore or a reject) must
be unreachable for a member, because one member that cannot take `E` refuses
the whole atomic step. A reachable one is a `broadcast-unhandled` error with
the path to it.

`orthos verify <file.system> --trace t.json` replays a trace of the running
system against the same rules, with each recorded member an instance of its
own, and checks every state against the invariants (see
[Verify traces](../how-to/verify-traces.md#system-traces)).

`orthos gen <file.system> --target ts|rust` generates a pure, atomic `step(world, event)` router importing each member spec's generated core. It returns `transitioned`, `rejected`, `ignored` or `unhandled`, with the world (unchanged unless it transitioned). A system with `per P` params also returns `invalid`, with a reason such as `c_min has no value for points["p"]`, for an event whose per-member param misses the value of an existing member of `P`; no rule runs and the world is unchanged.

---

## Recent Language Extensions

### Constant Multiplication, Division, and Unit Algebra (`CORE-03`, `TYPE-03`)

Expressions support `*`, Euclidean `/`, and `%` when multiplication has at least one constant integer operand and `/` or `%` has a non-zero constant integer divisor (preserving linear decidable arithmetic in Z3). Nominal `Int` types act as dimensional units:

- `Cents + Cents : Cents`, `Cents * Int : Cents`, `Cents / Int : Cents`, `Cents / Cents : Int`
- `Cents + Dollars`, `Cents * Cents`, `Cents / Dollars`, and `Int / Cents` are type errors.

### Information-Flow Labels (`TYPE-02`)

Entity/payload fields and event parameters may carry `@label` annotations (e.g. `email: String @pii`), and commands may declare `external [allows label | ...]` or `internal`. Orthos propagates labels through state updates to a fixed point and reports `label-leak` if labelled data flows into an `external` command that does not allow that label.

### Explicit Timeouts (`ASYNC-02`)

Events may be marked `timeout` (e.g. `PaymentTimedOut timeout`), and states that intentionally wait without a timeout may be listed in `waits indefinitely State1, State2`. Waiting states entered by emitting a `replies` command without a timeout handler emit a `missing-timeout` note.

A timer fires whenever a rule handles it: lint does not model time, so it can fire early while a reply is in flight, and it is not cancelled when the reply arrives first. Lint checks both races in every waiting state (`timer-race`): a late reply after the timeout, or a stale timer after the reply, must not fire the waiting state's handler again, and a stale timer must be handled (usually `shall ignore because "a stale timer"`). A late reply no rule handles after the timeout is an `unhandled-reply`.
