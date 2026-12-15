# Payment — review

**8 rules · 3 safety rules proved for all reachable states · 0 errors · 1 warning**

## Findings

- **warning** `redundant-invariant` `POL-01`, `POL-02` (line 16): POL-01 is redundant (subsumed by POL-02)

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### All states

- **POL-01** `Every Payment shall have amount > 0.` — *proved for all reachable states*
- **POL-02** `Every Payment shall have amount > 1.` — *proved for all reachable states*

### Pending

- **PAY-01** `When Authorize(code) occurs, if status == Pending and code != "", the system shall transition to Authorized and set auth_code = code.`
  - e.g. `Pending → Authorize(code = "0") → Authorized (auth_code = "0"); emits nothing`
- **PAY-04** `When Authorize(code) occurs, if status == Pending and code == "", the system shall reject with "an authorization needs a code".`

### Authorized

- **PAY-02** `When Capture(id) occurs, if status == Authorized and id != "", the system shall transition to Captured and set capture_id = id.`
  - e.g. `Authorized → Capture(id = "0") → Captured (capture_id = "0"); emits nothing`
- **PAY-03** `When Void occurs, if status == Authorized, the system shall transition to Pending.`
  - e.g. `Authorized → Void → Pending; emits nothing`
- **PAY-05** `When Capture(id) occurs, if status == Authorized and id == "", the system shall reject with "a capture needs an ID".`

### Captured

- **POL-03** `While in Captured, Payment shall have capture_id != "".` — *proved for all reachable states*

## State × event

| State | `Authorize` | `Capture` | `Void` |
| --- | --- | --- | --- |
| Pending (initial) | `PAY-01` → Authorized<br>`PAY-04` reject | — | — |
| Authorized | — | `PAY-02` → Captured<br>`PAY-05` reject | `PAY-03` → Pending |
| Captured (terminal) | — | — | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> Pending
    Pending --> Authorized: Authorize [PAY-01]
    Authorized --> Captured: Capture [PAY-02]
    Authorized --> Pending: Void [PAY-03]
```
