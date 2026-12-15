# Subscription — review

**6 rules · 2 safety rules proved for all reachable states · 0 errors · 0 warnings**

## Findings

No errors or warnings.

## Pure functions (trust points)

The host implements these calculations. The checks take each contract on trust; the generated core checks it at every call and stops the step with a contract violation when it does not hold.

- **refund(paid: Int, used_days: Int, period_days: Int) -> Int**
  - requires `0 <= paid and period_days > 0 and 0 <= used_days and used_days <= period_days`
  - ensures `0 <= result and result <= paid`
  - relied on by SUB-01

## Trust-point impact

What breaks if one host implementation violates its contract while every other contract holds: each function's ensures is dropped in turn and the invariants and forbidden emissions are re-checked (paths of up to 6 steps, then an unbounded proof). A rule that reads nothing the function's result flows into holds independently.

| Contract violated | Breaks | Holds independently |
| --- | --- | --- |
| `refund` | **SUB-01** | SUB-02 |

- `refund` breaks **SUB-01**: `Active → Cancel [SUB-05] → Cancelled → Settle [SUB-06] → Closed`, ending in `status = Closed, paid = 1, period_days = 26286, used_days = 0, refunded = 2`

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### All states

- **SUB-01** `Every Subscription shall have 0 <= refunded and refunded <= paid.` — *proved for all reachable states, assuming refund's contract*
- **SUB-02** `Every Subscription shall have period_days > 0 and 0 <= used_days and used_days <= period_days.` — *proved for all reachable states*

### Active

- **SUB-03** `When UseDay occurs, if status == Active and used_days < period_days, the system shall stay and set used_days = used_days + 1.`
  - e.g. `Active, period_days = 1, used_days = 0 → UseDay → Active (used_days = 1); emits nothing`
- **SUB-04** `When UseDay occurs, if status == Active and used_days == period_days, the system shall reject with "the period is used up".`
- **SUB-05** `When Cancel occurs, if status == Active, the system shall transition to Cancelled.`
  - e.g. `Active → Cancel → Cancelled; emits nothing`

### Cancelled

- **SUB-06** `When Settle occurs, if status == Cancelled, the system shall transition to Closed and set refunded = refund(paid, used_days, period_days) and emit PersistState, PayOut(refund(paid, used_days, period_days)).`
  - e.g. `Cancelled, paid = 1, period_days = 1, used_days = 0, refunded = 0 → Settle → Closed; emits PersistState, PayOut(0)`

## State × event

| State | `UseDay` | `Cancel` | `Settle` |
| --- | --- | --- | --- |
| Active (initial) | `SUB-03` stay<br>`SUB-04` reject | `SUB-05` → Cancelled | — |
| Cancelled | — | — | `SUB-06` → Closed |
| Closed (terminal) | — | — | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> Active
    Active --> Active: UseDay [SUB-03]
    Active --> Cancelled: Cancel [SUB-05]
    Cancelled --> Closed: Settle [SUB-06]
```
