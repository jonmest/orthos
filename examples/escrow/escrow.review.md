# Escrow — review

**23 rules · 12 safety rules proved for all reachable states (2 by Spacer) · 0 errors · 0 warnings**

## Findings

No errors or warnings.

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### All states

- **ESC-01** `Every Escrow shall have amount >= 100.` — *proved for all reachable states*
- **ESC-02** `Every Escrow shall have fee >= 0 and fee < amount.` — *proved for all reachable states*
- **ESC-22** `After OpenDispute or Refunded, the system shall never emit TransferToSeller.` — *proved for all reachable states by Spacer*
- **ESC-23** `The system shall emit TransferToSeller or RefundBuyer only after ReserveFunds is emitted.` — *proved for all reachable states by Spacer*

### Created

- **ESC-03** `While in Created, Escrow shall have not dispute_open.` — *proved for all reachable states*
- **ESC-07** `While in Created, an Escrow shall not emit TransferToSeller, RefundBuyer.` — *proved for all reachable states*
- **ESC-11** `When Fund(deposit_amount) occurs, if status == Created and deposit_amount == amount and kyc_verified, the system shall transition to Funded and emit PersistState, ReserveFunds, EmitAuditLog.`
  - e.g. `Created, amount = 100, kyc_verified = true → Fund(deposit_amount = 100) → Funded; emits PersistState, ReserveFunds, EmitAuditLog`
- **ESC-15** `When Cancel() occurs, if status == Created and (not dispute_open), the system shall transition to Cancelled and emit PersistState, EmitAuditLog.`
  - e.g. `Created, dispute_open = false → Cancel → Cancelled; emits PersistState, EmitAuditLog`
- **ESC-16** `When Fund(deposit_amount) occurs, if status == Created and (not kyc_verified), the system shall reject with "funding requires a KYC-verified buyer".`
- **ESC-17** `When Fund(deposit_amount) occurs, if status == Created and kyc_verified and deposit_amount != amount, the system shall reject with "the deposit must equal the escrow amount".`

### Funded

- **ESC-12** `When Release(approval_code) occurs, if status == Funded and kyc_verified and (not dispute_open) and approval_code > 0, the system shall transition to Released and emit PersistState, TransferToSeller, EmitAuditLog.`
  - e.g. `Funded, kyc_verified = true, dispute_open = false → Release(approval_code = 1) → Released; emits PersistState, TransferToSeller, EmitAuditLog`
- **ESC-13** `When OpenDispute() occurs, if status == Funded and (not dispute_open), the system shall transition to Disputed and set dispute_open = true and emit NotifyDispute, PersistState, EmitAuditLog.`
  - e.g. `Funded, dispute_open = false → OpenDispute → Disputed (dispute_open = true); emits NotifyDispute, PersistState, EmitAuditLog`
- **ESC-18** `When Release(approval_code) occurs, if status == Funded and approval_code <= 0, the system shall reject with "release needs a positive approval code".`
- **ESC-19** `When Release(approval_code) occurs, if status == Funded and approval_code > 0 and ((not kyc_verified) or dispute_open), the system shall reject with "release requires a KYC-verified buyer and no open dispute".`
- **ESC-20** `When OpenDispute() occurs, if status == Funded and dispute_open, the system shall ignore because "a dispute is already open".`

### Released

- **ESC-05** `While in Released, Escrow shall have kyc_verified and (not dispute_open).` — *proved for all reachable states*
- **ESC-09** `While in Released, an Escrow shall not emit RefundBuyer.` — *proved for all reachable states*

### Disputed

- **ESC-04** `While in Disputed, Escrow shall have dispute_open.` — *proved for all reachable states*
- **ESC-08** `While in Disputed, an Escrow shall not emit TransferToSeller.` — *proved for all reachable states*
- **ESC-14** `When ResolveRefund(arbitrator_id) occurs, if status == Disputed and dispute_open and arbitrator_id > 0, the system shall transition to Refunded and set dispute_open = false and emit PersistState, RefundBuyer, EmitAuditLog.`
  - e.g. `Disputed, dispute_open = true → ResolveRefund(arbitrator_id = 1) → Refunded (dispute_open = false); emits PersistState, RefundBuyer, EmitAuditLog`
- **ESC-21** `When ResolveRefund(arbitrator_id) occurs, if status == Disputed and arbitrator_id <= 0, the system shall reject with "a refund must name a valid arbitrator".`

### Refunded

- **ESC-06** `While in Refunded, Escrow shall have not dispute_open.` — *proved for all reachable states*

### Cancelled

- **ESC-10** `While in Cancelled, an Escrow shall not emit TransferToSeller, RefundBuyer.` — *proved for all reachable states*

## State × event

| State | `Fund` | `Release` | `OpenDispute` | `ResolveRefund` | `Cancel` |
| --- | --- | --- | --- | --- | --- |
| Created (initial) | `ESC-11` → Funded<br>`ESC-16` reject<br>`ESC-17` reject | — | — | — | `ESC-15` → Cancelled |
| Funded | — | `ESC-12` → Released<br>`ESC-18` reject<br>`ESC-19` reject | `ESC-13` → Disputed<br>`ESC-20` ignore | — | — |
| Released (terminal) | — | — | — | — | — |
| Disputed | — | — | — | `ESC-14` → Refunded<br>`ESC-21` reject | — |
| Refunded (terminal) | — | — | — | — | — |
| Cancelled (terminal) | — | — | — | — | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> Created
    Created --> Funded: Fund [ESC-11]
    Funded --> Released: Release [ESC-12]
    Funded --> Disputed: OpenDispute [ESC-13]
    Disputed --> Refunded: ResolveRefund [ESC-14]
    Created --> Cancelled: Cancel [ESC-15]
```
