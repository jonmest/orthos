# OrderSaga — review

**46 rules · 20 safety rules proved for all reachable states (3 by Spacer) · 2 obligations proved for all reachable states (2 by Spacer) · 0 errors · 0 warnings · 5 notes**

Imports: `Shipment` (`./shipment.orthos`)

## Findings

No errors or warnings.

<details>
<summary>5 notes</summary>

- **note** `missing-timeout` `ORD-17`: waiting state FraudReview (entered after emitting RunFraudCheck) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely FraudReview`
- **note** `missing-timeout` `ORD-18`: waiting state ReservingInventory (entered after emitting ReserveWarehouseStock) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely ReservingInventory`
- **note** `missing-timeout` `ORD-21`: waiting state ChargingPayment (entered after emitting ChargeCard) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely ChargingPayment`
- **note** `missing-timeout` `ORD-24`: waiting state Compensating (entered after emitting ReleaseWarehouseStock) has no timeout handler: add a TimerFired or `timeout` event transition, or mark `waits indefinitely Compensating`
- **note** `coverage-gap` `ORD-17`, `ORD-29` (line 148): SubmitOrder in Draft is unhandled for some inputs (no guard of ORD-17, ORD-29 holds), but only in states not reached within 8 steps (witness is such a state)
  - witness: `inventory_reserved = true, payment_captured = false, cust_id = "A", subtotal = 1, tax = 0, discount = 0`

</details>

## Rules

Each transition rule has one example found by the solver: the event with its params, the resulting state and the commands emitted. Its start state is reached from the initial state unless marked "(satisfies invariants)".

### All states

- **ORD-01** `Every Order shall have discount_cents <= subtotal_cents and fraud_score >= 0 and fraud_score <= 100 and compensation_steps >= 0.` — *proved for all reachable states*
- **ORD-45** `The system shall emit DispatchCarrier only after PaymentCaptured.` — *proved for all reachable states by Spacer*
- **ORD-46** `The system shall emit IssueRefund only after PaymentCaptured.` — *proved for all reachable states by Spacer*
- **ORD-47** `After PaymentDeclined, the system shall never emit DispatchCarrier.` — *proved for all reachable states by Spacer*

### Draft

- **ORD-37** `While in Draft, Order shall have compensation_steps == 0.` — *proved for all reachable states*
- **ORD-11** `While in Draft, an Order shall not emit ChargeCard, DispatchCarrier, IssueRefund.` — *proved for all reachable states*
- **ORD-17** `When SubmitOrder(cust_id: CustomerId, subtotal: Cents, tax: Cents, discount: Cents) occurs, if status == Draft and cust_id != "" and subtotal > 0 and discount <= subtotal and (not inventory_reserved) and (not payment_captured), the system shall transition to FraudReview and set customer_id = cust_id, subtotal_cents = subtotal, tax_cents = tax, discount_cents = discount, fraud_cleared = false and emit RunFraudCheck(cust_id, subtotal).`
  - e.g. `Draft, customer_id = "", subtotal_cents = 0, tax_cents = 0, discount_cents = 0, fraud_cleared = false, inventory_reserved = false, payment_captured = false → SubmitOrder(cust_id = "0", subtotal = 1, tax = 0, discount = 0) → FraudReview (customer_id = "0", subtotal_cents = 1); emits RunFraudCheck("0", 1)`
- **ORD-29** `When SubmitOrder(cust_id: CustomerId, subtotal: Cents, tax: Cents, discount: Cents) occurs, if status == Draft and (cust_id == "" or subtotal <= 0 or discount > subtotal), the system shall reject with "an order needs a customer, a positive subtotal, and a discount no larger than the subtotal".`

### FraudReview

- **ORD-02** `While in FraudReview, Order shall have customer_id != "" and subtotal_cents > 0 and (not inventory_reserved) and (not payment_captured) and compensation_steps == 0.` — *proved for all reachable states*
- **ORD-12** `While in FraudReview, an Order shall not emit ChargeCard, DispatchCarrier, IssueRefund.` — *proved for all reachable states*
- **ORD-18** `When FraudPassed(score: Int) occurs, if status == FraudReview and score >= 0 and score < 80, the system shall transition to ReservingInventory and set fraud_score = score, fraud_cleared = true and emit ReserveWarehouseStock(customer_id).`
  - e.g. `FraudReview, customer_id = "0", fraud_score = 0, fraud_cleared = false → FraudPassed(score = 0) → ReservingInventory (fraud_cleared = true); emits ReserveWarehouseStock("0")`
- **ORD-19** `When FraudRejected(score: Int) occurs, if status == FraudReview and score >= 80 and score <= 100 and compensation_steps == 0, the system shall transition to Cancelled and set fraud_score = score, fraud_cleared = false and emit NotifyOrderRejected(customer_id, score).`
  - e.g. `FraudReview, customer_id = "0", fraud_score = 0, fraud_cleared = false, compensation_steps = 0 → FraudRejected(score = 80) → Cancelled (fraud_score = 80); emits NotifyOrderRejected("0", 80)`
- **ORD-30** `When FraudPassed(score: Int) occurs, if status == FraudReview and (score < 0 or score >= 80), the system shall transition to Cancelled and set fraud_cleared = false and emit NotifyOrderRejected(customer_id, score).`
  - e.g. `FraudReview, customer_id = "0", fraud_cleared = false → FraudPassed(score = -1) → Cancelled; emits NotifyOrderRejected("0", -1)`
- **ORD-31** `When FraudRejected(score: Int) occurs, if status == FraudReview and (score < 80 or score > 100), the system shall transition to Cancelled and set fraud_cleared = false and emit NotifyOrderRejected(customer_id, score).`
  - e.g. `FraudReview, customer_id = "0", fraud_cleared = false → FraudRejected(score = 0) → Cancelled; emits NotifyOrderRejected("0", 0)`

### ReservingInventory

- **ORD-03** `While in ReservingInventory, Order shall have customer_id != "" and subtotal_cents > 0 and fraud_cleared and fraud_score < 80 and (not payment_captured) and compensation_steps == 0.` — *proved for all reachable states*
- **ORD-13** `While in ReservingInventory, an Order shall not emit DispatchCarrier, IssueRefund.` — *proved for all reachable states*
- **ORD-20** `When ReserveSku(sku: Sku) occurs, if status == ReservingInventory and sku != "" and not (sku in reserved_skus), the system shall stay in ReservingInventory and set reserved_skus = add(reserved_skus, sku) and emit LockSkuInventory(sku).`
  - e.g. `ReservingInventory, reserved_skus = {} → ReserveSku(sku = "0") → ReservingInventory (reserved_skus = {"0"}); emits LockSkuInventory("0")`
- **ORD-21** `When InventoryConfirmed() occurs, if status == ReservingInventory, the system shall transition to ChargingPayment and set inventory_reserved = true and emit ChargeCard(customer_id, subtotal_cents).`
  - e.g. `ReservingInventory, customer_id = "0", subtotal_cents = 1, inventory_reserved = false → InventoryConfirmed → ChargingPayment (inventory_reserved = true); emits ChargeCard("0", 1)`
- **ORD-22** `When InventoryOutOfStock() occurs, if status == ReservingInventory and compensation_steps == 0, the system shall transition to Cancelled and set inventory_reserved = false and emit ReleaseWarehouseStock(customer_id), ReleaseSkuLocks(reserved_skus), NotifyOutOfStock(customer_id).`
  - e.g. `ReservingInventory, customer_id = "0", reserved_skus = {}, inventory_reserved = false, compensation_steps = 0 → InventoryOutOfStock → Cancelled; emits ReleaseWarehouseStock("0"), ReleaseSkuLocks({}), NotifyOutOfStock("0")`
- **ORD-32** `When ReserveSku(sku: Sku) occurs, if status == ReservingInventory and sku == "", the system shall reject with "a SKU must not be empty".`
- **ORD-38** `When ReserveSku(sku: Sku) occurs, if status == ReservingInventory and sku != "" and sku in reserved_skus, the system shall ignore because "the SKU is already locked: a redelivered reservation".`

### ChargingPayment

- **ORD-04** `While in ChargingPayment, Order shall have customer_id != "" and subtotal_cents > 0 and fraud_cleared and fraud_score < 80 and inventory_reserved and (not payment_captured).` — *proved for all reachable states*
- **ORD-14** `While in ChargingPayment, an Order shall not emit DispatchCarrier.` — *proved for all reachable states*
- **ORD-23** `When PaymentCaptured() occurs, if status == ChargingPayment, the system shall transition to AwaitingShipment and set payment_captured = true and emit CreateShipmentLabel(customer_id).`
  - e.g. `ChargingPayment, customer_id = "0", payment_captured = false → PaymentCaptured → AwaitingShipment (payment_captured = true); emits CreateShipmentLabel("0")`
- **ORD-24** `When PaymentDeclined(reason: String) occurs, if status == ChargingPayment, the system shall transition to Compensating and set compensation_steps = 1 and emit ReleaseWarehouseStock(customer_id), ReleaseSkuLocks(reserved_skus), NotifyPaymentFailed(customer_id, reason).`
  - e.g. `ChargingPayment, customer_id = "0", reserved_skus = {}, compensation_steps = 0 → PaymentDeclined(reason = "") → Compensating (compensation_steps = 1); emits ReleaseWarehouseStock("0"), ReleaseSkuLocks({}), NotifyPaymentFailed("0", "")`
- **ORD-40** `When InventoryOutOfStock() occurs, if status == ChargingPayment, the system shall ignore because "the warehouse confirmed the stock: an out-of-stock report after the confirmation is stale".`

### AwaitingShipment

- **ORD-05** `While in AwaitingShipment, Order shall have customer_id != "" and subtotal_cents > 0 and fraud_cleared and fraud_score < 80 and inventory_reserved and payment_captured.` — *proved for all reachable states*
- **ORD-26** `When CarrierPickedUp(shipment_id: ShipmentId) occurs, if status == AwaitingShipment and shipment_id != "", the system shall transition to InTransit and set shipments = set_status(shipments, shipment_id, Shipment::PendingLabel) and emit DispatchCarrier(shipment_id), SendTrackingEmail(customer_id, shipment_id).`
  - e.g. `AwaitingShipment, customer_id = "0", shipments = {} → CarrierPickedUp(shipment_id = "0") → InTransit (shipments = {"0": Shipment::PendingLabel}); emits DispatchCarrier("0"), SendTrackingEmail("0", "0")`
- **ORD-42** `When PaymentDeclined(reason: String) occurs, if status == AwaitingShipment, the system shall ignore because "the payment was captured: a decline after the capture is stale".`
- **ORD-34** `When CarrierPickedUp(shipment_id: ShipmentId) occurs, if status == AwaitingShipment and shipment_id == "", the system shall reject with "a pickup must name the shipment".`

### InTransit

- **ORD-06** `While in InTransit, Order shall have customer_id != "" and subtotal_cents > 0 and fraud_cleared and fraud_score < 80 and inventory_reserved and payment_captured.` — *proved for all reachable states*
- **ORD-27** `When CarrierDelivered(shipment_id: ShipmentId) occurs, if status == InTransit and shipment_id in shipments, the system shall transition to Delivered and emit SendDeliveryConfirmation(customer_id, shipment_id).`
  - e.g. `InTransit, customer_id = "0", shipments = {"0": Shipment::PendingLabel} → CarrierDelivered(shipment_id = "0") → Delivered; emits SendDeliveryConfirmation("0", "0")`
- **ORD-35** `When CarrierDelivered(shipment_id: ShipmentId) occurs, if status == InTransit and not (shipment_id in shipments), the system shall reject with "only a shipment that was picked up can be delivered".`

### Delivered

- **ORD-07** `While in Delivered, Order shall have customer_id != "" and subtotal_cents > 0 and fraud_cleared and fraud_score < 80 and inventory_reserved and payment_captured.` — *proved for all reachable states*
- **ORD-28** `When RequestRefund(reason: String) occurs, if status == Delivered and reason != "", the system shall transition to Refunded and set payment_captured = false and emit IssueRefund(customer_id, subtotal_cents), ScheduleReturnPickup(customer_id, reason).`
  - e.g. `Delivered, customer_id = "0", subtotal_cents = 1, payment_captured = true → RequestRefund(reason = "0") → Refunded (payment_captured = false); emits IssueRefund("0", 1), ScheduleReturnPickup("0", "0")`
- **ORD-36** `When RequestRefund(reason: String) occurs, if status == Delivered and reason == "", the system shall reject with "a refund request must give a reason".`

### Compensating

- **ORD-08** `While in Compensating, Order shall have inventory_reserved and (not payment_captured) and compensation_steps == 1.` — *proved for all reachable states*
- **ORD-15** `While in Compensating, an Order shall not emit ChargeCard, DispatchCarrier.` — *proved for all reachable states*
- **ORD-25** `When CompensationCompleted() occurs, if status == Compensating and compensation_steps == 1, the system shall transition to Cancelled and set inventory_reserved = false, compensation_steps = 0 and emit RecordOrderCancelled(customer_id).`
  - e.g. `Compensating, customer_id = "0", inventory_reserved = true, compensation_steps = 1 → CompensationCompleted → Cancelled (inventory_reserved = false, compensation_steps = 0); emits RecordOrderCancelled("0")`
- **ORD-43** `When PaymentCaptured() occurs, if status == Compensating and not capture_refunded, the system shall stay and set capture_refunded = true and emit IssueRefund(customer_id, subtotal_cents).`
  - e.g. `Compensating, customer_id = "0", subtotal_cents = 1, capture_refunded = false → PaymentCaptured → Compensating (capture_refunded = true); emits IssueRefund("0", 1)`
- **ORD-44** `When PaymentCaptured() occurs, if status == Compensating and capture_refunded, the system shall ignore because "the late capture is refunded already: a redelivered capture".`

### Cancelled

- **ORD-09** `While in Cancelled, Order shall have (not inventory_reserved) and (not payment_captured) and compensation_steps == 0.` — *proved for all reachable states*
- **ORD-16** `While in Cancelled, an Order shall not emit ChargeCard, DispatchCarrier, IssueRefund.` — *proved for all reachable states*
- **ORD-39** `When CompensationCompleted() occurs, if status == Cancelled, the system shall ignore because "an order cancelled for lack of stock does not wait for the release to complete".`
- **ORD-41** `When InventoryConfirmed() occurs, if status == Cancelled, the system shall ignore because "the order was cancelled for lack of stock and has released what it reserved".`

### Refunded

- **ORD-10** `While in Refunded, Order shall have not payment_captured.` — *proved for all reachable states*

## State × event

| State | `SubmitOrder` | `FraudPassed` | `FraudRejected` | `ReserveSku` | `InventoryConfirmed` | `InventoryOutOfStock` |
| --- | --- | --- | --- | --- | --- | --- |
| Draft (initial) | `ORD-17` → FraudReview<br>`ORD-29` reject ⚠ | — | — | — | — | — |
| FraudReview | — | `ORD-18` → ReservingInventory<br>`ORD-30` → Cancelled | `ORD-19` → Cancelled<br>`ORD-31` → Cancelled | — | — | — |
| ReservingInventory | — | — | — | `ORD-20` stay<br>`ORD-32` reject<br>`ORD-38` ignore | `ORD-21` → ChargingPayment | `ORD-22` → Cancelled |
| ChargingPayment | — | — | — | — | — | `ORD-40` ignore |
| AwaitingShipment | — | — | — | — | — | — |
| InTransit | — | — | — | — | — | — |
| Delivered | — | — | — | — | — | — |
| Compensating | — | — | — | — | — | — |
| Cancelled (terminal) | — | — | — | — | `ORD-41` ignore | — |
| Refunded (terminal) | — | — | — | — | — | — |

| State | `PaymentCaptured` | `PaymentDeclined` | `CompensationCompleted` | `CarrierPickedUp` | `CarrierDelivered` | `RequestRefund` |
| --- | --- | --- | --- | --- | --- | --- |
| Draft (initial) | — | — | — | — | — | — |
| FraudReview | — | — | — | — | — | — |
| ReservingInventory | — | — | — | — | — | — |
| ChargingPayment | `ORD-23` → AwaitingShipment | `ORD-24` → Compensating | — | — | — | — |
| AwaitingShipment | — | `ORD-42` ignore | — | `ORD-26` → InTransit<br>`ORD-34` reject | — | — |
| InTransit | — | — | — | — | `ORD-27` → Delivered<br>`ORD-35` reject | — |
| Delivered | — | — | — | — | — | `ORD-28` → Refunded<br>`ORD-36` reject |
| Compensating | `ORD-43` stay<br>`ORD-44` ignore | — | `ORD-25` → Cancelled | — | — | — |
| Cancelled (terminal) | — | — | `ORD-39` ignore | — | — | — |
| Refunded (terminal) | — | — | — | — | — | — |

→ State: transition · stay: a transition that keeps the state · reject · ignore · —: no rule handles the event in that state · ⚠: some inputs fall through the rules' guards

## Lifecycle

```mermaid
stateDiagram-v2
    [*] --> Draft
    Draft --> FraudReview: SubmitOrder [ORD-17]
    FraudReview --> ReservingInventory: FraudPassed [ORD-18]
    FraudReview --> Cancelled: FraudRejected [ORD-19]
    ReservingInventory --> ReservingInventory: ReserveSku [ORD-20]
    ReservingInventory --> ChargingPayment: InventoryConfirmed [ORD-21]
    ReservingInventory --> Cancelled: InventoryOutOfStock [ORD-22]
    ChargingPayment --> AwaitingShipment: PaymentCaptured [ORD-23]
    ChargingPayment --> Compensating: PaymentDeclined [ORD-24]
    Compensating --> Cancelled: CompensationCompleted [ORD-25]
    AwaitingShipment --> InTransit: CarrierPickedUp [ORD-26]
    InTransit --> Delivered: CarrierDelivered [ORD-27]
    Delivered --> Refunded: RequestRefund [ORD-28]
    FraudReview --> Cancelled: FraudPassed [ORD-30]
    FraudReview --> Cancelled: FraudRejected [ORD-31]
    Compensating --> Compensating: PaymentCaptured [ORD-43]
```
