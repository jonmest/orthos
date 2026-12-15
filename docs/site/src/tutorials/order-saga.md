# Model a Distributed Order Saga

Single-service state machines are straightforward. Real backend bugs happen when an entity talks to multiple external services over asynchronous channels — fraud checks, warehouse inventory, payment gateways, and shipping carriers.

In this tutorial you will walk through the real `examples/order_saga/order_saga.orthos` spec in the repository and see how Orthos catches four classes of distributed bugs at design time:

1. **Duplicate webhook deliveries** (`at-least-once`),
2. **Leaked resources** when a workflow cancels mid-flight (`acquires` / `releases`),
3. **Unhandled replies** when an external service answers a request (`replies`),
4. **Out-of-order late replies** when two webhooks race (`order-dependent`),

and how its types rule out two more: negative amounts and mixed-up ids (Step 6).

---

## Step 1: Run `orthos lint` on the Order Saga

From the repository root, run:

```bash
orthos lint examples/order_saga/order_saga.orthos
```

You will see:

```text
examples/order_saga/order_saga.orthos:148: note[coverage-gap] ORD-17, ORD-29: SubmitOrder in Draft is unhandled for some inputs (no guard of ORD-17, ORD-29 holds), but only in states not reached within 8 steps (witness is such a state)
  witness: inventory_reserved = true, payment_captured = false, cust_id = "A", subtotal = 1, tax = 0, discount = 0
OK: OrderSaga (46 rules verified consistent; 20 safety rules proved for all reachable states (ORD-01, ORD-37, ORD-02, ORD-03, ORD-04, ORD-05, ORD-06, ORD-07, ORD-08, ORD-09, ORD-10, ORD-11, ORD-12, ORD-13, ORD-14, ORD-15, ORD-16 inductively; ORD-45, ORD-46, ORD-47 by Spacer); 2 obligations proved for all reachable states (stock, sku_lock by Spacer); 1 note)
```

Zero errors, zero warnings, 20 safety rules proved (three of them temporal rules about the order of steps, such as `[ORD-45] The system shall emit DispatchCarrier only after PaymentCaptured.`), and 2 resource obligations (`stock` and `sku_lock`) proved to never leak across *all* reachable paths.

Let's inspect the four features in `order_saga.orthos` that make this work.

---

## Step 2: Declare duplicate-prone events (`at-least-once`)

Webhooks and queue consumers deliver events at least once. In `order_saga.orthos`, those events are marked explicitly:

```text
events {
  SubmitOrder(cust_id: CustomerId, subtotal: Cents, tax: Cents, discount: Cents),
  FraudPassed(score: Int),
  FraudRejected(score: Int),
  ReserveSku(sku: Sku) at-least-once,
  InventoryConfirmed at-least-once,
  InventoryOutOfStock at-least-once,
  PaymentCaptured at-least-once,
  PaymentDeclined(reason: String) at-least-once,
  ...
}
```

Whenever an event is marked `at-least-once`, Orthos checks what happens if the exact same event with the exact same parameters arrives **twice in a row**.

Look at how `[ORD-20]` and `[ORD-38]` handle `ReserveSku`:

```text
[ORD-20] When ReserveSku(sku: Sku) occurs,
         if status == ReservingInventory and sku != "" and not (sku in reserved_skus),
         the system shall stay in ReservingInventory
         and set reserved_skus = add(reserved_skus, sku)
         and emit LockSkuInventory(sku).

[ORD-38] When ReserveSku(sku: Sku) occurs,
         if status == ReservingInventory and sku != "" and sku in reserved_skus,
         the system shall ignore because "the SKU is already locked: a redelivered reservation".
```

**Try breaking it:** If you remove `and not (sku in reserved_skus)` from `[ORD-20]` (and comment out `[ORD-38]`), `orthos lint` reports a `non-idempotent` error with a counterexample showing `ReserveSku("A")` arriving twice and emitting `LockSkuInventory("A")` twice.

---

## Step 3: Track resources that must be released (`acquires` / `releases`)

An order acquires warehouse `stock` and per-SKU `sku_lock` reservations before charging the card. If the order later cancels or finishes, every acquired resource must be released or consumed.

In the `commands` block:

```text
commands {
  ReserveWarehouseStock(customer_id: CustomerId)
    replies InventoryConfirmed | InventoryOutOfStock
    acquires stock,
  LockSkuInventory(sku: Sku) acquires sku_lock,
  ReleaseSkuLocks(skus: Set<Sku>) releases all sku_lock,
  CreateShipmentLabel(customer_id: CustomerId) releases stock and all sku_lock,
  ReleaseWarehouseStock(customer_id: CustomerId)
    replies CompensationCompleted
    releases stock,
  ...
}
```

Because `terminal Cancelled, Refunded` is declared in the domain block, Orthos tracks how many units of `stock` and `sku_lock` are held along every path.

- When payment succeeds (`[ORD-23]`), `CreateShipmentLabel` releases `stock` and all `sku_lock` (the inventory is consumed by shipping).
- When stock is unavailable (`[ORD-22]`), the order transitions directly to `Cancelled` and emits both `ReleaseWarehouseStock` and `ReleaseSkuLocks`.
- When payment is declined (`[ORD-24]`), the order moves to `Compensating` and emits both release commands before `[ORD-25]` transitions to `Cancelled`.

**Try breaking it:** Remove `ReleaseSkuLocks(reserved_skus)` from `[ORD-22]`. `orthos lint` immediately reports a `leaked-obligation` error with the exact sequence of events (`SubmitOrder` → `FraudPassed` → `ReserveSku` → `InventoryOutOfStock`) that ends in `Cancelled` while still holding a `sku_lock`.

---

## Step 4: Declare request/reply pairs (`replies`)

When a command asks an external service for a result, declare the reply events on the command:

```text
RunFraudCheck(cust_id: CustomerId, subtotal: Cents) replies FraudPassed | FraudRejected,
ChargeCard(customer_id: CustomerId, subtotal_cents: Cents) replies PaymentCaptured | PaymentDeclined,
```

Orthos checks every state the order can be in while waiting for a reply. In every waiting state, every possible reply must be handled (by a transition, `stay`, or an explicit `ignore`) — never rejected or left unhandled.

Look at `[ORD-30]` and `[ORD-31]` in `order_saga.orthos`:

```text
[ORD-30] When FraudPassed(score: Int) occurs,
         if status == FraudReview and (score < 0 or score >= 80),
         the system shall transition to Cancelled
         and set fraud_cleared = false
         and emit NotifyOrderRejected(customer_id, score).
```

Why does `[ORD-30]` transition to `Cancelled` instead of `shall reject`? Because a reply from an external service has already happened — rejecting it leaves the order stuck in `FraudReview` waiting forever. Failing closed to `Cancelled` settles the request cleanly.

---

## Step 5: Handle late and out-of-order webhooks (`order-dependent`)

Because `PaymentCaptured` and `PaymentDeclined` are both `at-least-once` replies to `ChargeCard`, both webhooks can arrive — in either order (for example, a gateway timeout triggers a decline, and a delayed capture webhook arrives seconds later).

Orthos compares both arrival orders from `ChargingPayment`:

1. `PaymentCaptured` then `PaymentDeclined`: `[ORD-23]` moves to `AwaitingShipment`, and `[ORD-42]` explicitly ignores the stale `PaymentDeclined`.
2. `PaymentDeclined` then `PaymentCaptured`: `[ORD-24]` moves to `Compensating`. If `PaymentCaptured` arrives late in `Compensating`, the customer's card *was* charged for an order being cancelled!

Look at `[ORD-43]` and `[ORD-44]` in `order_saga.orthos`:

```text
[ORD-43] When PaymentCaptured() occurs,
         if status == Compensating and not capture_refunded,
         the system shall stay
         and set capture_refunded = true
         and emit IssueRefund(customer_id, subtotal_cents).

[ORD-44] When PaymentCaptured() occurs,
         if status == Compensating and capture_refunded,
         the system shall ignore because "the late capture is refunded already: a redelivered capture".
```

If `[ORD-43]` were missing, `orthos lint` would report an `order-dependent` error showing both arrival orders side by side — catching a real double-loss bug before any code is written.

---

## Step 6: Let the types rule out negative amounts and mixed-up ids

The domain block declares four types:

```text
type Cents = Int in 0..
type CustomerId = String
type Sku = String
type ShipmentId = String
```

`Cents` is a range type: every amount field (`subtotal_cents`, `tax_cents`, `discount_cents`) and every amount param is a `Cents`, so no invariant has to say `subtotal_cents >= 0`. Lint assumes the range of every param and stored field, and proves that every update and every command argument stays in it; a rule that could make an amount negative is a `range-violation` error with the path that leads there. The generated `parseEvent`, `create` and `restore` refuse a negative amount with a `bad-field` error that names `Cents (0..)`, so `step` never sees one.

`CustomerId`, `Sku` and `ShipmentId` are named types: all three are strings, but they never mix. Passing a SKU where a shipment id is expected (`emit DispatchCarrier(sku)`), or comparing a customer id with a SKU, is a type error.

`fraud_score` stays a plain `Int` on purpose: a fraud verdict with a score outside 0..100 is a reply the order must still settle (`[ORD-30]`, `[ORD-31]`), not a malformed event to refuse.

---

## Step 7: Generate a human-readable review document

Finally, generate a review document you could paste into a pull request:

```bash
orthos doc --as review examples/order_saga/order_saga.orthos -o order_saga.review.md
```

Open `order_saga.review.md` (or check the committed `examples/order_saga/order_saga.review.md`). It contains:

- the proof summary header,
- every rule with a concrete example transition,
- a complete **state × event** decision table,
- a Mermaid lifecycle diagram.

---

## What's next

- Learn how to integrate a generated core with your database and message bus in [Generate a Pure Core and Wire Your App Shell](../how-to/generate-and-integrate.md).
- Understand the design principles behind these checks in [Catching Distributed Bugs at Design Time](../explanation/distributed-guarantees.md).
