# Catching Distributed Bugs at Design Time

Most serious bugs in backend services aren't typos in arithmetic — they happen at the boundaries where networks retry, processes crash mid-step, webhooks arrive out of order, and half-finished workflows forget to clean up resources.

Unit tests rarely catch these because tests usually simulate the happy path. Orthos lets you declare the realities of your distributed environment directly in the spec, and then checks every path against them automatically.

---

## 1. Duplicate deliveries (`at-least-once`)

Queues (SQS, Kafka, RabbitMQ) and webhooks (Stripe, shipping carriers) guarantee **at-least-once** delivery, not exactly-once. The same message can arrive twice in a row.

When you mark an event `at-least-once`, Orthos checks every rule that handles it: *"If this exact event with the exact same parameters arrives a second time right after the first, does anything change or emit another command?"*

- If the first delivery moves `status` to a new state that ignores the event, it is already safe.
- If the rule stays in the same state (like reserving a SKU), Orthos catches the double-emit (`non-idempotent`) until you guard against already-processed inputs and explicitly `ignore` the duplicate.

---

## 2. Crash ordering and double side effects (`persists` & `irreversible`)

Your application shell executes a step's commands one by one, and the process can crash between any two commands.

Suppose a rule emits `ChargeCard` first and `PersistState` second:

1. Process runs `ChargeCard` — the customer's card is charged.
2. Process crashes (OOM, deploy restart, network blip) *before* `PersistState` commits.
3. The queue redelivers the event. The database still shows the old state, so `step` fires the exact same rule again — charging the customer a second time.

By tagging your save command `persists` and external side effects `irreversible`, Orthos checks every rule and flags `effect-before-persist` whenever an irreversible command appears before `persists` (or without one).

**What about crashing *after* `PersistState` and *before* `ChargeCard`?** That's why your shell pairs `PersistState` with a transactional outbox (or durable workflow engine) that retries follow-up commands with an idempotency key. Orthos guarantees the core emits commands in the safe order; your shell handles durable dispatch.

---

## 3. Unhandled replies and webhook races (`replies` & `order-dependent`)

When a service sends an asynchronous request (`ChargeCard replies PaymentCaptured | PaymentDeclined`), two things go wrong in real systems:

- **Dropped or rejected replies (`unhandled-reply`):** The entity moved to another state (or received unexpected payload data in the reply) and rejects or drops the reply, leaving the workflow stuck waiting forever. Orthos tracks every state the entity can be in while a request is outstanding and requires every reply to be handled.
- **Racing webhooks (`order-dependent`):** When both replies are `at-least-once` (e.g., a timeout triggers `PaymentDeclined`, then a delayed `PaymentCaptured` webhook arrives), the two events can arrive in either order. Orthos checks both orders from the same state and flags cases where the second reply is silently dropped, forcing you to decide explicitly whether to compensate (like issuing a refund for a late capture) or ignore it.
- **Timers racing replies (`timer-race`):** A timeout (`TimerFired`, or an event marked `timeout`) can fire early while the reply is still in flight, and the reply then arrives late; or the reply arrives first and the timer, never cancelled, fires stale. Orthos checks both orders in every waiting state and flags a late event that fires the waiting state's own handler again (a refund after the order shipped, a second grant), or a stale timer no rule handles.

---

## 4. Resource leaks on cancellation paths (`acquires` & `releases`)

Multi-step workflows frequently reserve external resources — warehouse stock, SKU locks, payment holds, seat allocations — before knowing whether the whole workflow will succeed.

The classic bug is forgetting to release one of those resources on an uncommon failure branch (e.g., fraud check fails after an early lock, or out-of-stock cancels after partial SKU locks).

When you annotate commands with `acquires r`, `releases r`, and `releases all r`, Orthos tracks the held count of every resource across every path without adding any fields to your entity or generated code:

- If *any* path reaches a `terminal` state while still holding a resource, Orthos reports `leaked-obligation` with the exact event sequence that leaks it.
- If a rule releases a resource that wasn't held, Orthos warns with `release-without-acquire`.
- And using full-reachability proofs, Orthos can prove that **no path of any length ever leaks a resource**.
