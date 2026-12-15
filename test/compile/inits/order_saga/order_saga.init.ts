// Field values for the initial state of examples/order_saga/order_saga.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
import { Cents, CustomerId, type OrderSagaInit } from "./order_saga.ts";

const cents = (n: bigint): Cents => {
  const r = Cents.of(n);
  if (!r.ok) throw new Error(`not a ${r.expected}: ${n}`);
  return r.value;
};

export const init: OrderSagaInit = {
  customer_id: CustomerId.of("").value,
  subtotal_cents: cents(0n),
  tax_cents: cents(0n),
  discount_cents: cents(0n),
  fraud_score: 0n,
  fraud_cleared: false,
  inventory_reserved: false,
  payment_captured: false,
  capture_refunded: false,
  compensation_steps: 0n,
};
