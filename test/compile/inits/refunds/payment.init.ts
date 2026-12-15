// Field values for the initial state of examples/refunds/payment.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
import type { PaymentInit } from "./payment.ts";

export const init: PaymentInit = { captured: 0n, refunded: 0n, refund_count: 0n };
