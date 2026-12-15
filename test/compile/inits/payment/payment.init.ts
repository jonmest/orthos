// Field values for the initial state of examples/payment/payment.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
// POL-02 requires amount > 1.
import type { PaymentInit } from "./payment.ts";

export const init: PaymentInit = { amount: 2n };
