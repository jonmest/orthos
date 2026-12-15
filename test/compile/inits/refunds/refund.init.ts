// Field values for the initial state of examples/refunds/refund.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
import type { RefundInit } from "./refund.ts";

export const init: RefundInit = { payment: "", amount: 0n };
