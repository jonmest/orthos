// Field values for the initial state of examples/subscription/subscription.orthos,
// and the shell's implementation of its pure functions.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
import type { SubscriptionFunctions, SubscriptionInit } from "./subscription.ts";

export const init: SubscriptionInit = { paid: 3000n, period_days: 30n, used_days: 0n, refunded: 0n };

// The unused days' share of what was paid, rounded down
export const fns: SubscriptionFunctions = {
  refund: (paid, used_days, period_days) => (paid * (period_days - used_days)) / period_days,
};
