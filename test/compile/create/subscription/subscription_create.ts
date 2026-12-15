// The generated core for examples/subscription/subscription.orthos takes the
// shell's implementation of `refund` and checks its contract at every call:
// a result that breaks the ensures, or arguments that break the requires,
// make the step a typed contract violation that names the function, the
// clause and the arguments, with the state unchanged.
import {
  checkRefundContract,
  create,
  refundViolation,
  step,
  type SubscriptionFunctions,
  type SubscriptionState,
} from "./subscription.ts";
import { verifyFunctions } from "./subscription.prop.test.ts";

const show = (value: unknown) => JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v));
function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${show(value)}`);
}

const prorated: SubscriptionFunctions = {
  refund: (paid, used_days, period_days) => (paid * (period_days - used_days)) / period_days,
};
// Refunds more than was paid: breaks `result <= paid`
const generous: SubscriptionFunctions = { refund: (paid) => paid + 1n };
// Gives a different answer every time
let calls = 0n;
const drifting: SubscriptionFunctions = { refund: () => (calls += 1n) };

const created = create({ paid: 3000n, period_days: 30n, used_days: 0n, refunded: 0n }, prorated);
if (!created.ok) fail("valid field values rejected", created);

// Run Cancel then Settle under the given functions
const settle = (state: SubscriptionState, fns: SubscriptionFunctions) => {
  const cancelled = step(state, { tag: "Cancel" }, fns);
  if (cancelled.outcome !== "transitioned") fail("Cancel did not transition", cancelled);
  return step(cancelled.state, { tag: "Settle" }, fns);
};

const used = step(created.state, { tag: "UseDay" }, prorated);
const settled = settle(used.state, prorated);
if (settled.outcome !== "transitioned" || settled.state.refunded !== 2900n) fail("prorated refund", settled);
const payout = settled.commands.find((c) => c.tag === "PayOut");
if (payout?.tag !== "PayOut" || payout.amount !== 2900n) fail("PayOut carries the refund", settled);

// An implementation that breaks the ensures: the step is a typed violation
const broken = settle(created.state, generous);
if (
  broken.outcome !== "contract-violated" ||
  broken.violation.fn !== "refund" ||
  broken.violation.kind !== "ensures" ||
  broken.violation.clause !== "result <= paid" ||
  broken.violation.args.paid !== 3000n ||
  broken.violation.result !== 3001n ||
  broken.state.tag !== "Cancelled"
) {
  fail("expected a violation of `result <= paid`", broken);
}

// Arguments that break the requires
const outside = refundViolation({ paid: 1n, used_days: 5n, period_days: 3n });
if (outside?.kind !== "requires" || outside.clause !== "used_days <= period_days") {
  fail("expected a violation of `used_days <= period_days`", outside);
}

// The contract checks
if (checkRefundContract(prorated.refund).length !== 0) fail("prorated breaks its contract", checkRefundContract(prorated.refund));
if (!checkRefundContract(generous.refund).some((v) => v.kind === "ensures" && v.clause === "result <= paid")) {
  fail("generous passes its contract check", checkRefundContract(generous.refund));
}
if (!checkRefundContract(drifting.refund, [{ paid: 1000n, used_days: 0n, period_days: 1n }]).some((v) => v.kind === "pure")) {
  fail("drifting passes its contract check", null);
}

// Standalone contract test suite (Z3 boundary vectors + property fuzzing)
const summary = verifyFunctions(prorated);
if (summary.perFunction.refund.boundary <= 0 || summary.perFunction.refund.fuzzed <= 0) {
  fail("expected both boundary and fuzzed samples to be checked", summary);
}
const expectThrows = (label: string, run: () => void) => {
  try {
    run();
  } catch {
    return;
  }
  fail(`expected verifyFunctions to reject ${label}`, null);
};
expectThrows("generous", () => verifyFunctions(generous));
expectThrows("drifting", () => verifyFunctions(drifting));
