// Drives the generated TypeScript system module for examples/refunds: a
// refund and its payment's totals change in one step, and a refund over what
// is left of the capture is refused with neither, by the system's own rule. run_system.sh places it next to the
// generated code.
import * as Refunds from "./refunds.ts";

let world: Refunds.RefundsWorld = { payments: {}, refunds: {} };

function expect(event: Refunds.RefundsEvent, outcome: string, rule: string) {
  const out = Refunds.step(world, event);
  const got = "rule" in out ? out.rule : null;
  if (out.outcome !== outcome || got !== rule) {
    const reason = "reason" in out ? `: ${out.reason}` : "";
    throw new Error(`${event.tag}: expected ${outcome} ${rule}, got ${out.outcome} ${got ?? ""}${reason}`);
  }
  world = out.world;
}

expect({ tag: "Pay", p: "p1" }, "transitioned", "PS-10");
expect({ tag: "Capture", p: "p1", amount: 100n }, "transitioned", "PS-11");
expect({ tag: "IssueRefund", id: "r1", p: "p1", amount: 30n }, "transitioned", "PS-20");
const payment = world.payments["p1"];
if (payment === undefined || payment.refunded !== 30n || payment.refund_count !== 1n) {
  throw new Error("the payment's totals do not count the refund");
}
// Over what is left of the capture (100 - 30): refused with its own reason,
// and the refund is not created
expect({ tag: "IssueRefund", id: "r2", p: "p1", amount: 80n }, "rejected", "PS-22");
if (world.refunds["r2"] !== undefined) throw new Error("a refused refund was created");
expect({ tag: "IssueRefund", id: "r1", p: "p1", amount: 1n }, "rejected", "PS-21");
console.log("refunds system (ts): ok");
