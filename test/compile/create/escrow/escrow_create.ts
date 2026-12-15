// The generated `create` for examples/escrow/escrow.orthos accepts valid
// initial field values and reports every condition invalid ones violate.
import { create } from "./escrow.ts";

const valid = create({ amount: 100n, fee: 0n, kyc_verified: false, dispute_open: false });
if (!valid.ok || valid.state.tag !== "Created" || valid.state.amount !== 100n) {
  throw new Error(`valid field values rejected: ${JSON.stringify(valid, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

// An open dispute violates the initial predicate and ESC-03, an amount
// below 100 ESC-01, and a fee above the amount ESC-02.
const invalid = create({ amount: 50n, fee: 60n, kyc_verified: false, dispute_open: true });
const expected = ["initial", "ESC-01", "ESC-02", "ESC-03"];
if (invalid.ok || invalid.errors.map((e) => (e.kind === "invariant" ? e.rule : e.kind)).join() !== expected.join()) {
  throw new Error(`expected violations ${expected.join(", ")}`);
}
