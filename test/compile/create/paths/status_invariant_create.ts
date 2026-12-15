// The generated `create` for paths/status_invariant.orthos, whose invariants
// read the status: it is evaluated as the initial state (Draft), and the
// file compiles under tsc --strict although DR-01 compares it with Live.
import { create } from "./status_invariant.ts";

const valid = create({ n: 5n });
if (!valid.ok || valid.state.tag !== "Draft" || valid.state.n !== 5n) {
  throw new Error("valid field values rejected");
}

// DR-01 applies in Draft (the status is not Live), DR-02 does not
const invalid = create({ n: -1n });
if (invalid.ok || invalid.errors.map((e) => (e.kind === "invariant" ? e.rule : e.kind)).join() !== "DR-01") {
  throw new Error("expected exactly DR-01 to be violated");
}
