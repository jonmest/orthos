// Field values for the initial state of examples/escrow/escrow.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
// kyc_verified lets ESC-11 (Fund) fire: no event verifies the buyer later.
import type { EscrowInit } from "./escrow.ts";

export const init: EscrowInit = {
  amount: 100n,
  fee: 0n,
  kyc_verified: true,
  dispute_open: false,
};
