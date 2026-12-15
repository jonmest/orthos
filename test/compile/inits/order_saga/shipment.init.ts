// Field values for the initial state of examples/order_saga/shipment.orthos.
// test/compile/run.sh passes them to the generated `create`, which checks
// them against the spec, and runs the property tests and the simulator from
// the state it returns.
import { Attempts, type ShipmentInit } from "./shipment.ts";

const none = Attempts.of(0n);
if (!none.ok) throw new Error(`not ${none.expected}: 0`);

export const init: ShipmentInit = {
  carrier: "",
  tracking_number: "",
  delivery_attempts: none.value,
};
