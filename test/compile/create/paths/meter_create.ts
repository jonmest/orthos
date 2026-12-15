// The generated named and range types of paths/meter.orthos: `Percent.of`
// checks the range, `parseEvent`, `configure`, `create` and `restore`
// refuse a value outside it, and the step builds only values in range.
import {
  configure,
  create,
  Count,
  encode,
  OrderId,
  parseEvent,
  Percent,
  restore,
  step,
  UserId,
} from "./meter.ts";
import { runCorePropertyTests } from "./meter.prop.test.ts";
import { runSimulation } from "./meter.sim.ts";

const fail = (what: string): never => {
  throw new Error(what);
};

const percent = (n: bigint): Percent => {
  const r = Percent.of(n);
  return r.ok ? r.value : fail(`Percent.of refuses ${n}`);
};

// The checked constructor
const over = Percent.of(101n);
if (over.ok || over.expected !== "Percent (0..100)") fail("Percent.of accepts 101");
if (Percent.of(-1n).ok) fail("Percent.of accepts -1");
if (!Percent.of(0n).ok || !Percent.of(100n).ok) fail("Percent.of refuses a bound");
if (Count.of(-1n).ok) fail("Count.of accepts -1");
const order = OrderId.of("o-1").value;
const owner = UserId.of("u-1").value;

const configured = configure({ cap: percent(50n) });
if (!configured.ok) throw new Error("configure refuses a valid cap");
const config = configured.config;
// A cast forges a brand: configure checks the range again
const forged = configure({ cap: 200n as Percent });
if (forged.ok || forged.errors.map((e) => e.name).join() !== "cap") fail("configure accepts a forged cap");

const zero = Count.of(0n);
if (!zero.ok) throw new Error("Count.of refuses 0");
const created = create({ pct: percent(0n), hits: zero.value, order, owner }, config);
if (!created.ok) throw new Error("create refuses valid field values");
const forgedCreate = create({ pct: 101n as Percent, hits: zero.value, order, owner }, config);
if (
  forgedCreate.ok ||
  !forgedCreate.errors.some((e) => e.kind === "bad-field" && e.field === "pct" && e.expected === "Percent (0..100)")
) {
  fail("create accepts a forged Percent");
}

// parseEvent refuses a param outside its range, with the range
const outOfRange = parseEvent({ tag: "Bump", by: 101 });
if (
  outOfRange.ok ||
  outOfRange.errors.length !== 1 ||
  outOfRange.errors[0].kind !== "bad-field" ||
  outOfRange.errors[0].expected !== "Percent (0..100)"
) {
  fail("parseEvent accepts by = 101");
}
const notAnInt = parseEvent({ tag: "Bump", by: "x" });
if (notAnInt.ok || notAnInt.errors[0].kind !== "bad-field") fail("parseEvent accepts by = \"x\"");
const opened = parseEvent({ tag: "Open", order: "o-2", owner: "u-2" });
if (!opened.ok) throw new Error("parseEvent refuses a valid Open");
const bump = parseEvent({ tag: "Bump", by: 30 });
if (!bump.ok) throw new Error("parseEvent refuses by = 30");

const active = step(created.state, opened.event, config);
if (active.outcome !== "transitioned" || active.state.order !== "o-2") fail("Open does not set the order");
const bumped = step(active.state, bump.event, config);
if (bumped.outcome !== "transitioned" || bumped.state.pct !== 30n || bumped.state.hits !== 1n) {
  fail("Bump does not add to pct and hits");
}
const capped = step(bumped.state, bump.event, config);
if (capped.outcome !== "rejected" || capped.rule !== "M-03") fail("a Bump over the cap is not rejected");

// restore refuses a stored value outside its range
const record = encode(bumped.state);
const restored = restore(record, config);
if (!restored.ok || restored.state.pct !== 30n) fail("restore refuses the encoded state");
const tampered = { ...record, state: { ...(record.state as Record<string, unknown>), pct: "101" } };
const refused = restore(tampered, config);
if (
  refused.ok ||
  refused.errors.length !== 1 ||
  refused.errors[0].kind !== "bad-field" ||
  refused.errors[0].field !== "state.pct" ||
  refused.errors[0].expected !== "Percent (0..100)"
) {
  fail("restore accepts pct = 101");
}

runCorePropertyTests(created.state, config, { seeds: 5, stepsPerSeed: 20 });
runSimulation(created.state, config, 1, 20);
