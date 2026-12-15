// The generated configuration API for paths/rollout.orthos: `configure`
// checks each `where`, and `create`, `step` and `restore` read the
// configuration they are given; `encode` does not persist it.
import { configure, create, encode, restore, step } from "./rollout.ts";
import { runCorePropertyTests } from "./rollout.prop.test.ts";
import { runSimulation } from "./rollout.sim.ts";

const fail = (what: string): never => {
  throw new Error(what);
};

const refused = configure({ floor_ms: -1n, region: "us" });
if (refused.ok || refused.errors.map((e) => e.name).join() !== "floor_ms") {
  fail("configure accepts a negative floor");
}
const configured = configure({ floor_ms: 100n, region: "us" });
if (!configured.ok) throw new Error("configure refuses a valid configuration");
const config = configured.config;

const created = create({ min_ms: 0n, owner: "" }, config);
if (!created.ok) throw new Error("create refuses valid field values");

// The guard reads the floor: below it is rejected
const below = step(created.state, { tag: "Start", min: 50n }, config);
if (below.outcome !== "rejected" || below.rule !== "RO-04") fail("a canary below the floor starts");

const started = step(created.state, { tag: "Start", min: 100n }, config);
if (started.outcome !== "transitioned" || started.rule !== "RO-03") fail("a canary at the floor does not start");
if (started.state.tag !== "Canary" || started.state.owner !== "us") fail("the owner is not the region");
if (started.outcome === "transitioned") {
  const [notify] = started.commands;
  if (started.commands.length !== 1 || notify.region !== "us" || notify.min !== 100n) {
    fail("Notify does not carry the configured region");
  }
}

// The record holds the state only; restore re-checks the invariants under
// the configuration it is given
const record = encode(started.state);
if (JSON.stringify(record).includes("floor_ms")) fail("encode persists the configuration");
const restored = restore(record, config);
if (!restored.ok || restored.state.min_ms !== 100n) fail("restore refuses the encoded state");
const raised = configure({ floor_ms: 200n, region: "us" });
if (!raised.ok) throw new Error("configure refuses a raised floor");
const refusedRestore = restore(record, raised.config);
if (refusedRestore.ok || refusedRestore.errors.map((e) => (e.kind === "invariant" ? e.rule : e.kind)).join() !== "RO-02") {
  fail("restore accepts a canary below the deployment's floor");
}

runCorePropertyTests(created.state, config, { seeds: 5, stepsPerSeed: 20 });
const trace = runSimulation(created.state, config, 1, 20);
if (JSON.stringify(trace, (_, v) => (typeof v === "bigint" ? v.toString() : v)).indexOf('"config"') < 0) {
  fail("the simulated trace does not record the configuration");
}
