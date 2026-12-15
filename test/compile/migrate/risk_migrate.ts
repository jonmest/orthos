import { restore, migrateFromV1, V1, type MigrationHost } from "./risk.ts";

function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

const goodHost: MigrationHost = {
  score: (old) => (old.amount > 100n ? 80n : 20n),
};

const badHost: MigrationHost = {
  score: () => -5n,
};

const v1State: V1.State = { tag: "Open", amount: 50n };
const ok = migrateFromV1(v1State, goodHost);
if (!ok.ok || ok.state.score !== 20n || ok.migrated.join(",") !== "MIG-=Open") {
  fail("good host migration", ok);
}

const bad = migrateFromV1(v1State, badHost);
if (bad.ok || bad.errors.length !== 1 || bad.errors[0]?.kind !== "host-contract" || bad.errors[0].field !== "score") {
  fail("expected host-contract error", bad);
}

const v1Raw = {
  spec: V1.SPEC.name,
  version: V1.SPEC.version,
  hash: V1.SPEC.hash,
  state: { status: "Open", amount: "200" },
};
const rOk = restore(v1Raw, goodHost);
if (!rOk.ok || rOk.state.score !== 80n) fail("restore v1 with host", rOk);

const rBad = restore(v1Raw, badHost);
if (rBad.ok || rBad.errors[0]?.kind !== "host-contract") fail("restore v1 host-contract", rBad);
