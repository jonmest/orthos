import { create, encode, restore, migrateFromV1, SPEC, V1, type RestoreError } from "./shipment.ts";

function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

function assertEq(what: string, expected: unknown, actual: unknown): void {
  const e = JSON.stringify(expected, (_k, v) => (typeof v === "bigint" ? `${v}n` : v));
  const a = JSON.stringify(actual, (_k, v) => (typeof v === "bigint" ? `${v}n` : v));
  if (e !== a) fail(`${what}: expected ${e}, got ${a}`, actual);
}

// 1. Current v2 round-trip
const v2 = create({ carrier: "", tracking_number: "", delivery_attempts: 0n, return_reason: "" });
if (!v2.ok) fail("create v2", v2);
const v2Restored = restore(JSON.parse(JSON.stringify(encode(v2.state))));
if (!v2Restored.ok) fail("restore v2", v2Restored);
assertEq("v2 migrated empty", [], v2Restored.migrated);

// 2. migrateFromV1: DeliveryFailed (attempts < 3) -> AwaitingRedelivery (MIG-01)
const v1Redeliv: V1.State = {
  tag: "DeliveryFailed",
  carrier: "DHL",
  tracking_number: "T1",
  delivery_attempts: 2n,
};
const m1 = migrateFromV1(v1Redeliv);
if (!m1.ok) fail("migrateFromV1 MIG-01", m1);
assertEq("MIG-01 tag", "AwaitingRedelivery", m1.state.tag);
assertEq("MIG-01 return_reason", "", m1.state.return_reason);
assertEq("MIG-01 clauses", ["MIG-01"], m1.migrated);

// 3. migrateFromV1: DeliveryFailed (attempts == 3) -> AwaitingReturn (MIG-02)
const v1Return: V1.State = {
  tag: "DeliveryFailed",
  carrier: "DHL",
  tracking_number: "T2",
  delivery_attempts: 3n,
};
const m2 = migrateFromV1(v1Return);
if (!m2.ok) fail("migrateFromV1 MIG-02", m2);
assertEq("MIG-02 tag", "AwaitingReturn", m2.state.tag);
assertEq("MIG-02 return_reason", "max-attempts", m2.state.return_reason);
assertEq("MIG-02 clauses", ["MIG-02"], m2.migrated);

// 4. restore from v1 persisted record (implicit identity MIG-=InTransit)
const v1Raw = {
  spec: V1.SPEC.name,
  version: V1.SPEC.version,
  hash: V1.SPEC.hash,
  state: {
    status: "InTransit",
    carrier: "UPS",
    tracking_number: "T3",
    delivery_attempts: "1",
  },
};
const r1 = restore(v1Raw);
if (!r1.ok) fail("restore v1 InTransit", r1);
assertEq("v1 InTransit tag", "InTransit", r1.state.tag);
assertEq("v1 InTransit clauses", ["MIG-=InTransit"], r1.migrated);

// 5. Invariant re-check failure on corrupted v1 record
const rInv = restore({
  ...v1Raw,
  state: { ...v1Raw.state, delivery_attempts: "99" },
});
if (rInv.ok) fail("expected invariant error", rInv);
assertEq("invariant error kind", "invariant", rInv.errors[0]?.kind);

// 6. Unknown version
const rVer = restore({ ...v1Raw, version: 99 });
if (rVer.ok) fail("expected unknown-version", rVer);
assertEq("unknown-version", [{ kind: "unknown-version", version: 99 }] as RestoreError[], rVer.errors);

// 7. Hash mismatch on v1 and v2
const rHash1 = restore({ ...v1Raw, hash: "sha256:0" });
if (rHash1.ok) fail("expected v1 hash-mismatch", rHash1);
assertEq("v1 hash-mismatch", [{ kind: "hash-mismatch", version: 1, hash: "sha256:0" }], rHash1.errors);

const rHash2 = restore({ ...encode(v2.state), hash: "sha256:0" });
if (rHash2.ok) fail("expected v2 hash-mismatch", rHash2);
assertEq("v2 hash-mismatch", [{ kind: "hash-mismatch", version: SPEC.version, hash: "sha256:0" }], rHash2.errors);
