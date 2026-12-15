// The generated `encode` and `restore` for examples/escrow/escrow.orthos: a
// record survives a JSON round trip, and `restore` reports every error of
// each kind at once, invariants by rule ID.
import { create, encode, restore, SPEC, type RestoreError } from "./escrow.ts";

function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

function describe(e: RestoreError): string {
  switch (e.kind) {
    case "unknown-version":
      return `unknown-version:${String(e.version)}`;
    case "hash-mismatch":
      return `hash-mismatch:${e.version}:${e.hash}`;
    case "unknown-state":
      return `unknown-state:${String(e.tag)}`;
    case "bad-field":
      return `bad-field:${e.field}:${e.expected}`;
    case "missing-field":
      return `missing-field:${e.field}`;
    case "invariant":
      return `invariant:${e.rule}`;
  }
}

function expectErrors(raw: unknown, expected: string[]): void {
  const result = restore(raw);
  if (result.ok) fail(`accepted, expected ${expected.join(" ")}`, raw);
  const got = result.errors.map(describe);
  if (got.join(" ") !== expected.join(" ")) fail(`expected ${expected.join(" ")}, got ${got.join(" ")}`, raw);
}

const created = create({ amount: 100n, fee: 5n, kyc_verified: true, dispute_open: false });
if (!created.ok) fail("create", created);
const record = encode(created.state);
const stored = JSON.parse(JSON.stringify(record));
const restored = restore(stored);
if (!restored.ok) fail("round trip", restored);
if (JSON.stringify(encode(restored.state)) !== JSON.stringify(record) || restored.migrated.length !== 0) {
  fail("round trip changed the state", restored);
}

const state = stored.state as Record<string, unknown>;
const { fee: _fee, ...withoutFee } = state;

expectErrors({ ...stored, version: 99 }, ["unknown-version:99"]);
expectErrors({ ...stored, hash: "sha256:0" }, [`hash-mismatch:${SPEC.version}:sha256:0`]);
expectErrors({ ...stored, spec: "Order" }, ['bad-field:spec:"Escrow"']);
expectErrors("not a record", ["bad-field::a persisted Escrow"]);
expectErrors({ spec: "Escrow", version: SPEC.version, state }, ["missing-field:hash"]);
expectErrors({ ...stored, state: { ...state, status: "Lost" } }, ["unknown-state:Lost"]);
expectErrors({ ...stored, state: withoutFee }, ["missing-field:state.fee"]);
expectErrors({ ...stored, state: { ...state, amount: "ten", kyc_verified: 1 } }, [
  "bad-field:state.amount:Int",
  "bad-field:state.kyc_verified:Bool",
]);
// Every error at once
expectErrors({ ...stored, state: { status: "Lost", amount: 1.5 } }, [
  "unknown-state:Lost",
  "bad-field:state.amount:Int",
  "missing-field:state.fee",
  "missing-field:state.kyc_verified",
  "missing-field:state.dispute_open",
]);
// Well-typed, but below the minimum amount (ESC-01) with a fee above it
// (ESC-02); and Disputed without an open dispute (ESC-04)
expectErrors({ ...stored, state: { ...state, amount: "50", fee: "60" } }, ["invariant:ESC-01", "invariant:ESC-02"]);
expectErrors({ ...stored, state: { ...state, status: "Disputed" } }, ["invariant:ESC-04"]);
