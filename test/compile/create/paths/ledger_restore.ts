// The generated `encode` and `restore` for paths/ledger.orthos: Sets, Int-
// and String-keyed Maps and a sub-machine Map survive a JSON round trip,
// and every unreadable element is reported with its path.
import { SPEC, encode, restore } from "./ledger.ts";

function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

function expectErrors(raw: unknown, expected: string[]): void {
  const result = restore(raw);
  if (result.ok) fail(`accepted, expected ${expected.join(" ")}`, raw);
  const got = result.errors.map((e) =>
    e.kind === "bad-field" ? `bad-field:${e.field}:${e.expected}` : e.kind === "invariant" ? `invariant:${e.rule}` : e.kind,
  );
  if (got.join(" ") !== expected.join(" ")) fail(`expected ${expected.join(" ")}, got ${got.join(" ")}`, raw);
}

// 2^53 + 1 is not a JS number: Ints are persisted as decimal strings
const initial = restore({
  spec: SPEC.name,
  version: SPEC.version,
  hash: SPEC.hash,
  state: {
    status: "Open",
    total: "9007199254740993",
    note: "n",
    tags: ["a", "x"],
    amounts: { "3": "9007199254740993", "-1": "0" },
    owners: { a: "bob" },
    kids: { a: "Active", b: "Idle" },
  },
});
if (!initial.ok) fail("initial restore", initial);
const state = initial.state;
const stored = JSON.parse(JSON.stringify(encode(state)));
const restored = restore(stored);
if (!restored.ok) fail("round trip", restored);
if (JSON.stringify(encode(restored.state)) !== JSON.stringify(encode(state))) fail("round trip changed the state", restored);
if (restored.state.total !== 9007199254740993n || restored.state.amounts["3"] !== 9007199254740993n) {
  fail("an Int lost precision", restored);
}

const fields = stored.state as Record<string, unknown>;
expectErrors({ ...stored, state: { ...fields, tags: ["a", "a"] } }, [
  "bad-field:state.tags[1]:Set<String> without duplicates",
]);
expectErrors({ ...stored, state: { ...fields, tags: "a" } }, ["bad-field:state.tags:Set<String>"]);
expectErrors({ ...stored, state: { ...fields, amounts: { "01": "1", "2": "two" }, kids: { a: "Gone" } } }, [
  "bad-field:state.amounts[2]:Int",
  "bad-field:state.amounts[01]:Int",
  "bad-field:state.kids[a]:Kid",
]);
expectErrors({ ...stored, state: { ...fields, total: "-1" } }, ["invariant:LG-01"]);
