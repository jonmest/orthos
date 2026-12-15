import { restore, migrateFromV1, type V1 } from "./ticket.ts";

function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

// An open ticket has no payload, before and after
const open: V1.State = { tag: "Open", amount: 5n };
const o = migrateFromV1(open);
if (!o.ok || o.state.tag !== "Open" || "note" in o.state || o.migrated.join(",") !== "MIG-=Open") {
  fail("open ticket", o);
}

// A closed ticket carries its note and gains a reason, by the first clause that matches
const blank = migrateFromV1({ tag: "Closed", amount: 5n, note: "" });
if (!blank.ok || blank.state.tag !== "Closed" || blank.state.reason !== "blank" || blank.state.note !== "") {
  fail("blank note", blank);
}
const legacy = migrateFromV1({ tag: "Closed", amount: 5n, note: "done" });
if (!legacy.ok || legacy.state.tag !== "Closed" || legacy.state.reason !== "legacy" || legacy.state.note !== "done") {
  fail("legacy note", legacy);
}

// A persisted version 1 record: the note is read only in Closed
const v1 = (state: Record<string, unknown>) => ({
  spec: "Ticket",
  version: 1,
  hash: "sha256:b40658994ed0976f5161185105991d2df37a3f3d559223f7bde1e07a83340701",
  state,
});
const rOk = restore(v1({ status: "Closed", amount: "7", note: "x" }));
if (!rOk.ok || rOk.state.tag !== "Closed" || rOk.state.note !== "x" || rOk.state.reason !== "legacy") {
  fail("restore closed v1", rOk);
}
const rOpen = restore(v1({ status: "Open", amount: "7" }));
if (!rOpen.ok || rOpen.state.tag !== "Open") fail("restore open v1 without note", rOpen);
const rMissing = restore(v1({ status: "Closed", amount: "7" }));
if (rMissing.ok || rMissing.errors[0]?.kind !== "missing-field") fail("closed v1 without its note", rMissing);
