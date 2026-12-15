// Zero-command spec test for GEN-01, GEN-02, GEN-03, and the state-scoped
// fields of LANG-01: each state holds its own payload, and encode and
// restore read and write it per state.
import {
  create,
  encode,
  parseEvent,
  restore,
  runCommand,
  step,
  type PaymentCommandHandlers,
  type PaymentState,
} from "./payment.ts";

const handlers: PaymentCommandHandlers<void> = {};
void handlers;
void runCommand;

function fail(what: string, value: unknown): never {
  throw new Error(`${what}: ${JSON.stringify(value, (_k, v) => (typeof v === "bigint" ? `${v}n` : v))}`);
}

const created = create({ amount: 5n });
if (!created.ok) fail("create failed", created);
if (created.state.tag !== "Pending" || created.state.amount !== 5n || "auth_code" in created.state) {
  fail("unexpected created state", created.state);
}

function advance(state: PaymentState, event: Parameters<typeof step>[1]): PaymentState {
  const res = step(state, event);
  if (res.outcome !== "transitioned") fail(`${event.tag} did not transition`, res);
  return res.state;
}

// Entering a state builds its payload; leaving it drops it
const authorized = advance(created.state, { tag: "Authorize", code: "A1" });
if (authorized.tag !== "Authorized" || authorized.auth_code !== "A1") fail("authorized", authorized);
const captured = advance(authorized, { tag: "Capture", id: "C1" });
if (captured.tag !== "Captured" || captured.auth_code !== "A1" || captured.capture_id !== "C1") {
  fail("captured carries the code", captured);
}
const voided = advance(authorized, { tag: "Void" });
if (voided.tag !== "Pending" || "auth_code" in voided) fail("void drops the code", voided);

// Each state's record holds its payload, and restores to the same state
for (const state of [created.state, authorized, captured]) {
  const record = encode(state);
  const restored = restore(record);
  if (!restored.ok || JSON.stringify(encode(restored.state)) !== JSON.stringify(record)) {
    fail(`round-trip of ${state.tag}`, restored);
  }
}
const pendingRecord = encode(created.state).state as Record<string, unknown>;
if ("auth_code" in pendingRecord) fail("a Pending record has no auth_code", pendingRecord);

// A payload field is required, and typed, only in its states
const record = (state: Record<string, unknown>) => ({ ...encode(captured), state });
const missing = restore(record({ status: "Captured", amount: "5", auth_code: "A1" }));
if (missing.ok || missing.errors.length !== 1 || missing.errors[0].kind !== "missing-field" || missing.errors[0].field !== "state.capture_id") {
  fail("expected missing-field state.capture_id", missing);
}
const bad = restore(record({ status: "Authorized", amount: "5", auth_code: 7 }));
if (bad.ok || bad.errors[0].kind !== "bad-field" || bad.errors[0].field !== "state.auth_code") {
  fail("expected bad-field state.auth_code", bad);
}
const pending = restore(record({ status: "Pending", amount: "5" }));
if (!pending.ok || pending.state.tag !== "Pending") fail("Pending needs no payload", pending);
const invalid = restore(record({ status: "Captured", amount: "5", auth_code: "A1", capture_id: "" }));
if (invalid.ok || invalid.errors[0].kind !== "invariant" || invalid.errors[0].rule !== "POL-03") {
  fail("expected POL-03", invalid);
}

const unknown = parseEvent({ tag: "Anything" });
if (unknown.ok || unknown.errors[0].kind !== "unknown-event") {
  fail("expected unknown-event", unknown);
}
