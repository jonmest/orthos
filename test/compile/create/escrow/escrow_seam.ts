// Compile + runtime test of GEN-01 (parseEvent), GEN-02 (opaque state),
// GEN-03 (exhaustive command handlers), and RUN-01 (toAuditRecord) for Escrow.
import {
  SPEC,
  create,
  parseEvent,
  restore,
  runCommand,
  step,
  toAuditRecord,
  type EscrowCommandHandlers,
} from "./escrow.ts";

function assertEq<T>(label: string, expected: T, actual: T): void {
  const s = (v: unknown) => JSON.stringify(v, (_k, x) => (typeof x === "bigint" ? `${x}n` : x));
  if (s(expected) !== s(actual)) {
    throw new Error(`${label}: expected ${s(expected)}, got ${s(actual)}`);
  }
}

// --- GEN-02: Opaque state via create, step, restore ---
const created = create({ amount: 250n, fee: 10n, kyc_verified: true, dispute_open: false });
if (!created.ok) throw new Error("create failed");
const s0 = created.state;
assertEq("create tag", "Created", s0.tag);
assertEq("create amount", 250n, s0.amount);

// --- GEN-01: parseEvent ---
const parsedFund = parseEvent({ tag: "Fund", deposit_amount: "250" });
if (!parsedFund.ok) throw new Error("valid Fund rejected");
assertEq("parsed Fund", { tag: "Fund", deposit_amount: 250n }, parsedFund.event);

const parsedCancel = parseEvent({ tag: "Cancel" });
if (!parsedCancel.ok) throw new Error("valid Cancel rejected");

const badUnknown = parseEvent({ tag: "NoSuchEvent" });
if (badUnknown.ok) throw new Error("unknown event accepted");
assertEq("unknown event kind", "unknown-event", badUnknown.errors[0].kind);

const badMissing = parseEvent({ tag: "Fund" });
if (badMissing.ok) throw new Error("missing field accepted");
assertEq("missing field", [{ kind: "missing-field", field: "deposit_amount" }], badMissing.errors);

const badType = parseEvent({ tag: "Fund", deposit_amount: "not-an-int" });
if (badType.ok) throw new Error("bad field accepted");
assertEq("bad field", [{ kind: "bad-field", field: "deposit_amount", expected: "Int" }], badType.errors);

// --- GEN-03: Exhaustive command handlers ---
const log: string[] = [];
const handlers: EscrowCommandHandlers<string> = {
  TransferToSeller: () => "transfer",
  RefundBuyer: () => "refund",
  ReserveFunds: () => "reserve",
  PersistState: (cmd) => `persist:${cmd.state.tag}:${cmd.state.amount}`,
  EmitAuditLog: () => "audit",
  NotifyDispute: () => "notify",
};

const resTrans = step(s0, parsedFund.event);
if (resTrans.outcome !== "transitioned") throw new Error("expected transitioned");
for (const cmd of resTrans.commands) {
  log.push(runCommand(handlers, cmd));
}
assertEq("dispatched commands", ["persist:Funded:250", "reserve", "audit"], log);

// --- RUN-01: toAuditRecord across all 4 outcomes ---
const auditTrans = toAuditRecord("esc-1", s0, parsedFund.event, resTrans);
assertEq("audit transitioned", {
  "orthos.domain": "Escrow",
  "orthos.version": SPEC.version,
  "orthos.entity_id": "esc-1",
  "orthos.event": "Fund",
  "orthos.outcome": "transitioned",
  "orthos.rule_id": "ESC-11",
  "orthos.reason": null,
  "orthos.from_state": "Created",
  "orthos.to_state": "Funded",
  "orthos.commands": ["PersistState", "ReserveFunds", "EmitAuditLog"],
}, auditTrans);

// Rejected (ESC-17: deposit_amount != amount)
const wrongDeposit = parseEvent({ tag: "Fund", deposit_amount: 100 });
if (!wrongDeposit.ok) throw new Error("valid Fund rejected");
const resRej = step(s0, wrongDeposit.event);
const auditRej = toAuditRecord("esc-1", s0, wrongDeposit.event, resRej);
assertEq("audit rejected outcome", "rejected", auditRej["orthos.outcome"]);
assertEq("audit rejected rule", "ESC-17", auditRej["orthos.rule_id"]);
assertEq("audit rejected reason", "the deposit must equal the escrow amount", auditRej["orthos.reason"]);
assertEq("audit rejected commands", [], auditRej["orthos.commands"]);

// Ignored (ESC-20: Funded + dispute_open + OpenDispute)
const restoredDisputed = restore({
  spec: SPEC.name,
  version: SPEC.version,
  hash: SPEC.hash,
  state: { status: "Funded", amount: "250", fee: "10", kyc_verified: true, dispute_open: true },
});
if (!restoredDisputed.ok) throw new Error("restore Funded+dispute failed");
const openDispute = parseEvent({ tag: "OpenDispute" });
if (!openDispute.ok) throw new Error("parse OpenDispute failed");
const resIgn = step(restoredDisputed.state, openDispute.event);
const auditIgn = toAuditRecord("esc-1", restoredDisputed.state, openDispute.event, resIgn);
assertEq("audit ignored outcome", "ignored", auditIgn["orthos.outcome"]);
assertEq("audit ignored rule", "ESC-20", auditIgn["orthos.rule_id"]);
assertEq("audit ignored reason", "a dispute is already open", auditIgn["orthos.reason"]);

// Unhandled (Cancel while Funded)
const resUnh = step(resTrans.state, parsedCancel.event);
const auditUnh = toAuditRecord("esc-1", resTrans.state, parsedCancel.event, resUnh);
assertEq("audit unhandled outcome", "unhandled", auditUnh["orthos.outcome"]);
assertEq("audit unhandled rule", null, auditUnh["orthos.rule_id"]);
assertEq("audit unhandled reason", null, auditUnh["orthos.reason"]);
assertEq("audit unhandled from/to", ["Funded", "Funded"], [auditUnh["orthos.from_state"], auditUnh["orthos.to_state"]]);
