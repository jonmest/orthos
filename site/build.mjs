#!/usr/bin/env node
// Records real orthos output into site/index.html, so the page cannot show
// output the tool does not produce.
//   node site/build.mjs          rewrite the recorded block
//   node site/build.mjs --check  fail if the recorded block is stale
import { spawnSync } from "node:child_process";
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const root = join(import.meta.dirname, "..");
const page = join(import.meta.dirname, "index.html");
const built = join(root, "_build/default/bin/main.exe");
const orthos = process.env.ORTHOS ?? (existsSync(built) ? built : "orthos");
const work = mkdtempSync(join(tmpdir(), "orthos-site-"));

function run(expectedExit, ...args) {
  const result = spawnSync(orthos, args, { cwd: work, encoding: "utf8" });
  if (result.error) throw result.error;
  if (result.status !== expectedExit) {
    throw new Error(`orthos ${args.join(" ")} exited ${result.status}\n${result.stdout}${result.stderr}`);
  }
  return result.stdout + result.stderr;
}

const sharedRules = `[PAY-01] Every Payment shall have refunded >= 0 and refunded <= amount.
[PAY-02] When Capture occurs, if status == Pending,
         the system shall transition to Captured and emit PersistState.`;

/** The page's first draft of the refund rule, with all three bugs. */
const draftSpec = `domain Payment {
  entity Payment { amount: Int, refunded: Int }
  states { Pending, Captured }
  initial Pending where amount > 0 and refunded == 0
  events { Capture, Refund(req: Int) at-least-once }
  commands {
    PersistState persists,
    TransferFunds(amount: Int) irreversible
  }
}

${sharedRules}
[PAY-03] When Refund(req) occurs, if status == Captured and req > 0,
         the system shall stay and set refunded = refunded + req
         and emit TransferFunds(req), PersistState.
[PAY-04] When Refund(req) occurs, if status == Captured and req <= 0,
         the system shall reject with "refund must be positive".
`;

/** The same spec with the three bugs fixed, and a retry for a lost transfer. */
const fixedSpec = `domain Payment {
  entity Payment { amount: Int, refunded: Int }
  states { Pending, Captured, Refunding, Refunded }
  initial Pending where amount > 0 and refunded == 0
  terminal Refunded
  events {
    Capture, Refund(req: Int) at-least-once,
    TransferSettled at-least-once, RetryDue timeout
  }
  commands {
    PersistState persists,
    TransferFunds(amount: Int) irreversible replies TransferSettled
  }
}

${sharedRules}
[PAY-03] When Refund(req) occurs, if status == Captured and req == amount,
         the system shall transition to Refunding and set refunded = req
         and emit PersistState, TransferFunds(req).
[PAY-04] When Refund(req) occurs, if status == Captured and req != amount,
         the system shall reject with "refund must match the payment".
[PAY-05] When Refund(req) occurs, if status == Refunding or status == Refunded,
         the system shall ignore because "already refunding".
[PAY-06] When TransferSettled occurs, if status == Refunding,
         the system shall transition to Refunded and emit PersistState.
[PAY-07] When RetryDue occurs, if status == Refunding,
         the system shall stay and emit PersistState, TransferFunds(refunded).
[PAY-08] When RetryDue occurs, if status == Refunded,
         the system shall ignore because "already settled".
[PAY-09] When TransferSettled occurs, if status == Refunded,
         the system shall ignore because "already settled".
`;

function recordLint(spec, expectedExit) {
  writeFileSync(join(work, "payment.orthos"), spec);
  return { spec, output: run(expectedExit, "lint", "payment.orthos").trimEnd() };
}

/** The spec diff for a change that lets a refund exceed the payment. */
function recordDiff(oldSpec) {
  const newSpec = oldSpec
    .replace("refunded <= amount.", "refunded <= amount + 500.")
    .replace("req == amount,", "req >= amount and req <= amount + 500,")
    .replace("req != amount,", "(req < amount or req > amount + 500),");
  writeFileSync(join(work, "main.orthos"), oldSpec);
  writeFileSync(join(work, "branch.orthos"), newSpec);
  return run(1, "diff", "main.orthos", "branch.orthos").trimEnd();
}

function record() {
  return { draft: recordLint(draftSpec, 1), fixed: recordLint(fixedSpec, 0), diff: recordDiff(fixedSpec) };
}

const block = /(<script type="application\/json" id="recorded">)[\s\S]*?(<\/script>)/;

try {
  const html = readFileSync(page, "utf8");
  if (!block.test(html)) throw new Error("site/index.html has no recorded block");
  const json = JSON.stringify(record(), null, 1).replaceAll("<", "\\u003c");
  const updated = html.replace(block, (_, open, close) => `${open}\n${json}\n${close}`);
  if (!process.argv.includes("--check")) writeFileSync(page, updated);
  else if (updated !== html) {
    console.error("site/index.html is stale: run `just site` and commit the result");
    process.exitCode = 1;
  }
} finally {
  rmSync(work, { recursive: true, force: true });
}
