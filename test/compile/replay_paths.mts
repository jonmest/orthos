// Replays every counterexample path of an `orthos lint --format json`
// report through a generated TypeScript core, and fails unless each step
// has the outcome, rule, commands (in order) and next state (its changes
// applied to the state before) that bounded
// model checking claims: the Z3 encoding and the generated code must agree.
// A step's pure-function calls return the results the path records.
//
//   node replay_paths.mts CORE.ts LINT.json
//
// Prints the number of steps replayed.

import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

type Typed = { type: string; value: unknown };
type Named = { name: string } & Typed;
type Call = { fn: string; args: Typed[]; result: Typed };
type Step = {
  event: string;
  params: Named[];
  outcome: string;
  rule: string | null;
  commands: { name: string; args: Named[] }[];
  changes: Named[];
  calls?: Call[];
};
type Path = { config?: Named[]; initial: Named[]; steps: Step[] };
// A spec with configuration values has `configure`, and its `step` takes
// the configuration the path starts with; one with pure functions takes
// their implementation last
type Core = {
  configure?: (values: unknown) => { ok: boolean; config?: unknown; errors?: unknown };
  step: (state: unknown, event: unknown, ...context: unknown[]) => {
    outcome: string;
    rule?: string;
    state: unknown;
    commands?: Record<string, unknown>[];
  };
};

const [corePath, reportPath] = process.argv.slice(2);
const core: Core = await import(pathToFileURL(resolve(corePath)).href);
const report = JSON.parse(readFileSync(reportPath, "utf8"));

// A sub-machine value is its status, which the core holds without the
// import alias; likewise an enum value without the enum's name
const value = ({ type, value: v }: Typed): unknown => {
  switch (type) {
    case "int":
      return BigInt(v as number);
    case "bool":
    case "string":
      return v;
    // An enum value is written Slot::A; the core holds "A"
    case "state":
    case "enum":
      return (v as string).split("::").pop();
    case "set":
      return (v as Typed[]).map(value);
    case "map":
      return Object.fromEntries(
        (v as { key: Typed; value: Typed }[]).map((e) => [String(value(e.key)), value(e.value)]),
      );
    default:
      throw new Error(`no TypeScript value for ${JSON.stringify({ type, v })}`);
  }
};

// Field names as the generated core spells them
const tsName = (name: string) => (name === "tag" ? "tag_" : name);
const record = (named: Named[]) =>
  Object.fromEntries(named.map((n) => [tsName(n.name), value(n)]));
const coreState = (named: Named[]) => {
  const { status, ...fields } = record(named);
  return { tag: status, ...fields };
};

// Sets are compared as sets: their order is not part of the state
const canon = (x: unknown): string => {
  if (typeof x === "bigint") return `${x}n`;
  if (Array.isArray(x)) return `[${x.map(canon).sort().join(",")}]`;
  if (x !== null && typeof x === "object")
    return `{${Object.keys(x)
      .sort()
      .map((k) => `${k}:${canon((x as Record<string, unknown>)[k])}`)
      .join(",")}}`;
  return JSON.stringify(x);
};

let replayed = 0;
const fail = (where: string, what: string, expected: unknown, actual: unknown) => {
  throw new Error(
    `${where}: ${what} differs\n  orthos lint: ${canon(expected)}\n  generated:   ${canon(actual)}`,
  );
};

// The functions a step calls, returning what the path records
const recorded = (where: string, calls: Call[]) =>
  new Proxy(
    {},
    {
      get: (_target, fn) => (...args: unknown[]) => {
        const call = calls.find((c) => c.fn === fn && canon(c.args.map(value)) === canon(args));
        if (!call) throw new Error(`${where}: no recorded result for ${String(fn)}(${canon(args)})`);
        return value(call.result);
      },
    },
  );

for (const finding of report.findings) {
  const path: Path | null = finding.counterexample;
  if (!path) continue;
  let config: unknown = undefined;
  if (path.config) {
    if (!core.configure) throw new Error(`${finding.kind}: a configured path, but the core has no configure`);
    const configured = core.configure(record(path.config));
    if (!configured.ok)
      throw new Error(`${finding.kind}: configure refuses ${canon(record(path.config))}: ${canon(configured.errors)}`);
    config = configured.config;
  }
  let state: unknown = coreState(path.initial);
  // Each step lists only the fields it changed
  let fields: Named[] = path.initial;
  // The core's step takes the configuration, then the functions
  const takesFns = core.step.length > 2 + (path.config ? 1 : 0);
  for (const [i, s] of path.steps.entries()) {
    const where = `${finding.kind} ${finding.rules.join(", ")} (line ${finding.line}), step ${i + 1} ${s.event}`;
    const context = [...(path.config ? [config] : []), ...(takesFns ? [recorded(where, s.calls ?? [])] : [])];
    const result = core.step(state, { tag: s.event, ...record(s.params) }, ...context);
    if (result.outcome !== s.outcome) fail(where, "outcome", s.outcome, result.outcome);
    if ((result.rule ?? null) !== s.rule) fail(where, "rule", s.rule, result.rule);
    // A payload-less PersistState also carries the whole next state, which
    // is compared below
    const commands = (result.commands ?? []).map((c) =>
      Object.fromEntries(Object.entries(c).filter(([k]) => k !== "state")),
    );
    const expected = s.commands.map((c) => ({ tag: c.name, ...record(c.args) }));
    if (commands.length !== expected.length) fail(where, "commands", expected, commands);
    commands.forEach((c, j) => {
      if (canon(c) !== canon(expected[j])) fail(where, `command ${j + 1}`, expected[j], c);
    });
    const changed = new Set(s.changes.map((c) => c.name));
    fields = [...fields.filter((f) => !changed.has(f.name)), ...s.changes];
    const next = coreState(fields);
    if (canon(result.state) !== canon(next)) fail(where, "next state", next, result.state);
    state = result.state;
    replayed++;
  }
}

console.log(replayed);
