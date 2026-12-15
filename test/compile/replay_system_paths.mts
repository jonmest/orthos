// Replays every counterexample path of an `orthos lint --format json` report
// on a system through the generated TypeScript system module, and fails
// unless each step has the outcome, rule and next world (its changes and
// removals applied to the world before) that the product's model checking
// claims: system lint and the generated system step must agree. A step of a
// member's own event goes to that member's generated core, as the system's
// shell would send it. The product records no commands, so none are compared.
//
//   node replay_system_paths.mts SYSTEM.ts LINT.json COMPONENT=CORE.ts...
//
// Prints the number of paths and of steps replayed.

import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

type Typed = { type: string; value: unknown };
type Named = { name: string } & Typed;
type Step = {
  event: string;
  params: Named[];
  outcome: string;
  rule: string | null;
  changes: Named[];
  removed?: string[];
};
type Path = { config?: Named[]; initial: Named[]; steps: Step[] };
type Outcome = { outcome: string; rule?: string; reason?: string; state?: unknown; world?: unknown };
type Core = {
  configure?: (values: unknown) => { ok: boolean; config?: unknown; errors?: unknown };
  step: (...args: unknown[]) => Outcome;
};

const [systemPath, reportPath, ...componentArgs] = process.argv.slice(2);
const load = async (path: string) => import(pathToFileURL(resolve(path)).href);
const system: Core = await load(systemPath);
const cores: Record<string, Core> = {};
for (const arg of componentArgs) {
  const [component, core] = arg.split("=");
  cores[component] = await load(core);
}
const report = JSON.parse(readFileSync(reportPath, "utf8"));

// An enum or state value is written Slot::A; the core holds "A"
const value = ({ type, value: v }: Typed): unknown => {
  switch (type) {
    case "int":
      return BigInt(v as number);
    case "bool":
    case "string":
      return v;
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

// A path names a singleton's field host.f and a member's points["k"].f
const instancePattern = /^([a-z_][A-Za-z0-9_]*)(?:\[(.*)\])?$/;
const instanceOf = (name: string) => {
  const m = instancePattern.exec(name);
  if (!m) throw new Error(`not a component instance: ${name}`);
  return { component: m[1], key: m[2] === undefined ? null : String(JSON.parse(m[2])) };
};
const splitLast = (name: string) => {
  const dot = name.lastIndexOf(".");
  return [name.slice(0, dot), name.slice(dot + 1)];
};

// The world the fields of a path's state describe: each singleton's state,
// and each population's members by key
const worldOf = (fields: Map<string, Named>) => {
  const instances = new Map<string, { component: string; key: string | null; fields: Named[] }>();
  for (const [name, field] of fields) {
    const [instance, f] = splitLast(name);
    const entry = instances.get(instance) ?? { ...instanceOf(instance), fields: [] };
    entry.fields.push({ ...field, name: f });
    instances.set(instance, entry);
  }
  const world: Record<string, unknown> = {};
  for (const component of Object.keys(cores)) world[component] = {};
  for (const { component, key, fields: fs } of instances.values()) {
    const { status, ...rest } = record(fs);
    const state = { tag: status, ...rest };
    if (key === null) world[component] = state;
    else (world[component] as Record<string, unknown>)[key] = state;
  }
  return world;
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

const fail = (where: string, what: string, expected: unknown, actual: unknown) => {
  throw new Error(
    `${where}: ${what} differs\n  orthos lint: ${canon(expected)}\n  generated:   ${canon(actual)}`,
  );
};

// Each component's configuration, from the path's c.name values
const configure = (where: string, config: Named[]) => {
  const configs: Record<string, unknown> = {};
  const byComponent = new Map<string, Named[]>();
  for (const c of config) {
    const [component, name] = splitLast(c.name);
    byComponent.set(component, [...(byComponent.get(component) ?? []), { ...c, name }]);
  }
  for (const [component, values] of byComponent) {
    const core = cores[component];
    if (!core?.configure) throw new Error(`${where}: ${component} is configured, but its core has no configure`);
    const configured = core.configure(record(values));
    if (!configured.ok)
      throw new Error(`${where}: ${component}'s configure refuses ${canon(record(values))}: ${canon(configured.errors)}`);
    configs[component] = configured.config;
  }
  return configs;
};

let replayed = 0;
let paths = 0;
for (const finding of report.findings) {
  const path: Path | null = finding.counterexample;
  if (!path) continue;
  paths++;
  const label = `${finding.kind} ${finding.rules.join(", ")} (line ${finding.line})`;
  const configs = configure(label, path.config ?? []);
  const fields = new Map(path.initial.map((f) => [f.name, f]));
  let world = worldOf(fields) as Record<string, Record<string, unknown>>;
  for (const [i, s] of path.steps.entries()) {
    const where = `${label}, step ${i + 1} ${s.event}`;
    const event = { tag: "", ...record(s.params) };
    let result: Outcome;
    let rule: string | null;
    let next: unknown;
    if (s.event.includes(".")) {
      // A member's own event: rule "c:ID", stepped on the member's core
      const [instance, name] = splitLast(s.event);
      const { component, key } = instanceOf(instance);
      const core = cores[component];
      const before = key === null ? world[component] : world[component][key];
      result = core.step(before, { ...event, tag: name }, ...(component in configs ? [configs[component]] : []));
      rule = s.rule === null ? null : s.rule.replace(/^[^:]*:/, "");
      const state = result.outcome === "transitioned" ? result.state : before;
      next =
        key === null
          ? { ...world, [component]: state }
          : { ...world, [component]: { ...world[component], [key]: state } };
    } else {
      // A system event: rule "ID (c:ID, ...)", the member rules it drove
      result = system.step(world, { ...event, tag: s.event }, configs);
      rule = s.rule === null ? null : s.rule.replace(/ \(.*\)$/, "");
      next = result.world;
    }
    if (result.outcome !== s.outcome)
      fail(where, "outcome", s.outcome, result.reason ? `${result.outcome}: ${result.reason}` : result.outcome);
    if ((result.rule ?? null) !== rule) fail(where, "rule", rule, result.rule);
    for (const name of s.removed ?? []) fields.delete(name);
    for (const c of s.changes) fields.set(c.name, c);
    const expected = worldOf(fields);
    if (canon(next) !== canon(expected)) fail(where, "next world", expected, next);
    world = next as Record<string, Record<string, unknown>>;
    replayed++;
  }
}

console.log(`${paths} ${replayed}`);
