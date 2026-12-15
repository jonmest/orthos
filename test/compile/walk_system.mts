// Random walks over a system through the generated TypeScript system step,
// written as a lint report whose paths replay_system_paths_rust.mts replays
// through the generated Rust one: the two targets must agree on every step's
// outcome, rule and next world. The walks start where the probe paths of
// REPORT start (their configuration and singletons), and send the events
// those paths send (system events, and members' own events to a random
// member), with params drawn from small pools so that keys collide.
//
//   node walk_system.mts SYSTEM.ts REPORT.json OUT.json SEED WALKS STEPS [--traces=DIR] COMPONENT=CORE.ts...
//
// With --traces, each walk is also written to DIR/walk-N.json as a system
// trace (the worlds it passes through, keyed by component and member, and
// the event before each), for `orthos verify SYSTEM.system --trace`.
// Prints the number of walks and of steps written.

import { readFileSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

type Typed = { type: string; value: unknown };
type Named = { name: string } & Typed;
type Step = { event: string; params: Named[]; outcome: string; rule: string | null; changes: Named[]; removed?: string[] };
type Path = { config?: Named[]; initial: Named[]; steps: Step[] };
type Outcome = { outcome: string; rule?: string; state?: unknown; world?: unknown };
type Core = {
  configure?: (values: unknown) => { ok: boolean; config?: unknown };
  step: (...args: unknown[]) => Outcome;
};

const [systemPath, reportPath, outPath, seedArg, walksArg, stepsArg, ...rest] = process.argv.slice(2);
const tracesDir = rest.find((a) => a.startsWith("--traces="))?.slice("--traces=".length) ?? null;
const componentArgs = rest.filter((a) => !a.startsWith("--traces="));
const load = async (path: string) => import(pathToFileURL(resolve(path)).href);
const system: Core = await load(systemPath);
const cores: Record<string, Core> = {};
for (const arg of componentArgs) {
  const [component, core] = arg.split("=");
  cores[component] = await load(core);
}
const report = JSON.parse(readFileSync(reportPath, "utf8"));
const probes: Path[] = report.findings.map((f: { counterexample: Path | null }) => f.counterexample).filter(Boolean);
if (probes.length === 0) throw new Error(`${reportPath} has no paths to start from`);

// A small deterministic generator (mulberry32)
let seed = Number(seedArg) >>> 0;
const random = () => {
  seed = (seed + 0x6d2b79f5) >>> 0;
  let t = seed;
  t = Math.imul(t ^ (t >>> 15), t | 1);
  t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
};
const pick = <T,>(xs: T[]): T => xs[Math.floor(random() * xs.length)];

// The values a param is drawn from: a few small numbers and keys, and what
// the probe paths used
const keys = ["a", "b"];
const seen = { int: new Set<number>([-1, 0, 1, 2]), string: new Set<string>(keys) };
const templates = new Map<string, Named[]>();
for (const p of probes)
  for (const s of p.steps) {
    const name = s.event.includes(".") ? `${instanceOf(s.event.slice(0, s.event.lastIndexOf("."))).component}.${s.event.slice(s.event.lastIndexOf(".") + 1)}` : s.event;
    templates.set(name, s.params);
    for (const param of s.params) {
      if (param.type === "int") seen.int.add(param.value as number);
      if (param.type === "string") seen.string.add(param.value as string);
    }
  }
let existing: string[] = [];
const draw = (t: Typed): Typed => {
  switch (t.type) {
    case "int":
      return { type: "int", value: pick([...seen.int]) };
    // Mostly an existing member's key, so that addressed rules find it
    case "string":
      return { type: "string", value: existing.length > 0 && random() < 0.6 ? pick(existing) : pick([...seen.string]) };
    case "bool":
      return { type: "bool", value: random() < 0.5 };
    // A per-member param holds a value for every key a member can have
    // (any string the walk draws); now and then one misses a member's,
    // which both targets must refuse
    case "map": {
      const sample = (t.value as { key: Typed; value: Typed }[])[0]?.value ?? { type: "int", value: 0 };
      const missing = existing.length > 0 && random() < 0.1 ? pick(existing) : null;
      return {
        type: "map",
        value: [...seen.string]
          .filter((k) => k !== missing)
          .map((k) => ({ key: { type: "string", value: k }, value: draw(sample) })),
      };
    }
    case "set":
      return { type: "set", value: keys.filter(() => random() < 0.5).map((k) => ({ type: "string", value: k })) };
    default:
      return t;
  }
};

function instanceOf(name: string) {
  const m = /^([a-z_][A-Za-z0-9_]*)(?:\[(.*)\])?$/.exec(name);
  if (!m) throw new Error(`not a component instance: ${name}`);
  return { component: m[1], key: m[2] === undefined ? null : String(JSON.parse(m[2])) };
}

// TypeScript values as typed path values, and back
const toTs = ({ type, value: v }: Typed): unknown => {
  switch (type) {
    case "int":
      return BigInt(v as number);
    case "state":
    case "enum":
      return (v as string).split("::").pop();
    case "set":
      return (v as Typed[]).map(toTs);
    case "map":
      return Object.fromEntries((v as { key: Typed; value: Typed }[]).map((e) => [String(toTs(e.key)), toTs(e.value)]));
    default:
      return v;
  }
};
const typed = (v: unknown): Typed => {
  if (typeof v === "bigint") return { type: "int", value: Number(v) };
  if (typeof v === "boolean") return { type: "bool", value: v };
  if (typeof v === "string") return { type: "string", value: v };
  if (Array.isArray(v)) return { type: "set", value: v.map(typed) };
  if (v !== null && typeof v === "object")
    return {
      type: "map",
      value: Object.entries(v).map(([k, x]) => ({ key: { type: "string", value: k }, value: typed(x) })),
    };
  throw new Error(`no path value for ${String(v)}`);
};
const record = (named: Named[]) => Object.fromEntries(named.map((n) => [n.name === "tag" ? "tag_" : n.name, toTs(n)]));

// A world's fields as a path names them
const fieldsOf = (world: Record<string, unknown>) => {
  const fields = new Map<string, Named>();
  const add = (instance: string, state: Record<string, unknown>) => {
    for (const [f, v] of Object.entries(state)) {
      const name = f === "tag" ? "status" : f === "tag_" ? "tag" : f;
      fields.set(`${instance}.${name}`, { name: `${instance}.${name}`, ...typed(v) });
    }
  };
  for (const component of Object.keys(cores)) {
    const value = world[component] as Record<string, unknown>;
    if (value !== null && typeof value === "object" && "tag" in value) add(component, value as Record<string, unknown>);
    else for (const [key, state] of Object.entries(value)) add(`${component}[${JSON.stringify(key)}]`, state as Record<string, unknown>);
  }
  return fields;
};

const walks: { kind: string; rules: string[]; line: number; counterexample: Path }[] = [];
let written = 0;
for (let w = 0; w < Number(walksArg); w++) {
  const start = pick(probes);
  const configs: Record<string, unknown> = {};
  const byComponent = new Map<string, Named[]>();
  for (const c of start.config ?? []) {
    const dot = c.name.lastIndexOf(".");
    const component = c.name.slice(0, dot);
    byComponent.set(component, [...(byComponent.get(component) ?? []), { ...c, name: c.name.slice(dot + 1) }]);
  }
  for (const [component, values] of byComponent) configs[component] = cores[component].configure?.(record(values)).config;
  const world: Record<string, unknown> = {};
  const initial = start.initial;
  for (const component of Object.keys(cores)) world[component] = {};
  for (const [name, f] of fieldsOfInitial(initial)) world[name] = f;
  let before = fieldsOf(world);
  let current = world;
  const steps: Step[] = [];
  const traceStates: unknown[] = [traceState(world, null)];
  for (let i = 0; i < Number(stepsArg); i++) {
    const [name, params] = pick([...templates.entries()]);
    existing = Object.keys(cores).flatMap((c) =>
      "tag" in (current[c] as object) ? [] : Object.keys(current[c] as Record<string, unknown>),
    );
    const drawn = params.map((p) => ({ ...p, ...draw(p) }));
    const event = { ...record(drawn) };
    let result: Outcome;
    let next: Record<string, unknown>;
    let eventName: string;
    let meta: Record<string, unknown>;
    if (name.includes(".")) {
      const [component, own] = name.split(".");
      const members = Object.keys(current[component] as Record<string, unknown>);
      const single = "tag" in (current[component] as Record<string, unknown>);
      if (!single && members.length === 0) continue;
      const key = single ? null : pick(members);
      const state = key === null ? current[component] : (current[component] as Record<string, unknown>)[key];
      result = cores[component].step(state, { ...event, tag: own }, ...(component in configs ? [configs[component]] : []));
      const after = result.outcome === "transitioned" ? result.state : state;
      next = key === null ? { ...current, [component]: after } : { ...current, [component]: { ...(current[component] as object), [key]: after } };
      eventName = `${key === null ? component : `${component}[${JSON.stringify(key)}]`}.${own}`;
      meta = { event: own, component, ...(key === null ? {} : { key }), params: plain(event) };
    } else {
      result = system.step(current, { ...event, tag: name }, configs);
      next = result.world as Record<string, unknown>;
      eventName = name;
      meta = { event: name, params: plain(event) };
    }
    traceStates.push(traceState(next, meta));
    const after = fieldsOf(next);
    const ownRule = name.includes(".") && result.rule ? `${name.split(".")[0]}:${result.rule}` : (result.rule ?? null);
    steps.push({
      event: eventName,
      params: drawn,
      outcome: result.outcome,
      rule: ownRule,
      changes: [...after.values()].filter((f) => JSON.stringify(before.get(f.name)) !== JSON.stringify(f)),
      removed: [...before.keys()].filter((n) => !after.has(n)),
    });
    before = after;
    current = next;
    written++;
  }
  walks.push({ kind: "random-walk", rules: [`walk ${w}`], line: 0, counterexample: { config: start.config, initial, steps } });
  if (tracesDir !== null) {
    const config: Record<string, Record<string, unknown>> = {};
    for (const [component, values] of byComponent)
      config[component] = Object.fromEntries(values.map((v) => [v.name, json(toTs(v))]));
    writeFileSync(`${tracesDir}/walk-${w}.json`, JSON.stringify({ config, states: traceStates }));
  }
}

// --- The walk as a system trace ---

// A TypeScript value as trace JSON: Ints as numbers, sets as lists, maps
// as objects
function json(v: unknown): unknown {
  if (typeof v === "bigint") return Number(v);
  if (Array.isArray(v)) return v.map(json);
  if (v !== null && typeof v === "object") return Object.fromEntries(Object.entries(v).map(([k, x]) => [k, json(x)]));
  return v;
}

// A member's state as its record: the status, and its fields by name
function memberRecord(state: Record<string, unknown>) {
  return Object.fromEntries(
    Object.entries(state).map(([f, v]) => [f === "tag" ? "status" : f === "tag_" ? "tag" : f, json(v)]),
  );
}

// An event's params by name, as the event record holds them
function plain(event: Record<string, unknown>) {
  return Object.fromEntries(
    Object.entries(event)
      .filter(([k]) => k !== "tag")
      .map(([k, v]) => [k === "tag_" ? "tag" : k, json(v)]),
  );
}

function traceState(world: Record<string, unknown>, meta: Record<string, unknown> | null) {
  const state: Record<string, unknown> = meta === null ? {} : { "#meta": meta };
  for (const component of Object.keys(cores)) {
    const value = world[component] as Record<string, unknown>;
    state[component] =
      "tag" in value
        ? memberRecord(value)
        : Object.fromEntries(Object.entries(value).map(([k, m]) => [k, memberRecord(m as Record<string, unknown>)]));
  }
  return state;
}

// The singletons of a path's initial state, as the world holds them
function fieldsOfInitial(initial: Named[]) {
  const byInstance = new Map<string, Named[]>();
  for (const f of initial) {
    const dot = f.name.lastIndexOf(".");
    const instance = f.name.slice(0, dot);
    byInstance.set(instance, [...(byInstance.get(instance) ?? []), { ...f, name: f.name.slice(dot + 1) }]);
  }
  return [...byInstance.entries()].map(([instance, fs]): [string, unknown] => {
    const { status, ...rest } = record(fs);
    return [instance, { tag: status, ...rest }];
  });
}

writeFileSync(outPath, JSON.stringify({ findings: walks }));
console.log(`${walks.length} ${written}`);
