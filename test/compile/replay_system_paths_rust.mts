// Writes a Rust program that replays every counterexample path of an
// `orthos lint --format json` report on a system through the generated Rust
// system module, as replay_system_paths.mts does through the TypeScript one:
// each step must have the outcome, rule and next world the product's model
// checking claims. A path's states are built with each member core's
// `restore` from the values the path gives, and compared through `encode`,
// so no state is built or read by hand. A member's own event goes to that
// member's core. The product records no commands, so none are compared.
//
//   node replay_system_paths_rust.mts LINT.json RUST_DIR COMPONENT=MODULE...
//
// RUST_DIR holds the generated system module (the only one declaring a
// `World`) and each component's member module; the program is written to
// RUST_DIR/replay.rs. Prints the number of paths and of steps it replays.

import { readdirSync, readFileSync, writeFileSync } from "node:fs";
import { basename, join } from "node:path";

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

const [reportPath, rustDir, ...componentArgs] = process.argv.slice(2);
const report = JSON.parse(readFileSync(reportPath, "utf8"));
const source = (module: string) => readFileSync(join(rustDir, `${module}.rs`), "utf8");
const declared = (text: string, pattern: RegExp, what: string) => {
  const m = pattern.exec(text);
  if (!m) throw new Error(`the generated Rust declares no ${what}`);
  return m[1];
};

// The system module, and per component its member module with the names of
// its event enum and its configuration values (if it has any)
const systemModule = readdirSync(rustDir)
  .filter((f: string) => f.endsWith(".rs"))
  .map((f: string) => basename(f, ".rs"))
  .find((m: string) => /^pub struct \w+World \{/m.test(source(m)));
if (!systemModule) throw new Error(`no system module in ${rustDir}`);
const systemText = source(systemModule);
const sys = declared(systemText, /^pub struct (\w+)World \{/m, "World");
const systemConfigs = new RegExp(`^pub struct ${sys}Configs \\{`, "m").test(systemText);
type Component = { module: string; event: string; configValues: string | null };
const components: Record<string, Component> = {};
for (const arg of componentArgs) {
  const [component, module] = arg.split("=");
  const text = source(module);
  components[component] = {
    module,
    event: `${declared(text, /^pub enum (\w+)Event \{/m, "Event enum")}Event`,
    configValues: /^pub struct (\w+ConfigValues) \{/m.exec(text)?.[1] ?? null,
  };
}

const keywords = new Set(
  "as async await break const continue crate dyn else enum extern false fn for if impl in let loop match mod move mut pub ref return self static struct super trait true type unsafe use where while".split(" "),
);
const ident = (name: string) => {
  const snake = name.replace(/([a-z0-9])([A-Z])/g, "$1_$2").toLowerCase();
  return keywords.has(snake) ? `${snake}_` : snake;
};
const str = (s: string) => `String::from(${JSON.stringify(s)})`;

// A value as a Rust expression: [rawValue] as a member's Raw record holds it
// (names for states and enums, sorted vectors for collections), [eventValue]
// as an event's field takes it (collected into the field's collection type)
const rawValue = ({ type, value: v }: Typed): string => {
  switch (type) {
    case "int":
      return `${v}i64`;
    case "bool":
      return String(v);
    case "string":
      return str(v as string);
    case "state":
    case "enum":
      return str((v as string).split("::").pop() as string);
    case "set":
      return `sorted(vec![${(v as Typed[]).map(rawValue).join(", ")}])`;
    case "map":
      return `sorted(vec![${(v as { key: Typed; value: Typed }[])
        .map((e) => `(${rawValue(e.key)}, ${rawValue(e.value)})`)
        .join(", ")}])`;
    default:
      throw new Error(`no Rust value for ${JSON.stringify({ type, v })}`);
  }
};
const eventValue = (typed: Typed): string => {
  switch (typed.type) {
    case "set":
      return `[${(typed.value as Typed[]).map(eventValue).join(", ")}].into_iter().collect()`;
    case "map":
      return `[${(typed.value as { key: Typed; value: Typed }[])
        .map((e) => `(${eventValue(e.key)}, ${eventValue(e.value)})`)
        .join(", ")}].into_iter().collect()`;
    case "enum":
    case "state":
      throw new Error(`an event value of type ${typed.type} is not supported: ${JSON.stringify(typed)}`);
    default:
      return rawValue(typed);
  }
};
const eventExpr = (enumPath: string, name: string, params: Named[]) =>
  params.length === 0
    ? `${enumPath}::${name}`
    : `${enumPath}::${name} { ${params.map((p) => `${ident(p.name)}: ${eventValue(p)}`).join(", ")} }`;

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

// The instances the fields of a path's state describe, each with its Raw
// record as a Rust expression
const instances = (fields: Map<string, Named>) => {
  const byInstance = new Map<string, { component: string; key: string | null; fields: Named[] }>();
  for (const [name, field] of fields) {
    const [instance, f] = splitLast(name);
    const entry = byInstance.get(instance) ?? { ...instanceOf(instance), fields: [] };
    entry.fields.push({ ...field, name: f });
    byInstance.set(instance, entry);
  }
  return [...byInstance.values()].map(({ component, key, fields: fs }) => {
    const { module } = components[component];
    const raw = `${module}::${declared(source(module), /^pub struct (\w+Raw) \{/m, "Raw record")} { ${fs
      .map((f) => `${ident(f.name)}: Some(${rawValue(f)})`)
      .join(", ")}, ..Default::default() }`;
    return { component, key, module, raw };
  });
};

// The world a path's state describes, built with each core's restore
const worldExpr = (fields: Map<string, Named>) => {
  const all = instances(fields);
  const parts = Object.keys(components).map((component) => {
    const mine = all.filter((i) => i.component === component);
    const single = mine.find((i) => i.key === null);
    if (single) return `${component}: restored!(${single.module}, ${single.raw})`;
    return `${component}: BTreeMap::from([${mine
      .map((i) => `(${str(i.key as string)}, restored!(${i.module}, ${i.raw}))`)
      .join(", ")}])`;
  });
  return `${systemModule}::${sys}World { ${parts.join(", ")} }`;
};

// The checks that the world matches the path's state: the members of each
// population, and every instance's encoded state
const worldChecks = (where: string, fields: Map<string, Named>) => {
  const all = instances(fields);
  const lines: string[] = [];
  for (const component of Object.keys(components)) {
    const mine = all.filter((i) => i.component === component);
    if (mine.some((i) => i.key === null)) continue;
    const keys = mine.map((i) => str(i.key as string)).sort();
    lines.push(
      `assert_eq!(world.${component}.keys().cloned().collect::<Vec<String>>(), sorted::<String>(vec![${keys.join(", ")}]), ${JSON.stringify(`${where}: the members of ${component}`)});`,
    );
  }
  for (const i of all) {
    const state = i.key === null ? `world.${i.component}` : `world.${i.component}[${JSON.stringify(i.key)}]`;
    lines.push(
      `assert_eq!(${i.module}::encode(&${state}).state, Some(${i.raw}), ${JSON.stringify(`${where}: ${i.component}${i.key === null ? "" : `[${i.key}]`}`)});`,
    );
  }
  return lines;
};

// Each component's configuration, from the path's c.name values
const configsExpr = (where: string, config: Named[]) => {
  const values = new Map<string, Named[]>();
  for (const c of config) {
    const [component, name] = splitLast(c.name);
    values.set(component, [...(values.get(component) ?? []), { ...c, name }]);
  }
  const configured = (component: string) => {
    const { module, configValues } = components[component];
    if (!configValues) throw new Error(`${where}: ${component} is configured, but its core has no configure`);
    const fields = (values.get(component) ?? []).map((v) => `${ident(v.name)}: ${rawValue(v)}`).join(", ");
    return `${module}::configure(${module}::${configValues} { ${fields} }).expect(${JSON.stringify(`${where}: ${component}'s configure accepts the path's values`)})`;
  };
  const configuredComponents = Object.keys(components).filter((c) => components[c].configValues);
  return {
    configured,
    system: systemConfigs
      ? `${systemModule}::${sys}Configs { ${configuredComponents.map((c) => `${c}: ${configured(c)}`).join(", ")} }`
      : null,
  };
};

const outcomeMatch = (outcomePath: string, value: string, field: string) => `match &${value} {
        ${outcomePath}::Transitioned { rule, ${field}, .. } => ("transitioned", Some(*rule), ${field}.clone()),
        ${outcomePath}::Rejected { rule, .. } => ("rejected", Some(*rule), before.clone()),
        ${outcomePath}::Ignored { rule, .. } => ("ignored", Some(*rule), before.clone()),
        ${outcomePath}::Unhandled { .. } => ("unhandled", None, before.clone()),
        #[allow(unreachable_patterns)]
        other => (outcome_name(other), None, before.clone()),
    }`;

const functions: string[] = [];
let replayed = 0;
for (const finding of report.findings) {
  const path: Path | null = finding.counterexample;
  if (!path) continue;
  const label = `${finding.kind} ${finding.rules.join(", ")} (line ${finding.line})`;
  const configs = configsExpr(label, path.config ?? []);
  const fields = new Map(path.initial.map((f) => [f.name, f]));
  const body: string[] = [`let mut world = ${worldExpr(fields)};`];
  if (configs.system) body.push(`let configs = ${configs.system};`);
  for (const [i, s] of path.steps.entries()) {
    const where = `${label}, step ${i + 1} ${s.event}`;
    body.push(`// ${where}`);
    if (s.event.includes(".")) {
      // A member's own event: rule "c:ID", stepped on the member's core
      const [instance, name] = splitLast(s.event);
      const { component, key } = instanceOf(instance);
      const { module, event, configValues } = components[component];
      const slot = key === null ? `world.${component}` : `world.${component}[${JSON.stringify(key)}]`;
      const config = configValues ? `, &${configs.system ? `configs.${component}` : configs.configured(component)}` : "";
      const rule = s.rule === null ? null : s.rule.replace(/^[^:]*:/, "");
      body.push(
        `{
    let before = ${slot}.clone();
    let out = ${module}::step(&before, ${eventExpr(`${module}::${event}`, name, s.params)}${config});
    let (outcome, rule, state) = ${outcomeMatch(`${module}::${event.replace(/Event$/, "Outcome")}`, "out", "state")};
    assert_eq!((outcome, rule), (${JSON.stringify(s.outcome)}, ${rule === null ? "None" : `Some(${JSON.stringify(rule)})`}), "{}: {:?}", ${JSON.stringify(where)}, out);
    ${key === null ? `world.${component} = state;` : `world.${component}.insert(${str(key)}, state);`}
}`,
      );
    } else {
      // A system event: rule "ID (c:ID, ...)", the member rules it drove
      const rule = s.rule === null ? null : s.rule.replace(/ \(.*\)$/, "");
      body.push(
        `{
    let before = world.clone();
    let out = ${systemModule}::step(&before, ${eventExpr(`${systemModule}::${sys}Event`, s.event, s.params)}${configs.system ? ", &configs" : ""});
    let (outcome, rule, next) = ${outcomeMatch(`${systemModule}::${sys}Outcome`, "out", "world")};
    assert_eq!((outcome, rule), (${JSON.stringify(s.outcome)}, ${rule === null ? "None" : `Some(${JSON.stringify(rule)})`}), "{}: {:?}", ${JSON.stringify(where)}, out);
    world = next;
}`,
      );
    }
    for (const name of s.removed ?? []) fields.delete(name);
    for (const c of s.changes) fields.set(c.name, c);
    body.push(...worldChecks(where, fields));
    replayed++;
  }
  functions.push(`fn path_${functions.length}() {\n    ${body.join("\n    ")}\n}`);
}

const modules = [systemModule, ...new Set(Object.values(components).map((c) => c.module))];
writeFileSync(
  join(rustDir, "replay.rs"),
  `// Generated by replay_system_paths_rust.mts: replays system lint paths.
#![allow(dead_code, unused_mut, unused_variables, unused_imports, clippy::all)]

${modules.map((m) => `mod ${m};`).join("\n")}

use std::collections::BTreeMap;

// Any other outcome by its variant's name, as the TypeScript one spells it: Invalid is "invalid"
fn outcome_name<T: std::fmt::Debug>(outcome: &T) -> &'static str {
    let name = format!("{:?}", outcome).split(|c: char| !c.is_alphanumeric()).next().unwrap_or("").to_lowercase();
    Box::leak(name.into_boxed_str())
}

fn sorted<T: Ord>(mut v: Vec<T>) -> Vec<T> {
    v.sort();
    v
}

// A member's state, restored from its Raw record (unused by a system whose
// paths create every member they step)
#[allow(unused_macros)]
macro_rules! restored {
    ($module:ident, $raw:expr) => {
        $module::restore($module::Persisted {
            spec: Some($module::SPEC.name.to_string()),
            version: Some($module::SPEC.version),
            hash: Some($module::SPEC.hash.to_string()),
            state: Some($raw),
        })
        .expect("restore accepts a state of the path")
        .state
    };
}

${functions.join("\n\n")}

fn main() {
${functions.map((_, i) => `    path_${i}();`).join("\n")}
    println!("${functions.length} ${replayed}");
}
`,
);
console.log(`${functions.length} ${replayed}`);
