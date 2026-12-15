#!/usr/bin/env node
// Validates syntaxes/ears.tmLanguage.json. No npm dependencies.
//
// 1. Always: the JSON parses, every regex compiles in JS, no Oniguruma-only
//    constructs are used, every #include resolves, every scope ends in .orthos.
// 2. When vscode-textmate and vscode-oniguruma can be found (the copies that
//    ship with a VS Code install, or TEXTMATE_MODULES=<node_modules dir>),
//    tokenizes test/*.orthos, test/*.migrate and test/*.system with the real engine and checks the
//    vscode-tmgrammar-test style assertions in them (`// ^^^ scope`,
//    `// <--- scope`, `- scope` to exclude).
//
// Usage: node editors/vscode/test/check-grammar.js

"use strict";
const fs = require("fs");
const path = require("path");

const root = path.join(__dirname, "..");
const grammarPath = path.join(root, "syntaxes", "ears.tmLanguage.json");
const errors = [];

// --- 1. Static checks ------------------------------------------------------

const grammar = JSON.parse(fs.readFileSync(grammarPath, "utf8"));
const repository = grammar.repository || {};

// Constructs Oniguruma supports but JS does not (or reads differently).
const onigOnly = [
  [/\\[hHAzZGK]/, "Oniguruma-only escape"],
  [/\(\?[imx-]+[):]/, "inline flag group"],
  [/[*+?}]\+/, "possessive quantifier"],
  [/\\p\{/, "unicode property (needs the JS u flag)"],
];

function checkRegex(src, where) {
  try {
    new RegExp(src);
  } catch (e) {
    errors.push(`${where}: does not compile: ${e.message}`);
  }
  for (const [re, what] of onigOnly) {
    if (re.test(src)) errors.push(`${where}: ${what}: ${src}`);
  }
}

function checkScope(name, where) {
  for (const scope of name.split(/\s+/)) {
    if (!scope.endsWith(".orthos")) errors.push(`${where}: scope ${scope} lacks .orthos suffix`);
  }
}

function walk(node, where) {
  if (Array.isArray(node)) {
    node.forEach((n, i) => walk(n, `${where}[${i}]`));
    return;
  }
  if (node === null || typeof node !== "object") return;
  for (const key of ["match", "begin", "end", "while"]) {
    if (typeof node[key] === "string") checkRegex(node[key], `${where}.${key}`);
  }
  for (const key of ["name", "contentName"]) {
    if (typeof node[key] === "string") checkScope(node[key], `${where}.${key}`);
  }
  for (const key of ["captures", "beginCaptures", "endCaptures"]) {
    for (const k of Object.keys(node[key] || {})) {
      if (!/^\d+$/.test(k)) errors.push(`${where}.${key}: non-numeric capture ${k}`);
    }
  }
  if (typeof node.include === "string" && node.include.startsWith("#")) {
    if (!(node.include.slice(1) in repository)) {
      errors.push(`${where}: unresolved include ${node.include}`);
    }
  }
  for (const [k, v] of Object.entries(node)) {
    if (typeof v === "object") walk(v, `${where}.${k}`);
  }
}

walk(grammar.patterns, "patterns");
walk(repository, "repository");

// --- 2. Tokenizer assertions (optional) -------------------------------------

function findModules() {
  const candidates = [
    process.env.TEXTMATE_MODULES,
    path.join(root, "node_modules"),
    "/usr/share/code/resources/app/node_modules",
    "/usr/share/code/resources/app/node_modules.asar.unpacked",
    "/usr/share/antigravity/resources/app/node_modules",
    "/Applications/Visual Studio Code.app/Contents/Resources/app/node_modules",
    "/Applications/Visual Studio Code.app/Contents/Resources/app/node_modules.asar.unpacked",
  ].filter(Boolean);
  return candidates.find(
    (dir) =>
      fs.existsSync(path.join(dir, "vscode-textmate", "package.json")) &&
      fs.existsSync(path.join(dir, "vscode-oniguruma", "package.json")),
  );
}

function parseAssertions(text) {
  const cases = [];
  let source = -1;
  text.split("\n").forEach((line, i) => {
    const caret = /^\/\/(\s*)(\^+)\s+(.*)$/.exec(line);
    const arrow = /^\/\/\s*<(~*)(-+)\s+(.*)$/.exec(line);
    if (!caret && !arrow) {
      source = i;
      return;
    }
    const [col, len, spec] = caret
      ? [2 + caret[1].length, caret[2].length, caret[3]]
      : [arrow[1].length, arrow[2].length, arrow[3]];
    const [want, exclude] = spec.split(/\s+-\s+|^-\s+/).map((s) => (s || "").split(/\s+/).filter(Boolean));
    cases.push({ assertLine: i + 1, source, col, len, want, exclude: exclude || [] });
  });
  return cases;
}

async function runTokenizerTests(modules) {
  const vsctm = require(path.join(modules, "vscode-textmate"));
  const onig = require(path.join(modules, "vscode-oniguruma"));
  const wasm = fs.readFileSync(path.join(modules, "vscode-oniguruma", "release", "onig.wasm"));
  await onig.loadWASM(wasm.buffer.slice(wasm.byteOffset, wasm.byteOffset + wasm.byteLength));
  const registry = new vsctm.Registry({
    onigLib: Promise.resolve({
      createOnigScanner: (sources) => new onig.OnigScanner(sources),
      createOnigString: (s) => new onig.OnigString(s),
    }),
    loadGrammar: async (scope) =>
      scope === grammar.scopeName
        ? vsctm.parseRawGrammar(fs.readFileSync(grammarPath, "utf8"), grammarPath)
        : null,
  });
  const g = await registry.loadGrammar(grammar.scopeName);

  const testDir = __dirname;
  let checked = 0;
  for (const file of fs.readdirSync(testDir).filter((f) => f.endsWith(".orthos") || f.endsWith(".migrate") || f.endsWith(".system"))) {
    const text = fs.readFileSync(path.join(testDir, file), "utf8");
    const lines = text.split("\n");
    let stack = vsctm.INITIAL;
    const tokens = lines.map((line) => {
      const r = g.tokenizeLine(line, stack);
      stack = r.ruleStack;
      return r.tokens;
    });
    for (const c of parseAssertions(text)) {
      for (let col = c.col; col < c.col + c.len; col++) {
        const tok = tokens[c.source].find((t) => t.startIndex <= col && col < t.endIndex);
        const scopes = tok ? tok.scopes : [];
        const missing = c.want.filter((s) => !scopes.includes(s));
        const present = c.exclude.filter((s) => scopes.includes(s));
        if (missing.length || present.length) {
          const text = tok ? JSON.stringify(lines[c.source].slice(tok.startIndex, tok.endIndex)) : "<none>";
          errors.push(
            `${file}:${c.assertLine}: token ${text} at col ${col} has [${scopes.join(" ")}]` +
              (missing.length ? `, missing ${missing.join(" ")}` : "") +
              (present.length ? `, unexpected ${present.join(" ")}` : ""),
          );
          break;
        }
      }
      checked++;
    }
  }
  return checked;
}

(async () => {
  const modules = findModules();
  let summary = "tokenizer assertions skipped (vscode-textmate not found; set TEXTMATE_MODULES)";
  if (modules) {
    const n = await runTokenizerTests(modules);
    summary = `${n} tokenizer assertions checked using ${modules}`;
  }
  if (errors.length) {
    for (const e of errors) console.error(`FAIL ${e}`);
    process.exit(1);
  }
  console.log(`ok: grammar is valid; ${summary}`);
})().catch((e) => {
  console.error(e);
  process.exit(1);
});
