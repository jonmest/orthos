# Architecture & Package Map

This guide is for developers working on Orthos itself. It explains how the OCaml codebase is structured, how data flows from a `.orthos` file to Z3 proofs and generated code, and which module to open when you want to change or add a feature.

## High-level pipeline

Every Orthos command is built on the same layered pipeline:

```text
  .orthos / .migrate / .system files
                │
                ▼
         ┌─────────────┐
         │  lib/ears   │  Lex, parse, link imports, type-check, elaborate, hash
         └──────┬──────┘
                │  elaborated Ast.spec (+ Finding.finding list)
       ┌────────┴────────────────────────────┐
       ▼                                     ▼
┌─────────────┐                       ┌─────────────┐
│   lib/smt   │  Z3 symbolic state,   │  lib/model  │  The codegen model (Ir);
│             │  transition system,   │  lib/traces │  trace replay,
│             │  BMC, Spacer (CHC)    │             │  monitor, mining
└──────┬──────┘                       └──────┬──────┘
       │                                     │
  ┌────┼─────────────┬──────────────┐        │
  ▼    ▼             ▼              ▼        │
lint  diff        migrate        system      │
  │    │             │              │        │
  └────┴──────┬──────┴──────────────┘        │
              ▼                              ▼
       ┌───────────────────────────────────────────┐
       │      lib/codegen  ◀──  lib/reports        │  TS / Rust / OCaml cores;
       │  review, diff_report, lock, doc, viz, ... │  review packets and docs
       └──────────────────────┬────────────────────┘
                              │
         ┌────────────────────┼────────────────────┐
         ▼                    ▼                    ▼
     bin/main.ml          lib/mcp            lib/langserver
     (Cmdliner CLI)    (MCP stdio server)    (LSP over stdio)
```

## Dune library map and dependency DAG

Orthos is split into **13 Dune libraries** under `lib/`, plus the CLI executable in `bin/`. Dune enforces that the dependency graph between libraries is strictly acyclic:

| Library | Path | Depends on | Responsibility |
| --- | --- | --- | --- |
| `ears` | `lib/ears/` | `yojson` | Front-end: lexer, Menhir parser, ASTs, import linking, type checker, elaboration, spec hashing, version snapshots, migration plans, findings, and reporting. |
| `smt` | `lib/smt/` | `ears`, `unix`, `z3` | Shared Z3 substrate: symbolic states, transition system, bounded model checking (`bmc`), Spacer CHC proofs (`chc`), safety triage, model minimization, and concrete rule examples. |
| `lint` | `lib/lint/` | `ears`, `smt`, `unix`, `z3` | Single-spec verification passes: inductive checks, ranges, replies, obligations, idempotence, crash ordering, races, correlation, temporal patterns, pure fn contracts, vacuity, guarantees, and questions. |
| `diff` | `lib/diff/` | `ears`, `smt`, `lint`, `z3` | Semantic spec diff between two spec versions, weakening detection, and `unstated-guarantee-lost`. |
| `migrate` | `lib/migrate/` | `ears`, `smt`, `lint`, `z3` | Spec evolution checks (`orthos migrate check`): M1–M3 totality/overlap/preservation, M5 safe continuation, and M6–M7 in-flight replies and mixed-version events. |
| `system` | `lib/system/` | `ears`, `smt`, `unix`, `z3` | Multi-machine `.system` composition: loading, interface compatibility checks, product transition system, and system-level lint. |
| `model` | `lib/model/` | `ears` | `Ir`, the model every code generator works from: a spec's states, rules, invariants, payloads, functions and configuration, built from the elaborated spec. |
| `traces` | `lib/traces/` | `ears`, `model`, `unix`, `yojson` | Traces of a running system: ITF and JSONL decoding, the concrete single-step evaluator (`Trace.eval_step`), trace verification, scenarios, batch verification, the monitor, log comparison and spec mining. |
| `codegen` | `lib/codegen/` | `ears`, `smt`, `system`, `model`, `yojson` | Target code generators (`ts`, `rust`, `ocaml` + `.mli`, `prop_ts`, `sim_ts`, system steps), drift-check headers and migration chains. |
| `reports` | `lib/reports/` | `ears`, `smt`, `lint`, `diff`, `migrate`, `model`, `traces`, `validate`, `spec_equiv`, `codegen`, `yojson`, `unix` | Documents rather than code: review packets, `doc` and `viz`, certificates and assurance reports, diff and question reports, locks, the harden worklist, published contracts and Lean proofs. |
| `jsonrpc` | `lib/jsonrpc/` | `yojson` | Shared JSON-RPC 2.0 message framing and dispatch types. |
| `mcp` | `lib/mcp/` | `jsonrpc`, `yojson` | Model Context Protocol stdio server framework (wired to Orthos tools in `bin/mcp_tools.ml`). |
| `langserver` | `lib/langserver/` | `ears`, `lint`, `smt`, `system`, `jsonrpc`, `yojson`, `unix` | `.orthos` / `.migrate` Language Server Protocol (LSP) server over stdio. |
| `orthos` | `bin/` | all of the above + `cmdliner` | CLI entrypoint (`bin/main.ml`, assembling the command groups in `bin/cli_*.ml`) and MCP tool handlers (`bin/mcp_tools.ml`). |

Notice what is **not** coupled:
- `lib/ears` has zero dependency on Z3. Parsing, type checking, elaboration, and spec hashing stay fast and self-contained.
- `lib/smt` knows nothing about specific lint passes (`lib/lint`), diffs (`lib/diff`), migrations (`lib/migrate`), or systems (`lib/system`). All four higher-level analyses reuse the same symbolic state and transition-system machinery.
- `lib/model` and `lib/traces` have zero dependency on Z3, keeping code generation and trace replay decoupled from the SMT stack.

## Engineering standards and invariants

Before writing code in Orthos, keep these repository-wide rules in mind:

1. **Exhaustive pattern matches over our own ADTs.** Avoid `_` wildcards when matching on `Ast.expr`, `Ast.ty`, `Ast.rule_kind`, `Finding.kind`, etc. When you add a new AST constructor or finding kind, the OCaml compiler should force you to visit every call site.
2. **User-facing problems are values, never uncaught exceptions.** Parse errors, type errors, bad traces, missing files, and invalid CLI flags must return `result` or `Finding.finding` values. `invalid_arg` / `failwith` is reserved strictly for internal invariants guaranteed by the type checker or elaborator.
3. **Explicit `.mli` interfaces.** Every substantial module exposes a minimal `.mli` so internal helpers stay private and cross-library boundaries stay clean.
4. **Determinism.** Solver-backed examples, witnesses, and review documents must be deterministic across runs and machines (seeded Z3 solvers, no timeout-dependent minimization).
5. **Generated code must compile.** Codegen changes are not tested only with substring checks — the test harness compiles generated TypeScript (`tsc --strict`), Rust (`rustc -D warnings`), and OCaml (`ocamlopt -w +a-70 -warn-error +a`) and executes runtime assertions and 5-oracle differential tests.
6. **Keep the spec language small and decidable.** Orthos is a verification and codegen tool for state machines, not a general-purpose programming language. Complex calculations belong in host-language `pure fn` declarations behind `requires`/`ensures` contracts.
