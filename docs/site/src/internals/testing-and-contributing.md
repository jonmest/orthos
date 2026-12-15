# Testing Strategy & Extending Orthos

## Building and running tests

```bash
# Build the CLI and all libraries
dune build

# Run the entire test suite (unit tests, CLI tests, compile harness, differential tests)
dune test --force

# Run a single test executable quickly during iteration
dune exec test/test_orthos.exe
dune exec test/test_migrate.exe
dune runtest test/diff
dune runtest test/compile
```

## The test pyramid

Orthos has four layers of automated tests under `test/`:

### 1. Focused OCaml Alcotest suites (`test/test_*.ml`)
Every major feature has its own Alcotest file:
- `test_orthos.ml` — core parser, type checker, elaborator, Z3 lint, BMC, Spacer, `--bmc-budget`, trace replay.
- `test_types.ml`, `test_payloads.ml`, `test_definitions.ml` — enums, range/nominal types, state-scoped fields, `define`, constants, configs.
- `test_composition.ml`, `test_obligations.ml`, `test_dist.ml`, `test_correlation.ml`, `test_temporal.ml`, `test_fns.ml`, `test_vacuity.ml` — async replies, obligations, idempotence, crash consistency, races, stale replies, temporal patterns, pure fn contracts, vacuity.
- `test_diff.ml`, `test_lock.ml`, `test_review.ml`, `test_questions.ml` — semantic diff, weakening, `unstated-guarantee-lost`, locked rules, review determinism, questions.
- `test_persist.ml`, `test_migrate.ml`, `test_gen_check.ml` — spec hash, snapshots, M1–M7 migration checks, migration traces, `orthos gen --check`, JSON IR gating.
- `test_system.ml` — `.system` loading, interface checks, product lint.
- `test_agent.ml`, `test_lsp.ml` — MCP session/tools, finding explanation completeness (including README parity), and LSP server lifecycle.

### 2. CLI golden & diff tests (`test/cli/`)
Runs the compiled `orthos` binary end-to-end against example specs and checks deterministic `review.md` outputs and exit codes.

`test/golden/` holds the behaviour snapshot: the output and exit code of `lint` (text and JSON), `doc`, `doc --as assurance` and `harden --only simplify` over every example, path and fixture spec, one `.expected` file per command. Any change to what those commands print fails `dune test` with a diff; when the change is intended, run `dune promote` and commit the new `.expected` files with it, so the reviewer sees the behaviour change. Outputs that depend on solver timing are listed in `scripts/snapshot.unstable` and skipped. `scripts/snapshot.sh` takes the full snapshot (every command and codegen target, about 1000 outputs) for a large refactor.

### 3. Target compile & runtime harness (`test/compile/`)
Generates TypeScript, Rust, and OCaml cores for every example spec (plus migration and seam fixtures) and compiles them with strict compiler flags:
- TypeScript: `tsc --strict --noUnusedLocals --noUnusedParameters` + Node runtime execution, in the default mode and again with `--ts-number`; the `--out-dir` layout is type-checked, alone and with every flag
- Rust: `rustc --edition 2021 -D warnings`
- OCaml: `ocamlopt -w +a-70 -warn-error +a -strict-sequence` (compiling `.mli` before `.ml`)

If a codegen change emits invalid syntax, unused variables, or broken types in any target language, `test/compile` fails immediately.

Two replays check that the Z3 encoding and the generated code agree:
- `replay_paths.mts` replays every counterexample path `orthos lint` reports for the example and path specs through the generated TypeScript `step`, requiring the same outcome, rule, commands and next state.
- `replay_system_paths.mts` does the same for systems (`run_system.sh`), and `replay_system_paths_rust.mts` writes a Rust program that does it through the generated Rust system step (states built with each core's `restore`, compared through `encode`). A system's `probes` file (`test/compile/systems/*/probes`) lists invariants that do not hold; lint runs on the system with them appended, and every path it reports is replayed through the system step (system events) and the members' cores (a member's own events), requiring the same outcome, rule and next world. Every probe must yield a path. Then `walk_system.mts` takes 100 random walks of 12 steps from the probes' starts (the events the probe paths send, params from small pools) through the TypeScript step, and the Rust replay checks that the Rust step agrees on every one. The product records no commands, so they are not compared. To cover a new system rule or member state, add a probe whose path reaches it.

### 4. 5-oracle differential testing (`test/diff/`)
A codegen or solver bug silently invalidates proofs if Z3 verifies a different program from the one that ships. `test/diff/` prevents that by running deterministic seeded random walks over all examples, path specs, curated edge-case specs, and randomly generated `.orthos` specs through **five independent oracles** at every step:
1. Compiled **TypeScript** core
2. Compiled **Rust** core
3. Compiled **OCaml** core
4. Orthos's concrete **`Traces.Trace.eval_step`** + **`verify_trace`**
5. **Z3 concrete step uniqueness check** (`Symbolic.constrain_state` + asserting that no other post-state satisfies the transition relation)

On any divergence in next-state, commands, or outcome (`Transitioned` / `Rejected` / `Ignored` / `Unhandled`), `test/diff/walk.ml` runs a 2-phase minimizer to print a minimal concrete reproducer.

## Common contributor recipes

### Adding a new lint check
1. **Finding kind**: Add constructor(s) to `Finding.kind` in `lib/ears/finding.{ml,mli}` (including `string_of_kind` and `explain`). Update the finding-kinds list in `README.md` so `test_agent.ml` stays green.
2. **Check module**: Create `lib/lint/<check>.{ml,mli}` using `Smt.Symbolic`, `Smt.Transition_system`, and `Smt.Triage` / `Smt.Safety`.
3. **Wire into orchestrator**: Call your pass from `Lint.Z3_check.lint` (`lib/lint/z3_check.ml`), respecting `--depth`, `--bmc-budget`, and `--proof-budget`.
4. **Tests**: Add an Alcotest suite (or cases in an existing `test/test_*.ml`) covering positive detection, witness accuracy, clean specs (no false positives), and JSON output.

### Adding a new spec language construct
1. **Syntax & AST**: Add tokens in `lib/ears/lexer.mll`, grammar rules in `lib/ears/parser.mly`, and AST nodes in `lib/ears/ast.ml`.
2. **Static semantics**: Update `lib/ears/typecheck.ml`, `lib/ears/elaborate.ml` (desugar if possible so downstream stays small!), and `lib/ears/spec_hash.ml`.
3. **Verification**: Update `lib/smt/symbolic.ml` and `lib/smt/transition_system.ml` (the compiler's exhaustive match warnings will guide you to every site).
4. **Backends**: Update `lib/codegen/{ts,rust,ocaml}.ml` and `lib/traces/trace.ml`.
5. **Verification & differential tests**: Add unit tests, a compile fixture, and a curated case in `test/diff/spec_gen.ml` so all 5 oracles agree on the new construct.

### Adding a new CLI subcommand or MCP tool
1. Add the Cmdliner command term to its group's module (`bin/cli_check.ml`, `cli_build.ml`, `cli_runtime.ml` or `cli_agent.ml`) and list it in that module's `cmds`; arguments more than one group uses live in `bin/cli_args.ml`.
2. If agents should be able to call it, expose it in `bin/mcp_tools.ml` and update `editors/claude/skills/orthos/SKILL.md`.
3. Document it in `docs/site/src/reference/cli.md` and `README.md`.
