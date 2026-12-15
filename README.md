# Orthos

**Catch state-machine, concurrency, and migration bugs before you write application code — then generate a pure, tested core in TypeScript, Rust, or OCaml.**

Most painful backend bugs aren't syntax errors; they're lifecycle bugs scattered across HTTP handlers, webhook consumers, retry loops, and database migrations:

- a duplicate webhook charges a customer twice,
- a crash between an external API call and a database write double-pays on retry,
- an out-of-order async reply leaves an order stuck forever,
- a cancelled workflow leaks a stock reservation or lock, or
- a schema migration breaks assumptions on in-flight production records.

With **Orthos**, you describe the lifecycle once in a short, readable `.orthos` file. Orthos checks every rule and explores event sequences automatically to catch those bugs with concrete step-by-step examples, then compiles the verified spec into a dependency-free **pure core** (`step(state, event) -> nextState + commands`). Your app shell only runs the I/O commands (DB, HTTP, queues) — and `orthos verify` replays real or simulated traces against the spec to make sure nothing drifts.

Written in **OCaml** as a single fast native binary with zero JVM or runtime overhead.

---

## Quick Start

### 1. Write a 15-line spec (`payment.orthos`)

Declare your entity's data, states, events, commands, and rules:

```text
domain Payment {
  entity Payment { amount: Int, refunded: Int }
  states { Pending, Captured, Refunded }
  initial Pending where amount > 0 and refunded == 0
  terminal Refunded
  events { Capture, Refund(req: Int) at-least-once }
  commands { PersistState persists, TransferFunds(amount: Int) irreversible }
}

[PAY-01] Every Payment shall have refunded >= 0 and refunded <= amount.
[PAY-02] When Capture occurs, if status == Pending,
         the system shall transition to Captured and emit PersistState.
[PAY-03] When Refund(req) occurs, if status == Captured and req > 0,
         the system shall stay and set refunded = refunded + req
         and emit TransferFunds(req), PersistState.
```

A field that exists only in some states is declared in them, as in `states { Pending, Captured { capture_id: String } }`: rules read it only where the state is known, every way into the state sets or carries it, and the generated types hold it only there (see [state-scoped fields](docs/site/src/reference/spec-language.md#state-scoped-fields)).

A value the deployment chooses is a `config`, as in `config floor_ms: Int where floor_ms >= 0`: rules read it, lint proves them for every value its `where` allows, and the generated core takes it from `configure` as the last argument of `create`, `restore` and `step`, without storing it ([configuration](docs/site/src/reference/spec-language.md#configuration)). A calculation such as a proration is a `pure fn` with a contract (`requires`, `ensures`) that the host implements: lint proves the rules for every implementation that meets it (`SUB-01 assuming refund's contract`), reports calls that can break a `requires`, and the generated core takes the implementation as a typed port and checks the contract at every call ([pure functions](docs/site/src/reference/spec-language.md#pure-functions)). Named values are `const`s. Predicates and constants several specs share live in a definitions file, imported like a spec and used qualified, as in `compat::fits(contract, lo, hi)` ([definitions files](docs/site/src/reference/spec-language.md#definitions-files-shared-predicates-and-constants)).

### 2. Lint it and catch real bugs immediately

```bash
orthos lint payment.orthos
```

Before you write a single line of application code, Orthos catches three production bugs in `PAY-03` — each with the shortest sequence of events that triggers it:

```text
payment.orthos:13: error[invariant-violation] PAY-03, PAY-01: transition PAY-03 violates invariant PAY-01 on a path from a valid initial state
  witness: status = Captured, amount = 1, refunded = 0, req = 2
  counterexample (2 steps from the initial state):
    0. initial: status = Pending, amount = 1, refunded = 0
    1. Capture [PAY-02]
         status: Pending -> Captured
         emit PersistState
    2. Refund(req = 2) [PAY-03]
         refunded: 0 -> 2
         emit TransferFunds(2), PersistState

payment.orthos:13: error[non-idempotent] PAY-03: PAY-03 is not idempotent: Refund is delivered at least once, and a duplicate delivered right after PAY-03 handled it (same params) fires PAY-03 again, which emits TransferFunds, PersistState again
  counterexample (3 steps from the initial state):
    0. initial: status = Pending, amount = 1, refunded = 0
    1. Capture [PAY-02]
         status: Pending -> Captured
         emit PersistState
    2. Refund(req = 1) [PAY-03]
         refunded: 0 -> 1
         emit TransferFunds(1), PersistState
    3. Refund(req = 1) [PAY-03]
         refunded: 1 -> 2
         emit TransferFunds(1), PersistState

payment.orthos:13: error[effect-before-persist] PAY-03: PAY-03 emits TransferFunds (command 1 of 2) before PersistState (command 2), which saves the state: a crash after the effect leaves the entity in the state before Refund, and Refund, delivered at least once, comes again, fires PAY-03 again and emits TransferFunds a second time
```

### 3. Fix the spec and generate the pure core

Fix `PAY-03` to save state first, transition to `Refunded` on an exact match, and explicitly handle invalid or duplicate refunds:

```text
[PAY-03] When Refund(req) occurs, if status == Captured and req == amount,
         the system shall transition to Refunded
         and set refunded = amount
         and emit PersistState, TransferFunds(req).
[PAY-04] When Refund(req) occurs, if status == Captured and req != amount,
         the system shall reject with "refund must match payment amount".
[PAY-05] When Refund(req) occurs, if status == Refunded,
         the system shall ignore because "already refunded".
```

Now lint and generate a typed core (plus property tests):

```bash
orthos lint payment.orthos
# OK: Payment (5 rules verified consistent; 1 safety rule proved for all reachable states)

orthos gen payment.orthos --target ts --out ./src/generated/payment.ts --with-tests
```

Orthos emits a pure, dependency-free module (`ts`, `rust`, or `ocaml`) with zero I/O:

```ts
// src/generated/payment.ts (DO NOT EDIT — generated by orthos gen)
export type PaymentState =
  | { readonly tag: "Pending"; readonly amount: bigint; readonly refunded: bigint }
  | { readonly tag: "Captured"; readonly amount: bigint; readonly refunded: bigint }
  | { readonly tag: "Refunded"; readonly amount: bigint; readonly refunded: bigint };

export type PaymentEvent =
  | { readonly tag: "Capture" }
  | { readonly tag: "Refund"; readonly req: bigint };

export type PaymentCommand =
  | { readonly tag: "PersistState"; readonly state: PaymentState }
  | { readonly tag: "TransferFunds"; readonly amount: bigint };

export function create(init: PaymentInit): PaymentCreateResult;
export function step(state: PaymentState, event: PaymentEvent): PaymentStepResult;
export function encode(state: PaymentState): Persisted;
export function restore(raw: unknown): RestoreResult;
```

Every `step` returns one of four explicit outcomes — `transitioned`, `rejected` (with reason), `ignored` (with reason), or `unhandled` — so your shell never has to guess why nothing changed. `encode` and `restore` version-tag and hash-check persisted state so stale or corrupted records are rejected on load.

### 4. Wire up your shell and verify execution traces

Your application code implements `execute(cmd: PaymentCommand)` for your database, HTTP clients, and queues. Replay traces from production or a deterministic simulator (`--target ts-sim`) against the spec to guarantee zero drift:

```bash
orthos verify payment.orthos --trace ./traces/sim-run-42.itf.json
```

---

## What Orthos Catches

| Bug Class | What Orthos Checks |
| --- | --- |
| **Broken rules & contradictions** | Conflicting rules, impossible starting states, rules that can never fire, and transitions that violate a rule or emit a forbidden command. |
| **Gaps, overlaps & deadlocks** | Two rules matching the same input, inputs no rule mentions, states nothing can reach, and non-terminal states where an entity gets stuck. |
| **Duplicate webhooks / retries** | Events marked `at-least-once` that mutate state or re-emit commands if delivered twice in a row. |
| **Crash-window double-effects** | `irreversible` commands emitted before the `persists` command that saves state. |
| **Missing & out-of-order replies** | Async commands (`replies A \| B`) whose responses are dropped/rejected while waiting, or where two replies arriving in opposite orders produce different results. |
| **Steps in the wrong order** | Temporal rules such as `After Refunded, the system shall never emit TransferToSeller.` or `The system shall enter Shipped only after PaymentCaptured.`, proved for event sequences of any length or broken by a concrete path. Only safety: there is no unbounded "eventually". |
| **Leaked locks & reservations** | Resources (`acquires` / `releases`) still held when an entity reaches a `terminal` state, or released when never acquired. |
| **Unsafe production migrations** | `orthos version freeze` + `orthos migrate check` verifies that every stored v1 record migrates cleanly to v2, satisfies v2 rules, keeps working afterward, and handles in-flight replies and mixed-version events. |
| **Out-of-range values & mixed-up ids** | Range types (`type Percent = Int in 0..100`) that every update and command argument is proved to respect, and that the generated `parseEvent`, `create` and `restore` check at the boundary; named types (`type OrderId = String`) that never mix with another kind of id. |
| **Silent integer overflow** | Generated code uses exact `bigint` in TypeScript, checked `i64` in Rust, and checked `int` in OCaml — never silent wraparound. |

---

## The spec diff

A line-by-line git diff tells you which words changed, not what your system now does differently. `orthos diff old.orthos new.orthos` compares two specs by behavior, gives concrete examples for every change, and exits `1` in CI if any safety rule is weakened:

```markdown
# Escrow — spec diff

**WEAKENS 1 safety rule: ESC-02 · 1 rule changed · 1 behaviour change · 1 guarantee lost**

## Safety

- ⚠ **this change WEAKENS ESC-02**: now allowed: `fee == amount`, e.g. `amount = 100, fee = 100`
  - was: `fee >= 0 and fee < amount`
  - now: `fee >= 0 and fee <= amount`

## Lost guarantees

- **warning** (`unstated-guarantee-lost`): ESC-02 held in every reachable state of the old spec (`fee >= 0 and fee < amount`); the new spec no longer states it and reaches a state that breaks it, so the change is not only on paper. If that is intended, nothing to do; otherwise restore ESC-02 (already in the initial state `status = Created, amount = 100, fee = 100, kyc_verified = false, dispute_open = false`)

## Rules

- **ESC-11** changed
  - guard wider: `status == Created and deposit_amount == amount and kyc_verified` → `status == Created and deposit_amount >= amount and kyc_verified`; newly admitted input, e.g. `status = Created, amount = 100, kyc_verified = true, deposit_amount = 101`

## Behaviour by state and event

| State | Event | Before | After | e.g. |
| --- | --- | --- | --- | --- |
| Created | `Fund` | reject (ESC-17) | → Funded (ESC-11) | `amount = 100, kyc_verified = true, deposit_amount = 101` |
```

---

## Invariants across entities (`.system`)

A spec describes one entity. A `.system` file composes unchanged specs (keyed populations of payments and refunds, each refund on a payment) with the rules that span them, and states invariants over them:

```text
many payments: Payment by String
many refunds:  Refund by String on payments via payment

[PS-20] When IssueRefund(id, p, amount) occurs, if p in payments and not (id in refunds)
        and amount <= payments[p].captured - payments[p].refunded,
        the system shall create refunds[id] on p and step it with Issue(p, amount)
        and step payments[p] with Refunded(amount).

[PS-92] Every p in payments shall have sum(r in refunds on p, r.amount) <= p.captured.
```

`orthos lint refunds.system` proves each invariant **for any number of payments and refunds**, or shows a path with one member that breaks it. Six shape conditions make the proof on one member sound for all of them; each violation is a `system-shape` finding naming the condition. See [System files](docs/site/src/reference/spec-language.md#system-files-system) and the [refunds example](examples/refunds/refunds.system). Run `orthos gen <file.system> --target ts` to generate the atomic TypeScript system router.

---

## Using Orthos with AI Coding Agents

Coding agents are fast at writing glue code, but left unchecked they silently drift from requirements — or weaken a rule just to make a linter error go away. Orthos turns the spec into a strict contract between humans and agents:

1. **Draft & lint:** The agent writes or edits `.orthos` and runs `orthos lint` until every check is clean.
2. **Human review:** Run `orthos doc --as review spec.orthos -o review.md` to generate a PR-ready summary with concrete examples for every rule, a state × event table, and a Mermaid diagram.
3. **Lock critical rules:** A human locks approved rules with `orthos lock spec.orthos --all-safety`. In CI, `orthos lock --check spec.orthos --base origin/main` compares against the lock file on the target branch so an agent cannot delete, weaken, or bypass locked rules.
4. **Generate & implement:** `orthos gen` outputs the locked pure core; the agent only writes the I/O shell around it.

### MCP server & Claude Code skill

Register Orthos as a [Model Context Protocol](https://modelcontextprotocol.io) stdio server:

```bash
claude mcp add orthos -- orthos mcp
```

`orthos mcp` exposes 14 tools: `orthos_lint`, `orthos_review`, `orthos_diff`, `orthos_equiv`, `orthos_refine`, `orthos_simplify`, `orthos_mutate`, `orthos_report`, `orthos_questions`, `orthos_check_locks`, `orthos_migrate_check`, `orthos_gen`, `orthos_verify`, and `orthos_explain`.

To teach Claude Code the spec-first workflow and `.orthos` cheat sheet, install the bundled skill from [`editors/claude/skills/orthos/SKILL.md`](editors/claude/skills/orthos/SKILL.md):

```bash
mkdir -p ~/.claude/skills && cp -r editors/claude/skills/orthos ~/.claude/skills/
```

---

## CLI Quick Reference

| Command | Description |
| --- | --- |
| `orthos lint <spec.orthos\|file.system> [--format text\|json] [--depth N] [--emit-scenarios FILE] [--require-proof] [--proof-timeout S] [--proof-budget S]` | Check rules, search event sequences up to `--depth` (default 8), and prove safety rules and resource obligations; `--emit-scenarios` captures counterexamples as regression scenarios; for a `.system` file, prove its cross-entity invariants for any number of members. |
| `orthos gen <spec.orthos\|ir.json> [--target ts\|ts-sim\|ts-test\|ocaml\|ocaml-test\|rust\|rust-test] [-o FILE\|--out-dir DIR] [--with-tests] [--check] [--validate] [--migration FILE.migrate]... [--ts-number] [--ts-camel-case] [--format text\|json]` | Generate a pure core (default `ts`), optional property tests (`ts`, `rust`, `ocaml`), simulator, and embedded version migrations. `--check` fails if the committed file is stale or hand-edited; `--validate` proves with Z3 that the generated `step` matches the spec (translation validation) before writing. `--ts-camel-case` emits idiomatic `lowerCamelCase` properties while keeping the spec's names on the wire. |
| `orthos export --to certificates <spec.orthos> -o DIR [--proof-format smt2\|lean\|both] [--check-with SOLVER] [--allow-unchecked] [--format text\|json]` | Export each proved safety rule as standalone SMT-LIB2 obligations (checked with `z3` by default) and/or a self-contained Lean 4 proof module, with a `certificate.json` manifest. |
| `orthos doc --as assurance <spec.orthos> [--format md\|json] [--no-validate] [-o FILE]` | Generate an assurance report (`ASSUR-01`) showing the exact evidence level per rule and pure function (proved, translation-validated, model-checked, tested). |
| `orthos diff --require refines <old.orthos> <new.orthos> [--no-stutter] [--format text\|json]` | Prove one-way step-wise refinement (`PROOF-02`) between an abstract spec and a concrete spec, or produce a concrete counterexample witness. |
| `orthos test <spec.orthos> <file.scenarios> [--format text\|json]` | Run spec-level Given/When/Then scenarios (`BEH-03`) against a spec's transition semantics. |
| `orthos harden --only mutants <spec.orthos> [--scenarios FILE [--capture]] [--max-mutants N] [--strict] [--format text\|json]` | Run spec mutation testing (`BEH-07`): each mutant lint and scenarios miss comes with the path where it behaves differently, as a question; `--capture` pins the spec's answer as scenarios. |
| `orthos harden --only simplify <spec.orthos> [--apply-safe] [--bump] [--format text\|json]` | Propose and optionally apply proved bisimilar simplifications (`SIMPLIFY-01` §4–§7): redundant guard conjuncts, state grouping, rule merging, and indistinguishable-state proposals. |
| `orthos harden <spec.orthos> [--max-mutants N] [--scenarios FILE] [--format text\|json]` | The hardening worklist (`ADV-01`): the unstated guarantees to add as rules, each with the surviving mutants it kills, the score once they are added, the survivors no rule kills, the surprising answers and the proved simplifications. |
| `orthos verify [spec.orthos] [--migration FILE.migrate] [--trace FILE \| --batch DIR_OR_JSONL] [--max-wait [STATE:]MS]... [--now-ms MS] [--format text\|json]` | Replay an ITF JSON trace or JSONL production audit log (single or `--batch`), checking full outcome/rule/target/command conformance (`TRACE-02`, `RUN-02`) and real-clock waiting-state deadlines (`RUN-04`). |
| `orthos verify --follow <spec.orthos> [--input FILE] [--max-wait [STATE:]MS]... [--format text\|json]` | Out-of-band shadow streaming monitor (`RUN-03`): consume a JSONL event stream line-by-line, track per-entity shadow state, and alert immediately on divergence or deadline breaches. |
| `orthos export <spec.orthos> --to openapi\|asyncapi\|client-ts [-o FILE]` | Publish a behavioral contract (`STD-01`) in OpenAPI 3.1 or AsyncAPI 3.0 JSON with `x-orthos` metadata (the events each state may accept, and whether each at-least-once event's duplicate is proved harmless), or as a TypeScript client module with the same per-state table (`mayAccept`), so a UI offers only actions the backend may accept. |
| `orthos mine <trace.jsonl> [--domain NAME] [-o FILE.orthos]` | Mine a draft, lint-ready `.orthos` specification from production JSONL event logs (`MINE-01`). |
| `orthos mine --against <spec.orthos> <trace.jsonl> [--format text\|json]` | Compare a production log with a spec (`FIND-04`): what production did that the spec forbids (with counts and entity IDs; exit 1), and the rules, states, commands and events the spec allows that the log never exercised. |
| `orthos policy check --policy <policy.orthos> <spec.orthos> [--format text\|json]` | Verify a product spec against a reusable compliance policy pack in `policies/` (`STD-02`) via lint, `@pii` label-flow checks, and refinement. |
| `orthos doc --as review <spec.orthos> [--migration FILE.migrate] [--questions] [-o review.md] [--format md\|json] [--depth N] [--proof-timeout S] [--proof-budget S]` | Generate a human review doc: findings, evidence, concrete examples, state × event table, and Mermaid diagram (`--questions` adds the questions and unstated guarantees). |
| `orthos harden --only questions <spec.orthos> [--all] [--after STATE]... [--accept KEY]... [--answers FILE] [--log LOG.jsonl] [--format text\|json] [--depth N] [--proof-timeout S] [--proof-budget S]` | Ask yes/no questions about what the spec allows (after a terminal state, twice, re-entry, reachability, monotonicity, and the saga, lease and recurring patterns it recognises), each answered with a shortest path or a proof, the surprising first, with the rule that would forbid it; then the unstated guarantees, proved facts no rule states (sums such as `refunded + remaining == captured` among them), as invariants to paste, and the temporal ones (`After Closed, the system shall never emit PayBack.`). `--accept` records an intended answer in `<spec>.questions.json`; `--log` adds the facts a production log shows as candidates, shown only when proved. |
| `orthos diff --require equivalent <old.orthos> <new.orthos> [--map FILE.equiv] [--format text\|json]` | Spec equivalence: prove a refactored spec behaves the same as the old one (same declarations, `create`/`restore` acceptance, step outcomes, reasons, commands and next states, no new crash), resting on the old spec's inductive invariants, or show a witness where they differ; exits `1` if not equivalent. |
| `orthos diff <old.orthos> <new.orthos> [--emit-migration FILE] [--migration FILE] [-o diff.md] [--format md\|json] [--allow-weakening] [--depth N] [--proof-timeout S] [--proof-budget S]` | Compare two spec versions by behavior with concrete examples; exits `1` if any safety rule is weakened. |
| `orthos lock <spec.orthos> [RULE-ID...] [--all-safety] [--accept-changes] [--lock FILE]` | Human-run. Lock approved rules in `<spec>.lock.json` so they cannot be removed, weakened, or silently changed. |
| `orthos lock --check <spec.orthos> [--lock FILE] [--base REV] [--migration FILE] [--format text\|json] [--depth N]` | Verify a spec against its lock file (use `--base origin/main` in CI); exits `1` on violations. |
| `orthos version freeze <spec.orthos>` | Save a hash-checked snapshot (`versions/<name>@<N>.orthos`) before evolving a deployed spec. |
| `orthos migrate check <file.migrate> [--format text\|json] [--depth N] [--proof-timeout S] [--proof-budget S] [--require-proof]` | Verify a migration between a frozen version and a new spec (totality, invariants, continuation, in-flight replies/events). |
| `orthos doc <spec.orthos> [-o FILE]` | Export a stakeholder Markdown + Mermaid doc (fast, no solver). |
| `orthos doc --as diagram <spec.orthos> [-o FILE]` | Export a self-contained interactive HTML state diagram with pan/zoom and SVG/PNG export. |
| `orthos mcp` | Serve Orthos tools over stdio via MCP for AI coding agents. |
| `orthos lsp` | Serve a language server over stdio: diagnostics, hover, go to definition, symbols and code lens for `.orthos` files. |

`lint`, `check`, `gen`, `verify`, `lock --check`, and `migrate check` support `--format json` for CI and tooling (`gen --format json` requires `-o FILE`).

<details>
<summary>All finding kinds (for JSON reports and <code>orthos_explain</code>)</summary>

**Kinds:** loading (`syntax-error`, `import-not-found`, `invalid-ir`); type checking (`unknown-name`, `unknown-type`, `type-mismatch`, `signature-mismatch`, `invalid-update`, `invalid-initial`, `field-out-of-state`, `missing-state-field`, `label-leak`, `duplicate-declaration`, `duplicate-rule-id`, `missing-reason`, `unused`); Z3 (`no-initial-state`, `contradiction`, `dead-transition`, `forbidden-emit`, `invariant-violation`, `redundant-invariant`, `overlapping-guards`, `coverage-gap`, `unreachable-state`, `deadlock`, `terminal-exit`, `suggested-invariant`, `unhandled-reply`, `ignored-reply`, `missing-timeout`, `unsound-set-status`, `leaked-obligation`, `release-without-acquire`, `non-idempotent`, `effect-before-persist`, `order-dependent`, `temporal-violation`, `stale-reply`, `timer-race`, `correlation-mismatch`, `fn-precondition`, `unrealizable-contract`, `range-violation`, `vacuous-rule`, `counter-decreases`, `vacuous-invariant`, `vacuous-temporal`, `redundant-rule`, `non-inductive-invariant`, `critical-unproved`, `critical-assumes-contract`, `z3-unknown`); spec diff (`unstated-guarantee-lost`); spec equivalence (`equiv-map-invalid`, `equiv-declaration-mismatch`, `equiv-initial-mismatch`, `equiv-restore-mismatch`, `equiv-step-mismatch`, `equiv-unsafe-lookup`, `equiv-unsafe-call`, `equiv-new-arithmetic`); trace replay (`invalid-trace`, `trace-unknown-state`, `trace-not-initial`, `trace-invariant-violation`, `trace-forbidden-emit`, `trace-illegal-transition`, `trace-illegal-migration`, `trace-int-overflow`, `trace-missing-key`, `trace-contract-violation`, `trace-missing-call`, `trace-torn-broadcast`); locked rules (`locked-rule-violation`, `locked-rule-strengthened`, `lock-file-error`); migrations (`migration-version-mismatch`, `migration-missing-field`, `migration-undropped-field`, `migration-resurrects-terminal`, `migration-unmapped-state`, `migration-overlap`, `migration-dead-clause`, `migration-invariant-violation`, `migration-range-violation`, `migration-host-assumption`, `migration-reaches-violation`, `migration-deadlock`, `migration-reply-mismatch`, `migration-unhandled-reply`, `migration-event-mismatch`, `migration-event-changed`); generated code (`generated-missing`, `generated-stale`, `generated-drifted`); system files (`system-shape`, `system-invariant-violation`, `broadcast-unhandled`, `create-not-initial`).

</details>

---

## Documentation

Full documentation lives in [`docs/site/`](docs/site/src/SUMMARY.md) (structured with [Diátaxis](https://diataxis.fr/)). Browse it locally with `mdbook serve docs/site`, or jump straight to a page:

- **Tutorials**
  - [Build Your First Spec](docs/site/src/tutorials/first-spec.md)
  - [Model a Distributed Order Saga](docs/site/src/tutorials/order-saga.md)
- **How-to Guides**
  - [Read and Fix `orthos lint` Findings](docs/site/src/how-to/lint-and-fix.md)
  - [Generate a Pure Core and Wire Your App Shell](docs/site/src/how-to/generate-and-integrate.md)
  - [Verify Your Running App Against a Spec](docs/site/src/how-to/verify-traces.md)
  - [Review Specs, Diffs, and Locked Rules](docs/site/src/how-to/review-and-diff.md)
  - [Safely Evolve a Spec in Production](docs/site/src/how-to/evolve-and-migrate.md)
  - [Use Orthos with AI Coding Agents](docs/site/src/how-to/ai-agents.md)
- **Reference**
  - [CLI Reference](docs/site/src/reference/cli.md)
  - [Spec Language (`.orthos`)](docs/site/src/reference/spec-language.md)
  - [Checks, Findings, and Evidence](docs/site/src/reference/checks.md)
  - [Generated Code Reference](docs/site/src/reference/generated-code.md)
- **Explanation**
  - [Why a Pure Core and an I/O Shell?](docs/site/src/explanation/pure-core-shell.md)
  - [The Spec as Your Review Surface](docs/site/src/explanation/spec-as-review-surface.md)
  - [How Orthos Verifies Your Spec](docs/site/src/explanation/how-verification-works.md)
  - [Catching Distributed Bugs at Design Time](docs/site/src/explanation/distributed-guarantees.md)

---

## Building & Editor Support

```bash
dune build          # builds _build/default/bin/main.exe
dune test           # runs the full test suite
```

Syntax highlighting and a VS Code extension for `.orthos` files live in [`editors/`](editors/README.md).

### Editor support (`orthos lsp`)

`orthos lsp` is a language server over stdio, so any LSP client can use it. It runs the lint pipeline in-process on the text of the open document and gives you:

- **Diagnostics** on open, change (after a short idle period) and save: every finding, with severity (`error`, `warning`, `note` as information), the finding kind as the code, the rule IDs in the message, and the witness or counterexample path as text in the message. Findings are anchored to their line; related information points at each rule the finding names.
- **Hover** on a rule ID (rule text and evidence level: proved, bounded or violated), on a state, event, command, field, enum, named `type`, `define`, `pure fn`, `const` or `config` name (its declaration), on a qualified name of an imported file (`compat::fits`, `Shipment::InTransit`: its declaration there), and on a finding kind (what it means and how it is usually fixed).
- **Go to definition** for states, events, commands, fields, enums and their values (`Slot::A`), named types, `define` predicates, pure functions, constants, configuration values, qualified names of imported files (into that file) and rule IDs.
- **Document symbols** (outline) and a **code lens** above each safety rule showing its evidence (`proved`, `bounded`, `violated`).

In VS Code, link `editors/vscode` into your extensions directory, run `npm install` there once (it fetches `vscode-languageclient`), and set `orthos.path` if `orthos` is not on your `PATH`. See [`editors/README.md`](editors/README.md) and the [editor support guide](docs/site/src/how-to/editor-support.md). Working example specs (escrow, order saga, shipment migrations, refunds, and more) are in [`examples/`](examples/).

## License

MIT. See [`LICENSE`](LICENSE).
