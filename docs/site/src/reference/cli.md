# CLI Reference

Complete command and flag reference for `orthos`.

## Shared options

Several commands share these options:

| Flag | Default | Meaning |
| --- | --- | --- |
| `--format text\|json` | `text` | `text` writes findings/status to stderr; `json` writes a single JSON report to stdout. |
| `--format md\|json` | `md` | Used by `doc --as review`, `doc --as assurance` and `diff` to output Markdown or structured JSON. |
| `-o FILE`, `--out FILE` | stdout | Write generated output to `FILE` instead of stdout. |
| `--depth N` | `8` | Maximum path length searched from valid initial states (`0` disables path search). |
| `--proof-timeout SECONDS` | `3` | Time limit per safety rule/obligation for full-reachability proofs (`0` disables them). |
| `--proof-budget SECONDS` | `10` | Total time budget across all safety rules/obligations for full-reachability proofs. |

---

## `orthos lint`

Parse an `.orthos` spec, check consistency, search paths up to `--depth`, and prove safety rules and resource obligations. Given a definitions file (a file with only a `definitions { ... }` block), lint type-checks its constants and predicates. Given a [system file](spec-language.md#system-files-system) (`.system`), lint type-checks it and its member specs, checks the shape conditions, and proves each system invariant for any number of members or shows a path that breaks it, with one member (two for an invariant of two members, `c + 1` for a cap `count(...) <= c`). The other spec commands refuse a system file and say which commands take one.

```bash
orthos lint <SPEC.orthos|SYSTEM.system> [--format text|json] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS] [--require-proof]
```

**Exit codes:** `0` if no errors (warnings and notes allowed); `1` on spec errors; `2` if the solver returned only `z3-unknown`.

Add `--require-proof` to make a safety rule that is only bounded (model-checked to a depth, or one step from valid states) an error instead of a note: the run succeeds only when every rule is proved for all reachable states. Use it in CI so a proof cannot quietly regress to a weaker result when the solver is capped.

---

## `orthos gen`

Compile a verified `.orthos` spec into a dependency-free pure core.

```bash
orthos gen <SPEC.orthos> [--target LANG] [-o FILE] [--with-tests] [--format text|json]
```

| Flag | Default | Meaning |
| --- | --- | --- |
| `--target LANG` | `ts` | Output target: `ts`, `ts-sim`, `ts-test`, `ocaml`, or `rust`. |
| `-o FILE`, `--out FILE` | stdout | Output file path. Required when `--format json` is used. |
| `--with-tests` | off | With `--target ts -o <file.ts>`, also emits `<file>.prop.test.ts`. |
| `--out-dir DIR` | — | With `--target ts`, emit a modular `types.ts`, `core.ts`, `codec.ts`, and `index.ts` instead of one file. |
| `--ts-number` | off | Compile `Int` to a safe-integer `number` instead of `bigint` (weakens exact integers past 2^53 - 1). |
| `--ts-camel-case` | off | Name TS fields and parameters in `lowerCamelCase`; the persisted wire format keeps the spec's names. |
| `--format text\|json` | `text` | Report format. |

**Exit codes:** `0` on success; `1` on lint errors, invalid IR, or invalid arguments.

---

## `orthos verify`

Replay an execution trace in ITF JSON format (`.itf.json`) against an `.orthos` spec.

```bash
orthos verify <SPEC.orthos> --trace <TRACE.itf.json> [--format text|json]
```

| Flag | Required | Meaning |
| --- | --- | --- |
| `--trace TRACE.itf.json` | yes | Path to the ITF JSON execution trace. |
| `--format text\|json` | no | Report format (default `text`). |

**Exit codes:** `0` if every state and transition matches the spec; `1` on any trace violation or load error.

On a system file, `orthos verify <SYSTEM.system> --trace <TRACE.json>` replays a system trace: its states keyed by component and member, and the event before each (see [Verify traces](../how-to/verify-traces.md#system-traces)). Every member the trace records is checked as an instance of its own: each step against the system rules, as the generated system `step` runs them, and each state against the invariants of one member and of two, and the parent links. A step that leaves unchanged a member a `step every` changes is `trace-torn-broadcast`.

---

## `orthos doc --as review`

Generate a review document containing findings, proof evidence, concrete examples for every rule, a state × event table, and a Mermaid lifecycle diagram.

```bash
orthos doc --as review <SPEC.orthos|SYSTEM.system> [--questions] [--format md|json] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS] [-o FILE]
```

`--questions` adds the sections "Questions for the author" and "Unstated guarantees", as `orthos harden --only questions` shows them.

Given a system file, the review lists:
- the components, with their specs, instances, parents and own events;
- the findings, those of member specs marked with their file;
- each system invariant, with its evidence (`proved for any number of remotes`), and the parent links lint derives;
- the rules, by event;
- an event × component table of what each event creates or steps.

`--questions` and `--migration` apply to member specs; review each member spec for those.

**Exit codes:** `0` if no lint errors; `1` if the spec has errors (the document is still written with the errors listed).

---

## `orthos diff`

Compare two versions of a spec semantically, with a concrete witness for every behavioral difference.

```bash
orthos diff <OLD.orthos> <NEW.orthos> [--format md|json] [--allow-weakening] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS] [-o FILE]
orthos diff --require equivalent <OLD.orthos> <NEW.orthos> [--map FILE.equiv] [--format text|json]
orthos diff --require refines <OLD.orthos> <NEW.orthos> [--no-stutter] [--format text|json]
```

Without `--require`, `diff` describes every behavioural difference. With it, `diff` checks one relation and answers yes or no, with a witness when no: `equivalent` (below) or `refines` (one-way step-wise refinement, `PROOF-02`: the initial states, the invariants and every transition of NEW simulated by OLD, with stuttering unless `--no-stutter`). A flag of the other mode is refused: `--allow-weakening`, `--migration`, `--emit-migration`, `-o`, the proof flags and `--format md` belong to the plain diff; `--map` to `equivalent`; `--no-stutter` to `refines`.

| Flag | Default | Meaning |
| --- | --- | --- |
| `--allow-weakening` | off | Exit `0` even when the change weakens a safety rule. |

**Exit codes:** `0` if no safety rule is weakened (or `--allow-weakening` is set); `1` if a safety rule is weakened; `2` if either spec fails to parse or type-check.

Given two system files (`orthos diff OLD.system NEW.system`), the diff lists:
- the components, events, rules and invariants added, removed or changed;
- each member spec whose behaviour changed (diff its two versions for how);
- each old invariant settled on the new system.

An old invariant is weakened when it held before (proved, or model-checked) and the new system either reaches a state that breaks it, shown with the path, or can no longer state it. Weakening exits `1`, as for specs. `--migration` and `--emit-migration` apply to member specs.

---

## `orthos diff --require equivalent`

Prove that two specs are equivalent (spec equivalence): their generated cores accept the same configuration values, `create` and `restore` accept the same records, and every event in every state the old core can hold gives the same result (outcome, reject or ignore reason, commands in order with their arguments, next state). The new spec may also not crash where the old one did not: no Map lookup whose key may be missing, no new Int arithmetic. Use it to certify a hand refactor. This is not translation validation (`orthos gen --validate`), which checks generated code against its spec.

```bash
orthos diff --require equivalent <OLD.orthos> <NEW.orthos> [--map FILE.equiv] [--format text|json]
```

| Flag | Default | Meaning |
| --- | --- | --- |
| `--map FILE` | identity | The equivalence map, for renamed or merged states (below). |

Pure functions must be declared alike in both specs, contracts included; a call is then the same value in both, and the proof holds for every implementation that meets the contracts. A new call whose `requires` may fail where the old spec made none is refused (`equiv-unsafe-call`).

The proof covers the states the old core can hold: those that satisfy the field types and the old spec's inductive invariants (`orthos lint` warns, with `non-inductive-invariant`, about the others). The verdict names the invariants it rests on and the ones it leaves out.

An equivalence map uses the clauses of a migration file: `[ID] Old -> New.` with optional `where` guards and `and set` values; `host` values are not allowed, and the same spec version on both sides is fine. A state the map does not mention maps to itself. When several old states merge into one new state, a `reverse` clause must say which old state the new one stands for:

```
equivalence Toggle

[EQ-01] Off -> On.
[EQ-02] reverse On -> On.
```

Each finding has a rule ID, a location and a witness: the state, the event and its params, and the two results. With `--format json` the report adds `equivalent`, `checked` (false when declaration or map errors stopped the semantic checks), `basis` and `excluded`.

**Exit codes:** `0` if the specs are equivalent; `1` if not (or Z3 gave up); `2` if a spec or the map cannot be loaded.

---

## `orthos harden`

`harden` shows how well a spec is pinned down. Without `--only` it prints the hardening worklist (below, under Additional commands). `--only questions`, `--only mutants` and `--only simplify` run one of its parts, with that part's own flags; a flag of another part is refused. `--max-mutants` and `--scenarios` belong to the worklist and to `mutants`; `--depth` to everything but `simplify`.

### `orthos harden --only questions`

Ask yes/no questions about what the spec allows without saying so, answer each with a shortest path or a proof, and list the unstated guarantees: facts proved in every reachable state that no rule states, as invariants ready to paste (bounds, relations between number fields, sums such as `refunded + remaining == captured`, and values in a state). Then the unstated temporal guarantees: what the answers prove never happens after a terminal or `--after` state, or twice, as temporal rules ready to paste, one per state (`After Closed, the system shall never emit PayBack.`).

Besides the questions every spec gets, recognised patterns ask their own (FIND-08). Each pattern's reason names it, and a proved "no" becomes a temporal guarantee like the others. A pattern is a hint for a question, never a finding:

- **saga** (`saga:C:T`): C is an effect (an `irreversible` command, one that `acquires`, or one whose verb is charge, capture, pay, transfer, reserve, lock and the like), and T is a terminal state that sounds like a failure (`Cancelled`, `Refunded`, `Failed`). Once C is emitted, can T be entered with no undoing command (a refund, release or reversal, or another irreversible command) emitted? A command emitted only on the way into a terminal state is not asked about.
- **lease** (`lease:A:R`): A and R are named as an acquire and its release (`ReserveSeat` and `ReleaseSeat`, `Lock` and `Unlock`), and A declares no resource (`acquires r` is `leaked-obligation`'s). Once A is emitted, can the lifecycle end before R?
- **recurring** (`recurring:S:C`): a rule emits C without changing the state (a charge per period), and S is a state that sounds final but is not terminal. After S, can C still be emitted?

A "no" is proved when it can be: by Spacer, or, when Spacer cannot settle it (pure functions, for instance), by lemmas Orthos infers and checks. One left unproved says "not proved" and the depth searched; a larger `--proof-budget` often settles it.

```bash
orthos harden --only questions <SPEC.orthos> [--all] [--after STATE]... [--accept KEY]... [--answers FILE] [--log LOG.jsonl] [--format text|json] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS]
```

| Flag | Default | Meaning |
| --- | --- | --- |
| `--all` | off | Show every question (recorded ones and "no" answers too), every guarantee, and the questions the spec decides. By default: the 10 highest-ranked "yes" answers not recorded, and the 10 most useful guarantees of each kind. |
| `--after STATE` | none | Ask the after-state questions about this state too, as for a terminal state (repeatable). The answers file can list such states under `marked`. |
| `--accept KEY` | none | Record the current answer to the question as intended, in the answers file (repeatable). |
| `--answers FILE` | `<spec>.questions.json` | The answers file. |
| `--log LOG.jsonl` | none | A production log in `verify --batch`'s format. The facts that held in every state its entities went through become guarantee candidates too: bounds at the values seen, and relations and sums between any Int fields of one type that the log never contradicts. They are shown only if the spec proves them, so a log can surface a conservation law (`left + right == total`) that no template finds, and never a fact the spec does not guarantee. |

**Exit codes:** `0`; `1` if the spec fails to load or an argument names no question or state.

---

## `orthos lock`

Human-run command that locks approved rules in a `.lock.json` file (default: `<spec>.lock.json` next to `<SPEC.orthos>`). Adds to any rules already locked.

```bash
orthos lock <SPEC.orthos> [RULE-ID...] [--all-safety] [--accept-changes] [--lock FILE] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS]
```

| Flag | Default | Meaning |
| --- | --- | --- |
| `RULE-ID...` | — | Specific rule IDs to lock (invariants, prohibitions, or transitions). |
| `--all-safety` | off | Lock every invariant and forbidden-emission rule in the spec. |
| `--accept-changes` | off | Rewrite the lock even if currently locked rules were changed or weakened. |
| `--lock FILE` | `<spec>.lock.json` | Custom path for the lock file. |

**Exit codes:** `0` on success; `1` if existing locked rules are violated without `--accept-changes`; `2` on invalid arguments or load errors.

Given a system file (`orthos lock SYSTEM.system [ID...]`), the lock covers system rules and invariants. `--all-safety` locks every system invariant. The lock snapshots every file the system reads: the system file, its member specs and definitions files, and the files they import.

---

## `orthos lock --check`

Verify a spec against its lock file; nothing is written, so agents and CI may run it. `RULE-ID`, `--all-safety` and `--accept-changes` belong to writing a lock and are refused with `--check`; `--base`, `--migration` and `--format` are refused without it.

```bash
orthos lock --check <SPEC.orthos> [--lock FILE] [--base REV] [--format text|json] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS]
```

| Flag | Default | Meaning |
| --- | --- | --- |
| `--lock FILE` | `<spec>.lock.json` | Custom path for the lock file. |
| `--base REV` | working tree | Read the lock file from git revision `REV` (e.g., `origin/main`) instead of the working tree. |

**Exit codes:** `0` if all locked rules are intact; `1` on a `locked-rule-violation`; `2` on a missing/corrupt lock file or load error.

For a system file, each locked invariant is settled, in its locked version, on the system as it is now. So a rewrite or a member spec change that keeps it holding is not a violation. Removing it, reaching a state that breaks it (shown with the path), or making it unstatable is a violation. A locked system rule must stay as written. `--migration` applies to specs.

---

## `orthos version freeze`

Write a hash-checked snapshot of the spec's current version to `versions/<name>@<N>.orthos` next to `<SPEC.orthos>`.

```bash
orthos version freeze <SPEC.orthos>
```

Re-running on an unchanged spec is a no-op. Refuses with exit code `1` if `versions/<name>@<N>.orthos` already exists with a different hash.

---

## `orthos migrate check`

Check a `.migrate` file between a frozen old spec version and a newer spec version.

```bash
orthos migrate check <MIGRATION.migrate> [--system SYSTEM.system] [--format text|json] [--depth N] [--proof-timeout SECONDS] [--proof-budget SECONDS] [--require-proof]
```

| Flag | Default | Meaning |
| --- | --- | --- |
| `--require-proof` | off | Treat bounded (unproved) preservation and continuation checks as errors (for CI). |
| `--system SYSTEM.system` | none | A system file that imports the migration's new version: also check that the migration keeps the system's invariants (of one member, of two, and the parent links) for the members already stored. A violation is a path of the system with the old version, ending in members that migrate to a state breaking the invariant; its finding is located in the system file, and the JSON report lists each invariant's evidence under `system`. |

**Exit codes:** `0` if no error findings; `1` on migration errors; `2` if a file cannot be loaded or parsed.

---

## `orthos export`

`export` writes a spec as an artifact for another tool, chosen with `--to`: `openapi`, `asyncapi` or `client-ts` (a behavioural contract, under Additional commands), or `certificates` (below). `--format`, `--check-with`, `--allow-unchecked`, `--proof-format` and the proof flags belong to `certificates` and are refused with the others.

```bash
orthos export --to certificates <SPEC.orthos> -o DIR [--proof-format smt2|lean|both] [--check-with SOLVER] [--allow-unchecked] [--format text|json]
```

Exports independently checkable SMT-LIB2 and/or Lean 4 proof certificates (initiation, per-branch consecution and safety) and a `certificate.json` manifest for every proved safety rule. Each SMT-LIB2 obligation is checked with `z3` unless `--allow-unchecked`.

---

## `orthos doc`

`doc` writes a document about a spec for one reader, chosen with `--as`: `stakeholder` (the default), `review` (above), `assurance` (below, under Additional commands) or `diagram`. A flag of another document is refused: `--migration` and `--questions` belong to `review`, `--no-validate` to `assurance`, and `--format` and the proof flags to both.

With no `--as`, it exports a stakeholder Markdown document with a Mermaid diagram, rules, and state × event table (runs no solver).

```bash
orthos doc <SPEC.orthos> [-o FILE]
```

---

## `orthos doc --as diagram`

Export a self-contained interactive HTML state-machine diagram with pan, zoom, focus, and SVG/PNG export (runs no solver).

```bash
orthos doc --as diagram <SPEC.orthos> [-o FILE]
```

---

## `orthos mcp`

Serve Orthos as an MCP (Model Context Protocol) server over stdio using JSON-RPC 2.0. Exposes `orthos_lint`, `orthos_review`, `orthos_diff`, `orthos_equiv`, `orthos_refine`, `orthos_simplify`, `orthos_mutate`, `orthos_report`, `orthos_questions`, `orthos_check_locks`, `orthos_migrate_check`, `orthos_gen`, `orthos_verify`, and `orthos_explain`.

```bash
orthos mcp
```

---

## `orthos lsp`

Serve the Orthos language server over stdio (LSP, `Content-Length` framing), providing diagnostics, hover, go-to-definition, document symbols, code lenses, and `SIMPLIFY-01` quick-fix code actions. Editors start it themselves; see [Editor Support](../how-to/editor-support.md).

```bash
orthos lsp
```

It reads LSP messages on standard input and writes them on standard output, so nothing else may print there. It exits with status `0` after `shutdown` and `exit`, and `1` if `exit` arrives without `shutdown` or the input ends first.

---

## Additional Verification, Runtime, and Composition Commands

- **`orthos doc --as assurance <SPEC.orthos> [--format md|json] [--no-validate] [-o FILE]`** — Assurance report (`ASSUR-01`) showing evidence per rule and pure function.
- **`orthos test <SPEC.orthos> <FILE.scenarios> [--format text|json]`** — Execute spec-level Given/When/Then scenarios (`BEH-03`).
- **`orthos harden --only mutants <SPEC.orthos> [--scenarios FILE [--capture]] [--max-mutants N] [--strict] [--format text|json]`** — Spec mutation testing (`BEH-07`): single-edit mutants of the event rules (a guard conjunct dropped or a comparison flipped, another target, an update dropped or off by one, a command dropped, a reject for an ignore or the other way, a rule dropped or tried before the previous rule for its event), spread over the rules up to `--max`, killed by a lint error or a failing scenario. A mutant nothing kills is a property you have not stated, shown as a question (FIND-01): the shortest path on which it behaves differently, with what the spec and the mutant each do at the last step (state, commands, outcome). If the spec is right, `--capture` appends to the `--scenarios` file (created if missing) a scenario per survivor that pins the spec's step, which kills it from then on; delete those whose mutant is right and change the rule instead. A mutant no path of the depth tells apart from the spec is `equivalent` (for example a guard conjunct the state already implies) and does not count against the kill rate.
- **`orthos harden --only simplify <SPEC.orthos> [--apply-safe] [--bump] [--format text|json]`** — Proved bisimilar spec simplification (`SIMPLIFY-01` §4–§7).
- **`orthos harden <SPEC.orthos> [--max-mutants N] [--scenarios FILE] [--format text|json]`** — The hardening worklist (`ADV-01`), ordered by what each item settles:
  - **Rules to add**: unstated guarantees and temporal guarantees (true of the spec, stated by no rule), each listed with the surviving mutants it kills. A kill is concrete: the mutant's run of the survivor's path breaks the rule. Only suggestions that kill something are listed; `orthos harden --only questions --all` shows the rest.
  - **The score after**: the mutation score once every suggested rule is added, the point that adding them and rerunning `harden --only mutants` would reach.
  - **Survivors no rule kills**: each shown as what the spec does and what the mutant does. Pin the spec's step with `orthos harden --only mutants --capture`, or change the rule.
  - **Surprising answers and simplifications**: the questions answered "yes" that no recorded answer settles (answers come from the spec's answers file, as for `orthos harden --only questions`), and the proved simplifications.
- **`orthos verify <SPEC.orthos> --batch <DIR_OR_JSONL> [--max-wait [STATE:]MS]... [--now-ms MS]`** — Batch JSONL/ITF verification (`TRACE-02`, `RUN-02`) with real-clock waiting-state deadlines (`RUN-04`).
- **`orthos verify --follow <SPEC.orthos> [--input FILE] [--max-wait [STATE:]MS]... [--format text|json]`** — Out-of-band shadow streaming monitor (`RUN-03`).
- **`orthos export <SPEC.orthos> --to openapi|asyncapi|client-ts [-o FILE]`** — Behavioral contract export with `x-orthos` extensions (`STD-01`): `actions` lists, per state, the events some rule may accept there and those rules; each at-least-once event says whether lint `proved`, `violated` or left `unsettled` that a duplicate delivery changes nothing (DIST-01). `client-ts` writes a standalone TypeScript module with the states, the events, `possibleEvents` per state and `mayAccept(status, event)`: an event it leaves out is always rejected or unhandled in that state, so a UI can hide it; data and params still decide at runtime.
- **`orthos mine <TRACE.jsonl> [--domain NAME] [-o FILE.orthos]`** — Mine a draft `.orthos` spec from JSONL event logs (`MINE-01`).
- **`orthos mine --against <SPEC.orthos> <TRACE.jsonl> [--format text|json]`** — Compare a production log with a spec (`FIND-04`). The log is `verify --batch`'s format, and each entity is replayed from its first record. It reports two lists:
  - **What production did that the spec forbids**: a recorded outcome, rule, target state or command list that the spec's replay does not produce, and recorded field values (an `after` object) that break an invariant. Each is grouped, with its count and the first entity IDs. Each is a bug, or a wrong spec. Exits 1 when there are any.
  - **What the spec allows that the log never exercised**: transition rules that never fired, and states, commands and events never seen. Each is a question: should it be forbidden? Reject and ignore rules the log never needed are listed apart.
- **`orthos policy check --policy <POLICY.orthos> <SPEC.orthos> [--format text|json]`** — Verify a product spec against a compliance policy pack (`STD-02`).
