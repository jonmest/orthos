# Use Orthos with AI Coding Agents

AI coding agents are great at drafting specs and writing I/O glue, but left unchecked they can silently drop edge cases, invent inconsistent state transitions, or weaken rules to make errors go away.

Orthos is designed for a tight **agent + human** workflow:

1. **Agent drafts or edits** the `.orthos` spec.
2. **Orthos checks it deterministically** (`orthos lint` / `orthos lock --check`) and returns concrete witnesses for any bug.
3. **Human reviews intent** using `orthos doc --as review` and `orthos diff` — and locks critical rules with `orthos lock`.
4. **Orthos generates the pure core** (`orthos gen`).
5. **Agent implements only the I/O shell** around the generated core and verifies traces with `orthos verify`.

---

## Option 1: Connect via MCP (`orthos mcp`)

Orthos includes a built-in [Model Context Protocol](https://modelcontextprotocol.io) server over stdio (JSON-RPC 2.0).

Register it with Claude Code:

```bash
claude mcp add orthos -- orthos mcp
```

Any other MCP client can run `orthos mcp` as a stdio server. It exposes these tools (and `orthos_migrate_check`, see the migration guide):

| MCP tool | What the agent uses it for |
| --- | --- |
| `orthos_lint` | Check a spec after every edit. Returns the JSON lint report and a short text summary. Supports `depth` and `timeout_seconds`. |
| `orthos_review` | Produce the Markdown review document for human sign-off. |
| `orthos_diff` | Compare old and new spec versions (`old_spec_path`/`old_spec_source` and `new_spec_path`/`new_spec_source`). Flags weakened safety rules. |
| `orthos_equiv` | Prove a hand refactor changes no behaviour (spec equivalence: `old_spec_*`, `new_spec_*`, optional `map_path`), or show the state and event where the two specs differ. |
| `orthos_questions` | Ask yes/no questions about what the spec allows, each answered with a path or a proof and a suggested rule; list unstated guarantees. Show the answers to the human; `accept` records only what they confirm. |
| `orthos_check_locks` | Verify the spec against its `.lock.json` file (`spec_path`, optional `lock_path` and `base`). |
| `orthos_gen` | Generate the core into `out_dir` from a clean spec (`target`, `with_tests`). |
| `orthos_verify` | Replay an ITF trace (`trace_path`) against the spec. |
| `orthos_explain` | Look up what a finding `kind` means and how to fix it — including what the agent must *not* do to silence it. |

Most tools accept either `spec_path` (required when the spec uses `import`) or inline `spec_source` (for unsaved drafts). `timeout_seconds` defaults to `120`.

> Notice that `orthos lock` is intentionally **not** an MCP tool. Locking and `--accept-changes` are human-only actions.

---

## Option 2: Use the CLI with `--format json`

If your agent runs shell commands directly instead of MCP, pass `--format json` to `lint`, `check`, `gen`, `verify`, `lock --check`, `doc --as review`, `diff`, or `migrate check`:

```bash
orthos lint order_saga.orthos --format json
orthos lock --check order_saga.orthos --format json
orthos gen order_saga.orthos --target ts -o src/generated/order_saga.ts --format json
orthos verify order_saga.orthos --trace traces/run.itf.json --format json
```

In JSON mode:

- Exactly one JSON document is printed to **stdout** and nothing to stderr.
- `ok` is `true` if and only if the exit code is `0`.
- Every finding includes `severity`, `kind`, `rules`, `file`, `line`, `message`, `witness`, and `counterexample` (when reached).
- `gen --format json` requires `-o FILE` so generated code does not mix with the JSON report on stdout.

---

## Install the Claude Code skill

The repository includes a ready-to-use skill at `editors/claude/skills/orthos/SKILL.md` that teaches agents the Orthos workflow, language syntax, and safety rules (never weaken invariants, never edit `.lock.json`).

Install it globally or for a single project:

```bash
# All projects
mkdir -p ~/.claude/skills && cp -r editors/claude/skills/orthos ~/.claude/skills/

# Current project only
mkdir -p .claude/skills && cp -r /path/to/orthos/editors/claude/skills/orthos .claude/skills/
```

---

## Guardrails to put in CI

1. **Lock your safety rules:** Run `orthos lock spec.orthos --all-safety` as a human and protect `*.lock.json` in `CODEOWNERS`.
2. **Gate PRs with `--base`:** Run `orthos lock --check spec.orthos --base origin/main` in CI so an agent cannot modify the lock file to pass its own PR.
3. **Prevent manual edits to generated code:** Regenerate the core in CI (`orthos gen ...`) and assert `git diff --exit-code` on generated files.
