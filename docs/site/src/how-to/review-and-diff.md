# Review Specs, Diffs, and Locked Rules

Orthos gives you three commands for reviewing intent and preventing accidental regressions:

- `orthos doc --as review` — generates a PR-ready review document with concrete examples and a state × event matrix.
- `orthos diff` — compares two versions of a spec by *behavior* (not just text lines) and flags weakened safety rules.
- `orthos lock` and `orthos lock --check` — locks approved rules so neither a refactor nor an AI agent can silently weaken or change them.

---

## Generate a review document for a pull request

Run:

```bash
orthos doc --as review escrow.orthos -o escrow.review.md
```

Paste `escrow.review.md` into your PR description or commit it alongside the spec. It includes:

1. **Evidence header** — how many rules are verified consistent, how many safety rules and resource obligations are proved for all reachable states, and any errors or warnings.
2. **Findings** — any lint errors or warnings with witnesses (notes are folded into a `<details>` block).
3. **Every rule with a concrete example** — under each transition rule, a concrete example state and event that fires it, plus whether each safety rule is proved or bounded. Locked rules are marked with 🔒.
4. **State × event table** — every state as a row, every event as a column, showing which rules handle each cell (and marking gaps with ⚠).
5. **Lifecycle diagram** — a Mermaid state diagram.

For structured data instead of Markdown, pass `--format json`.

> Need a quick stakeholder doc without running the solver? Use `orthos doc escrow.orthos -o escrow.md`, or an interactive browser diagram with `orthos doc --as diagram escrow.orthos -o escrow.html`.

---

## Compare two versions of a spec with `orthos diff`

A git diff shows which lines changed, not what the system now allows or forbids. Run `orthos diff` instead:

```bash
orthos diff old/escrow.orthos new/escrow.orthos -o diff.md
```

`orthos diff` compares both specs semantically and gives a concrete witness for every behavioral difference:

- **Safety:** rules that were *weakened* (the new spec allows a state or emission the old spec forbade), *strengthened*, or *restated* (rewritten with identical meaning).
- **Evidence:** safety rules whose proof level changed (e.g., `proved` → `violated`).
- **Interface:** added, removed, or changed states, events, commands, fields, enums, terminal states, or initial conditions.
- **Rules:** guards that became *wider* (with a newly admitted input), *narrower* (with a newly excluded input), or *different*, plus target/update/command changes.
- **Behaviour by state and event:** every `(state, event)` cell where an input is now handled differently.
- **Reachability:** states newly reachable or no longer reachable within `--depth`.

### Gating CI on safety weakening

`orthos diff` exits with status **1** whenever a change weakens a safety rule (and **2** if a spec fails to parse or type-check). Once a human has reviewed and accepted an intentional weakening, pass `--allow-weakening`:

```bash
orthos diff old/escrow.orthos new/escrow.orthos --allow-weakening
```

---

## Lock critical rules for human sign-off

Locking prevents anyone — especially an automated coding agent trying to make lint findings disappear — from silently deleting, weakening, or altering approved rules.

### 1. Create or update a lock file (human-run)

```bash
# Lock every invariant and forbidden-emission rule
orthos lock escrow.orthos --all-safety

# Also lock specific transition rules (adds to existing locks)
orthos lock escrow.orthos ESC-11 ESC-13
```

This writes `escrow.lock.json` next to `escrow.orthos` containing the locked rule IDs, their text, and a snapshot of the spec. Commit `escrow.lock.json` and protect it in `CODEOWNERS`:

```text
*.lock.json  @your-org/spec-owners
```

### 2. Verify locks locally and in CI

```bash
orthos lock --check escrow.orthos
```

`lock --check` compares the current spec against the lock's snapshot **by meaning, not text**:

- Rewriting a locked rule with identical behavior passes.
- Strengthening a locked safety rule passes (with a `locked-rule-strengthened` note).
- Removing a locked rule, weakening a locked safety rule, or changing a locked transition rule's guard/outcome/updates/commands fails with exit code **1** (`locked-rule-violation`) and a concrete witness.

In CI, pass `--base` pointing at the target branch (e.g., `origin/main`) so that a PR cannot bypass the check by editing `escrow.lock.json` in the same branch:

```yaml
- name: Check locked spec rules
  run: orthos lock --check specs/escrow.orthos --base origin/${{ github.base_ref }}
```

### 3. Intentionally update a locked rule

`orthos lock` refuses to overwrite a lock file while any locked rule is violated. After a human reviews and approves a change to a locked rule, run:

```bash
orthos lock escrow.orthos --accept-changes
```

Commit the updated `.lock.json` file.
