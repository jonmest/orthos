# Verification Engine (`lib/smt` & `lib/lint`)

Orthos's verification stack is split into two layers:
- **`lib/smt`** provides the reusable Z3 transition-system substrate (encoding states, steps, bounded search, Spacer proofs, and model minimization).
- **`lib/lint`** implements each individual check on top of `lib/smt` and orchestrates them in `Lint.Z3_check.lint`.

## Layer 1: Shared Z3 substrate (`lib/smt`)

### `Symbolic` (`lib/smt/symbolic.ml`)
`Symbolic.t` owns a `Z3.context` and maps an elaborated `Ast.spec` (plus its imported specs) to Z3 sorts and terms:

- **States** (`TState`) are encoded as bounded integers `0 <= s < |states|` with domain axioms.
- **Enums** (`TEnum`) are Z3 algebraic datatypes (`Z3.Datatype`).
- **Total enum maps** (`TMap (TEnum e, v)`) are **scalarized** into one scalar Z3 term per enum value (`field[Value]`). This avoids Z3 array-theory axiom blowup during bounded model checking.
- **Partial maps** (`TMap (k, v)`) carry a value array plus a boolean presence array (`field__keys`) — and for sub-machine maps (`Map<K, Sub>`), a child status array (`field__status`). Map equality checks `keys_l = keys_r` and pointwise value agreement on present keys.
- **Sets** (`TSet t`) are boolean arrays `Array<t, Bool>`.
- **Pure functions** (`pure fn`) are encoded as uninterpreted Z3 functions constrained by their `requires => ensures` contract axioms.
- **Ghost state (opt-in flags on `Symbolic.create`)**:
  - `~obligations:true`: adds an integer counter per resource tracking held units.
  - `~temporal:true`: adds a boolean monitor variable per temporal pattern rule.
  - `~correlation:true`: adds attempt-tracking terms for `correlated by` commands.
  Ghost state is invisible to codegen and to checks that don't enable it.
- **Two-spec vocabularies (`Symbolic.create_pair`)**: puts two spec versions (`old`, `new`) into **one Z3 context**. Fields, event params, and enums with the same name and type share the same Z3 symbol; anything differing gets an `old.` or `new.` prefix. Both `lib/diff` and `lib/migrate` build on `create_pair`.

### `Transition_system` (`lib/smt/transition_system.ml`)
Encodes a spec's `init(s)` and `trans(s, step, s')` with the **exact semantics** of generated `step`:
- Rules for an event are tried in declaration order; `fires(s, step, r)` asserts rule `r`'s guard holds and no earlier rule's guard for that event holds.
- `trans` uses a **frame-factored encoding**: instead of repeating every field equality in an N-way disjunction over all rules, each state variable's next value is a single `ITE` chain over only the `Transition` rules that actually write that field. `Reject`, `Ignore`, and `unhandled` fall through to the pre-state variable automatically.
- `Transition_system.with_init` swaps the initial predicate (used by `lib/migrate`'s M5 continuation check to start v2 from migrated v1 states).

### `Bmc` (`lib/smt/bmc.ml`) — Bounded Model Checking
Unrolls `init(s_0) ∧ trans(s_0, step_0, s_1) ∧ ... ∧ trans(s_{k-1}, step_{k-1}, s_k)` up to `depth` (default `8`):
- Uses **assumption-based queries** (`Z3.Solver.check solver assumptions`) instead of `push`/`pop` so Z3 retains learned clauses across depths and target properties.
- Enforces a wall-clock budget (`--bmc-budget`, default `10_000` ms; `0` disables). When the budget expires, BMC stops cleanly at `completed_depth` and reports accurate `Bounded completed_depth` evidence.
- Extracts concrete counterexample paths and blames the first step that breaks a property.

### `Chc` (`lib/smt/chc.ml`) & `Safety` (`lib/smt/safety.ml`) — Unbounded Proofs via Spacer
When a safety property is not inductive in 1 step and BMC finds no counterexample within `depth`:
- `Chc` encodes the transition system as Constrained Horn Clauses (CHCs) using Z3's `Fixedpoint` engine (`spacer`):
  - `init(s) => Inv(s)`
  - `Inv(s) ∧ trans(s, step, s') => Inv(s')`
  - `Inv(s) ∧ bad(s) => false`
- Three outcomes:
  - **Proved (`Proved_spacer`)**: Spacer synthesizes a strengthening inductive invariant `Inv(s)`. Orthos extracts the delta beyond the spec's existing invariants and reports it as a `suggested-invariant` note.
  - **Refuted (`Violated`)**: Spacer finds a counterexample trace longer than `depth`, which BMC replays into a concrete witness path.
  - **Unknown / timeout**: stays `Bounded depth` (governed by `--proof-timeout` per rule and `--proof-budget` across all rules).

### `Triage`, `Minimal`, and `Example` (`lib/smt/{triage,minimal,example}.ml`)
- **`triage.ml`**: shared severity-downgrading logic — a 1-step finding confirmed on a reachable path stays an error/warning with that path; one not reached within `depth` drops one severity level; one proved unreachable by Spacer is dropped.
- **`minimal.ml`**: deterministically minimizes counterexample models (smallest integers, shortest lexicographically smallest strings, smallest sets/maps) using seeded solvers and no timeouts so witnesses and `orthos doc --as review` output are identical across machines.
- **`example.ml`**: synthesizes a minimal concrete firing example for each rule (used by `orthos doc --as review`).

## Layer 2: Single-spec checks (`lib/lint`)

`Lint.Z3_check.lint` (`lib/lint/z3_check.ml`) is the main orchestrator. It reuses incremental `push`/`pop` background solvers for fast one-step queries and runs all passes in sequence:

| Module | What it checks |
| --- | --- |
| `z3_check.ml` | Static contradictions (with unsat core), redundant invariants, initial-state feasibility, dead transitions, overlapping guards, coverage gaps, 1-step inductive invariants, forbidden emissions, reachability, terminal exits, deadlocks, and orchestrates BMC + Spacer triage. |
| `ranges.ml` | Range-type bounds preservation across initial states and transitions. |
| `set_status.ml` | Ensures parent `set_status` calls cannot force a child sub-machine into a state violating the child's own invariants. |
| `replies.ml` | Async request/reply completeness: every reply declared on an emitted command must be handled in every state where it can arrive. |
| `obligations.ml` | Resource obligations (`acquires`/`releases`): catches leaked resources in terminal states and release-without-acquire bugs. |
| `idempotence.ml` | Duplicate delivery (`at-least-once` events): checks whether delivering the same event twice changes state or re-emits commands unexpectedly. |
| `crash.ml` | Crash consistency: flags `irreversible` commands emitted before a `persists` command in the same transition. |
| `races.ml` | Reply/event arrival-order sensitivity: checks if two in-flight replies arriving in opposite orders lead to different outcomes or states. |
| `correlation.ml` | Stale-reply detection for `replies ... correlated by k` commands when a second attempt supersedes an outstanding one. |
| `temporal.ml` | Dwyer temporal patterns (absence, precedence) checked via ghost monitors in BMC and Spacer. |
| `contracts.ml` | Pure function contract checks (`requires`/`ensures` consistency and satisfiability). |
| `preconditions.ml` | Verifies every call site of a `pure fn` satisfies its `requires` precondition. |
| `vacuity.ml` | Detects vacuous rules and trivially true invariants. |
| `guarantees.ml` | Extracts unstated behavioral guarantees that hold across a spec (used by `lib/diff` for `unstated-guarantee-lost`). |
| `questions.ml` | Powers `orthos harden --only questions` / `orthos doc --as review --questions`: generates ranked yes/no behavioral questions answered via BMC and Spacer. |
