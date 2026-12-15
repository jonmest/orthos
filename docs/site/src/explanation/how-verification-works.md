# How Orthos Verifies Your Spec

When you run `orthos lint`, Orthos doesn't run a handful of hardcoded unit tests — it uses a constraint solver (Z3) to reason about **all possible inputs and sequences of events**.

You don't need a background in formal logic to use Orthos effectively, but knowing the three stages it runs in makes every finding and evidence summary easy to interpret.

---

## Stage 1: Fast one-step checks

First, Orthos checks every rule locally over **a single step from any state that satisfies your invariants**:

- Can all invariants hold at the same time? (If not, `contradiction` tells you the minimal conflicting rules.)
- Does at least one valid starting state exist? (`no-initial-state`)
- Can each transition rule's guard ever be true? (`dead-transition`)
- Can any two rules for the same event match the same input? (`overlapping-guards`)
- Can a transition break a `shall have` invariant or emit a forbidden command? (`invariant-violation`, `forbidden-emit`)
- Are there `(state, event)` inputs that no rule handles? (`coverage-gap`)
- Do `at-least-once` events stay safe when delivered twice in a row? (`non-idempotent`)
- Do `irreversible` commands come after `persists`? (`effect-before-persist`)

One-step checks are very fast and cover **every possible integer, string, boolean, set, and map value** — not just random samples.

**The catch:** a one-step check might find a hypothetical bad state that satisfies your written invariants, yet your system can never actually reach starting from `initial`. That is why Stage 2 runs next.

---

## Stage 2: Exhaustive path search (up to `--depth` steps)

Next, Orthos explores **all possible event sequences of up to `--depth` steps** (default `8`) starting from every valid initial state, using the exact same transition semantics as the generated `step` function.

This does two things:

1. **Turns hypothetical bugs into concrete counterexamples.** If a real path from `initial` reaches an invariant violation, overlap, coverage gap, unhandled reply, leaked resource, or non-idempotent duplicate, Orthos prints the **shortest path** step by step.
2. **Downgrades unreachable findings.** If a one-step finding only occurs in states that no path within `--depth` reaches, Orthos drops it by one severity level (for example, an invariant violation becomes a warning, and a coverage gap becomes a note).

Path search also finds whole-lifecycle bugs that one-step checks cannot see:

- `unreachable-state` (a declared state no path enters),
- `deadlock` (a reachable non-terminal state where no transition can ever fire),
- `terminal-exit` (a transition mutating state inside a `terminal` state),
- `leaked-obligation` (reaching a `terminal` state while still holding an acquired resource),
- `temporal-violation` (a step that does what a temporal rule forbids at that point of the lifecycle).

Temporal rules are about the order of steps, not about one state: "after Refunded, never emit TransferToSeller" depends on what happened before. Orthos compiles each one to a *monitor*, a hidden Boolean that every state of the checked model keeps (has the trigger happened? has the required step happened?). With the monitor in the state, the rule is an ordinary safety property, and the same path search and proofs settle it. The monitor exists only inside the checker: generated code never sees it.

---

## Stage 3: Full-reachability proofs (for paths of *any* length)

Path search up to 8 steps is great at finding bugs, but it cannot prove a bug doesn't hide at step 9 or step 1,000.

So for every safety rule and resource obligation that survived Stage 2, Orthos tries to **prove it holds for all reachable states, no matter how long the event sequence**:

1. **Direct (inductive) proof:** If every valid starting state satisfies the safety rules, and every transition from a valid state keeps them true, then by simple induction the rules hold forever — for 10 steps or 10 billion steps. This finishes in milliseconds.
2. **Reachability proof (Spacer):** If a rule isn't self-contained in one step (for example, it depends on an unstated relationship between two fields), Orthos asks Z3's Spacer engine to search for a proof across all reachable states (within `--proof-timeout` per rule and `--proof-budget` total).
   - If Spacer finds a **proof**, Orthos double-checks it independently and marks the rule **proved for all reachable states**. If it needed an extra unstated invariant, Orthos shows it to you as a `suggested-invariant` note so you can optionally add it to your spec.
   - If Spacer finds a **long counterexample** (say, 14 steps deep), Orthos replays it and reports it as a normal error with the full trace.
   - If Spacer runs out of time, Orthos is honest: it reports the rule as **model-checked to depth *k* only** (never claiming a proof it didn't finish).

---

## Why Orthos stays fast

Notice that the `.orthos` language deliberately excludes loops, recursion, and arbitrary host-language code. Keeping the spec language small and decidable is what lets Orthos check every possible input and prove whole-lifecycle properties in a few seconds right in your terminal.
