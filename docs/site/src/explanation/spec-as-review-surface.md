# The Spec as Your Review Surface

AI coding tools have made writing code cheap. The real bottleneck for engineering teams has shifted to **reviewing and signing off** on changes.

When an agent hands you a 2,500-line pull request touching handlers, repositories, and state transitions, you face an uncomfortable choice:

1. Spend hours tracing every branch by hand (losing the speed AI promised), or
2. Skim the diff, click **Approve**, and hope no subtle edge case slipped through.

Orthos offers a third option: **review the spec, not the generated implementation.**

---

## Dividing the work cleanly

| Who | Owns what |
| --- | --- |
| **Humans** | Business intent. Decide the states, rules, and invariants; review `orthos doc --as review` and `orthos diff`; own locked rules. |
| **AI agents** | Drafting and iterating on `.orthos` specs; fixing lint findings; writing the I/O shell and tests around the generated core. |
| **Orthos** | Everything checkable mechanically: contradictions, overlaps, coverage gaps, deadlocks, duplicate deliveries, reply races, resource leaks, and code generation. |

Instead of arguing over whether a 1,000-line TypeScript file faithfully implements a Jira ticket, you review a 100-line `.orthos` spec (plus its generated review document) where:

- every rule has a concrete example,
- every `(state, event)` pair appears in one compact table,
- every safety rule states whether it is **proved for all reachable states** or **checked to depth *k***.

Once you approve the spec, the core is generated mechanically. Code review shrinks to the much smaller question: *"Does the shell wire up `restore`, `step`, and the emitted commands cleanly?"*

---

## Why semantic diffs and locked rules matter

Specs can be rubber-stamped too if they are hard to inspect under change. Two features keep intent review sharp over the life of a project:

1. **Behavioral diffs (`orthos diff`):** A text diff tells you that `<` changed to `<=` on line 35. `orthos diff` tells you: *"This change WEAKENS `ESC-02`: now allows `fee == amount`, e.g. `amount = 100, fee = 100`."* Reviewers see the exact behavioral impact immediately.
2. **Locked rules (`orthos lock` + `orthos lock --check --base origin/main`):** If you tell an AI agent to "make the lint errors go away," its path of least resistance can be weakening or deleting an invariant. Locking critical rules makes that impossible without an explicit, human-reviewed `--accept-changes` commit.

## Complementary to LLM review

Deterministic checks and LLM code review are better together than either alone:

- **LLM review** is broad — it can spot a missing business requirement or a confusing domain model that no automated checker could ever know about. But it is probabilistic and varies from run to run.
- **Orthos** is narrower, but gives the exact same answer every time in milliseconds. It provides a reliable floor that does not move.
