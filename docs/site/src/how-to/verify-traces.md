# Verify Your Running App Against a Spec

Even with a generated pure core, your application shell can still have bugs: it might skip a command, emit an extra side effect, initialize an entity incorrectly, or let another service mutate the database directly.

`orthos verify` replays an execution trace (in ITF JSON format) against your `.orthos` spec and reports every divergence.

---

## Step 1: Produce an ITF trace

A trace is a JSON file in [Informal Trace Format (ITF)](https://apalache.informal.systems/docs/adr/015adr-trace.html) listing the sequence of states an entity went through and the commands emitted on each step.

You can produce traces in two ways:

1. **From your app or test suite:** log `{ current, lastEmitted }` after each step (see the shape below).
2. **From the generated TypeScript simulator:** generate a simulator with `orthos gen`:

   ```bash
   orthos gen escrow.orthos --target ts -o escrow.ts
   orthos gen escrow.orthos --target ts-sim -o escrow.sim.ts
   ```

Here is a minimal valid trace (`examples/escrow/escrow-trace.itf.json`):

```json
{
  "#meta": {
    "format": "ITF",
    "source": "Escrow simulation run"
  },
  "vars": ["current", "lastEmitted"],
  "states": [
    {
      "#meta": { "index": 0 },
      "current": {
        "status": { "tag": "Created" },
        "amount": { "#bigint": "5000" },
        "fee": { "#bigint": "150" },
        "kyc_verified": true,
        "dispute_open": false
      },
      "lastEmitted": { "#set": [] }
    },
    {
      "#meta": { "index": 1 },
      "current": {
        "status": { "tag": "Funded" },
        "amount": { "#bigint": "5000" },
        "fee": { "#bigint": "150" },
        "kyc_verified": true,
        "dispute_open": false
      },
      "lastEmitted": {
        "#set": [
          { "tag": "ReserveFunds" },
          { "tag": "PersistState" },
          { "tag": "EmitAuditLog" }
        ]
      }
    }
  ]
}
```

Key formatting rules for ITF traces:

- Integers use `{"#bigint": "5000"}` so large values never lose precision.
- The first state (`index: 0`) must be a valid initial state: the declared `initial` status, satisfying the `where` predicate, with empty Sets and partial Maps.
- A rejected, ignored, or unhandled step changes nothing, so record it as a **stutter**: the same `current` state again with an empty `lastEmitted` set.

---

## Step 2: Run `orthos verify`

Pass the `.orthos` spec and `--trace`:

```bash
orthos verify examples/escrow/escrow.orthos --trace examples/escrow/escrow-trace.itf.json
```

A clean trace prints:

```text
OK: examples/escrow/escrow-trace.itf.json verified (3 states, 2 transitions against Escrow)
```

For CI or automated pipelines, add `--format json`:

```bash
orthos verify examples/escrow/escrow.orthos --trace examples/escrow/escrow-trace.itf.json --format json
```

---

## Step 3: Interpret trace violations

If the trace diverges from the spec, `orthos verify` exits with status `1` and pinpoints the exact state index or transition (`[i]` or `[i, j]` in JSON):

| Finding kind | What went wrong | Where to look |
| --- | --- | --- |
| `trace-not-initial` | State 0 is not a valid starting state (wrong status, failed `where` condition, or non-empty Set/Map). | Your entity creation code — route it through `create`. |
| `trace-unknown-state` | A state's `status` is not declared in the spec. | Your state serializer or a legacy writer using an old status name. |
| `trace-invariant-violation` | A state in the trace breaks a `shall have` rule. | Code mutating fields outside `step`, or corrupt DB rows. |
| `trace-forbidden-emit` | A step emitted a command forbidden by a `shall not emit` rule in that state. | Your command executor running side effects that `step` did not emit. |
| `trace-illegal-transition` | State `i` → `i+1` cannot be explained by any rule in the spec. | A direct DB update, ops script, or second writer bypassing `step`. |
| `trace-missing-key` | A guard or update reads a Map key absent from the trace state (or a total map is missing an enum key). | Your trace exporter omitting map entries. |
| `trace-int-overflow` | An integer exceeded 63-bit signed range during replay. | Unexpected huge values in your producer or missing bounds in the spec. |

---

## System traces

A `.system` file replays a trace of the whole system: `orthos verify shop.system --trace t.json`. The trace is one JSON object. Each state holds every singleton's record (its `status` and the fields that exist in that status) and, for each population, an object from member key to record; a member missing from it does not exist. Every state after the first names the event that led to it in `#meta`: a system event with its params (a per-member param as an object from member key to value), or a member's own event with its `component` and, for a population, its `key`. Configuration values go in `config`, by component.

```json
{
  "states": [
    { "hub": { "status": "Open", "level": 0 }, "groups": {}, "items": {} },
    { "#meta": { "event": "MakeGroup", "params": { "g": "G" } },
      "hub": { "status": "Open", "level": 0 },
      "groups": { "G": { "status": "Active", "size": 0 } }, "items": {} },
    { "#meta": { "event": "Grow", "component": "groups", "key": "G" },
      "hub": { "status": "Open", "level": 0 },
      "groups": { "G": { "status": "Active", "size": 1 } }, "items": {} }
  ]
}
```

The first state must be initial: every singleton in a valid initial state, no member yet. Each step must give the recorded state: the system rule the event selects, with every member it steps accepting, or no change when the event is refused. A field a creation leaves to the member's initial condition is taken as recorded. Every state is checked against the invariants, of one member and of every two, its caps and other counts and sums (computed exactly over the recorded members, per parent for an aggregate on a parent; the message shows each value, such as `(sum(...) = 30)`), and every member's parent link.

| Finding kind | What went wrong | Where to look |
| --- | --- | --- |
| `trace-torn-broadcast` | A rule with `step every` fired, and a member it changes is unchanged in the next state. | A broadcast that is not one transaction: a member stored apart, or a loop that stopped part way. |
| `trace-illegal-transition` | The next state is not the one the rules give; the message names the rule that fired and each field that differs. | A second writer, or a step that skips the system rules. |
| `trace-invariant-violation` | A state breaks a system invariant, for the members named (for a cap, every member it counts), or a member's parent link. | The step before it. |

The test suite writes random walks of the generated TypeScript system step as system traces, and `orthos verify` replays every one: replay and the generated code agree on every step.

---

## Using `orthos verify` in production

A low-risk way to adopt Orthos on an existing service is **nightly batch verification**:

1. Export yesterday's audit log or event stream per entity into ITF JSON files.
2. Run `orthos verify spec.orthos --trace entity-123.itf.json` in a batch job.
3. Any failure catches drift immediately — manual DB edits, rogue scripts, or subtle shell bugs — without putting Orthos in your live request path.
