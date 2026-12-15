# Safely Evolve a Spec in Production

When you update a stateful workflow in production, thousands of entities are already stored in your database under the old spec version — and external services may still have replies in flight.

Orthos gives you a safe, verifiable evolution workflow:

1. **Freeze** the currently deployed spec version (`orthos version freeze`).
2. **Bump `version N`** and edit your spec.
3. **Write a `.migrate` file** describing how old persisted entities map to the new spec.
4. **Verify the migration** (`orthos migrate check`) before deploying.

---

## Step 1: Version your spec and freeze the deployed copy

Add `version 1` as the first line inside your `domain` block (if omitted, the version defaults to `1`). Generated `encode` and `restore` functions embed the spec's name, version, and a SHA-256 content hash in every persisted record — so `restore` refuses records whose spec changed without a version bump.

Before making breaking changes to a deployed spec, freeze the version currently running in production:

```bash
orthos version freeze shipment.orthos
```

This creates `versions/shipment@1.orthos` next to `shipment.orthos` with a header recording its SHA-256 hash (and rewrites any relative import paths so the snapshot stays self-contained). Commit `versions/shipment@1.orthos` to git and never edit it.

> Freezing an unchanged spec again is a no-op. Trying to freeze a modified spec without bumping `version N` is refused.

---

## Step 2: Bump the version and update the spec

In `shipment.orthos`, bump `version 1` to `version 2` and make your changes (such as splitting `DeliveryFailed` into `AwaitingRedelivery` and `AwaitingReturn`, adding `return_reason: String`, or removing `legacy_note`).

Run `orthos lint shipment.orthos` to make sure version 2 is clean on its own.

---

## Step 3: Write a `.migrate` file

Create `shipment.1-2.migrate` next to `shipment.orthos`:

```text
migration Shipment
  from "versions/shipment@1.orthos"
  to   "shipment.orthos"

[MIG-01] DeliveryFailed where delivery_attempts < 3  -> AwaitingRedelivery.
[MIG-02] DeliveryFailed where delivery_attempts == 3 -> AwaitingReturn
         and set return_reason = "max-attempts".
[MIG-03] set return_reason = "".
[MIG-04] drop field legacy_note.
[MIG-05] set risk_score = host ensures risk_score >= 0 and risk_score <= 100.
```

How migration rules work:

- **State clauses** (`[ID] OldState [where guard] -> NewState [and set f = expr, ...].`) map entities from an old state to a new state. Clauses for the same old state are tried in file order; the first matching guard wins.
- **Unchanged states and fields are implicit by name:** any old state with no clause that still exists in the new spec maps to itself (`MIG-=State`). Any field with the same name and type carries over automatically. Renames are never guessed — express them with a clause or with `drop` + `set`.
- **Global sets** (`[ID] set f = expr.`) apply to every clause that does not explicitly set `f`.
- **Explicit drops** (`[ID] drop field a, b.`) acknowledge data loss when removing or re-typing a field. Omitting a drop is an error (`migration-undropped-field`).
- **Host-computed values** (`set f = host ensures P.`) let your application shell compute a field at migration time (e.g., from a lookup table) while telling Orthos what condition `P` the shell guarantees. Orthos flags each one as a `migration-host-assumption` note so reviewers can audit trust points.
- **Terminal states stay terminal:** mapping an old terminal state to a non-terminal state is rejected (`migration-resurrects-terminal`).

- **Configuration changes** (`[ID] config floor_ms from 1000 to 5000.`) check a new deployment value against the entities stored under the old one; clauses read the new value. A change of configuration alone needs no version bump: migrate from the frozen snapshot of the current version to the spec itself. See [Configuration changes](../reference/spec-language.md#configuration-changes).

> Tip: If a `where` guard ends in a map index (like `m[k]`), wrap it in parentheses before the arrow: `where (m[k]) -> NextState`.

---

## Step 4: Check the migration with `orthos migrate check`

Run:

```bash
orthos migrate check shipment.1-2.migrate
```

For CI pipelines where you want every preservation and continuation check to be *proved* (not merely checked to `--depth`), add `--require-proof`:

```bash
orthos migrate check shipment.1-2.migrate --require-proof
```

`orthos migrate check` verifies six things automatically:

1. **Snapshot integrity & version order:** the frozen snapshot has not been tampered with and `to` has a higher version than `from` (or the same spec, when the migration only changes configuration).
2. **Totality:** every reachable entity of every old state matches at least one clause (`migration-unmapped-state`).
3. **No accidental overlap or dead clauses:** flags clauses that overlap (`migration-overlap`) or can never match (`migration-dead-clause`).
4. **Invariant preservation:** every migrated entity satisfies all invariants of the new spec in its target state, under the new configuration values (`migration-invariant-violation`), so `restore` will never reject a migrated record.
5. **Safe continuation:** migrated entities do not start from version 2's initial state, so Orthos re-checks version 2's invariants, forbidden emissions, resource obligations (carrying over held resources from version 1!), and deadlocks starting *from the migrated entities* (`migration-reaches-violation`, `migration-deadlock`).
6. **In-flight replies and mixed-version rollouts:**
   - Any reply to an in-flight command from version 1 still matches its signature in version 2 (`migration-reply-mismatch`) and is handled in the migrated state (`migration-unhandled-reply`).
   - Any event version 1 handles keeps a compatible signature during rolling deploys (`migration-event-mismatch`), and behavior differences between old and new versions are listed (`migration-event-changed`).

Pass `--format json` to get a machine-readable report including every clause, field source, and evidence level.

### A member of a system

When the spec is a member of a `.system` file, its migration must also keep the system's invariants, which relate members to each other and to the singletons. Pass the system file, which imports the new version:

```bash
orthos migrate check item.migrate --system shop.system
```

Every invariant of the system, of one member and of two, and every parent link is settled on the system as it ran with the old version (the paths the stored members went through), over the values the migration gives each stored member. A clause that resets a field an invariant ties to another component, such as `set closed = false` when every item's `closed` must match the hub's state, is a `migration-invariant-violation` with the path of the old system that stores such an item and what it migrates to. A configuration value the migration changes is read with its old value here (a warning says so). A system whose rules step a member together with its parent or a singleton, or whose invariants count or sum members beyond a cap of 3, is not settled here: its proofs follow members they do not track, which the migration would change too. `migrate check --system` gives a warning (an error with `--require-proof`); lint the new system, and check the migration of the member spec on its own.
