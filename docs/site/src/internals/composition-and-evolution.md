# Diff, Migrations, and Multi-Machine Systems

Three domain libraries sit on top of `lib/smt` (and `lib/lint`) to reason about **multiple specs at once**: comparing two versions (`lib/diff`), migrating live entities between versions (`lib/migrate`), and composing separate services (`lib/system`).

## Semantic spec diff (`lib/diff`)

`lib/diff/diff.ml` implements `orthos diff <old.orthos> <new.orthos>` and powers `orthos lock --check`.

How it works:
1. Builds both specs in a single Z3 context with `Symbolic.create_pair`.
2. **Rule matching**: matches event rules by ID or signature so renamed IDs don't look like unrelated deletions and additions.
3. **Behavioral cell comparison**: for each `(state, event)` pair, asks Z3 whether the guard widened, narrowed, changed target state, changed field updates, or changed emitted commands — returning a concrete witness for every behavioral difference.
4. **Safety weakening detection**: checks whether any invariant or forbidden emission from `old` is no longer implied by `new` (even if rewritten differently). If a safety rule was weakened or removed, `orthos diff` exits `1` unless `--allow-weakening` is passed.
5. **Unstated guarantees (`unstated-guarantee-lost`)**: uses `Lint.Guarantees` to detect facts that *held* in `old` (even if never written down as an explicit rule) and are now broken by a concrete path in `new`.
6. **Migration awareness**: without `--migration`, warns (`migration-unmapped-state`) for any `old` state missing in `new` unless Spacer proves it unreachable. With `--migration`, compares mapped state pairs and embeds the migration check results.

## Spec evolution and migration checking (`lib/migrate`)

`lib/migrate/` implements `orthos migrate check <file.migrate>` over a resolved `Ears.Migration_plan.t`:

| Module | Role |
| --- | --- |
| `map.ml` | Builds the paired Z3 context (`Symbolic.create_pair`) and lowers each migration clause (`fires_i(s)` and the migrated v2 state `m_i(s)`, with `host ensures` modeled as fresh constants constrained only by their `ensures` predicate). |
| `migrate.ml` | Runs **M1** (totality — every reachable v1 state matches a clause, unless Spacer proves it unreachable), **M2** (overlap & dead clauses), and **M3** (invariant preservation in v2). Each check is formulated as a safety property `bad(s)` over the **v1 transition system** and settled with the same inductive → BMC → Spacer pipeline as `lint`. |
| `continuation.ml` | Runs **M5** (safe continuation): migrated entities aren't reachable from v2's `initial`, so v2's own lint doesn't cover them. `continuation.ml` builds a modified v2 transition system via `Transition_system.with_init` starting from `init2 ∨ image(v1_inv ∧ spacer_certs ∧ clauses)` and runs BMC + Spacer to check v2 safety rules, obligations, and deadlocks — producing full paths `v1 steps → migration clause → v2 steps`. |
| `in_flight.ml` | Runs **M6** (in-flight replies: uses `Lint.Replies.waiting` on v1 to ensure every outstanding command's replies still exist with the same signature and are handled from migrated v2 states) and **M7** (mixed-version events: ensures v1 producers sending v1 events don't hit signature mismatches or silent behavioral breaks). |

`lib/migrate/migrate.mli` exposes `Migrate.check` and `Migrate.Continuation`, keeping `Map` and `In_flight` internal to the library.

## Multi-machine systems (`lib/system`)

`lib/system/` implements `.system` files that wire multiple independent `.orthos` machines (singletons and keyed populations) together:

| Module | Role |
| --- | --- |
| `load.ml` | Parses a `.system` file and loads all referenced component `.orthos` specs and their imports. |
| `check.ml` | Static interface compatibility checks: every routed command/event must match the target component's declared signature and types, population keys must match, and pure functions over system members are validated. |
| `product.ml` | Builds a single **product vocabulary** (`Product.t`) combining all components into one `Ast.spec` without name clashes: component `c`'s field `f` becomes `c.f`, population members get ghost fields `c#present` and `c#key`, member states become enums, and member events not reserved for system routing become `c.E`. |
| `generic.ml` | The **generic product** as an `Ast.spec`: the singletons, one member of each population with its parent, the system's rules and the members' own rules. It also lists the properties lint settles on it (one-member invariants, parent links, broadcast coverage, creations) and the candidate lemmas. |
| `instances.ml` | Reads the system rules over a product with several instances of a population: each rule once per choice of the instances it addresses, its `all` conditions on every instance, its `step every` on every instance in scope. |
| `pair.ml` | Invariants of two members (`Every m, n in P`): one product per way the two members' parents can coincide. Each product has a second instance of `P`, and of the ancestors not shared, made with `Product.with_copies`; the rules come from `instances.ml`. |
| `cap.ml` | Caps (`count(m in P [on p] where φ) <= c`): no `c + 1` members all satisfy `φ`, settled on one product per layout of `c + 1` members (at each ancestor level, which chains share an instance: nested set partitions), made with `Product.with_instances`. |
| `anonymous.ml` | Counts and sums beyond caps (`Check.shape = Aggregate`): a ghost running total per aggregate (`#sum PS-90.1`), updated by each rule with the change in the contributions of the members it steps, and an anonymous sibling of each tracked member (instance index 11 and up) that a `#havoc` event moves to any state the population's facts allow. `lint.ml` proves those facts (one-member invariants and parent links) under the same assumption, round after round, until a fixpoint, then confirms a violation that moves an anonymous member on products with up to 3 real members. |
| `check_invariants.ml` | The checks of an invariant's head and predicate: one member, two, a cap, or an invariant over aggregates (S7: the body reads only the counted member, no broadcast changes what it reads), and aggregates refused in rules or nested. |
| `migration.ml` | `migrate check --system`: settles the new system's invariants on the old system's products (generic, pair and cap), with ghost fields `c@new.f` for each migrated instance's new values, tied to the old member by the clause that migrates it; an enum the new version changes is declared again as `E@new`. |
| `replay_trace.ml`, `replay.ml` | `orthos verify` on a system: decodes a system trace, gives every member it records an instance of its own (`Product.with_instances`), and evaluates each step directly (the selected rule, then each target's first accepting choice from `Generic.choices`), so a broadcast to many members costs one evaluation per member, not one rule per combination. |
| `lint.ml` | Settles the properties on these products with the engines in `lib/smt`: inductive, then BMC, then Spacer. It turns verdicts into findings and evidence. |
| `witness.ml` | Renders a product path as a system path: instances by population and key, per-member params as maps, each member's rule named by its key. |

Because `lib/system` compiles a multi-machine `.system` into a product `Ast.spec` fed into `lib/smt`, it gets BMC paths, Spacer proofs, and minimized counterexamples for free without duplicating any solver logic.
