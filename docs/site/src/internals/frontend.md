# Front-End (`lib/ears`)

`lib/ears` turns `.orthos`, `.migrate`, and `.system` source files into typed, elaborated, hashable OCaml ASTs and defines the shared `Finding` and `Report` types used by every downstream library. It has **no Z3 dependency**.

## Modules at a glance

| Module | Role |
| --- | --- |
| `lexer.mll`, `parser.mly`, `grammar_error.ml`, `parse.ml` | ocamllex + Menhir front-end with structured syntax error reporting. |
| `ast.ml`, `migration_ast.ml`, `system_ast.ml` | Core ASTs for specs, migration files, and multi-machine system wiring files. |
| `link.ml` | Resolves `import` declarations on disk and loads imported specs recursively (detecting cycles and missing files). |
| `typecheck.ml` | Static type checking, name resolution, state-scoped field checks, range/nominal type checks, pure function contract checks, and unused-declaration warnings. |
| `elaborate.ml` | Idempotent desugaring pass that turns a type-checked spec into the minimal core language. |
| `spec_hash.ml` | Deterministic SHA-256 hash of a normalized spec AST (+ imported states and contracts). |
| `version_snapshot.ml` | Implements `orthos version freeze` snapshot creation and hash verification. |
| `migration_plan.ml` | Resolves a `.migrate` file against old and new specs (implicit identities, explicit drops, `host ensures`, and static checks like M4). |
| `finding.ml`, `report.ml` | Unified finding/severity/evidence/counterexample types and text/JSON formatters. |

## Parsing pipeline

1. **`lexer.mll`** tokenizes keywords (`domain`, `states`, `fields`, `initial`, `terminal`, `define`, `pure`, `fn`, `enum`, `type`, `config`, `const`, `when`, `while`, `shall`, `transition`, `stay`, `reject`, `ignore`, `emit`, `acquires`, `releases`, `replies`, `correlated`, `at-least-once`, `irreversible`, `persists`, etc.), rule IDs (`[PAY-01]`), literals, and operators.
2. **`parser.mly`** is a Menhir grammar supporting three entrypoints:
   - `.orthos` specs (`Ast.spec`),
   - `.migrate` files (`Migration_ast.t`), and
   - `.system` files (`System_ast.t`).
3. **`parse.ml`** wraps the lexer and parser so syntax errors become structured `Finding.finding` values with file/line/column spans (via `grammar_error.ml`) rather than uncaught Menhir exceptions.

## Type checking (`typecheck.ml`)

`Typecheck.check_spec` validates a parsed spec (along with its linked imports) before any solver runs:
- Every referenced state, field, enum value, constant, config value, predicate, event, command, and pure function must be declared.
- Event rules for the same event must agree on parameter names, arity, and types (`event-signature-mismatch`).
- State-scoped fields (`in StateA, StateB`) may only be read or written when the rule's guard or state context guarantees the entity is in one of those states.
- Nominal types and range types are checked for compatibility.
- Pure functions (`pure fn`) are checked for well-typed signatures and `requires`/`ensures` contracts (and range types in pure fn signatures are rejected where unsupported).
- Unused states, fields, enums, predicates, events, and commands produce warnings.

If `Typecheck.check_spec` produces any `Error`-severity finding, `Lint.Z3_check` stops early and does not invoke Z3.

## Elaboration (`elaborate.ml`)

Downstream consumers (Z3, codegen, trace replay) do **not** want to re-implement named predicates, constants, or bounded quantifiers. `Elaborate.spec` rewrites a type-checked spec into a smaller core AST:

- **Named predicates (`define`)**: every call is inlined by substituting arguments for parameters; the elaborated spec has no predicate definitions left.
- **Constants (`const`)**: every reference is replaced by its literal value; the elaborated spec has no constants left. *(Configuration values `config` stay symbolic names because their values are chosen at deploy time.)*
- **Bounded quantifiers (`all v: E (...)`, `any v: E (...)`)**: expanded into finite conjunctions or disjunctions over `E`'s declared values, in declaration order.

**Key design property:** `Elaborate.spec` is **idempotent**. Every downstream consumer (`Symbolic`, `Codegen`, `Traces.Trace`) may safely call it on whatever spec it receives.

## Spec hashing & snapshots (`spec_hash.ml`, `version_snapshot.ml`)

`Spec_hash.hash` computes a canonical SHA-256 digest over the normalized AST — insensitive to comments, whitespace, and layout, while covering states, fields, types, rules, resource effects, command roles, at-least-once flags, pure fn contracts, and imported spec states.

This single hash powers three features:
1. **Versioned codecs (`SPEC.hash`)**: runtime `restore` rejects records whose hash does not match the frozen version.
2. **Version snapshots (`orthos version freeze`)**: writes `versions/<name>@<N>.orthos` with a hash header and refuses to overwrite an existing version with a different hash.
3. **Drift detection (`orthos gen --check`)**: embeds `spec-sha256:<hash>` in generated file headers to distinguish stale files from hand-edited files.

## Findings and evidence (`finding.ml`, `report.ml`)

Every diagnostic across Orthos — whether from the parser, type checker, Z3 lint, diff, migration checker, trace verifier, or `gen --check` — is represented as an `Ears.Finding.finding`:

- `severity`: `Error | Warning | Note`
- `kind`: a closed ADT (`Finding.kind`) mapped to a stable kebab-case string (e.g. `invariant-violation`, `effect-before-persist`, `migration-unmapped-state`)
- `rule_ids`: the exact rules involved
- `message`: actionable plain-English explanation
- `counterexample`: optional concrete witness (single state or multi-step path of `(state, event, params, rule)` steps)
- `evidence`: `Proved of (Inductive | Strengthened | Spacer) | Bounded of int | Violated`

> **Contributor note:** `test/test_agent.ml` enforces that every `Finding.kind` has an explanation in `lib/ears/finding.ml` and appears in the README's finding-kinds list. Whenever you add a constructor to `Finding.kind`, update both.
