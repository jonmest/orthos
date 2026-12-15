# Orthos style guide

How Orthos code is written. The goal is code that a newcomer can read top to
bottom, and that the compiler checks as much as possible. Read this before
writing code.

Most rules here exist because the codebase drifted away from them. Where a tool
enforces a rule, the tool is named; the rest are for review.

## Formatting

- `dune fmt` formats everything (ocamlformat, configured in `.ocamlformat`).
  Never hand-format, never argue about layout.
- `just hooks` installs a pre-commit hook that runs the formatting and size
  checks; CI runs both too.

## Size and shape

- **A file holds one idea.** Keep files under about 1,000 lines. When a file
  needs `(* --- Section --- *)` banners to stay navigable, each section wants
  to be its own module.
- **A function does one thing and fits on a screen.** Aim for under about 60
  lines. A long function reads as a short pipeline of named steps:

  ```ocaml
  (* Bad: 800 lines of interleaved decisions and output *)
  let generate model = ...

  (* Good *)
  let generate model =
    [ header model; helpers model; state_types model; transitions model ]
    |> Layout.concat
  ```

- Before adding a branch or a flag to a long function, split the function.
- `scripts/size_budget.sh` (`just size`) fails when a file passes 1,000 lines
  or a top-level function passes 100. The only entries in
  `scripts/size_budget.allow` are one false positive (`edgeItems`, a JavaScript `let` inside a string in
  `viz.ml`), and `Finding_explain.explanation`, the one exhaustive match over
  every finding kind: it gives each kind its name and explanation, so a new
  kind cannot be added without both. Their numbers may only go down, except
  that a new finding kind raises `explanation` by its one line. Never add an
  entry or raise one to make the check pass: split the code.

## Modules and interfaces

- **Every library module has an `.mli`**, exposing only what callers need. An
  interface is also what lets the compiler report unused code.
- `bin/` is thin: argument parsing and wiring. Logic lives in `lib/`.
- **Share, don't copy.** Before writing a helper (case conversion, escaping,
  indentation, list utilities), search for one. If a helper is needed by two
  modules, it moves to a shared module (for codegen: `Codegen.Names`,
  `Codegen.Layout`, `Codegen.Json_util`), and the copies are deleted in the
  same change.
- When a module is split, the original name may stay as the subsystem's
  front door: a short module that re-exports the pieces under its unchanged
  `.mli` (`Typecheck`, `Finding`, `Rust`, `Ts`). Callers outside the subsystem
  use the front door; the pieces use each other directly.

## Types

- **Make illegal states unrepresentable.** A group of booleans that describe
  one thing is a variant or a set of variants:

  ```ocaml
  (* Bad *)
  type helpers = { u_add : bool; u_sub : bool; u_mul : bool; ... }

  (* Good *)
  type helper = Int_add | Int_sub | Int_mul | Int_div | Int_mod | Set_eq
  ```

- **No `_` wildcard over our own ADTs.** List the constructors, so that adding
  one makes the compiler point at every site to revisit. This includes
  catch-all variables (`| other -> ...`) over our own types. Wildcards over
  strings, ints and types from other libraries (Yojson, the standard
  library's `option`/`list`/`result`) are fine. In tests, `| _ -> Alcotest.fail`
  after the one expected constructor is fine: the test pins one case. So is a
  parser's error arm over its token type (`| got -> fail "expected X, got %s"`):
  a new token belongs there, so listing every token adds noise and no safety.
- To ask whether a value is one specific constructor of a large enumeration,
  compare it (`f.kind = Finding.UnreachableState`) rather than matching with a
  wildcard arm.
- Prefer records with named fields over tuples of more than two elements.

## Functions and data flow

- **Immutable by default.** A `ref` is fine inside one small, local loop. A
  function that builds its result through several refs is a `fold`, a `map`,
  or a recursive function.
- **Context records over optional-argument chains.** When the same optional
  arguments (`?migrations`, `?imported_specs`, ...) are threaded through
  several layers, bundle them into a record built once at the edge.
- Use `let*` / `let+` (result binding operators) instead of nested
  `match ... with Ok ... | Error ...` ladders.

## Errors

- User-facing problems are values (`result`, findings), never exceptions.
- `failwith`, `invalid_arg` and `assert false` are only for internal
  invariants the types guarantee; the message says which invariant broke.

## Naming

- Names say what a thing is, in full: `uses_int_add`, not `u_add`;
  `transition`, not `tr`. Short names are fine for tiny scopes (`x`, `acc`).
- No `_old`, `_new`, `_2`, `_impl`, `helper` or `do_` names. If two versions
  exist, one of them should be deleted.

## Comments

- Comments explain **why**: a decision, a constraint, a non-obvious invariant.
  Never restate what the next line does.
- No commented-out code, no change logs in comments. Git holds history.
- `.mli` doc comments describe the contract: what a function promises, not how.

## Code generation

Generated code is a program, not a string.

- **Build output through a document layer, not string concatenation.**
  Emitters return structured documents (text, concatenation, nesting, groups);
  indentation, wrapping and escaping happen in one place. Avoid long runs of
  `add "...\n"` and ad-hoc `sprintf`/`^` building. The layer is
  `Codegen.Layout`: `line`, `concat`, `indent`, `when_` for optional parts,
  `fit ~flat broken` for a line that wraps only past the width (`?measure`
  when only part of the line counts), and `wrap ~prefix ~suffix` for a block
  inside delimiters. Never re-split rendered text or compute columns by hand.
- Generation options are values passed down (e.g. the TypeScript `mode`
  record), never global refs set around a call.
- **Static runtime code lives in real files** (e.g. `lib/codegen/runtime/`)
  embedded at build time, so it can be read, linted and tested as the language
  it is.
- Generated code must compile in its target language; tests prove it.

## Tests

- One test file per feature area. Prefer table-driven tests over copies of the
  same test body.
- CLI behaviour is tested end to end with dune cram tests (`.t` files), which
  show the command and its exact output.

## Things agents should not produce

- Defensive checks for cases the types already rule out.
- Compatibility shims, renamed copies, or code kept "just in case".
- Parameters that are accepted and ignored; `let _ = ...` to silence warnings.
- A near-copy of an existing helper.
- A fix in one codegen target that should apply to all of them.
