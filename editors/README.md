# Editor support

`vscode/` is a VS Code extension for `.orthos` specs, `.migrate` migrations and `.system` system files. It has two layers:

- **Highlighting** (no code, no dependencies):
  - `syntaxes/ears.tmLanguage.json`: the TextMate grammar (scope
    `source.orthos`). Other tools that read TextMate grammars (Shiki, GitHub
    Linguist, the JetBrains TextMate Bundles plugin) can reuse it.
  - `language-configuration.json`: `//` comments, bracket matching,
    auto-closing pairs and brace indentation.
- **Language server** (`extension.js`): starts `orthos lsp` through
  `vscode-languageclient` for diagnostics from lint, hover, go to definition,
  an outline and evidence code lenses. See
  [Use Orthos in Your Editor](../docs/site/src/how-to/editor-support.md).

## Install in VS Code

Build a `.vsix` and install it (needs Node; `vsce` is fetched by `npx`), then
reload the window:

```sh
cd editors/vscode
npm install
npx @vscode/vsce package --allow-missing-repository --skip-license
code --install-extension orthos-ears-0.2.0.vsix --force
```

Use `code-insiders` or `codium` for Insiders or VSCodium. Rerun the last two
commands after changing the grammar or `extension.js`.

Do not symlink the folder into `~/.vscode/extensions`: VS Code only loads
extensions registered in `~/.vscode/extensions/extensions.json`, so a linked
folder is silently ignored (no highlighting, no language server).

`orthos` must be on your `PATH`, or set the `orthos.path` setting to the
executable (changing it restarts the server; the command "Orthos: Restart
Language Server" does it on demand). If the language client could not be
loaded, the extension stays in highlighting-only mode and says so once.

## What gets highlighted

Scopes follow TextMate conventions so standard themes color them:

| Construct | Scope |
|---|---|
| Rule ID `[POL-01]` | `entity.name.tag.rule-id` |
| `When`, `While`, `If`, `Where`, `where`, `then`, `Every`, `shall`, `emit`, `transition`, `stay`, `set`, `occurs`, `reject`, `ignore`, `replies`; in temporal rules `After`, `never`, `until`, `only after`, `enter`, `accept`, `is emitted` | `keyword.control` |
| `the`, `system`, `to`, `in` (after `While`/`stay`), `a`/`an` before the entity | `keyword.other` |
| `in` (membership) | `keyword.operator.word` |
| `and`, `or`, `not` | `keyword.operator.logical` |
| `import`, `as` | `keyword.control.import` |
| `domain`, `entity`, `states`, `initial`, `terminal`, `events`, `commands`, `define`, `enum`, `type` | `storage.type.*` |
| Enum name after `enum` and in a quantifier / its values in `enum Slot { ... }` | `entity.name.type.enum` / `variable.other.enummember` |
| `all`, `any` (quantifiers), and the quantified variable | `keyword.operator.quantifier`, `variable.parameter` |
| `Int`, `Bool`, `String`, `State` / `Set`, `Map` | `support.type.primitive` / `support.type.collection` |
| Other types in declarations (`Map<String, Extension>`) | `entity.name.type` |
| Entity name (`entity Payment`, `Every Payment`, `a Payment shall`) | `entity.name.type.entity` |
| State names (in `states { }`, after `initial`, in `terminal` lists, `While in`, `transition to`, `stay in`, `enter`, `status ==`, `Mod::State`, and enum values `Slot::Primary`, which the grammar cannot tell apart) | `entity.name.type.state` |
| Event names (in `events { }`, after `When` and `accept`, the replies after `replies`, and the bare names after `After`, `until` and `only after`, which may also be states) | `entity.name.function.event` |
| `\|` between replies | `punctuation.separator.alternative` |
| Command names (in `commands { }`, in `emit` lists, before `is emitted`) | `entity.name.function.command` |
| Predicate names (after `define`, and calls such as `compatible(c, sdk)`) | `entity.name.function.predicate` |
| Field names in declarations, `set x =`, `->status` | `variable.other.property` |
| Import alias, domain name, `Mod::` | `entity.name.namespace` |
| `status` | `variable.language.status` |
| `add`, `remove`, `put`, `set_status` calls | `support.function.builtin` |
| Strings, integers, `true`/`false` | `string.quoted.double`, `constant.numeric.integer`, `constant.language.boolean` |
| `== != < <= > >=`, `+ -`, `=` | `keyword.operator.comparison`, `.arithmetic`, `.assignment` |
| `// ...` | `comment.line.double-slash` |

Names are classified by context, not by lookup: a state used in a plain
expression (`x == Pending`) stays uncolored. Declaration blocks must open their
`{` on the same line as the keyword (`states {`), as in all examples. The old
`states: A, B` form is still recognised.

## Test

```sh
node editors/vscode/test/check-grammar.js
node editors/vscode/test/check-extension.js   # or: npm test in editors/vscode
```

`check-extension.js` runs `extension.js` against stand-ins for `vscode` and
`vscode-languageclient`: it must start `<orthos.path> lsp`, and must fall back
to highlighting only when the client is not installed. The server itself is
tested over real stdio pipes in `test/test_lsp.ml`.

`check-grammar.js` has no npm dependencies. It always checks that the grammar JSON
parses, that every regex compiles in JavaScript and avoids Oniguruma-only
syntax, and that every `#include` resolves. If it finds `vscode-textmate` and
`vscode-oniguruma` (it looks in the usual VS Code install locations, or set
`TEXTMATE_MODULES` to a `node_modules` directory that has both), it also
tokenizes `test/*.orthos` with the real engine and checks the scope assertions
written in them, otherwise it says the assertions were skipped. Assertions use
a subset of the
[`vscode-tmgrammar-test`](https://github.com/PanAeon/vscode-tmgrammar-test)
format: `// ^^^ scope` under the previous source line, `// <--- scope` for
columns from 0, and `- scope` for scopes that must be absent.

## Claude Code skill

`claude/skills/orthos/SKILL.md` is a Claude Code skill for agents that write
and fix specs. See "Using Orthos with agents" in the top-level README for
installing it and registering the MCP server (`orthos mcp`).
