# Use Orthos in Your Editor (LSP)

`orthos lsp` is a language server for `.orthos` files. It runs the same checks as `orthos lint`, in-process, on the text you are editing, so findings show up as you type instead of after a CLI run.

## What you get

| Feature | Behaviour |
| --- | --- |
| **Diagnostics** | Every finding of `orthos lint`: severity from `error`/`warning`/`note` (notes are shown as information), the finding kind as the diagnostic code (`coverage-gap`, `unknown-name`, ...), the rule IDs in the message (`[ESC-11] ...`), and the witness or counterexample path as text under the message. Each is anchored to its line. Related information links to the rules the finding names. |
| **Hover** | On a rule ID: the rule's text and its evidence level (`proved (inductive)`, `proved (spacer)`, `bounded (model-checked to depth k)`, `violated`). On a state, event, command, field, enum or `define` name: its declaration. On a finding kind: what it means and how it is usually fixed. |
| **Go to definition** | States, events, commands, fields, enums and enum values (`Slot::A`), `define` predicates, rule IDs. |
| **Document symbols** | States, events, commands, rules, plus fields, enums and predicates. |
| **Code lens** | Above each safety rule: `orthos: proved (...)`, `bounded`, or `violated`, from the last finished check. |

A `.migrate` file gets syntax diagnostics only: checking a migration needs the two spec files it names, so run `orthos migrate check` for that.

## When checks run

The check runs when you open a file, after you stop typing for a short moment (0.4 s) and on save. Lint can take seconds on a large spec, and the server is single-threaded, so a check that has started runs to the end. If you edited the file while it ran, its result is discarded and a new check starts after the next idle moment. Hover, definition and symbols are answered from the text alone and work while the spec does not parse; evidence levels and code lenses appear once a check has finished without errors.

Imports are resolved relative to the file, so unsaved changes to an imported spec are not seen until you save it.

## VS Code

The extension lives in `editors/vscode`. Package it, install it, and reload the window:

```sh
cd editors/vscode
npm install
npx @vscode/vsce package --allow-missing-repository --skip-license
code --install-extension orthos-ears-0.2.0.vsix --force
```

Symlinking the folder into `~/.vscode/extensions` does not work: VS Code only loads extensions registered in its `extensions.json`, and ignores the link.

Make sure `orthos` is on your `PATH` (`dune build && dune install`), or set the **`orthos.path`** setting to the executable (for example `/path/to/_build/default/bin/main.exe`). Changing the setting restarts the server; **Orthos: Restart Language Server** does it on demand.

If the language client cannot be loaded, the extension still highlights `.orthos`, `.migrate` and `.system` files, and says once that the client is missing.

## Other editors

Start `orthos lsp` as a stdio language server for the `ears` language, with no arguments. For example, in Neovim:

```lua
vim.filetype.add({ extension = { orthos = "ears", migrate = "ears", system = "ears" } })
vim.api.nvim_create_autocmd("FileType", {
  pattern = "ears",
  callback = function(args)
    vim.lsp.start({
      name = "orthos",
      cmd = { "orthos", "lsp" },
      root_dir = vim.fs.root(args.buf, { ".git" }) or vim.fn.getcwd(),
    })
  end,
})
```

The server asks for full-document sync, uses UTF-16 columns (the LSP default), and advertises `hoverProvider`, `definitionProvider`, `documentSymbolProvider` and `codeLensProvider`.
