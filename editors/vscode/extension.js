"use strict";
// Starts `orthos lsp` as a language client for .orthos, .migrate and .system files.
//
// The TextMate grammar works without any of this. If `vscode-languageclient`
// is not installed (run `npm install` in this folder), the extension stays in
// highlighting-only mode and says so once.

const vscode = require("vscode");

let client;

function loadLanguageClient() {
  try {
    return require("vscode-languageclient/node");
  } catch (e) {
    if (e && e.code === "MODULE_NOT_FOUND") return undefined;
    throw e;
  }
}

function serverCommand() {
  const configured = vscode.workspace.getConfiguration("orthos").get("path");
  return typeof configured === "string" && configured.trim() !== "" ? configured.trim() : "orthos";
}

async function stop() {
  const running = client;
  client = undefined;
  if (running) await running.stop();
}

async function start(lc) {
  await stop();
  client = new lc.LanguageClient(
    "orthos",
    "Orthos",
    { command: serverCommand(), args: ["lsp"] },
    {
      documentSelector: [
        { scheme: "file", language: "ears" },
        { scheme: "untitled", language: "ears" },
      ],
    }
  );
  try {
    await client.start();
  } catch (e) {
    client = undefined;
    vscode.window.showWarningMessage(
      `Orthos: could not start "${serverCommand()} lsp" (${e && e.message ? e.message : e}). ` +
        'Set "orthos.path" to the orthos executable. Syntax highlighting still works.'
    );
  }
}

function activate(context) {
  const lc = loadLanguageClient();
  if (!lc) {
    vscode.window.showInformationMessage(
      "Orthos: diagnostics, hover and go to definition need the language client. " +
        "Run `npm install` in the extension folder (editors/vscode) and reload; " +
        "syntax highlighting works without it."
    );
    return;
  }
  context.subscriptions.push(
    vscode.commands.registerCommand("orthos.restartServer", () => start(lc)),
    vscode.workspace.onDidChangeConfiguration((e) => {
      if (e.affectsConfiguration("orthos.path")) return start(lc);
    })
  );
  return start(lc);
}

function deactivate() {
  return stop();
}

module.exports = { activate, deactivate };
