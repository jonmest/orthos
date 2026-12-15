#!/usr/bin/env node
// Checks extension.js against stand-ins for `vscode` and `vscode-languageclient`:
// it must start `<orthos.path> lsp`, and must fall back to highlighting only
// (without throwing) when the language client is not installed.
// No npm dependencies.

"use strict";
const Module = require("module");
const path = require("path");
const assert = require("assert");

const extensionPath = path.join(__dirname, "..", "extension.js");

function load({ withClient, orthosPath }) {
  const calls = { messages: [], clients: [], commands: [] };
  const vscodeStub = {
    workspace: {
      getConfiguration: () => ({ get: () => orthosPath }),
      onDidChangeConfiguration: () => ({ dispose() {} }),
    },
    window: {
      showInformationMessage: (m) => calls.messages.push(m),
      showWarningMessage: (m) => calls.messages.push(m),
    },
    commands: { registerCommand: (id) => (calls.commands.push(id), { dispose() {} }) },
  };
  class LanguageClient {
    constructor(id, name, serverOptions, clientOptions) {
      Object.assign(this, { id, name, serverOptions, clientOptions });
      calls.clients.push(this);
    }
    async start() {}
    async stop() {}
  }
  const originalLoad = Module._load;
  Module._load = function (request, parent, isMain) {
    if (request === "vscode") return vscodeStub;
    if (request === "vscode-languageclient/node") {
      if (!withClient) {
        const err = new Error("Cannot find module 'vscode-languageclient/node'");
        err.code = "MODULE_NOT_FOUND";
        throw err;
      }
      return { LanguageClient };
    }
    return originalLoad.call(this, request, parent, isMain);
  };
  delete require.cache[extensionPath];
  // The stand-ins stay in place until `restore()`: activate() loads the
  // language client when it runs, not when the module is required.
  return {
    extension: require(extensionPath),
    calls,
    restore: () => (Module._load = originalLoad),
  };
}

(async () => {
  // With the client: `orthos.path` is the command, the argument is `lsp`.
  {
    const { extension, calls, restore } = load({ withClient: true, orthosPath: "/opt/bin/orthos" });
    const context = { subscriptions: [] };
    await extension.activate(context);
    assert.strictEqual(calls.clients.length, 1, "one language client is started");
    const server = calls.clients[0].serverOptions;
    assert.strictEqual(server.command, "/opt/bin/orthos");
    assert.deepStrictEqual(server.args, ["lsp"]);
    assert.ok(calls.clients[0].clientOptions.documentSelector.some((s) => s.language === "ears"));
    assert.ok(calls.commands.includes("orthos.restartServer"));
    await extension.deactivate();
    restore();
  }
  // An empty setting falls back to `orthos` on the PATH.
  {
    const { extension, calls, restore } = load({ withClient: true, orthosPath: "  " });
    await extension.activate({ subscriptions: [] });
    assert.strictEqual(calls.clients[0].serverOptions.command, "orthos");
    await extension.deactivate();
    restore();
  }
  // Without the client: no throw, no server, one explanatory message.
  {
    const { extension, calls, restore } = load({ withClient: false, orthosPath: "orthos" });
    await extension.activate({ subscriptions: [] });
    assert.strictEqual(calls.clients.length, 0);
    assert.strictEqual(calls.messages.length, 1);
    assert.ok(/npm install/.test(calls.messages[0]));
    await extension.deactivate();
    restore();
  }
  console.log("extension: OK");
})().catch((e) => {
  console.error(e);
  process.exit(1);
});
