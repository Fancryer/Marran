'use strict';

const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');

/** @type {LanguageClient | undefined} */
let client;

/**
 * Start `marran lsp` for `.marr` files.
 *
 * The workspace folder becomes the server's project root; the server resolves
 * `marr.av` and the bundled modules from there.
 *
 * @param {vscode.ExtensionContext} context
 */
function activate(context) {
  const configuration = vscode.workspace.getConfiguration('marr');
  const command = configuration.get('serverExecutable', 'marran-exe');
  const args = configuration.get('serverArguments', ['lsp']);
  const folder = vscode.workspace.workspaceFolders?.[0];

  const serverOptions = {
    command,
    args,
    options: folder ? { cwd: folder.uri.fsPath } : {},
  };

  const clientOptions = {
    documentSelector: [{ scheme: 'file', language: 'marr' }],
  };

  client = new LanguageClient(
    'marr',
    'Mårran Language Server',
    serverOptions,
    clientOptions,
  );
  context.subscriptions.push(client.start());
}

function deactivate() {
  return client ? client.stop() : undefined;
}

module.exports = { activate, deactivate };
