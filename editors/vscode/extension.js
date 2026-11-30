'use strict';

const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');

/** @type {LanguageClient | undefined} */
let client;

/**
 * Build a client for `marran lsp`.
 *
 * The first workspace folder becomes the server's project root; the server
 * resolves `marr.av` and the bundled modules from there.
 */
function createClient() {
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

  return new LanguageClient(
    'marr',
    'Mårran Language Server',
    serverOptions,
    clientOptions,
  );
}

async function startClient(context) {
  client = createClient();
  context.subscriptions.push(client);
  try {
    await client.start();
  } catch (error) {
    const message = error instanceof Error ? error.message : String(error);
    vscode.window.showErrorMessage(
      `Mårran: could not start the language server (${message}). ` +
        'Install marran-exe or set "marr.serverExecutable" to its full path.',
    );
  }
}

async function restartClient(context) {
  const old = client;
  client = undefined;
  if (old) {
    await old.stop();
    old.dispose();
  }
  await startClient(context);
}

/**
 * @param {vscode.ExtensionContext} context
 */
function activate(context) {
  context.subscriptions.push(
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (
        event.affectsConfiguration('marr.serverExecutable') ||
        event.affectsConfiguration('marr.serverArguments')
      ) {
        vscode.window
          .showInformationMessage('Mårran: restart the language server?', 'Restart')
          .then((choice) => {
            if (choice === 'Restart') {
              return restartClient(context);
            }
            return undefined;
          });
      }
    }),
  );
  return startClient(context);
}

function deactivate() {
  return client ? client.stop() : undefined;
}

module.exports = { activate, deactivate };
