'use strict';

const crypto = require('crypto');
const fs = require('fs');
const https = require('https');
const path = require('path');
const { pipeline } = require('stream/promises');
const zlib = require('zlib');

const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');

const RELEASES = 'https://github.com/Fancryer/Marran/releases';
const NIGHTLY_TAG = 'server-latest';
const REQUEST_TIMEOUT_MS = 30000;
const MAX_MANIFEST_BYTES = 1024 * 1024;
const MANAGED_SETTINGS = [
  'serverExecutable',
  'serverArguments',
  'serverChannel',
  'serverAutoUpdate',
];
const HOVER_COMMANDS = ['marr.openSource', 'marr.expandAlias'];

/** @type {LanguageClient | undefined} */
let client;
/** @type {vscode.OutputChannel | undefined} */
let output;
/** @type {string | undefined} */
let runningCommand;
/** @type {Promise<{command: string, manifest: object, updated: boolean}> | undefined} */
let prepareInFlight;
/** @type {Map<string, vscode.Range>} */
const hoverRanges = new Map();
/** @type {Map<string, boolean>} */
const hoverAnchorAlternate = new Map();
/** @type {vscode.TextEditorDecorationType | undefined} */
let hoverDecorationType;
/** @type {{uri: string, line: number, character: number, expires: number} | undefined} */
let suppressedHover;

function messageOf(error) {
  return error instanceof Error ? error.message : String(error);
}

function log(message) {
  output?.appendLine(`[server] ${message}`);
}

function hoverKey(uri, line, character) {
  return `${uri}:${line}:${character}`;
}

function clearHoverState(uri) {
  const prefix = `${uri}:`;
  for (const key of Array.from(hoverRanges.keys())) {
    if (key.startsWith(prefix)) hoverRanges.delete(key);
  }
  for (const key of Array.from(hoverAnchorAlternate.keys())) {
    if (key.startsWith(prefix)) hoverAnchorAlternate.delete(key);
  }
  if (suppressedHover?.uri === uri) suppressedHover = undefined;
}

/** Consume the one-shot hover request belonging to an inline update. */
function suppressedHoverAt(uri, position) {
  const suppressed = suppressedHover;
  if (!suppressed) return false;
  if (suppressed.expires <= Date.now()) {
    suppressedHover = undefined;
    return false;
  }
  if (
    suppressed.uri === uri &&
    suppressed.line === position.line &&
    suppressed.character === position.character
  ) {
    suppressedHover = undefined;
    return true;
  }
  suppressedHover = undefined;
  return false;
}

async function provideHoverWithAliases(document, position, token, next) {
  const uri = document.uri.toString();
  if (suppressedHoverAt(uri, position)) return undefined;
  const hover = await next(document, position, token);
  if (!hover) return hover;
  if (hover.range) {
    const key = hoverKey(uri, position.line, position.character);
    hoverRanges.set(key, hover.range);
    if (hoverRanges.size > 64) {
      const oldest = hoverRanges.keys().next().value;
      if (oldest !== undefined) hoverRanges.delete(oldest);
    }
  }
  return hover;
}

function configuration() {
  return vscode.workspace.getConfiguration('marr');
}

function serverChannel() {
  return configuration().get('serverChannel', 'stable') === 'nightly'
    ? 'nightly'
    : 'stable';
}

function autoUpdateEnabled() {
  return configuration().get('serverAutoUpdate', true);
}

/**
 * The executable the user explicitly configured, if any.
 *
 * A value at any scope means the user wants to run that program; the managed
 * download then steps aside.  The default (`marran`) does not count.
 */
function manualExecutable() {
  const info = configuration().inspect('serverExecutable');
  if (!info) return undefined;
  const value =
    info.workspaceFolderValue ?? info.workspaceValue ?? info.globalValue;
  return typeof value === 'string' && value ? value : undefined;
}

function serverArguments() {
  const args = configuration().get('serverArguments', ['lsp']);
  return Array.isArray(args) ? args.map(String) : ['lsp'];
}

function manifestUrl(channel) {
  return channel === 'nightly'
    ? `${RELEASES}/download/${NIGHTLY_TAG}/server-manifest.json`
    : `${RELEASES}/latest/download/server-manifest.json`;
}

function platformKey() {
  return `${process.platform}-${process.arch}`;
}

function executableName() {
  return process.platform === 'win32' ? 'marran.exe' : 'marran';
}

/** Open an HTTPS response, following GitHub's redirects to the asset host. */
function requestStream(url, redirects = 5) {
  return new Promise((resolve, reject) => {
    const request = https.get(
      url,
      { headers: { 'user-agent': 'Fancryer.marr' } },
      (response) => {
        const status = response.statusCode ?? 0;
        if ([301, 302, 303, 307, 308].includes(status)) {
          const location = response.headers.location;
          response.resume();
          if (!location) {
            reject(new Error(`redirect without a location: ${url}`));
            return;
          }
          if (redirects <= 0) {
            reject(new Error(`too many redirects: ${url}`));
            return;
          }
          let next;
          try {
            next = new URL(location, url).toString();
          } catch (error) {
            reject(error);
            return;
          }
          resolve(requestStream(next, redirects - 1));
          return;
        }
        if (status !== 200) {
          response.resume();
          reject(new Error(`HTTP ${status}: ${url}`));
          return;
        }
        resolve(response);
      },
    );
    request.setTimeout(REQUEST_TIMEOUT_MS, () => {
      request.destroy(new Error(`timeout: ${url}`));
    });
    request.on('error', reject);
  });
}

async function readJson(url) {
  const response = await requestStream(url);
  const chunks = [];
  let size = 0;
  for await (const chunk of response) {
    size += chunk.length;
    if (size > MAX_MANIFEST_BYTES) {
      response.destroy();
      throw new Error('the server manifest is too large');
    }
    chunks.push(chunk);
  }
  return JSON.parse(Buffer.concat(chunks).toString('utf8'));
}

async function download(url, destination) {
  const response = await requestStream(url);
  await fs.promises.mkdir(path.dirname(destination), { recursive: true });
  await pipeline(response, fs.createWriteStream(destination));
}

function sha256(file) {
  return new Promise((resolve, reject) => {
    const hash = crypto.createHash('sha256');
    const stream = fs.createReadStream(file);
    stream.on('error', reject);
    stream.on('data', (chunk) => hash.update(chunk));
    stream.on('end', () => resolve(hash.digest('hex')));
  });
}

/** A cached server is only useful when it is a non-empty regular file. */
function usableFile(file) {
  try {
    const stat = fs.statSync(file);
    return stat.isFile() && stat.size > 0;
  } catch {
    return false;
  }
}

function serverRoot(context) {
  return path.join(context.globalStorageUri.fsPath, 'server');
}

function installDirectory(context, manifest, channel) {
  const version = String(manifest.version).replace(/[^0-9A-Za-z.+-]/g, '_');
  const commit =
    typeof manifest.commit === 'string'
      ? manifest.commit.replace(/[^0-9A-Za-z]/g, '').slice(0, 12)
      : '';
  const releasedOn = String(channel).replace(/[^0-9A-Za-z]/g, '');
  return path.join(
    serverRoot(context),
    [releasedOn, version, commit].filter(Boolean).join('-'),
  );
}

/**
 * Download and install the server for this manifest, unless it is cached.
 *
 * The archive is checked against the SHA-256 in the manifest before it is
 * unpacked, and the executable appears under its final name only through an
 * atomic rename, so a half-finished download is never launched.
 */
function prepareServer(context) {
  if (!prepareInFlight) {
    prepareInFlight = prepareServerOnce(context).finally(() => {
      prepareInFlight = undefined;
    });
  }
  return prepareInFlight;
}

async function prepareServerOnce(context) {
  const channel = serverChannel();
  const manifest = await readJson(manifestUrl(channel));
  if (!manifest || typeof manifest.version !== 'string' || !manifest.version) {
    throw new Error('the server manifest has no version');
  }
  const assets = manifest.assets;
  if (!assets || typeof assets !== 'object') {
    throw new Error('the server manifest has no assets');
  }
  const key = platformKey();
  const asset = assets[key];
  if (!asset || typeof asset.url !== 'string' || typeof asset.sha256 !== 'string') {
    throw new Error(`the ${channel} channel has no server for ${key}`);
  }
  if (!/^https:\/\//i.test(asset.url)) {
    throw new Error(`refusing a non-HTTPS server URL: ${asset.url}`);
  }
  if (!/^[0-9a-f]{64}$/i.test(asset.sha256)) {
    throw new Error(`the manifest has an invalid checksum for ${key}`);
  }

  const directory = installDirectory(context, manifest, channel);
  const executable = path.join(directory, executableName());
  if (usableFile(executable)) {
    return { command: executable, manifest, updated: false };
  }

  await fs.promises.mkdir(directory, { recursive: true });
  const archive = `${executable}.gz.tmp-${process.pid}`;
  const temporary = `${executable}.tmp-${process.pid}`;
  try {
    log(`downloading ${manifest.version} (${key}) from ${asset.url}`);
    await download(asset.url, archive);
    const actual = await sha256(archive);
    if (actual.toLowerCase() !== asset.sha256.toLowerCase()) {
      throw new Error(`checksum mismatch for ${key}`);
    }
    await pipeline(
      fs.createReadStream(archive),
      zlib.createGunzip(),
      fs.createWriteStream(temporary),
    );
    await fs.promises.rm(archive, { force: true });
    if (process.platform !== 'win32') {
      await fs.promises.chmod(temporary, 0o755);
    }
    if (!usableFile(executable) && fs.existsSync(executable)) {
      await fs.promises.rm(executable, { force: true });
    }
    try {
      await fs.promises.rename(temporary, executable);
    } catch (error) {
      // Another window may have installed the same build first.
      if (!usableFile(executable)) throw error;
      await fs.promises.rm(temporary, { force: true });
    }
  } catch (error) {
    await fs.promises.rm(temporary, { force: true }).catch(() => {});
    await fs.promises.rm(archive, { force: true }).catch(() => {});
    throw error;
  }

  log(`installed ${manifest.version} at ${executable}`);
  return { command: executable, manifest, updated: true };
}

/** The newest server for this channel left in global storage. */
async function newestInstalled(context, channel) {
  const root = serverRoot(context);
  let entries;
  try {
    entries = await fs.promises.readdir(root, { withFileTypes: true });
  } catch {
    return undefined;
  }

  const prefix = `${channel}-`;
  const candidates = [];
  for (const entry of entries) {
    if (!entry.isDirectory() || !entry.name.startsWith(prefix)) continue;
    const executable = path.join(root, entry.name, executableName());
    try {
      const stat = await fs.promises.stat(executable);
      if (stat.isFile() && stat.size > 0) candidates.push({ executable, mtime: stat.mtimeMs });
    } catch {
      // Not a server directory.
    }
  }
  candidates.sort((left, right) => right.mtime - left.mtime);
  return candidates[0]?.executable;
}

/** Remove old downloads, keeping the current one and the previous one. */
async function pruneServers(context, keepDirectory) {
  const root = serverRoot(context);
  let entries;
  try {
    entries = await fs.promises.readdir(root, { withFileTypes: true });
  } catch {
    return;
  }

  const older = [];
  for (const entry of entries) {
    if (!entry.isDirectory()) continue;
    const directory = path.join(root, entry.name);
    if (path.resolve(directory) === path.resolve(keepDirectory)) continue;
    try {
      const stat = await fs.promises.stat(directory);
      older.push({ directory, mtime: stat.mtimeMs });
    } catch {
      // Removed by another update.
    }
  }

  older.sort((left, right) => right.mtime - left.mtime);
  for (const { directory } of older.slice(1)) {
    await fs.promises.rm(directory, { recursive: true, force: true }).catch(() => {});
  }
}

async function resolveServer(context) {
  if (manualExecutable()) return manualExecutable();
  if (!autoUpdateEnabled()) return 'marran';

  try {
    const prepared = await prepareServer(context);
    if (prepared.updated) {
      await pruneServers(context, path.dirname(prepared.command));
    }
    return prepared.command;
  } catch (error) {
    log(`managed server unavailable: ${messageOf(error)}`);
  }

  return (await newestInstalled(context, serverChannel())) ?? 'marran';
}

async function startClient(context, command) {
  const folder = vscode.workspace.workspaceFolders?.[0];
  const serverOptions = {
    command,
    args: serverArguments(),
    options: folder ? { cwd: folder.uri.fsPath } : {},
  };
  const clientOptions = {
    documentSelector: [{ scheme: 'file', language: 'marr' }],
    initializationOptions: { interactiveHover: true },
    // Structural hover renders its Source link and alias expanders as command
    // URIs, and aliases as theme-coloured HTML spans.
    markdown: {
      isTrusted: { enabledCommands: HOVER_COMMANDS },
      supportHtml: true,
    },
    middleware: {
      provideHover: provideHoverWithAliases,
    },
  };

  client = new LanguageClient(
    'marr',
    'Mårran Language Server',
    serverOptions,
    clientOptions,
  );
  runningCommand = command;
  context.subscriptions.push(client);
  log(`starting ${command}`);

  try {
    await client.start();
  } catch (error) {
    const detail = messageOf(error);
    log(`could not start ${command}: ${detail}`);
    const choice = await vscode.window.showErrorMessage(
      `Mårran: could not start the language server (${detail}). ` +
        'Set "marr.serverExecutable" to a working marran, or open the Mårran output channel.',
      'Show Output',
    );
    if (choice === 'Show Output') output?.show();
  }
}

async function restartClient(context) {
  const old = client;
  client = undefined;
  runningCommand = undefined;
  if (old) {
    await old.stop();
    old.dispose();
  }
  await startClient(context, await resolveServer(context));
}

async function activationCommand(context) {
  if (manualExecutable()) return manualExecutable();
  if (!autoUpdateEnabled()) return 'marran';

  // Start from a previously downloaded server immediately.  The update check
  // below then runs in the background, so an offline start does not wait for a
  // manifest request that cannot succeed.
  const installed = await newestInstalled(context, serverChannel());
  if (installed) return installed;

  return vscode.window.withProgress(
    {
      location: vscode.ProgressLocation.Notification,
      title: 'Mårran: preparing the language server',
    },
    async (progress) => {
      progress.report({ message: 'downloading the server…' });
      return resolveServer(context);
    },
  );
}

/** Check again in the background and offer a restart when a new build is ready. */
async function checkForUpdate(context) {
  if (manualExecutable() || !autoUpdateEnabled()) return;

  try {
    const prepared = await prepareServer(context);
    if (!prepared.updated) return;
    await pruneServers(context, path.dirname(prepared.command));
    if (prepared.command === runningCommand) return;

    const choice = await vscode.window.showInformationMessage(
      `Mårran: language server ${prepared.manifest.version} is ready.`,
      'Restart',
    );
    if (choice === 'Restart') await restartClient(context);
  } catch (error) {
    log(`update check failed: ${messageOf(error)}`);
  }
}

function promptRestart(context) {
  vscode.window
    .showInformationMessage('Mårran: restart the language server?', 'Restart')
    .then((choice) => {
      if (choice === 'Restart') return restartClient(context);
      return undefined;
    })
    .catch((error) => log(`restart failed: ${messageOf(error)}`));
}

function sourcePosition(value) {
  const number = Number(value);
  return Number.isFinite(number) && number > 0 ? Math.floor(number) - 1 : 0;
}

/** Open a declaration's source file at its one-based line and column. */
async function openSource(file, line, column) {
  if (typeof file !== 'string' || !file) return;
  const position = new vscode.Position(sourcePosition(line), sourcePosition(column));
  await vscode.window.showTextDocument(vscode.Uri.file(file), {
    preview: true,
    selection: new vscode.Range(position, position),
  });
}

function aliasPosition(line, character) {
  const lineNumber = Number(line);
  const characterNumber = Number(character);
  if (
    !Number.isFinite(lineNumber) ||
    !Number.isFinite(characterNumber) ||
    lineNumber < 0 ||
    characterNumber < 0
  ) {
    return undefined;
  }
  return new vscode.Position(Math.floor(lineNumber), Math.floor(characterNumber));
}

/** Toggle one alias occurrence in the current hover and update it in place. */
async function expandAlias(uri, line, character, aliasId, expandedIds) {
  if (typeof uri !== 'string' || typeof aliasId !== 'string' || !client) return;
  const position = aliasPosition(line, character);
  if (!position) return;
  const current = new Set(
    Array.isArray(expandedIds)
      ? expandedIds.filter((id) => typeof id === 'string')
      : [],
  );
  if (current.has(aliasId)) {
    for (const id of Array.from(current)) {
      if (id === aliasId || id.startsWith(`${aliasId}.`)) current.delete(id);
    }
  } else {
    current.add(aliasId);
  }
  const expanded = Array.from(current).sort();

  let markdown;
  try {
    markdown = await client.sendRequest('marr/interactiveHover', {
      uri,
      line: position.line,
      character: position.character,
      expanded,
    });
  } catch (error) {
    log(`interactive hover failed: ${messageOf(error)}`);
    return;
  }
  if (typeof markdown !== 'string' || !markdown) return;

  const editor = vscode.window.visibleTextEditors.find(
    (candidate) => candidate.document.uri.toString() === uri,
  );
  if (!editor || !hoverDecorationType) return;

  const key = hoverKey(uri, position.line, position.character);
  const range = hoverRanges.get(key);
  let anchor = position;
  if (range && range.start.line === position.line) {
    const alternate = !hoverAnchorAlternate.get(key);
    hoverAnchorAlternate.set(key, alternate);
    const offset =
      alternate &&
      range.end.line === range.start.line &&
      range.end.character > range.start.character
        ? 1
        : 0;
    anchor = new vscode.Position(
      position.line,
      range.start.character + offset,
    );
  }

  // The inline hover content is supplied synchronously as a decoration
  // hover message: VS Code runs a synchronous hover pass before the LSP
  // provider answers, and without a synchronous part it hides the old hover
  // for a moment.  That gap lets a moving pointer cancel the update.  The
  // pending LSP request for this anchor is suppressed so the decoration
  // content is not duplicated.
  const decorationRange = range ?? new vscode.Range(position, position);
  const contents = new vscode.MarkdownString(markdown);
  contents.isTrusted = { enabledCommands: HOVER_COMMANDS };
  contents.supportHtml = true;
  suppressedHover = {
    uri,
    line: anchor.line,
    character: anchor.character,
    expires: Date.now() + 2000,
  };
  editor.setDecorations(hoverDecorationType, [
    { range: decorationRange, hoverMessage: contents },
  ]);

  const savedSelections = editor.selections;
  editor.selection = new vscode.Selection(anchor, anchor);
  try {
    await vscode.commands.executeCommand('editor.action.showHover', {
      focus: 'noAutoFocus',
    });
  } catch (error) {
    suppressedHover = undefined;
    log(`could not update hover: ${messageOf(error)}`);
  } finally {
    editor.selections = savedSelections;
    editor.setDecorations(hoverDecorationType, []);
  }
}

/**
 * @param {vscode.ExtensionContext} context
 */
async function activate(context) {
  output = vscode.window.createOutputChannel('Mårran');
  context.subscriptions.push(output);
  hoverDecorationType = vscode.window.createTextEditorDecorationType({});
  context.subscriptions.push(hoverDecorationType);

  context.subscriptions.push(
    vscode.commands.registerCommand('marr.openSource', openSource),
    vscode.commands.registerCommand('marr.expandAlias', expandAlias),
  );

  context.subscriptions.push(
    vscode.workspace.onDidChangeTextDocument((event) => {
      clearHoverState(event.document.uri.toString());
    }),
    vscode.workspace.onDidCloseTextDocument((document) => {
      clearHoverState(document.uri.toString());
    }),
  );

  context.subscriptions.push(
    vscode.workspace.onDidChangeConfiguration((event) => {
      const affected = MANAGED_SETTINGS.some((key) =>
        event.affectsConfiguration(`marr.${key}`),
      );
      if (affected) promptRestart(context);
    }),
  );

  await startClient(context, await activationCommand(context));
  checkForUpdate(context).catch((error) =>
    log(`update check failed: ${messageOf(error)}`),
  );
}

function deactivate() {
  const current = client;
  client = undefined;
  runningCommand = undefined;
  return current ? current.stop() : undefined;
}

module.exports = { activate, deactivate };
