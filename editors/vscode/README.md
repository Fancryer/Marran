# Mårran for VS Code

A minimal client for the Mårran language server.  It starts `marran-exe lsp`
over stdio and connects diagnostics, hover, go to definition, completion and
document symbols for files with the `marr` language id.

Syntax highlighting is not part of this client; install the existing
`fancryer.marr` grammar next to it if you want it.

## Requirements

- VS Code 1.80 or newer;
- a `marran-exe` that contains the `lsp` command on `PATH`, or an absolute
  path in the `marr.serverExecutable` setting.

## Build and run

```sh
cd editors/vscode
npm install
```

Then open this directory in VS Code and press <kbd>F5</kbd> to start an
Extension Development Host, or package it with `npm run package`.

## Settings

| Setting | Default | Meaning |
|---|---|---|
| `marr.serverExecutable` | `marran-exe` | the executable that provides `lsp` |
| `marr.serverArguments` | `["lsp"]` | arguments passed to it |

The first workspace folder is the server's project root, so `marr.av` and the
bundled modules are resolved from there.
