# Mårran Language Support

Editor support for [Mårran](https://github.com/Fancryer/Marran): syntax
highlighting for `.marr` files and a client for the `marran lsp` language
server.

## Features

- Syntax highlighting for modules, declarations, effects, rows, enums,
  patterns, comments, strings, numbers and built-in types.
- Diagnostics for the open document and the files it imports.
- Hover with the inferred type.
- Go to definition for resolved names.
- Completion for declarations and built-ins.
- Document symbols for top-level declarations.

Semantic tokens (LSP semantic highlighting) are not implemented yet; the
colours come from the TextMate grammar.

## Requirements

The language server is part of the Mårran compiler, not of this extension.
Install `marran-exe` and make sure it provides the `lsp` command:

```sh
marran-exe lsp
```

If `marran-exe` is not on `PATH`, set its absolute path in
`marr.serverExecutable`.

## Settings

| Setting | Default | Meaning |
|---|---|---|
| `marr.serverExecutable` | `marran-exe` | the executable that provides `lsp` |
| `marr.serverArguments` | `["lsp"]` | arguments passed to it |

The first workspace folder is the server's project root, so `marr.av` and the
bundled modules are resolved from there.

## Building

Node.js 22 or newer is required by the current `@vscode/vsce`.

```sh
cd editors/vscode
npm install
npm run package
```

This writes a `.vsix` file. To publish it, use a Marketplace personal access
token for the publisher account:

```sh
npm run publish -- -p <personal-access-token>
```

## Development

Run `npm install` once, then `npm run build`. The extension entry point is the
bundled `dist/extension.js`, and `npm run package` rebuilds it through the
`vscode:prepublish` script.

Open this directory in VS Code and press <kbd>F5</kbd> to start an Extension
Development Host. Open the project folder in the new window and set
`marr.serverExecutable` if the executable is not on `PATH`.
