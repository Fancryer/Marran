# Mårran Language Support

Editor support for [Mårran](https://github.com/Fancryer/Marran): syntax
highlighting for `.marr` files and a client for the `marran lsp` language
server.

## Features

- Syntax highlighting for modules, declarations, effects, rows, enums,
  patterns, comments, strings, numbers and built-in types.  Effect and row
  constructors and the operation at the head of a handler clause are
  highlighted too.
- Diagnostics for the open document and the files it imports, reported at the
  token that caused them.
- Hover with the type of the expression, the declared scheme of a top-level
  name, or the type of a local binding.  A name that shadows a built-in
  describes itself, and the hover covers the exact name token.
- Go to definition for resolved names, selecting the declaration's name token.
- References to a name, and rename of a value or type, across the whole
  checked program.
- Code actions for an undefined name: the did-you-mean replacement and an
  import of a name another module publishes.
- Completion for declarations and built-ins.
- Document symbols for top-level declarations, with the name token as the
  selection range.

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

This writes a `.vsix` file.

## Publishing

Marketplace personal access tokens are retired on 1 December 2026. This
extension publishes through [Trusted
Publishing](https://code.visualstudio.com/api/working-with-extensions/publishing-extension#publish-with-github-actions-and-trusted-publishing):
GitHub Actions exchanges a short-lived OpenID Connect token for a Marketplace
session, so no long-lived secret is stored.

The workflow is `.github/workflows/publish-vscode.yml`. Configure the policy
once on the [publisher management page](https://marketplace.visualstudio.com/manage):

- open the `Fancryer` publisher and select **Trusted Publishing**;
- create a policy with repository owner `Fancryer`, repository `Marran`,
  workflow `publish-vscode.yml`, and an empty environment.

Then tag the release commit whose `editors/vscode/package.json` version is
`0.1.1`:

```sh
git tag vscode-v0.1.1
git push origin vscode-v0.1.1
```

The tag starts the workflow, which verifies the tag against `package.json`,
installs the locked dependencies, and runs `vsce publish --oidc`. The workflow
can also be started from the Actions tab after it reaches the default branch.

Alternatively, `npm run package` writes a `.vsix` file that you can upload
through **New extension** or **Update** on the publisher management page. This
needs no token at all and is the quickest way to publish the first version.

## Development

Run `npm install` once, then `npm run build`. The extension entry point is the
bundled `dist/extension.js`, and `npm run package` rebuilds it through the
`vscode:prepublish` script.

Open this directory in VS Code and press <kbd>F5</kbd> to start an Extension
Development Host. Open the project folder in the new window and set
`marr.serverExecutable` if the executable is not on `PATH`.
