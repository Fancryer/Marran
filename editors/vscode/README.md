# Mårran Language Support

Editor support for [Mårran](https://github.com/Fancryer/Marran): syntax
highlighting for `.marr` files and a client for the Mårran language server.
The extension and its `.marr` language icon use the compact Mårran emblem with
the M formed by stars.

## Features

- Syntax highlighting for modules and imports (including the `@native` and
  `@package` scope markers, aliases and `[_]`), declarations, effects, rows,
  enums, opaque and foreign declarations, `using`, patterns, comments,
  strings, numbers, built-in types and the C scalar types.  Effect and row
  constructors and the operation at the head of a handler clause are
  highlighted too.
- Diagnostics for the open document and the files it imports, reported at the
  token that caused them.
- Structured hover for declarations, types, effects, enums, constructors,
  operations, fields, natives and built-ins: signature, `Defined in`,
  documentation, native examples and a clickable `Source` link, plus the type
  of expressions, local bindings and syntax targets.  Type aliases in a
  signature are clickable and expand one level in place.  A name that shadows
  a built-in describes itself, and the hover covers the exact name token.
- Go to definition for resolved names, selecting the declaration's name token.
- References to a name, and rename of a value or type, across the whole
  checked program.
- Code actions for an undefined name: the did-you-mean replacement and an
  import of a name another module publishes.
- Completion for declarations and built-ins.
- Document symbols for top-level declarations, with the name token as the
  selection range.
- Semantic tokens for resolved names: types, enums, constructors, fields,
  parameters, variables, functions, effects and rows.
- Formatting for the whole document in the canonical layout of `marran fmt`;
  a document that does not parse is left alone.

Highlighting has two layers: the TextMate grammar paints structure, keywords
and literals, and the language server adds semantic tokens for names it
resolves.  A name the server cannot resolve keeps the grammar's colour.

## Requirements

The language server is part of the Mårran compiler, not of this extension.
By default the extension downloads the matching `marran` from the
[GitHub releases](https://github.com/Fancryer/Marran/releases) into its global
storage on first use and keeps it up to date.  The archive is checked against
the SHA-256 in `server-manifest.json` before it is launched.

The extension needs network access the first time it prepares a server, and
when it checks for a newer build.  If that is not possible, install
`marran` yourself and set `marr.serverExecutable` to its path; a configured
executable disables the managed download.  Without either, the extension falls
back to `marran` on `PATH`.

## Settings

| Setting | Default | Meaning |
|---|---|---|
| `marr.serverExecutable` | `marran` | run this executable instead of the managed download; a relative name is looked up on `PATH` |
| `marr.serverArguments` | `["lsp"]` | arguments passed to the server |
| `marr.serverChannel` | `stable` | `stable` follows compiler releases; `nightly` follows the newest development build |
| `marr.serverAutoUpdate` | `true` | download the managed server and check for updates |

The first workspace folder is the server's project root, so `marr.av` and the
bundled modules are resolved from there.

## Server updates

A stable release tag such as `v0.2.5.2` publishes one asset per platform plus a
`server-manifest.json`.  The `stable` channel reads the latest stable release;
the `nightly` channel reads the rolling `server-latest` prerelease.  When a new
build is installed, the extension offers to restart the language server.

Setting `marr.serverExecutable` at any scope, or turning off
`marr.serverAutoUpdate`, leaves server management to you.
