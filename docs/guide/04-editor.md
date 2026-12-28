# The editor and the language server

The compiler contains its own language server.  The VS Code extension is a
client for it; any editor that speaks the Language Server Protocol can use the
same server, and the command line works on its own.

## 1. What runs where

`marran lsp` is the server.  It reads JSON-RPC frames from standard input
and writes them to standard output, and it writes its own tracing to standard
error, so it must be started by an editor rather than used from a terminal.

The workspace folder the editor announces is the project root: the server
changes to that directory, so imports and `marr.av` are found the same way as
for `run` and `check`.  A check covers the open document and everything it
imports, and the server keeps a bounded cache of whole-program analyses; a
change still rechecks the whole program after a short delay.

## 2. Install and start

Install **Mårran Language Support** (`Fancryer.marr`) from the Marketplace, or
from a terminal:

```marr-sh
code --install-extension Fancryer.marr
```

Then open a folder that contains `.marr` files.  The extension starts the
server on demand, and the first start downloads the matching server build into
VS Code's global storage if it is not there yet (see
[Installation §5](01-installation.md#5-install-the-editor-extension)).  The
**Mårran** output channel in the panel shows what the client and the server
did.

Av files have a separate syntax-only extension, **Mårran Av**
(`Fancryer.marr-av`).  It highlights the configuration profile in `.av` files
(`marr.av`, `morko.av` and registry entries and pages) and the strict
interface profile in `.ilyn`, `morko.lock` and the `marr.bamse` index.  It
starts no language server and does not validate a schema.

## 3. What the editor gives you

| Feature | Behaviour |
|---|---|
| Diagnostics | errors and warnings for the open document and the files it imports, placed at the token that caused them |
| Hover | the inferred type of an expression, the declared scheme of a top-level name, the type of a local binding, or a one-line description of a built-in type or effect |
| Go to definition | jumps to the declaration's name token; a standard-library declaration opens from the source compiled into the server |
| References | every use of a top-level or local name, with or without its declaration |
| Rename | renames a value or a type; a built-in is refused and an `import ... as` renames the imported spelling, not the alias |
| Code actions | for `E0007`, the did-you-mean replacement and an import of a name another module publishes; a module the project has on disk is offered even when nothing imports it yet |
| Completion | declarations in scope and built-ins |
| Semantic tokens | names coloured by their resolved kind: types, enums, constructors, fields, parameters, variables, functions, effects and rows |
| Document symbols | top-level declarations, with the name token as the selection |
| Formatting | the whole document in the canonical layout of `marran fmt`; a document that does not parse is left alone |

Unused-binding warnings are opt-in through `warnings.unused` in `marr.av`
(see [the warning groups](../reference-manual/12-cli.md#125-unused-warnings)); the server reads
those settings too.  An enabled warning appears in the problem list with
severity Warning, tag Unnecessary and source `marran`, and has no error code.
Warnings never stop a check or a run.

Formatting is the same layout `marran fmt` writes to a file: width 90, a
construct that fits on one line, and a fixed shape for `if`/`else`, the arms of
`match` and `handle`, blocks and lambdas; a comment and a blank line stay where
the author put them.  The server answers `textDocument/formatting`; formatting
a save is the editor's setting, not the server's.  In VS Code:

```json
{
  "[marr]": {
    "editor.formatOnSave": true
  }
}
```

Hover and go to definition answer only on a name token, so a word inside a
comment or a string is not mistaken for a name.  A parameter, `val`, match
pattern or handler argument shadows a top-level name of the same spelling, and
hover describes the local binding.  A built-in type or effect has no
declaration to show, so hover gives the guide's one-line description instead:
`String — text`, `Output — writes text to the output`.  `Bytes` says the same
whether it was written bare or imported from `std.text`, because the checker
reads the spelling as the native byte string in either case.

The source of a standard-library module is compiled into the server.
Go to definition writes the file it needs to the user's cache — on Unix
`$XDG_CACHE_HOME/marr/stdlib/<version>/`, usually `~/.cache/marr/stdlib/`, and
on Windows `%LOCALAPPDATA%\marr\stdlib\<version>\` — and opens that copy, so
the declaration is in a real file even though the project has no `packages/`
tree.  A source file that exists in the project is opened where it is.

!!! note "Highlighting has two layers"

    The TextMate grammar paints structure, keywords and literals.  On top of it
    the server sends semantic tokens for names only, resolved against the
    checked program: a declared type is a type, a constructor is an enum
    member, a record field is a property, and a name the language provides
    carries the `defaultLibrary` modifier.  An imported `Bytes` is painted as
    the native type it elaborates to, exactly like `String`.  A name the server
    cannot resolve is left to the grammar.  The tokens come from the analysis
    of the last check, so a file that does not type-check still colours the
    names its declarations resolve.

## 4. Settings

| Setting | Default | Meaning |
|---|---|---|
| `marr.serverExecutable` | `marran` | run this executable instead of the managed download; a relative name is looked up on `PATH` |
| `marr.serverArguments` | `["lsp"]` | arguments passed to the server |
| `marr.serverChannel` | `stable` | `stable` follows compiler releases; `nightly` follows the rolling development build |
| `marr.serverAutoUpdate` | `true` | download the managed server and check for updates |

Setting `marr.serverExecutable` at any scope turns the managed download off.
That is the right choice when you built the compiler yourself:

```json
{
  "marr.serverExecutable": "/home/you/.local/bin/marran"
}
```

## 5. Channels and updates

The `stable` channel reads the server manifest attached to the latest compiler
release.  The `nightly` channel reads the `server-latest` prerelease, which is
rebuilt from the development branch.  The manifest lists the version, the
commit, the archive for each platform, and its SHA-256.

The extension verifies the checksum before unpacking and installs the new
server atomically, so an interrupted download cannot leave a half-installed
binary.  It checks for a newer build in the background and offers a
**Restart** button when one is ready.  Turning `marr.serverAutoUpdate` off
keeps whatever server is already installed and stops the background check.

If no managed server and no configured executable are available, the extension
falls back to `marran` on `PATH`.

## 6. Troubleshooting

**The editor shows no diagnostics.**  Open the **Mårran** output channel and
**Developer: Show Logs → Extension Host**.  Check that `marran lsp` starts
by hand and waits for input; a server that exits immediately explains an empty
problem list.

**The extension cannot download a server.**  The `stable` channel is empty
until a compiler release publishes server assets.  In that case install a
server manually, point `marr.serverExecutable` at it, or switch to `nightly`.
Check that the machine can reach `github.com` and
`objects.githubusercontent.com`.

**A new server was installed but the old one is still running.**  Accept the
restart prompt, or reload the window.  A running server keeps the executable
it was started with.

**The server does not start on Linux.**  The prebuilt executable needs glibc
2.35 or newer and `libgmp10`; build from source on an older distribution.

## 7. Next

Chapter 5, *Programs, modules and imports*, leaves the editor and starts the
language.
