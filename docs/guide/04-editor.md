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
| Hover | structured documentation for declarations, types, effects, enums, constructors, effect operations, record fields, module headers, natives and built-ins: signature, `Defined in`, documentation, native examples and a `Source` link; also the type and range of expressions, local bindings and syntax targets |
| Go to definition | jumps to the declaration's name token; a standard-library declaration opens from the source compiled into the server |
| References | every use of a top-level or local name, with or without its declaration |
| Rename | renames a value or a type; a built-in is refused and an `import ... as` renames the imported spelling, not the alias |
| Code actions | for `E0007`, the did-you-mean replacement and an import of a name another module publishes; a module the project has on disk is offered even when nothing imports it yet |
| Completion | declarations in scope and built-ins |
| Semantic tokens | names coloured by their resolved kind: types, enums, constructors, fields, parameters, variables, functions, effects and rows |
| Document symbols | top-level declarations, with the name token as the selection |
| Formatting | the whole document in the canonical layout of `marran fmt`; a document that does not parse is left alone |
| Language icon | the Explorer and tabs show the compact Mårran emblem when the active file icon theme has no `.marr` icon |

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

### 3.1. Structured hover

Hover starts with a canonically formatted signature or declaration in a fenced
`marr` code block, so the editor highlights it with the Mårran grammar.  The
remaining sections appear in this fixed order, each omitted when there is
nothing to show:

1. a `Defined in ...` line — `Defined in <module path>` for a project
   declaration, `Defined in <module> (<package> <version>)` for a package
   declaration, `Defined in @native <module>` for a native name and
   `Defined in builtins` for a language built-in;
2. the full documentation comment attached to the declaration, shown as plain
   text;
3. an `Examples` section for native declarations, preserving code blocks and
   text blocks in their original order;
4. a clickable `Source` link that opens the declaration's file and position,
   omitted when no source location exists.  The link calls the VS Code
   extension command `marr.openSource` with an absolute file path and the
   one-based line and column; a standard-library source is materialised from
   the server first, like go to definition.

Signatures are laid out with explicit line breaks at the canonical width
(90 columns), using the same break points as `marran fmt`, so long types and
declarations do not rely on the editor's soft-wrap.

The signature is the declaration's source spelling, so local type aliases
stay named instead of being expanded; this applies to declarations, record
fields, enumeration constructors and effect operations.  Bound type
parameters are printed bare while effect and row variables keep their
backtick.  Project and package declarations, types, effects, row aliases,
enumerations and their constructors, effect operations, record fields, module
headers, native names and built-ins all use this structure.

In VS Code, transparent type aliases in a signature are clickable.  Clicking
an alias expands that occurrence by one level in place, substituting its type
arguments and leaving every other alias collapsed; aliases inside the
expansion are clickable too, and clicking an expanded alias collapses it.
After every toggle the signature is reformatted with the same explicit line
breaks at the canonical width, so the hover stays readable instead of
scrolling horizontally, and the whole signature block shares one code
background padded to a stable width so it does not shrink-wrap when aliases
expand.  The update replaces the hover content in place instead of hiding and
reopening it, so moving the mouse during the update does not dismiss the
panel, and expansion state does not survive after the hover closes.  The
extension sets the Marran language default `editor.hover.above` to `false`, so
the panel opens below the line and grows downward in place instead of jumping
sides when it expands; an explicit user setting still wins.  The interactive signature uses theme-coloured HTML spans
instead of the grammar-highlighted fenced block, so its token colours follow
the active theme.  Other editors keep the fenced `marr` block.  A re-export shows the
declaring module and package, its documentation and its `Source` location, not
the module that re-exported it.  A local binding or an ordinary expression
stays a code-only type hover, without `Defined in`, documentation or links.

Hover also answers on syntax positions that are not names: `if` on the whole
`if` expression, `then`/`else` on their branches, `match` on the whole
`match`, a guard `if` on its `Boolean` guard expression, an individual pattern
in `match`, `let`, a lambda or a comprehension, `=>` on the whole right-hand
side of a match or handler clause, `handle`/`under` on the whole `under`
expression, `to` in `under … to BLOCK handle` on the handled block, handler
`then` on `then x`, the operation and argument names of a handler clause on
their own tokens, and `let`/`in` or `using`/`in` on the whole expression.
Each segment of a path expression such as `r@f1@f2` answers on its own token,
including paths on the left of `:=`; a field segment shows its field
documentation when it has one.  A field name in a record pattern in `match`
also answers with the field's type, documentation, provenance and `Source`, and
the rest of a nested pattern answers with its pattern type.  Pending effect rows are kept in every type
hover.  `match … to` has no special hover on `to`, `resume` has no keyword
hover, and branch-start `|` in a match clause is not a hover target in this
release.

The same structured text is available from the command line: `morko doc NAME`
(or `marran doc NAME`) prints it for a project declaration or a cached
dependency, using the declaration forms `name`, `M::name` and
`pkg::M::name`.  `morko docs --out DIR` writes the documentation artifact for
the whole package; the registry site renders it beside signatures.

Go to definition still answers only on a name token, so a word inside a
comment or a string is not mistaken for a name.  A parameter, `val`, match
pattern or handler argument shadows a top-level name of the same spelling, and
hover describes the local binding.  `Bytes` says the same whether it was
written bare or imported from `std.text`, because the checker reads the
spelling as the native byte string in either case.

### 3.2. Documentation comments

Every `//|` line comment and every `/| … |\` block comment is a candidate
documentation comment; position decides whether it is one.  A run of adjacent
`//|` lines immediately above a declaration, enumeration case, effect
operation, record field or `module` header is that declaration's
documentation.  A single `/| … |\` block immediately above it works the same
way, keeping its paragraphs and relative indentation.  A blank line between the
comment and the declaration breaks the attachment, and a line run and a block
comment are never combined: when both stand next to the declaration, the
nearest single group is the documentation and the other is an ordinary
comment.  Comments anywhere else — inside a body, between statements or after
an expression — are ordinary comments and do not appear in hover or in the
interface.

```marr
//| Geometry primitives.
module Geometry

//| A point in the plane.
/|
  The coordinates are integers in the same units as the drawing surface.
  Blank lines and relative indentation are kept in the description.
|\
type Point = #{
  //| Horizontal coordinate.
  var x : Int;
  //| Vertical coordinate.
  var y : Int;
}

//| The result of a lookup.
enum Lookup
//| The key was found.
| Found (value String)
//| The key is absent.
| Missing

//| A small key-value store.
effect Store
  //| Returns the stored value for a key.
  read : String -> Int
end
```

The module header's own comment, the type's comment and each field's, case's
and operation's comment are independent: the type's doc does not include its
fields' docs, and a case or operation shows its own doc when hovered.  A
single-line record has no place for a per-field comment, so its fields have no
docs.  Documentation is plain text, without markup; every renderer escapes it,
so a package-supplied comment cannot inject Markdown or HTML into hover, the
site or a terminal.  `doc` is stored in the `ilyn` interface (format version 4)
but is excluded from `publicHash`, so fixing a typo in a comment does not
change a module's public identity.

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
