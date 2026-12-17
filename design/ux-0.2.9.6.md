# UX — design for 0.2.9.6

Status: **decided**, 2026-12-17.  Five items ship: coloured diagnostics,
shell completions, better suggestions, `morko list` and semantic tokens.  No
syntax, static semantics, evaluated value or layout changes; every byte the
default writes through a pipe is today's byte, which keeps the differential
gate meaningful.

`morko list` is specified in `design/morko-list.md`; this note does not repeat
it.  Sections 1–4 cover the other four items and what they cost.

## 0. What exists today

- **The renderer is plain text.**  `src/ErrorContext.hs` produces `Text` with
  no escape at all, and every consumer shares it: the command line prints
  `failureText` (`app/Main.hs:249`), the language server answers with the same
  rendering, and the tests compare it byte for byte.
  `Severity(SevError|SevWarning|SevNote)` and `severityText` already exist, but
  no call site emits a warning: the checker reports errors only.
- **The command line is parsed by hand.**  `src/Cli.hs` walks the argument list
  in `parseCliOptions`; there is no option library, so there is no generated
  completion either.
- **Suggestions are partial.**  `src/Suggest.hs` computes optimal string
  alignment distance and is called for a value name (`src/Elaborator.hs:803`),
  a type or alias (`1135`) and, through the loader, for a module that is not
  found (`src/Loader.hs:930`, `951`).  The language server offers two code
  actions for `E0007`: the did-you-mean replacement and an import of the name
  (`src/Lsp/Analysis.hs`, `importSuggestions`).
- **The editor has no semantic tokens.**  `docs/guide/04-editor.md` §3 says so.
  The occurrence table behind references, rename and hover
  (`src/Lsp/References.hs`) already records a span, the spelling, the resolved
  symbol and whether the occurrence is a declaration; `Symbol` carries a
  `DeclKind` (`funct`, `type`, `effect`, `row`, `enum`) and `Lsp.Position`
  turns a span into a UTF-16 range.

## 1. Colour

### 1.1 The policy

```text
--color=auto|always|never        (default: auto)
```

`auto` colours when standard error is a terminal and `TERM` is not `dumb`.
`NO_COLOR` (set to anything) and `CLICOLOR=0` turn colour off; `CLICOLOR_FORCE`
(set to anything but `0`) turns it on; an explicit `--color` wins over all three
variables, in either direction.  When `CLICOLOR_FORCE` and `NO_COLOR` (or
`CLICOLOR=0`) are both set, `CLICOLOR_FORCE` wins: a request for colour is as
explicit as a refusal, and the variable that names colour at all is the stronger
signal.  There is no configuration key: colour is a
property of the output, not of the project, and a flag answers the same question
without a second source of truth.  A pipeline that wants colour writes
`--color=always`; a terminal that wants none writes `NO_COLOR=1`.

`morko` takes the same flag, the same variables and the same palette: one
terminal has one colour scheme, and two renderers with two schemes is a smell
the user sees on every failed `publish`.

### 1.2 Where the decision lives

`app/Main.hs` is the only place that knows the handle: it reads the flag, the
environment and `hIsTerminalDevice stderr` once, and passes a `Style` down.
`app-morko/MorkoMain.hs` does the same for its own standard error, and both
renderers take the `Style` from a shared module so a palette cannot drift.  The
renderer grows a variant that takes it:

```haskell
data Style = Plain | Ansi Palette

data Palette = Palette
  { palError, palWarning, palNote, palCode, palLocation, palGutter
  , palSecondary, palName :: Text
  }

renderDiagnosticWith :: Style -> SourceMap -> Diagnostic -> Text
```

`renderDiagnostic` stays as it is, defined as the `Plain` case, so the server,
the tests and the differential gate keep calling the function they call today.
The style does not travel through `src/Suite.hs`: a `Failure` that was rendered
from diagnostics carries them (and their source map) alongside the plain text,
and the command line paints that pair.  So `Failure.failureText` stays plain for
every caller that reads bytes, the front end keeps returning structured
`FrontendFailure` as it already did, and the one place that knows the handle is
still the one place that decides how to paint.

### 1.3 What is coloured

| Part | Style |
|---|---|
| `error` / `warning` | bold, red / yellow |
| `[E0007]` | dim |
| `-->` and the path | dim |
| the line gutter and `\|` | dim |
| the caret run | the severity colour |
| secondary `-` runs | blue |
| the `= ` prefix of a note | dim |
| a name in `` `backticks` `` inside a message or note | bold |

The quoted source line is not coloured: syntax colour belongs to the editor.
Columns do not move — every escape is inserted around a run of text that is
already there, and nothing is re-wrapped.

### 1.4 Windows

`auto` colours on Windows only when `WT_SESSION` or `TERM` is present, because
an old `conhost` window needs `ENABLE_VIRTUAL_TERMINAL_PROCESSING`, which this
program does not set; the escapes would be printed as text.  `--color=always`
prints them anyway: that is what "always" means.

### 1.5 Tests

- The plain bytes of every existing diagnostic fixture do not move; the suite
  compares them today and keeps doing so.
- New golden bytes: one error with a note and a secondary label under
  `--color=always`; the same fixture under `NO_COLOR`, `CLICOLOR=0`,
  `TERM=dumb`, `--color=never`, and `--color=always` with `NO_COLOR` set.
- The language server's answer contains no `ESC`: it renders with `Plain`.
- A pipe is plain by default: `marran check prog.marr | cat` is byte-identical
  to `--color=never`.

## 2. Completions

```text
marran completions bash|zsh|fish|pwsh
morko  completions bash|zsh|fish|pwsh
```

The command writes a script to standard output and does nothing else: no file is
written, no path is guessed, and the shell's own directory is the user's
business.  The script completes the commands, the flags, their fixed values
(the phases and formats of `dump`, the two engines) and file paths for the
arguments that take one.

Each binary keeps one table in its command-line module — `marranCompletion` in
`src/Cli.hs`, `morkoCompletion` in `src/Morko/Cli.hs`; the generator and the
`--help` text read it, so the synopsis and the generated `commands:` and
`options:` sections cannot drift from the words the shells offer.  A test
requires every entry of the table to appear in every generated script.  The scripts are static: completing package
names would need a hidden command, a network read or a cache, and a flag that
selected it without implementing it would be a dead option.  Package-name
completion is a candidate for a later release with its own command.

bash, zsh and fish are checked here with their own syntax checkers
(`bash -n`, `zsh -n`, `fish -n`); the PowerShell script is generated and
reviewed, not executed by this machine.

## 3. Suggestions

Additions to the existing did-you-mean machinery, all as notes on errors that
already exist:

- a typo in an **effect** name and in a **declared row** name;
- a typo in a **constructor** in a pattern;
- a typo in a **module** name in an `import` (the loader already computes the
  candidates it looked for);
- **declared but not exported**: when the name exists in the imported module and
  is private, say that instead of offering a did-you-mean for some other name;
- **qualified hint**: when the name is reachable only as `M.name` because the
  module is imported under an alias, say which spelling to write.

One addition is not a note but a change to where the editor looks.  The
add-import action today walks `progSources`, the modules of the checked program,
so a module that nothing imports yet cannot be suggested — precisely the case a
new file hits.  The loader gains an enumeration of the modules a project has on
disk (the module directories of the project and of its dependencies, one
`*.marr` per module name); the action offers those too, and the check still
loads nothing extra.

No new warnings in this release: `SevWarning` has no producer, and introducing
one forces a decision this note does not make — whether a warning changes
`check`'s exit code, whether `run` prints it, how it is silenced, and whether CI
fails on it.

## 4. Semantic tokens

### 4.1 Coverage

Tokens are for **names only**.  Keywords, operators, literals, strings and
comments stay with the TextMate grammar the extension ships: the grammar is good
at structure, the server is good at meaning, and a partial token set is legal
(LSP paints what it is given and leaves the rest to the grammar).  A token that
cannot be resolved is not sent.

### 4.2 The legend

| Name | Kind | Modifiers |
|---|---|---|
| a `val` whose type is not an arrow | `variable` | `declaration`, `readonly` |
| a `val` whose type is an arrow | `function` | `declaration` |
| a function, lambda or handler parameter | `parameter` | `declaration` |
| a block `val` or `var`, a `let` binder, a pattern binder, an `as` name | `variable` (`val` and `imm` also `readonly`) | `declaration` |
| a declared type or alias | `type` | `declaration` |
| an enum | `enum` | `declaration` |
| a constructor | `enumMember` | `declaration` |
| a record field in a projection or a literal | `property` | `declaration` |
| a type, effect or row variable | `typeParameter` | `declaration` |
| a declared effect | `type` | `declaration` |
| a declared row | `typeParameter` | `declaration` |
| `M` in `M.name`, and the module of an `import` | `namespace` | `declaration` for the import |
| a built-in type or effect | its kind | `defaultLibrary` |

The legend is the standard one, not a custom one.  The `lsp` package hard-codes
`defaultSemanticTokensLegend` when it advertises the provider, so a server
cannot add an `effect` or `row` kind, and an extension that mapped such kinds
through `semanticTokenScopes` would be describing a legend the server never
sends.  An effect is painted as the `type` it behaves like; a row is painted as
the `typeParameter` it abstracts.  The extension therefore ships unchanged.

`readonly` is the honest modifier for a `val`; a `var` binding carries no
modifier.  A `val` holding an arrow is a `function` and not `readonly`: the
thing that is read-only is the name, and the function is what a reader wants to
see there.

### 4.3 The walk

The occurrence table is the base, and it needed three gaps closed:

- a constructor was declared with the span of its whole `enum`
  (`declareTop constructor KindFunct sp`), so a token built from it painted the
  enum's name;
- a record field was dropped (`Ast.NPropAccess e _` walked `e` only), and so
  was the alias in `M.name`;
- an `as` binder and a nested pattern recorded the span of the pattern rather
  than the name token.

So `Lsp.References` widens to every name token with its own span.  `Symbol`
gains `Constructor FilePath Text`, `Field FilePath Text Text` and
`TypeVariable FilePath Int Text` (record shape, field and a signature's type,
effect or row variable); `DeclKind` does not change, because constructors are
values in the published namespace and fields and variables are not published at
all, so `ilyn` keeps its current shape.  Widening the walk also fixes two rename
gaps — a constructor and a record field — as a consequence, not as a separate
feature.

`Field` is structural: the middle text is the pretty-printed, closed record type
without its pending row, so two records with the same fields and mutability are
the same shape and a projection and the literal it reads agree.  The typed
program supplies the shape for a projection or a literal, keyed by the
expression the field is read from or written to; a record type annotation
computes the same text from its own syntax.

A local's category travels with its binding, not with the name: `val`, `imm`,
`var`, a `let` binder, a pattern binder and an `as` name are variables
(`val` and `imm` also `readonly`); a function parameter, a lambda parameter and
a handler argument are parameters.

A type, effect or row variable is bound where its signature lists it, in a
scope of its own: it resolves in a type, effect or row position and never in a
value position, and its uses carry the same `typeParameter` token as its binder.

A name that no declaration or import resolves is not sent.  The qualifier in
`M.name` and the module of an `import` have no declaration, so they are lexical
tokens: the first is a namespace, the second a namespace with `declaration`.
Built-in type and effect names resolve to nothing either, so they are
recognised by spelling and carry `defaultLibrary`.

### 4.4 Wire and refresh

`textDocument/semanticTokens/full` only; no `range` and no `delta` variant in
this release, so the server does not advertise them.  Tokens are sorted by
position and delta-encoded; the length of a token is the UTF-16 length, which
`Lsp.Position` already computes.  `resultId` is the hash of the file the last
check read.  After a recheck the server sends
`workspace/semanticTokens/refresh` when the client advertised
`workspace.semanticTokens.refreshSupport`, so colours follow an edit even when
the editor does not ask again.

### 4.5 A file that does not check

Tokens come from the elaborated program, which `analysisOfElaborated` keeps even
when the checker fails: a type error leaves the colouring in place, as hover
already works there.

## 5. What stays out

- **Warnings**: no code emits one, and the exit-code policy is a decision of its
  own (§3).
- **Structural refactorings** — extract a function, inline, move a declaration,
  rename a module with its file: they need to print code, and `src/Format.hs`
  prints nothing from a parsed value by design.  The route that keeps D24 is a
  splice: take the token ranges of the moved subtree, insert tokens for the new
  header and the call, and hand the sequence to `Format`, so literals and
  comments travel with their spans.  They are `0.3.5`, after protocols.
- **Dynamic completion** of package names (§2).
- **A colour key** in `marr.av` (§1.1).
- **`--format json`** for `morko list` (`design/morko-list.md` §7).

## 6. Decisions

| # | Decision | Date |
|---|---|---|
| U1 | Semantic tokens ship in `0.2.9.6`, not in a later release. | 2026-12-17 |
| U2 | Structural refactorings are not part of `0.2.9.6`; they come after the 0.2 line, with the token-splice printer as the route. | 2026-12-17 |
| U3 | Colour is chosen by `--color=auto|always|never` plus `NO_COLOR`, `CLICOLOR`, `CLICOLOR_FORCE`; the flag wins, and there is no configuration key. | 2026-12-17 |
| U4 | On Windows `auto` colours only when `WT_SESSION` or `TERM` is present. | 2026-12-17 |
| U5 | Completions are `marran completions <shell>` and `morko completions <shell>`, for bash, zsh, fish and PowerShell, static, table-driven, written to standard output. | 2026-12-17 |
| U6 | Suggestions gain effects, rows, constructors, imported module names, "declared but not exported" and the qualified hint; the add-import action also offers modules that are on disk but not yet in the checked program. | 2026-12-17 |
| U7 | Tokens cover names only; structure stays with the TextMate grammar. | 2026-12-17 |
| U8 | The legend is the standard one: an effect is a `type` and a declared row a `typeParameter`; no custom kind and no `semanticTokenScopes` contribution, so the extension ships unchanged. | 2026-12-17 |
| U9 | The occurrence walk is widened to every name token, with `Symbol` gaining constructors, fields and signature type variables; `DeclKind` and `ilyn` do not change. | 2026-12-17 |
| U10 | No warning channel in `0.2.9.6`. | 2026-12-17 |
| U11 | `morko` takes the same palette, the same `--color`, the same variables, from a shared module. | 2026-12-17 |
| U12 | Structural refactorings are `0.3.5`, after protocols. | 2026-12-17 |

## 7. Exit criteria

- `marran check` writes colour when standard error is a terminal or
  `--color=always` is given, and plain bytes under `NO_COLOR`, `CLICOLOR=0`,
  `TERM=dumb`, `--color=never` or a pipe; the server never emits an escape.
- `marran completions bash|zsh|fish|pwsh` and `morko completions ...` print
  scripts that mention every command and flag of the table; `bash -n`, `zsh -n`
  and `fish -n` accept their scripts.
- A typo in an effect, a row, a constructor and an imported module gets a note; a
  private name reports "declared but not exported"; the qualified hint appears
  for a name that is reachable only as `M.name`; the add-import action offers a
  module nothing imports yet.
- A fixture file yields the expected token stream: kinds, modifiers, offsets and
  lengths, and no token for an unresolved name; the stream is delta-encoded as
  LSP requires; the server refreshes after a recheck.
- `morko list` meets the criteria of `design/morko-list.md` §10.
- `marran fmt --check app packages` is clean, the suite passes, and the
  differential gate is unchanged when output is not a terminal.
