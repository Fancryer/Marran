# Release notes

This page is generated from [`CHANGELOG.md`](https://github.com/Fancryer/Marran/blob/0.3/CHANGELOG.md)
by `docs/tools/release_notes.py`, so the site and the GitHub release pages share
one source.  Each release heading below corresponds to one published release.

## 0.3.0.9 - 2027-01-02

Release candidate for the `0.3.0` line: versioned documentation, formatted and
interactive hover, and a small standard-library refresh.

- Documentation is versioned from this release.  `mike` deploys each `0.x.y`
  line to the `docs-archive` branch with the `latest` alias and a root
  redirect; the documentation workflow derives the line from `package.yaml`,
  checks pull requests with `mkdocs build --strict`, and assembles the Pages
  artifact from the archive branch.  `0.x.y.z` milestones update their line in
  place and receive a separate version only for an unexpected change.
- Structured hover signatures are formatted by the language server with
  explicit line breaks at canonical width 90 and the formatter's break rules,
  shared by LSP hover, `morko doc` and the registry site.  Declarations,
  record fields, constructors and effect operations keep source-spelling type
  aliases instead of elaborating them.
- The VS Code extension (0.1.10) renders a signature with expandable
  transparent type aliases as theme-coloured HTML.  Clicking an alias expands
  that occurrence by one level with type-argument substitution, nested aliases
  stay clickable, and clicking an expanded alias collapses it.  The expanded
  signature is reflowed with explicit breaks, its single code background keeps
  a stable width, and the hover content is replaced in place without a
  hide/reopen gap, so moving the pointer during an update does not dismiss it.
  The extension defaults `editor.hover.above` to `false` for Marran; other
  clients and signatures without aliases keep the fenced `marr` block.
- `time` exposes public validators `validate`, `validate_date`,
  `validate_clock`, `is_leap` and `days_in_month` (returning `Maybe[Int]`) and
  strict ISO 8601/RFC 3339 parsers `parse_iso8601` and `parse_rfc3339`;
  `validate` rejects offsets outside `-23:59..+23:59` with
  `offset_minutes is not in -23:59..+23:59`.
- The standard library adds `bytes::ends_with`, `is_empty` for `array`, `map`
  and `set`, `list::find_index` and `list::index_of`, `file::copy` (bytes
  only, replacing the target), and `format::fixed : Int -> Float -> Builder`
  (exact decimal places, halves away from zero, `NaN`/`Infinity` as `show`).
  `random::shuffle` assigns independent random keys and sorts them, giving
  O(n log n) comparisons while keeping its signature.  Template specifiers and
  `args` short options remain out of scope.
- The eight standard-library packages move to version `0.3.0.9` with compiler
  range `>=0.3.0.9 <0.4.0` and exact `=0.3.0.9` dependency pins.  The `ilyn`
  format version 4, BAMSE `formatVersion` 4 and `builtinVersion` 3,
  `morko.lock` version 2 and docs version 1 are unchanged; `compilerVersion`
  is `0.3.0.9`, so artifacts from earlier compilers are stale.
- The documentation site gains a shared wordmark hero on the home and manual
  pages, the VS Code extension gains its emblem and light/dark language icon
  for `.marr` files, and the Pygments lexer recognises the current keywords,
  negative numeric literals and package/module qualifiers.  Guide chapter 4,
  chapter 16, the standard-library reference, the reference manual, the hover
  and release design records and the extension changelog cover the release.

## 0.3.0.8 - 2027-01-01

Record patterns in `match` and qualified infix names.

- `match … to` clauses accept record patterns `#{name; name = pattern; ...}`
  without `val`/`var`/`imm` qualifiers or `: T` annotations.  Without `...` a
  pattern is exact and requires exactly the named fields; a trailing `...`
  after `;` makes it partial and ignores fields not named.  `...` may appear
  only last and `#{...}` with no named field is rejected.  A field pattern
  after `=` may be any match pattern, including refutable literals,
  constructors, arrays and `val`; aliases, alternatives and guards work as
  usual.  `let` record patterns keep their existing qualifier form.
- Record-pattern matching forces the subject to WHNF and charges its record
  pending row once.  A plain field binder aliases the field cell without
  forcing it, a nested pattern forces only when it needs the value, and
  touching a `var` field costs `Read`.  A binder of a `var` field is a mutable
  alias: assigning it updates the field, the right-hand side sees the old
  value, `_` declines the field without a read, and an alias around a
  destructuring keeps the mutable field alias.  A binder of a `val` or `imm`
  field is immutable.  Duplicate fields or binders and same-scope shadowing
  are `E0009`; an unknown field is `E0015`; a missing or extra field in an
  exact pattern is an error.  Coverage is conservative: a record pattern is
  irrefutable only when all field patterns are irrefutable, and a refutable
  field needs another clause; deep field-value hints remain a `0.3.x` backlog
  item.
- Enumeration `var` fields are mutable through their pattern binders without
  new syntax: `match b to | #MkBox x => x := 3` updates the field, the
  right-hand side sees the old value, `_` declines the field without a read,
  and an alias around a destructuring keeps the mutable field binding.
  Alternatives of one clause must agree on binder names, types and
  mutability.  Record-pattern field binders follow the same rule.
- Backticked infix names accept qualified references (`M::op`, `p::M::op`),
  resolved like ordinary qualified names in expressions; the lexer, parser,
  AST/pretty-printer, formatter, elaborator, warnings, references, hover and
  semantic tokens handle the qualified spelling, including adjacent operands
  such as ``a `foo`bar::baz`foo` b``.  Record-field paths as infix remain out
  of scope.
- Record-pattern fields in hover answer with the field's type, documentation,
  provenance and clickable `Source`; pending rows are kept.  Hover signatures
  preserve local type aliases from the source, print bound type parameters
  bare and keep backticks on effect and row variables.  Hover signature and
  example code blocks are fenced with the `marr` language so editors highlight
  them with the Mårran grammar.  The hover `Source` link now calls the VS Code
  `marr.openSource` command with an absolute path, line and column (extension
  0.1.9 registers it and allows it in trusted hover Markdown), and
  standard-library sources are materialised before the link is built.
- The formatter fixes `match ()` (unit subject) and preserves parentheses in
  nested tuple patterns; record patterns format like record literals with an
  optional trailing `...`.
- The `ilyn` writer still emits format version 4, `morko.lock` version 2 and
  docs version 1 are unchanged, and `builtinVersion` stays 3.  BAMSE
  `formatVersion` becomes 4: `PAT ` gains the record pattern kind and
  `FIELDGET` gains bit 1 `.box` for a linked record `var` field binder.
  `compilerVersion` is `0.3.0.8`, so artifacts from earlier compilers are
  stale.
- The reference manual (grammar, expressions/patterns, effects, evaluation,
  artifacts and compatibility), guide chapters 4, 10 and 11, editor and hover
  documentation, the BAMSE schema and the design records cover the new
  surface.  A new runnable guide example
  `app/marr/guide/10-records/patterns.marr` demonstrates exact, partial,
  nested and mutable-field record patterns.

## 0.3.0.7 - 2027-01-01

Structured hover and declaration documentation comments.

- Hover is structured: a canonically formatted signature code block, `Defined
  in`, the full declaration documentation, optional native `Examples` as
  code/text blocks, and an optional clickable `Source` link to the declaration
  location.  It covers declared and native functions, values, types, effects,
  row aliases, enums and their constructors, effect operations, record fields,
  module headers, builtins and re-exports through the origin chain, plus
  control-flow and clause targets (`if`/`then`/`else`, `match`/`handle`,
  patterns, `=>`, `to`, handler operation and argument names, `let`/`in`,
  `using`/`in`, pending rows and path segments).  A branch-start `|` has no
  hover yet; `match … to` gives no `to` hover and `resume` gives no keyword
  hover.
- Documentation comments (`//|` line runs and `/| … |\` block comments) attach
  to top-level declarations, enumeration cases, effect operations, record
  fields and module headers.  A blank line breaks attachment; the nearest
  single comment group attaches and line runs are not combined with block
  comments.  Comments inside bodies remain ordinary comments.  The lexer keeps
  skipping comments and recovers the attached text through a side channel.
- The `ilyn` interface writer emits format version 4 with optional `doc` fields
  on declarations, module headers, record fields and case/operation records.
  Readers accept versions 1–4; versions 1–3 read as having no documentation,
  and later versions are refused with `E0023`.  Documentation is excluded from
  `publicHash`, so a doc-only edit does not change another module's interface
  hash; re-exports carry the origin's documentation.
- `morko doc` prints the structured documentation for a project declaration or
  a cached dependency, and `morko docs` writes the documentation archive
  (`morko-docs` format version 1 at `docs/<name>/<version>.av`) or renders the
  project documentation with `--out DIR`.  The registry site consumes the same
  hover structure and escaping.
- The formatter keeps comments above the module header and record-type fields
  in place instead of moving them, and the documentation examples and
  reference manual are updated for structured hover, doc comments, the `ilyn`
  format and the new `morko` commands.  A new guide chapter 19 covers foreign
  functions and FFI.
- Package-qualified imports resolve standard-library packages as well as
  third-party packages: `import @std.system args` reads the module from the
  snapshot compiled into the compiler, or from the locked tree when the lock
  turns the snapshot off.  The package-scope error also lists the available
  packages when the requested one is missing.
- Source files with CRLF line endings no longer leave a carriage return in
  line documentation comments, and hover `Source` links use `/` separators on
  Windows as they do in site URLs.
- `marran` with no command now runs the configured program (the same as `run`
  with no target) instead of executing the bundled example suite.
  `marran test` plans its target in memory through TROLL (or the interpreter
  with `--interpreter`), so the default `tests.marr` runs in a fresh project
  without a prior `marran build`.
- A qualified reference through a nonexistent `native` package now explains
  that `@native` is a scope marker, not a package qualifier, and suggests the
  native module's own qualifier such as `Output::sayn`.
- Stack caches in CI and the server release are keyed by a cache schema and the
  GHC version, so precompiled dependencies built with a different toolchain
  cannot be restored through a broad prefix.

## 0.3.0.6 - 2026-12-30

Collection constructors and literals.

- `array`, `list` and `iter` gain `init n x` and `make n f`.  `n <= 0` gives
  an empty result without evaluating `x` or `f`; `init` evaluates `x` once to
  WHNF and shares that one value/cell in every element, while `make` calls `f`
  with `0 .. n - 1` from left to right, forcing each result and carrying the
  callback row `` `R ``.  `array` and `list` are eager and `iter` is lazy:
  `iter::init` forces `x` when the first item is demanded and shares it
  thereafter, and `iter::make` calls `f i` only when item `i` is demanded.
  `array::init` and `array::make` do not introduce `Error`, and `array`
  re-exports `Arrays::range`/`range.` as `range`/`range.`.
- Array comprehensions are `[ expr | p1 in s1 [if g1] | ... | pn in sn [if gn] ]`.
  The result expression comes first; one or more generators are separated by
  `|`, and each generator has its own optional `if` guard that sees its own
  pattern and every earlier pattern.  Generators run as nested loops left to
  right: each later source can read earlier binders and is evaluated once per
  surviving combination, and a false guard skips later sources and the element.
  The comprehension is eager, returns a new array, and its row includes all
  source rows and pending rows, all guards and the element expression.
- `Arrays::range : Int -> Int -> Int -> {Error} [Int]` and
  `Arrays::range. : Float -> Float -> Float -> {Error} [Float]` build finite
  arrays with an inclusive bound.  `start`, `step` and `bound` are evaluated
  once from left to right and checked when the result is forced: a zero step
  performs `Error`, and for `Float` so does `NaN` or an infinity in any
  operand.  A positive step walks upwards, a negative step downwards, a
  direction mismatch is empty and `start == bound` gives one element.  The
  range literal `[start, step; bound]` is sugar for the matching call and
  carries `Error`; there is no separate static rejection of invalid constant
  ranges, and no infinite array.
- An array literal entry may be a spread `...expr`.  Spread is shallow and
  allowed only in array literals: its source is evaluated and forced to WHNF
  when the literal is evaluated, its element cells are inserted into the new
  result array unchanged and shared, ordinary elements remain delayed, and an
  empty source contributes nothing.  A spread source's pending row enters the
  result's pending row; there is no record spread or spread in patterns,
  comprehensions or range literals.
- The BAMSE `builtinVersion` becomes 3, naming the native table with the
  range natives; an index or unit built for the older table is rejected as
  stale.  The interpreter and TROLL/BAMSE implement the constructors, pure
  comprehensions and new literals; the standard library and documentation
  cover the new surface.
- The standard-library packages move to version `0.3.0.6` with compiler range
  `>=0.3.0.6 <0.4.0` and exact `=0.3.0.6` dependency pins; the `0.3.0.4` and
  `0.2.9.5` snapshots remain for older compilers.

## 0.3.0.5 - 2026-12-28

Tooling patch for the package index.

- `morko index check --build` still validates every entry's pages, tarball and
  manifest, but it compiles only entries whose `marr` range admits the
  compiler running the check.  Historical entries for another compiler line
  stay in the index instead of failing the check or being removed.
- The `std.* 0.3.0.4` and `range 0.2.0` package manifests use the compiler
  range `>=0.3.0.4 <0.4.0`, so `0.3.0.x` patch releases remain in range; the
  packages were republished under the same versions before entering the
  index.
- `marran build` reads its source as UTF-8 regardless of the process locale,
  the same way the loader already does.  A non-ASCII source no longer fails
  with a decoding exception when a child process starts without a UTF-8
  locale.

## 0.3.0.4 - 2026-12-28

Stabilization, documentation cleanup and the native/standard-library naming
cleanup.

- Ordered sequences use `length`: `Arrays::length` replaces `alen`,
  `Strings::length` replaces `slen`, `array::length` replaces `array.len`, and
  `bytes::length` is the length of a `Bytes` value; `map`, `set` and `file`
  keep `size`.  `Numbers::ieq`, `ineq`, `feq`, `fneq` and `Strings::seq`,
  `sneq` are removed in favour of `Conv::==` and `Conv::!=`; the float
  unary/min/max names become `neg.`, `abs.`, `max.` and `min.`.  The change
  ships with migration notes and no deprecated aliases.
- `Booleans::and` and the new `Booleans::or` force both arguments left to right;
  `&&` and `||` remain short-circuiting.  `Conv::==` and `Conv::!=` with the
  instantiated type `Int -> Int -> Boolean` compile to the existing `IEQ` and
  `INEQ` opcodes; `Float` and `String` comparisons stay on the generic native
  call.  Fused `Float`/`String` comparison opcodes are recorded in the backlog.
- The BAMSE `builtinVersion` is 2, naming the new native table; an index or unit
  built for the old table is rejected as stale.
- The standard-library packages move to version `0.3.0.4` with compiler
  range `>=0.3.0.4 <0.4.0` and exact `=0.3.0.4` dependency pins; the
  `0.2.9.5` tarballs stay for older compilers.
- `morko list --registry` prints `NAME`, `VERSION`, `MARR` and `DESCRIPTION`;
  the compiler range is the newest version's range.  The catalog `index.av`
  now carries `marr` as a required field, so an older index must be rebuilt
  with `morko index build`.  Each version section of a generated package page
  has an anchor equal to its version (`#0.2.0`).
- The documentation site is audited: the near-duplicate companion pages for the
  standard library, CLI, diagnostics, syntax, Av profiles, the `ilyn` schema and
  package formats are removed and the guide links to the normative reference
  chapters.  A Release notes page generated from this file by
  `docs/tools/release_notes.py` is linked from the home page and checked in CI.
- The parser, checker, interpreter, TROLL/BAMSE generation, tests, examples,
  benchmarks and documentation use the new names and semantics.  The
  standard-library manifests accept compiler `0.3.0.4`.

## 0.3.0.3 - 2026-12-26

Top-level constants and stabilization of the provisional standard-library
modules.

- `module val name : T = expr` declares a monomorphic, pure, first-order
  constant initialized once before `main`.  The initializer has the empty
  effect row and a first-order data type; opaque types are allowed when their
  representation is first-order data.  Constants are immutable `GLOB` entries
  with initializer blocks, read with `LOADGLOBAL`, and an initialization cycle
  is reported as `E0020`.  BAMSE exports and imports constants under the kind
  `val`.
- Standard-library constants replace the nullary functions: `Bytes.empty`
  (also native `Bytes::empty`), `Math.pi`, `Math.e`, `Format.empty`,
  `Path.separator` and `Http.default_limits`; the private `path.no_parts` and
  `encoding.alphabet` are constants as well.  Calling an old nullary spelling
  such as `Math.pi ()` is rejected with a diagnostic pointing to the constant.
- `val` is the default field qualifier and may be omitted in enum
  constructors, record types, record type arguments, record literals and
  updates.  Record literals accept field shorthand (`#{name}` for
  `#{name = name}`), and export lists accept qualified re-export groups
  (`M [entries]` and `@P M [entries]`).
- `net.Socket`, `net.Listener` and `format.Builder` are opaque; `net`, `http`,
  `format`, `path`, `bytes` and `math` become stable for the rest of `0.3`.
  The source `random::random_int` checks its bounds; the native `Random`
  module remains provisional.
- Standard-library wrappers use qualified native imports.  The migration
  renames `either.from_maybe` to `of_maybe`, `time.from_unix_ms` to
  `of_unix_ms`, `log.level_from_string` to `level_of_string`,
  `format.printf`/`printfln` to `sayf`/`sayfn`, and `array.alen` to `len`;
  `text.slice` and `text.of_chars` are removed.  `array` and `list` again
  form one cycle unit, and `array.reverse` and `list.reverse` compile on
  TROLL.
- BAMSE `formatVersion` is `3`: `SYM ` exports and imports carry the
  declaration's module key, and symbols are keyed by
  `(unit, kind, module, name)`, so two modules merged into one cycle unit may
  publish the same name.  Exports are sorted by `(kind, module, name)` and
  imports by `(unit, kind, module, name)`.
- The parser, formatter, loader, checker, interpreter, TROLL/BAMSE generation,
  warnings, LSP and documentation cover the new surface.  The standard-library
  manifests accept compiler `0.3.0.3`.

## 0.3.0.2 - 2026-12-25

Imports and packages: qualified-only imports, selective lists and the `[_]`
wildcard, module and package aliases, `@package` imports, on-demand package
loading, and the removal of `#` import selectors and native operation
prefixes.

- Imports are qualified-only by default: `import m` makes `m::name` available
  without unqualified names.  A bracketed list is additive
  (`import m [f g as h]`), `[_]` is the sole-element wildcard
  (`import m [_]`), and mixed or kinded wildcards are rejected.  There are no
  implicit re-exports: a module without an export list offers only its own
  declarations.
- Module aliases (`import m as M`, `import @p m as M`, and combined package
  and module aliases) replace the qualifier or module segment from that
  import.  A package alias replaces the package qualifier (`import @p as T`).
- Package imports use `@package`: `import @p` introduces `p::m::d` and loads
  package modules on demand, while `import @p m` supplies both `m::d` and
  `p::m::d`.  Two packages exporting one module name report the bare qualifier
  as ambiguous and name the package-qualified alternatives.  Directory imports
  join paths without requiring a trailing slash, package paths and package
  imports are confined to the package root (including symlink resolution), and
  the old `pkg/module` path prefix is rejected with the `@package` spelling.
- `@native` is a scope marker: `import @native` puts every native module in
  the qualified table, `import @native Module` one module, and `[f]`/`[_]`
  add unqualified names by the same rules as source modules.
  `import @native [_]` is not a form.
- `#` import selectors are removed.  `import Base#map` and
  `import Base#funct map` are syntax errors naming the bracket form, and
  `import Base#map as transform` points to `import Base [map as transform]`.
- Native operation prefixes `bytes_`, `file_`, `net_`, `process_` and `time_`
  are removed: `Bytes::length`, `File::exists`, `Net::connect`,
  `Process::run` and `Time::ms` are the qualified spellings, with the bare
  names added through a bracket list.  The native `Bytes`, `File`, `Net`,
  `Process` and `Time` modules are marked provisional in chapter 10, and the
  standard-library wrapper modules use the new names.
- `Mutation`, `Io` and `Main` are built-in row aliases visible in every
  module.
- The parser, loader, checker, interpreter, TROLL/BAMSE generation, warnings,
  formatter, LSP (semantic tokens, hover, completion, references/rename and
  import suggestions for aliases, package qualifiers and wildcards) and the
  VS Code grammar cover the new surface.  Qualified-only unqualified uses
  carry a note naming the qualified spelling and the bracket or `[_]` fix.
- The examples, standard-library packages, test fixtures, guide, reference
  manual, companion references and README are migrated; the FFI runtime suite
  and package-manager smoke test use the new spelling.  The source
  standard-library manifests accept compiler `0.3.0.2`.

## 0.3.0.1 - 2026-12-24

The compiler command is `marran`; `marran-exe` is not kept as an alias.

- The `marran` executable component replaces `marran-exe`; `--version`, help,
  shell completions and diagnostics name `marran`.  `morko` resolves only
  `marran`, and the launcher is `tools/marran`.
- Release assets are `marran-<target>.gz` (and `marran.exe` on Windows);
  `server-manifest.json` keeps the `assets` section for the compiler and
  `morko` for the package manager.  CI and the package-manager smoke job use
  the new name.
- The VS Code extension defaults to and downloads `marran`, with no fallback
  to the old name; the extension is released separately from its own tag.
- The guide, CLI reference, reference manual, README, Pygments examples and
  live benchmark scripts use `marran`; historical records are unchanged.

## 0.3.0 - 2026-12-24

FFI and opaque types, `using` lifetimes, C scalar conversions and the `rec`
and signed-literal syntax of the `0.3.0` scope.

- `foreign 'library' effect E ... end` declares a library's operations with a
  mandatory C symbol and `as`; `foreign 'library' type Name close` declares an
  opaque foreign handle with its mandatory release operation.  A release
  operation that matches several visible foreign effects of the same logical
  library is rejected as an ambiguous release operation rather than choosing
  one.  One block is one logical library; operations have one tuple argument
  (flattened recursively for C), one boundary result and no implicit `Error`
  row.  A Mårran `under` handler for a foreign effect is rejected (`E0016`).
- The fixed boundary ABI crosses C scalars, `Boolean` (`uint8_t`), `String`
  and `Bytes` (by-value `{ const uint8_t *ptr; size_t len; }` with boundary
  copies) and foreign handles (raw `uint64_t` token in the runtime table).
  `Int` and `Float` remain bignum/decimal values and cross only through the
  new `FFI` native module conversions (`cint32_of_int`/`int_of_cint32`,
  `cdouble_of_float`/`float_of_cdouble`, and the analogous names for every C
  scalar), with out-of-range integer conversions reported through
  `Error`.
- The runtime loads shared libraries and resolves symbols through a small C
  helper and libffi (`dlopen`/`dlsym` on Unix, `LoadLibraryA`/`GetProcAddress`
  on Windows), caching a loaded library per run.  A missing/denied
  library or wrong ABI is a static error from `marr.av`'s `foreign` section
  (`allow`, `libs` with `file` and `abi 1`) and repeatable
  `--allow-foreign=NAME`; a missing file, load failure, missing symbol, stale
  handle, invalid UTF-8 result, malformed buffer or callback conversion error
  is a run-time diagnostic naming the operation/library/symbol.
- Pure callbacks cross as libffi closures valid only during the call; errors
  are returned after the C call and never unwind through C.
- `opaque type Name[params] = representation` hides its representation outside
  the defining module: `show` prints `<Name>` (nesting shows the first hidden
  wrapper), `==`/`parse with [T]` are static type errors there, and foreign
  handles print `<handle lib::type #n>` and compare identity by table entry
  and generation.  `imm` snapshots preserve handle identity.
- `using name = acquire in body` releases the handle through its type's
  `close` operation on every exit (normal return, `Error`, aborting/returning
  clauses, early `resume`), charging acquire, body and close effects.  Nested
  and sequential scopes close innermost first, all remaining closes run before
  a chosen error, a runtime close failure on normal exit is an ordinary
  `Error` (a non-zero C return is discarded), a body error wins, and leaked
  handles are released once at shutdown as a safety net without
  double-closing.
- `val rec`/`let rec` and signed numeric literals (`-1`, `-3.5`, `-0x10`;
  `- 1` stays partial application) are part of the surface; an annotated
  self-mention without `rec` keeps the one-release migration diagnostic.
- The FFI runtime shares the interpreter's store with TROLL: compiled code
  reaches interpreted FFI/`using`/opaque declarations through the import
  table, and a separate `marran-ffi-test` suite exercises the mock shared
  library (scalars, strings/bytes, handles, callbacks, errors, `using`,
  finalizers, imports and TROLL parity).  Formatter, qualified names, LSP
  semantic tokens/hover/completions, the VS Code extension grammar (including
  signed numeric literals) and documentation cover the new surface.

## 0.2.9.9 - 2026-12-21

Release candidate closing the `0.2` line: the English normative reference
manual, the consolidated limitations and deprecation record, and TROLL/BAMSE
parity fixes.  No syntax or evaluated value changes; the static restriction on
`imm` snapshots of enumerations with mutable content is tightened.

- The reference manual is complete: fifteen normative chapters for
  `0.2.9.9` under `docs/reference-manual/`, with the companion reference pages
  updated to the same release.  Complete examples under `app/marr/reference/`
  are checked verbatim against their chapter by `ReferenceManualSpec` and run
  through the differential harness.
- Known limitations and the deprecation status of the release are consolidated
  in `docs/limitations.md`; the chapter 14 compatibility policy and the fixed
  `0.3.0` plan are normative text.
- The `0.3.x` design note records the qualified-only import decision of
  2026-12-21 (`design/morko-0.2.9.1.md` §15): `import m` is qualified-only,
  selective lists are additive, `[_]` is the sole-element wildcard,
  `import @p` introduces `p::m::d` with on-demand loading, and `@native` is a
  scope marker.  Implementation is left to `0.3.x`.
- Chapter 10 classifies the standard library for `0.3`: a single provisional
  table lists names that are planned or likely to change, including the whole
  modules `map`, `set`, `net`, `http`, `regex`, `format`, `process`, `time`,
  `path`, `bytes` and `math`, plus native `Bytes` and `Random`; every other
  name is stable.  The classification is a plan: a breaking change to a
  stable name in `0.3` still carries a migration note.
- `imm` refuses to freeze an enumeration whose content contains mutable state:
  an own `var` field, a field type or type argument reaching a `var` field or
  mutation effect, a nested unfreezable enum, or an abstract type argument.
  Enumerations with only freezable `val`/`imm` fields still snapshot normally.
  The visible case is rejected by the checker (`E0001`); a value hidden behind
  polymorphism or a closure is refused by the run-time copy (`E0020`).
- TROLL matches the interpreter on assignment failures (`rtError`), on
  captures frozen by deferred block calls and delayed handlers (no spurious
  `EvSnapRead`), on `CASEFIELD` reads of `var` fields through the `read` flag,
  and on deferred lambdas that capture mutable bindings.  `CASEFIELD` accepts
  only the `read` flag and the disassembler prints `CASEFIELD.read`.
- Every strict test program is now differential between TROLL and the
  interpreter, `TrollSpec` compares both plain and `MARRAN_CHECK_EVENTS=1`
  runs, and accepted conformance programs run through both engines.
- Both project templates list every unused-name warning group, and the
  library, executables and test suite build without GHC warnings.
  - `marran new` and `morko init` write `warnings.unused` in `marr.av` with all
    ten groups set to `false`, so a project shows the available switches
    without enabling any.
  - Unused imports, bindings and exports, duplicate exports, shadowed names
    and partial matches are removed without changing behaviour.
- The final vector logo assets are wired into the site, README and
  stylesheets, and the site ships its own favicon set (SVG, PNG sizes, ICO
  fallback and touch icon) instead of the Material default.  The guide,
  reference pages and manual now share the northern content styling, code
  highlighting palette, cards and navigation states; Av/ilyn documents,
  standard-library signatures and command synopses and console examples have
  their own highlighting.  The
  standard-library packages remain the `0.2.9.5` snapshot.

## 0.2.9.8 - 2026-12-19

Unused-name warnings, opt-in and off by default.  No syntax, static semantics,
evaluated value or layout changes; with every group off, the compiler behaves
as before.

Ten groups can be enabled under `warnings.unused` in `marr.av` or with
`--warn unused.<group>` / `--no-warn unused.<group>`; layers merge per leaf and
an unknown group is `E0022`.

- The command line prints enabled warnings to standard error for `check`,
  `run`, `test` and `build` without changing standard output or exit codes.
  Warnings carry no error code; `dump` prints none.
- The language server reads the same settings from `marr.av` and publishes
  warnings as diagnostics with severity Warning, tag Unnecessary and source
  `marran`.

## 0.2.9.7 - 2026-12-18

A hover answers for the names the language provides, an imported `Bytes`
carries the same colour as `String`, and a standard-library declaration opens
in a file that exists.

- Hover on a built-in type or effect gives the guide's one-line description
  instead of nothing: `Int — whole numbers, without a bound`, `String — text`,
  `Output — writes text to the output`.  `Bytes` says the same whether it was
  written bare or imported from `std.text`, and `Nothing` is described like the
  other built-in types.  A local binder of the same spelling still wins.
- An imported `Bytes` is a `defaultLibrary` type, like `String`: the checker
  reads the spelling as the native byte string, so the colour follows the
  checker rather than the alias in `std.text`.  `Nothing` is sent as a
  built-in type too.  The TextMate grammar's type list gains `Bytes`, which
  reaches an editor with the next extension release.
- Go to definition and references for a standard-library module no longer
  point at a project-relative `packages/...` path that does not exist.  The
  server writes the source it already carries to
  `$XDG_CACHE_HOME/marr/stdlib/<version>/` (`%LOCALAPPDATA%\marr\...` on
  Windows) and returns that absolute path; a source that exists in the project
  is still opened where it is.

## 0.2.9.6 - 2026-12-17

Everyday work: the diagnostics a terminal shows are painted, both binaries
write shell completions, a typo gets the name it meant, `morko list` answers
what the project depends on, and the editor colours a name by what it resolved
to.  No syntax, static semantics, evaluated value or layout changes; every byte
the default writes through a pipe is the previous release's byte, which keeps
the differential gate meaningful.

- Diagnostics can carry colour.  `--color auto|always|never` decides it; `auto`
  paints when standard error is a terminal (on Windows, only when `WT_SESSION`
  or `TERM` says so) and `TERM=dumb` turns it off.  `NO_COLOR` and `CLICOLOR=0`
  disable it, `CLICOLOR_FORCE` enables it and wins over them, and an explicit
  flag wins over every variable.  The palette follows
  `design/ux-0.2.9.6.md` §1.3.  `morko` shares the module and the policy, and
  paints its own diagnostics on the manifest, the lock and the configuration;
  the one-line `morko: ...` prose stays plain.  The language server never emits
  an escape, and the diagnostic renderer still returns plain bytes.
- `marran-exe completions bash|zsh|fish|pwsh` and `morko completions ...` write
  one static script to standard output.  Both read the same table that the
  parser and `--help` read, so a command or flag cannot reach one and miss the
  others; the help keeps its literal synopsis and gains `commands:` and
  `options:`.
- A diagnostic suggests the name it was meant to name: an effect, a
  constructor, an imported module, a module that is on disk but misspelled, a
  name that the imported module declares but does not export, and the `M.name`
  spelling of a name an alias took away.  The add-import action now also offers
  a module the project has on disk even when nothing imports the file yet.
- `morko list` prints the lock's packages and whether their trees are on disk;
  `--registry` prints the catalog and a bare name prints every version of one
  package with its compiler range and yanking state; `--local <name>` asks the
  project's list about one package.  It resolves nothing, fetches nothing when
  the answer is the project's, and writes nothing.  `--format av` prints the
  fetched registry page unchanged and a `morko-list` document for the project.
- The language server sends semantic tokens for names: a declared type is a
  `type`, an enum an `enum`, a constructor an `enumMember`, a record field a
  `property`, a parameter, a variable and a function by how they were bound,
  and an imported module or the qualifier of `M.name` a `namespace`.  The
  legend is the standard one, so an effect paints as a `type` and a declared
  row as a `typeParameter`; the extension ships unchanged.  A built-in carries
  `defaultLibrary`, and a name nothing resolves is left to the TextMate
  grammar.  `textDocument/semanticTokens/full` is the only form, its `resultId`
  is the hash of the checked text, and the server asks for a refresh after a
  recheck when the client supports one.
- Widening the name walk to every token closes two reference and rename gaps:
  a constructor and a record field now follow their declaration.
- A standard-library module keeps one spelling on Windows: the copy compiled
  into the executable and the tree on disk answer at the same path, so a
  checkout neither builds a unit twice nor reports its index entry twice.

The decisions and the costs are in `design/ux-0.2.9.6.md` and
`design/morko-list.md`.

## 0.2.9.5 - 2026-12-16

Packages: the standard library becomes eight packages, the compiler carries the
same eight as its built-in set, and both project templates ship.  The library a
compiler ships is now the library the registry serves, byte for byte.  Imports
stay flat, and no syntax, static semantics or evaluated value changes; the two
observable differences are called out at the end.

- The 31 modules move from `app/stdlib/` to `packages/std.<name>/src/`, one
  directory per package: `std.core` (prelude, maybe, either, ordering),
  `std.containers` (array, list, map, set, iter, sort), `std.text` (text, bytes,
  encoding, parse, format, json, csv), `std.regex`, `std.math` (math, random),
  `std.system` (io, file, path, args, env, process, time, log), `std.test` and
  `std.net` (net, http).  Each has a `morko.av` at the compiler's version, an
  exact pin on each package it depends on (`std.core "=0.2.9.5"`) and a
  `marr.av` that declares `modules "src"`.
- The built-in set is those eight, read at compile time and rebuilt when a file
  changes.  A bare import is answered from the snapshot as before, so a
  downloaded compiler still runs `import list` in an empty directory, offline,
  with no manifest and no lock.
- `marr.av` gains `modules` (default `.`), the directory whose `*.marr` files
  are the package's modules.  It is a project-layer key: the compiler resolves
  it against the declaring file, a project's `tests.marr` can import a module
  from `src/` by its flat name, and `morko` records it in the lock for a
  dependency, because the loader reads no package's configuration.  Containment
  is still checked against the package root.
- `morko.lock` becomes `formatVersion 2`: an entry carries `modules`, and a
  standard-library package the compiler carries is `kind "builtin"` with a name
  and a version and nothing else.  Version 1 is still read; a `morko` from
  `0.2.9.4` answers a version-2 lock with "it reads version 1" rather than a
  parse error.  The snapshot and the lock are never mixed: a lock that names a
  standard-library package at another version turns the built-in set off for the
  whole library; a `builtin` entry at a version this compiler does not carry is
  fetched from the index by exact version and verified against the entry's
  digest.
- `morko init [DIR]` writes a package project: `morko.av` at `0.1.0` with
  `std.core` and `std.test` seeded at `^0.2.9.5`, `marr.av` with
  `modules "src"`, `src/main.marr`, `tests.marr` and `.gitignore`.  It resolves
  its lock without the network — both entries are `builtin` — so the template
  builds, checks and tests offline out of the box.  It refuses a non-empty
  directory and a name the naming rules refuse, including a `std.*` name.
- `marran new NAME` writes the bare project the quickstart describes: `marr.av`
  with `inputFile "main.marr"`, a program that needs only a native module, and
  `.gitignore` for `.marran/`.  Nothing package-related is written.  It moves
  here from `0.2.9.6`.
- An index entry gains an optional `modules` key (`morko publish` writes it from
  `marr.av`); an entry written without it reads as `.`.  `std.*` is publishable
  only from `https://github.com/Fancryer/Marran`, enforced by `morko publish`
  and by `morko index check`, which names the owner.
- A version may carry a fourth number: `0.2.9.5` is a version, it sorts after
  `0.2.9` and before `0.2.9.6`, and `^`, `~`, `=`, partial versions and the
  prerelease rule extend to it.  The eight are `0.2.9.5` for this reason.
- The eight are published in the index with the release, although every
  compiler carries them: without entries, nothing that depends on `std.text`
  could be published, since the index gate resolves such a dependency against
  the registry.

The two observable differences are both the documented rename of a std module's
source path: a diagnostic and an `.ilyn` file say
`packages/std.containers/src/list.marr` where they said `app/stdlib/list.marr`,
and `build`'s `interpreted UNIT KIND NAME` lines name the new paths, in the
order of the new import graph.  The `.ilyn` hashes that mix in a unit key move
with it.  No compiled program prints a different value.

The decisions are in `design/stdlib-0.2.9.5.md`.

## 0.2.9.4 - 2026-12-16

VM performance: the report of the six places `design/bench-0.2.9.0-zeta.md` §6
names as the remaining cost of the machine, each with its own design note and
its own measurement on an `-O2` build.  Three items are closed without code,
because the measurement put their ceiling inside the noise; of the other three,
the per-instruction frame copy was already in the tree, and this release adds
`Map.insert`'s search and the start-up work.  No syntax or static semantics
changes; the two observable differences are called out below.

- `run` and `check` run the front end once.  The elaborated program that was
  checked is the one the emitter reads, instead of `writeIlyn` running
  `prepareInterfaces` again, and the lexer dispatches on the first character
  where it used to build an error object for every failed alternative of a
  ~40-way `choice` on every token.  `run` of a 12-unit probe: 762 → 385 ms and
  1387 → 440 MB; `check`: 701 → 322 ms and 1329 → 381 MB; a 20 000-token lexer
  probe: 785 → 87 MB.  A file that fails is lexed again with the whole grammar,
  so every diagnostic keeps its bytes.
- `Map.insert` finds its place by halving the interval and copies the tail
  once, where it rebuilt the record and concatenated the tail at every level:
  `weblog` falls from 2.21 s to 0.88 s and 10.6 GB to 4.0 GB at `small`, and
  `events` reaches 0.32x the interpreter's wall time.  The representation stays
  an array; a tree waits for the `0.3.2` opacity.
- Closed without code: handler bodies on VM frames (an install costs 2–3 µs,
  0.7–1 % of `events`); `frSlots` as a flat vector (43 % of the `spin` probe's
  instructions but 0.1 % of its allocation; 12 % more `MUT` for 0.1 % less
  memory); and the `grep` peak RSS (the live set is a chain of record versions,
  not the input or the result).
- The per-instruction frame copy, kept before this release, is confirmed by the
  same report: the running frame's program counter and operand stack are loop
  arguments, 620 → 584 B of allocation per instruction on the `spin` probe, and
  `grep` (+5.7 %), `weblog` (+6.8 %) and `events` (+5.3 %) faster with every
  other row inside drift.
- `check` of a library now succeeds and writes its interfaces, as `docs/cli.md`
  and `0.2.9.2` already said.  The refusal was an artefact of the second front
  end, which re-read the entry as a program after checking it as a module.
- Fixed: `try` demanded a `$` payload after it had returned, so the native's
  error was performed outside the handler and `read_text` of a missing path
  answered `Right` instead of `Left` on TROLL.  The eleven sites in `file.marr`
  and `process.marr` wrap the result in `force`, which runs inside the handler.
- The canonical layout revises D7 (`design/fmt-0.2.9.3.md`): `$` keeps the
  operator on the line that carries its left operand, and a chain that does not
  fit is chopped one operand per line with the operator ending the line.  The
  formatter's shapes were settled with it: `if` breaks a condition that does
  not fit before `then`, `else if` collapses, the arms of a `match` are
  all-or-nothing, and a lambda head stays on `{` while its body breaks.  The
  released `0.2.9.3` calls the reformatted files non-canonical, so `app/` ships
  reformatted here; the token sequence does not change.

The numbers, the gates and the decision for every item are in
`design/bench-0.2.9.4.md`; `design/frontend-cache.md` is the backlog proposal
for the next start-up step.

## 0.2.9.3 - 2026-12-15

The canonical layout: `marran fmt` writes it, the language server answers it,
and every source under `app/` is written in it.  No syntax, static
semantics or evaluated value changes.

- `marran fmt PATH...` rewrites a file or a directory in the canonical layout
  and says nothing on success; `fmt -` formats standard input to standard
  output.  `--check` writes nothing, names every file that is not canonical and
  exits 1.  A parse failure writes nothing at all and exits 3, because every
  file is formatted before the first one is written; a file that cannot be
  read, or that is not valid UTF-8, is refused with the same exit code.
- The layout is fixed at width 90 and is not configurable: every construct
  that fits is one line, however the author split it; a construct that does not
  fit breaks where its rule says; `if` and `else`, the arms of `match` and
  `handle`, blocks, lambdas and `let ... in` have a fixed shape.  A comment and
  a blank line stay where the author put them, and a literal is copied from the
  source, so `0x20` stays hexadecimal.  The token sequence is unchanged, so the
  program is unchanged.
- The written file has no trailing whitespace and no final newline, and uses LF
  on every platform; a source checked out with CRLF is normalised.  CI runs
  `fmt --check app`, so a file that is not canonical fails the build.
- The language server answers `textDocument/formatting` with the same text and
  leaves a document that does not parse alone.  Formatting a save is the
  editor's setting (`"editor.formatOnSave"` for `marr` in VS Code), not the
  server's.
- `morko index site --out DIR` renders the registry's human-facing HTML site
  from `entries/` at deploy time: a catalog and one page per package, only
  `*.html` written, a page whose entries are gone removed, and other files in
  the directory left alone.

## 0.2.9.2 - 2026-12-14

The first real package went through the registry and found three defects that
would have blocked every library package.  No syntax, static semantics or
evaluated value changes.

- `marran check` reads a module, not only a program.  The file may be a library
  such as `module List`, and the check covers it and every module it imports;
  `dump lex`, `parse`, `elaborate` and `infer` read the file the same way.
  `run`, `test` and `dump interpret` still require `module Main`: the rule
  belongs to running a file, not to reading it.  Before this, a package whose
  entry module was a library could not pass the index gate at all.
- `morko index check --build` builds each package with `marran build` instead
  of `marran check`, which is what a consumer does and what the gate is for.
- `morko publish` resumes a run that stopped after uploading the asset or after
  pushing the branch.  The asset is compared by its `sha256` digest, so the
  same bytes are not uploaded twice and a different digest is still an error;
  a branch that already carries the same entry is reused with its pages rebuilt
  on top of it, and an open pull request for that branch is reported instead of
  opened a second time.
- The `0.2.9.2` packages work — the split stdlib, `morko init` and the project
  template — moves to `0.2.9.5`; this release takes the number for the fixes.

## 0.2.9.1 - 2026-12-14

Mörkö: a package manager, shipped as a second binary next to the compiler.  A
project lists its dependencies in `morko.av`, pins the resolved set in
`morko.lock`, and takes a package from a registry of author-hosted tarballs, a
git commit or a directory.  No syntax, static semantics or evaluated value
changes: the compiler still never reads `morko.av`, so a missing module is
`cannot find the module` and a package problem is a `morko` message.

- `marran` and `morko` are separate programs of one version.  `marran build`
  only compiles and never resolves; `morko build` resolves first, then runs the
  compiler in the project directory with the lock's package roots.  `morko`
  looks for `marran`, then `marran-exe`, on `PATH`.
- A range is semver with the Cargo spellings: `^`, `~`, `=`, `>=`, `>`, `<=`,
  `<`, `*`, and a conjunction by space or comma.  A bare `1.2.3` is `^1.2.3`;
  `1.2` is `>=1.2.0 <2.0.0`.  A prerelease is a candidate only when a bound
  names it or the resolver was asked for one.
- The resolver keeps one version per name and backtracks.  It prefers a locked
  version, visits names in ascending order and candidates in descending order,
  and a yanked version is not a candidate; `--locked` refuses a lock that the
  manifest has outgrown, and `--offline` never touches the network.
- A tarball is fetched by its `sha256`, its digest is verified before it is
  unpacked, and the tree is cached by that digest.  Pages and validator files
  live beside it, and a page is refreshed with `If-None-Match`.  The digest
  says which bytes arrived, not what they contain: the members are listed
  first, and an absolute path, a `..` component or a member that is not a file
  or a directory is refused before anything is extracted.
- CI runs the two binaries the way a user does: a path dependency builds
  through `morko build`, the lock answers `morko build --locked --offline`, and
  an uncached page is refused offline instead of fetched.
- A git dependency is an `https://` URL and a full commit: a commit is cloned
  once into `$XDG_CACHE_HOME/marr/git/<sha256(url)>/<commit>/`, and the tree
  without `.git` is what a project sees.
- `morko check`, `fetch`, `build`, `add`, `remove` and `update` read the
  manifest; `add` and `remove` splice the text of the manifest and restore it
  when the resolution they trigger fails.  `morko --version` needs neither a
  project nor a configuration.
- The loader takes a package's module as `<package>/<module>` inside that
  package's root and refuses a path that leaves it (D18), so a package cannot
  reach a file its author did not ship.
- `morko index build` renders the registry's pages and its catalog from
  `entries/`; `morko index check --build` proves a pull request by comparing the
  generated pages, verifying every tarball and its `morko.av`, and compiling
  each package.  Both share the reader the resolver uses.
- `morko publish` builds the tarball itself, so the same tree is the same bytes
  on every platform: sorted paths, fixed mode and mtime, no symlinks, no `..`,
  and `morko.av` at the root without `.git/`, `.marran/` or `morko.lock`.  It
  uploads the asset to the author's release `v<version>` and opens the index
  pull request that adds the entry and its regenerated page.  A version is
  immutable: an existing asset or entry is an error.
- `morko yank <name>@<version>` opens the pull request that flips `yanked` in
  one entry.  Both commands print what they would send with `--dry-run`, take
  the token from `GITHUB_TOKEN` or `--token`, and fork the index when the token
  cannot push to it.  Nothing is merged by a machine.
- A release attaches both executables for every platform and lists `morko` next
  to `assets` in `server-manifest.json`; an older reader sees the compiler
  exactly as before.
- The bytes are a contract of their own: `docs/morko-formats.md` gives every
  key, every list order, what each reader refuses, and which file names a
  format version.
- Fixed: the page reader compared versions as text, so `0.9.0` sorted after
  `0.10.0` and a prerelease sorted after its release.  Fixed: a `FILE` entry
  could hold the unit's key rather than a module's path, so a cycle's span
  named no file at all.  A `FILE` entry now spells a module with `/` on every
  platform, and so does every diagnostic printed from a span: the archive of a
  tree is the same bytes whatever built it, and a diagnostic names a module one
  way everywhere.  Fixed: a cache directory was named after the whole digest,
  colon included, which Windows cannot create; the cache is keyed by the hex
  part on every platform.  Fixed: the entry `morko publish` writes into the
  index was named with the platform's separator.

Planned, not in this version: `morko init` (`0.2.9.2`) and the `0.3.x` import
surface.  The registry's first package, `range`, is published by `morko
publish` once this line's binaries exist.

## 0.2.9.0 - 2026-12-12

The last stage of the `0.2.9.0` series: the performance pass and its report,
`design/bench-0.2.9.0-zeta.md`.  No syntax, static semantics or evaluated value
changes.  On an `-O2` build TROLL now runs the small benchmark set at
0.86–0.89x the interpreter's wall time and the tiny set at 0.94x, from
1.06–1.07x when the pass started; `events` is the one row that still loses, at
1.06–1.13x, and the report says where its time goes.  Both engines stay
byte-identical on every benchmark program and every suite program.  The version
banner and the `compilerVersion` of `ilyn` and BAMSE artifacts are `0.2.9.0`.

- A literal's elements are inferred in linear time.  The checker appended each
  typed entry to the accumulated list inside the fold, so a literal of *n*
  elements copied its prefix *n* times; the entries are now built in reverse and
  flipped once.  `check` of a 10 000-element literal: 1.43 s → 0.35 s.
- The regex engine reads its program in one slice.  It walked the prefix of the
  program for every opcode, operand and class range, and re-dropped the string
  for every match of `find_all`/`replace`; it now reads an instruction with one
  `drop` and stops at the first completed thread.  `Regex = #{val source String;
  val program [Int]}`, the program encoding and the public effect rows are
  unchanged.
- The loader prefers a stdlib module on disk.  `loadAll` used the map embedded
  in the binary first, so an edited `app/stdlib/*.marr` measured the last build;
  a file that exists now wins and the embedded copy is the fallback.
- `snapshot-read` counts one read per `var` cell.  The interpreter logged
  `EvSnapRead` per binding occurrence and TROLL per copied cell, so the
  `snapshot` workload's `EVENTS:` line differed; `snapshotEnv` takes a
  `countReads` flag and the line is byte-identical again.
- Parsing a unit is linear in its size, and a unit is parsed once per run.  The
  instruction parser checked the length of the whole remaining word stream for
  every instruction, and `loadTree` parsed each archive once to verify it and
  again to link it; `dump bamse --check` of a 2.2 MB unit went 5.7 s → 0.33 s
  and a TROLL `run` of that program 13.0 s → 1.7 s.
- A unit's constant table is assembled in linear time.  The sorted list is
  deduplicated by adjacent equality and an operand resolves through a `Map`
  keyed by the sort key instead of `lookup` on the list.  `build` of the same
  program: 13.5 s → 3.6 s; the archive order is unchanged.
- The evaluator leaves the monadic tower for simple instructions.  Instructions
  that only move values and the program counter run in a plain loop and
  re-enter `Interp` only when the next one needs it; every guard is
  conservative, a traced run keeps the old path, and a slow instruction still
  sets its span before it can fail.
- A record read indexes the field instead of walking it.  `FIELDGET` no longer
  allocates a list of the record's fields for every read.
- A saturated integer operation is one instruction.  `IADD`, `ISUB`, `IMUL`,
  `IEQ`, `INEQ`, `ILT`, `IGT`, `ILE` and `IGE` replace a root lookup, a partial
  application and a native call, and report the same errors as the native.  The
  archive gains these nine opcodes; no other opcode is added.
- Unboxed integers (point 5 of the report) are deferred, and the
  superinstruction experiment (`LOAD2`, `STORELOAD`) was measured at 0.96–1.04x
  — inside the between-run drift — and reverted with its two opcodes; §6.1 of
  the report records the numbers.

## 0.2.9.0-epsilon - 2026-12-11

The fifth stage of the `0.2.9.0` series.  The compiled subset now covers the
whole suite: `Strict.uncompiled` is empty, so every program the tests run
enters a compiled `main`, and a program whose `main` cannot be compiled fails
its test instead of running interpreted.  What `build` still lists as
interpreted is a declaration with no code of its own (`type`, `enum`), an
enum's constructor name, or a name a unit takes in by `import`; a function body
of the standard library compiles.  The boundary those names cross is the one
Q30 (c) allows, and the differential runners keep it byte-exact.  The plain and
event differential runners report 50 runs each with no differences.  The
version banner and the `compilerVersion` of `ilyn` and BAMSE artifacts are
`0.2.9.0-epsilon`.

- An `imm` binding compiles.  `FREEZE` copies the graph the right-hand side
  closes over with one memo, so a snapshot keeps the interpreter's sharing and
  terminates on a cycle; a copied `var` field becomes `val`, and the resulting
  cell is a deferred call of a block whose frame is frozen.  A frozen frame
  evaluates a store's right-hand side and drops the store, so the copy is the
  interpreter's.  A right-hand side that applies an enumeration case with a
  `var` field is eager: the value is built where the `imm` stands and the value
  itself is copied, so a later force cannot allocate behind the frozen type; a
  record literal stays lazy and is built in the frozen frame.  A snapshot that
  reaches `resume` is refused, as the interpreter refuses it.
- A record literal may carry `var` fields, and `r@a := e` compiles.  `FIELDSET`
  copies the spine from the outside in, pins the right-hand side to the
  environment before the write and replaces the binding in the record's
  environment.  A write through a `val` record is allowed, because the
  mutability of the name and of the field are different things; a non-`var`
  field keeps the interpreter's "not `var`" message, and reading a `var` field
  logs the same `EvRead`.
- A `let` with a record pattern compiles: the subject is forced once, each name
  binds the field's cell by its canonical index, the field's mutability is kept,
  and a nested pattern recurses.
- `resume` compiles in any position, not only as the tail of its clause.  Both
  engines treat it as a transfer of control: evaluating it, including inside the
  value a clause returns, passes control to the operation's continuation, and
  the rest of the clause does not run; the clause value is computed before it
  becomes the resumption.  This is the rule `docs/guide/15-handlers.md` §5
  states, and the delta stage's tail-only restriction is gone.
- An over-application compiles.  `CALL`, `TAILCALL` and the deferred form
  already apply the extra arguments to the result, so only the generator's
  refusal goes.
- An operation used as a value is read where it stands (`OPVALUE`), and the
  application that consumes it is an ordinary `CALL`, so a lookup failure names
  the name and a failure inside the operation names the call, as the
  interpreter's two positions do.  An operation name that more than one effect
  declares is no longer refused at build time: `PERFORM` carries the name and
  the search reports "provided by more than one effect" where two handlers on
  the stack provide it.
- A recursive `val` whose right-hand side is not a lambda compiles as a
  deferred self cell; forcing it before the cell is filled hits the blackhole
  and reports the interpreter's `E0020`.
- A type-directed lambda compiles.  `{[T] ...}` receives its type parameters as
  leading hidden slots of its block, so `TYPEAPP` on a name that holds the
  closure feeds the representations one at a time before the value argument,
  and a `with [T]` that names an enclosing hidden parameter passes that cell
  instead of a canonical text.
- The archive gains `FREEZE` and `OPVALUE`, and `FIELDSET` is complete; no
  other opcode is added.

## 0.2.9.0-delta - 2026-12-08

The fourth stage of the `0.2.9.0` series.  It adds no syntax, no typing rule
and no effect row; a compiled program still prints the same bytes, reports the
same errors and exits the same way (Q24 a).  The version banner and the
`compilerVersion` of `ilyn` and BAMSE artifacts are `0.2.9.0-delta`.  Every
native the standard library offers now belongs to the compiled subset.

- An operation of a declared effect compiles.  The unit collects the
  operations of its own effects, and a call to one becomes `PERFORM` with the
  operation's position in the flattened operation table and its declared
  arity.  An operation name declared by more than one effect is refused, which
  is the same ambiguity the interpreter reports when two handlers on the stack
  provide the name.
- `PERFORM` no longer reads only the root binding.  The machine resolves the
  name through the same handler stack the interpreter uses, innermost handler
  first, and builds the same curried operation closure, so an operation
  performed deep in compiled code reaches the handler installed around it.  The
  delayed form resolves the closure before it defers the application, because
  the interpreter's closure searches the stack when it is applied.
- `under … handle` compiles to one `HANDLE`.  The body, every clause and the
  `then` block are blocks of the unit with one shared capture vector; `HANDLE`
  builds that vector from the cells of the installing frame, so a handler can
  name the function's parameters and the values around it.
- A handler in a position the interpreter delays -- the argument of a call, the
  right-hand side of a `val` -- becomes a cell instead of being installed where
  it stands.  Nothing in its body runs until something forces the cell, and the
  handler installs over the stack as it is at that moment, exactly as the
  interpreter's thunk does.  `val y = under … handle …` therefore prints
  nothing until `y` is read.  A handler in a position compiled code evaluates
  early is refused, so that declaration stays with the interpreter.
- The `HAND` table is written and linked.  Each entry names the effect, the
  two component blocks and the operation's position inside the effect.  The
  loader merges the units' handlers and rebases the effect, block and handler
  indices they hold.  A handler's clauses also fill the unit's effect table,
  so a handler still names its effect when the unit never performs one of its
  operations itself -- the call may reach an interpreted callee or another
  unit.
- A clause without `resume` aborts the handled block: the clause's value is
  the value of the whole `under` expression, the rest of the body never runs,
  and the handler is popped before its result is used.  `then` is applied to
  that result exactly as it is to a normal return, which is the interpreter's
  rule.
- A clause that mentions `resume` compiles.  The operation's continuation is
  the clause block's hidden last parameter, and `HAND` flag bit 0 tells the
  loader and the machine that the block takes it.  Both engines build the
  continuation with the same code, so the checks agree in order and in
  wording: the owning handler must still be installed, the continuation is
  one-shot, and the resumption continues in the environment of the operation
  call site.  Returning from a resuming clause without having resumed is the
  one resumption, as in the interpreter.
- A resuming clause is compiled only when `resume` is its own tail, where the
  interpreter evaluates it at once.  Under an `if` branch, in an argument or
  behind a call the interpreter returns a lazy value first, spends the
  continuation on the clause's return and reports the one-shot error when the
  branch is forced; compiled code has no such boundary, so the declaration
  stays with the interpreter and the error is the same.
- Inside a handled body or a clause, a clause's operation shadows a function,
  an import or a native of the same name, because the interpreter binds it in
  a fresh environment there.  A compiled body now does the same, including a
  native such as `min`, while the same name outside the handler is still the
  native.  `then` runs in the handler's own environment and is unaffected.
- The body is forced to weak head normal form while the handler is still
  installed, so a thunk that escapes it cannot perform its effects after the
  handler is gone.  Chains of nested handlers unwind correctly: an aborting
  clause restores the stack as it was when its handler was installed, dropping
  the handlers installed inside the body.
- `Error` belongs to the compiled subset.  `error` is an operation of the
  built-in effect, so a call to it becomes `PERFORM`; `try`, `/`, `%` and
  `assert` report through the same effect and stay impure natives.  In a
  position the interpreter delays they compile to a deferred cell, and a
  strict position keeps the declaration with the interpreter, so no operation
  happens earlier than the interpreter would perform it.  A unit that only
  calls an import performing `Error` still carries the effect, because the
  linker merges the two `EFF` entries.
- A run-time diagnostic names the call that failed.  Every instruction records
  the span of the source expression that produced it; `CALL`, `TAILCALL`,
  `NATIVE` and `PERFORM` carry the application's span, not the callee's name.
  The machine moves the diagnostic position to it before executing the
  instruction, and a deferred call remembers the span of the call that
  allocated it, so a failure raised when its value is forced names that call
  rather than whatever forced it.  The interpreter follows the same rule and
  carries the span on `VTailCall`, so a failing division is reported even when
  it is the last expression of a function.  Both engines now print the same
  position for every `E0020` case, including a call inside a tail position.
- The linked image carries `FILE` and `SPAN`, with every unit's span file index
  rebased by that unit's file offset, because the machine cannot render a
  position without them.  The `SPAN` table of a unit is filled by the
  generator; `dump bamse` prints the position of every instruction that has
  one.
- `with` compiles when it applies type arguments to a type-directed native.
  The arguments are the canonical `ilyn` texts of their types: the assembler
  interns each one in the `TYPE` table, names an argument tuple for the list,
  and `TYPEAPP` builds the value waiting for those types.  The machine pushes
  the native, applies the tuple and only then the real argument, so
  `parse with [Int] '42'` is the same call in both engines.
- `parse` joins the compiled natives as an observable one: a text that is not
  a value of the requested type reports `Error`, so a binding defers the call,
  a `try` around it catches the same message, and a strict position keeps the
  declaration with the interpreter.  An enumeration is reconstructed from its
  declaration rather than from the text, so `parse with [Maybe#[Int]] 'Some
  5'` works even when the program never builds `Maybe`.
- The `TYPE`, `ENUM` and argument-tuple tables travel through the linker.  The
  builder collects the type arguments every `with` performs, deduplicates and
  sorts them, and adds the declarations they name to `ENUM`; the loader merges
  the units' tuples and rebases the type indices a field or a tuple holds, and
  every `TYPEAPP` operand is patched to the merged tuple.  A type argument
  that names an enumeration of another unit cannot be written here, because
  the declaration's fields are not this unit's to describe, so that
  declaration stays with the interpreter and the run is the interpreter's.
- The loader decodes each `ENUM` entry with its parameters seeded as `a0`,
  `a1`, …, so a field keeps the parameter it names, and attaches the decoded
  declarations to every type it reads from `TYPE`.  A value built by `parse`
  therefore finds the cases of a nested enumeration without asking the
  checker again.
- Every native the native modules offer compiles.  A value native is either
  pure -- it forces only flat data or measures an array without looking
  inside, reports no `Error`, terminates, never applies a program function and
  never hands on an unforced cell -- or observable, which reaches further and
  therefore defers as a whole in a delayed position and is refused in a strict
  one.  An operation of a built-in effect compiles as `PERFORM` and reaches
  the shared handler stack, whose bottom frames are the built-in effects;
  `Input`, `Random`, `Time`, `Env`, `File`, `Process`, `Net`, `System` and
  `Output` need no native table entry.  The three groups are derived from
  `Builtins`, and a test fails when a new name is in none of them.
- A call in a forced position reads exactly the arguments its callee forces at
  the point of the call.  A native that may ignore an argument (`id`, `const`,
  the second operand of `||`, `&&`, `and`, and the function of `map`, `filter`,
  `any`, `all`, `foldl` or `foldr`, which an empty array never applies)
  receives a cell instead, so `const 1 (noisy ())` runs no `noisy` and
  `map (make ()) []` runs no `make`.  A parameter is a thunk like any
  local, so every parameter is recorded as possibly holding a deferred call:
  reading one in a strict position is refused and a call over one takes the
  delayed form.  This is what keeps `funct f (p (Int, Int)) = (fst p, 2)` from
  forcing `f (noisy ())` before the interpreter does.
- A float constant is written to the archive in normal form.  `Scientific`
  keeps the zeros a literal was written with, so `1.0` used to be coefficient
  10 at exponent -1, which the canonical reader rejects; the assembler now
  normalises the value, and the archive of a unit with a `Float` literal
  passes `dump bamse --check`.

## 0.2.9.0-gamma - 2026-12-08

The third stage of the `0.2.9.0` series.  Like the stages before it, it adds no
syntax, no typing rule and no effect row; a compiled program still prints the
same bytes, reports the same errors and exits the same way (Q24 a).  The
version banner and the `compilerVersion` of `ilyn` and BAMSE artifacts are
`0.2.9.0-gamma`.

- A call in a delayed position is postponed as a whole instead of leaving its
  declaration to the interpreter.  `CALL`, `TAILCALL`, `NATIVE` and `PERFORM`
  carry the `delayed` flag and allocate a `VDefer` cell that performs the
  application when the value is forced: an imported declaration, a compiled
  block, a native, or an operation.  `val y = + (noisy ()) 1` now compiles and
  prints `noisy` when `y` is forced, not when it is bound; `val y = f 3` does
  the same for an impure function of the same unit, and an operation bound to a
  `val` is performed when the binding is forced.
- The generator keeps the eager form for a call whose callee and operands are
  pure, so a chain of arithmetic bindings still allocates no deferred cells.
  Purity is a fixpoint over the unit's call graph: an operation or an imported
  call anywhere in a body makes it impure, and a call to an impure function
  makes the caller impure in turn.  The generator plans twice, once with every
  local callee assumed pure to compute that set and once with the real one to
  choose the form.
- A call that compiled code has to evaluate before the interpreter would -- the
  condition of a delayed `if`, a statement of a delayed block -- still keeps
  its declaration with the interpreter, because neither has a deferred form.
- An `imm` binding stays with the interpreter.  The interpreter gives it a copy
  of the thunk and its environment, so two readers run the effect twice; a
  compiled binding has no snapshot and would share one cell.  The snapshot is a
  later stage (Q31 ii).
- A snapshot copies a deferred cell the way it copies a thunk: the callee and
  every argument are frozen and the copy runs the call again.  An interpreted
  declaration that binds compiled code's delayed cell with `imm` therefore sees
  a new call, as the interpreter would, and a differential run stays
  byte-identical.
- A statement forces its value to weak head normal form, so `POP` does too
  before dropping it.  A statement whose value is a deferred cell performs the
  call, which the interpreter's S-Expr rule also does.
- A lambda becomes an anonymous BAMSE block.  The generator numbers the
  lambdas of each declaration, plans the body in a forced position and records
  the free runtime locals as captures; the frame is the parameter followed by
  the captured cells, and `LOADCAP` reads them.  `CLOSURE` pushes the closure,
  capture is by reference (the closure and the creation site share the cell),
  and a function may take or return a function value.  `build` still counts
  declarations, not blocks, so a lambda does not change the notice.
- A compiled block is boxed as `VBlockClosure` when it leaves the operand
  stack: stored in a local, passed as an argument or returned.  The value keeps
  its block, its captured cells and a partial application's argument prefix,
  and `applyValue` applies it one argument at a time, so a compiled closure
  reaches either engine and the interpreter's own closure reaches compiled
  code through the same path.  `CALL` and `TAILCALL` build a partial below the
  arity, enter the block at the arity and apply the rest to the result above
  it.  A snapshot freezes the prefix and the captures and runs the immutable
  block again.
- Partial application is compiled for a same-unit function, an imported one
  and a whitelisted native; a native stays the shared `VPartial`.  A bare
  top-level function used as a value still stays with the interpreter, because
  the interpreter binds it once while the machine would allocate a closure at
  each mention and `===` is physical equality; the refusal is per declaration.
- Array literals and pairs compile.  `ARRAY n` pops the element cells and
  `PAIR` the two components; both build the same value the interpreter's
  literal builds, so a cell made by either engine is read by `alen`, `at`,
  `fst` and `snd` from the other.  An element or a component is a thunk in the
  interpreter, so it is planned as a delayed position: a pure call there stays
  eager, an impure one takes the deferred form, and the effect happens when
  something forces the aggregate -- `sayn xs` prints the array after running
  the deferred elements, `alen` does not run them at all.
- Records compile.  `CONSTRUCT` opens the environment of a record literal
  from its fields' cells and `FIELDGET` hands on the cell of one field, so the
  two engines hold the same value: a record built by either one is read by the
  other, prints the same way and can cross the function boundary.  A literal's
  fields are thunks in the interpreter, so they are planned as delayed
  positions, and a field read forces the receiver to weak head normal form
  where the read stands.  The operand of `FIELDGET` is the field's index in the
  canonical sorted order, which is also the interpreter's `Env` map order, and
  the layout -- names, types and mutabilities -- travels in the `TYPE` table.
- The `TYPE` table is filled in.  A constructor's `CCtor` constant names the
  canonical `ilyn` text of its record type; the builder deduplicates the texts
  per unit, the linker merges them into one sorted table and rewrites the
  constants' indices, and the loader decodes an entry once into the existing
  `IR.TypeRep`.  Record types in the table use a closed empty row, so two
  literals with the same fields share one entry regardless of the row the
  checker gave the literal.
- A record update compiles as well: the checker gives it the base's full field
  list, where an inherited field is a read through the base, so the machine
  builds it with the same constructor as a literal.
- A record with a `var` or `imm` field and a field read whose receiver would
  have to force a deferred cell stay with the interpreter.
- Enumerations compile.  A constructor is the machine's one `CONSTRUCT`, whose
  `CCtor` constant names the case and the mutability of each field: a nullary
  constructor is the value itself and a case with fields is a function of them,
  which is exactly the `VPartial` the interpreter builds.  The instruction
  builds the interpreter's value -- the case name and one cell per field -- so
  `sayn`, `==` and a compiled value crossing the boundary agree without a
  second shape.  A field is a thunk in the interpreter and is planned as a
  delayed position, and the mutabilities travel in the constant, so a `var` or
  `imm` field allocates the cell the interpreter would.
- A constructor also fills the `ENUM` table.  Each unit publishes the
  declarations its compiled constructors name; the builder renders every field
  type with the declaration's parameters seeded, interns the canonical text in
  the `TYPE` table and writes the entry; the linker rebases the entry's string
  and type indices beside the constants.  An enumeration is also supported as a
  parameter or a result, because the machine keeps one address and never looks
  inside.
- A constructor of an enumeration declared in another unit still reaches the
  compiled caller through the boundary: the imported declaration is a value
  when the case is nullary and a function otherwise, so the caller calls the
  import with the fields -- or with none -- and keeps the interpreter's
  call-by-need order.
- `match` compiles as a chain of tests and jumps.  The subject is forced once
  where the match stands -- `FORCE`, the same normalisation the interpreter
  performs before it looks at a clause -- and parked in a slot; a clause is a
  sequence of tests that jump to its failure label instead of allocating a
  Boolean, and the accepted clause leaves its value where the match's end
  label is.  `CASE` compares the case name and its arity and `CASEFIELD` hands
  on the cell of one field, `TESTCONST` compares an integer, float, string,
  Boolean or unit literal by the constant's own kind, `PAIRGET` hands on a
  component of a pair, and a name binds the cell itself, as the interpreter's
  clause environment does.  A guard runs after the pattern, `as` binds the
  whole value, the alternatives of one clause share the slots its bindings
  name, and a nested `match` is an ordinary expression of its clause.  The
  checker proves the clause set total, so compiled code has no failure path.
- A pattern that the machine cannot test stays with the interpreter:
  `val e` compares with `==`, an array pattern slices a shared buffer, a cast
  pattern is a type-directed step, and `|->`/`<-|` take a subject apart by
  structure.  The refusal is per declaration, so a function that writes one of
  them keeps its own body while the rest of the unit compiles.
- Each written pattern fills the `PAT` table: the builder interns the kind and
  the canonical text the shared pretty-printer writes, deduplicates and sorts
  them so two builds agree, and every `MATCH` operand indexes the entry of the
  alternative it precedes.  The linker concatenates the tables of the units
  and rewrites the operands, and the disassembler prints the pattern of each
  clause beside its tests.
- Forcing an aggregate that is already a value now descends into it.  The
  interpreter's `forceValue` returned a cell that already held an array or a
  pair without forcing what it contained, so `sayn (alen xs)` followed by
  `sayn xs` printed `!vthunk: 1!` where the guide shows `[1, 2, 3]`; the walk
  now descends in that case too, as the function's contract already said, and
  both engines print the elements.  Scalar cells are untouched and keep the
  fast path.
- The differential suite gains closures, nested functions, calls through a
  value, partial applications (local, imported and native), over-application,
  an effectful closure and a closure captured from a deferred cell, plus two
  cross-unit programs that pass a compiled closure into an imported function --
  compiled and interpreted -- and apply the closure it returns.  The generator
  tests check the lambda block, its `freeVars`, `LOADCAP` and the short `CALL`
  of a partial.
- The differential suite gains a deferred operation, an impure local callee, an
  unforced binding, an `imm` copy and a snapshot of a deferred cell, and the
  generator tests check the delayed flag on `CALL` and `NATIVE` and the
  remaining refusals.
- The differential suite gains arrays and pairs: a literal, a function that
  returns an array, `alen`, `fst`, `snd`, an empty array and a pair built
  from impure components, where the effects happen when the aggregate is
  forced.  The generator tests check `ARRAY`/`PAIR`, their operands and the
  delayed flag on an element's call.
- The differential suite gains records: a literal read in source order, a
  nested record, a record passed to and returned from a function, a literal
  whose fields perform effects (reading one runs only that field, and showing
  the record runs the rest in canonical order), and a record built by the
  interpreter that a compiled reader takes apart.  The generator tests check
  the constructor's layout constant, the sorted field order, the `FIELDGET`
  indices and the canonical text of the `TYPE` entry.
- The differential suite gains enumerations: a nullary constructor, a case with
  one field and a case with two, an enumeration passed to and returned from a
  function, a case whose fields perform effects (they run when the value is
  shown, not when it is built), a recursive declaration and a program that
  builds an imported constructor, where both units fill an `ENUM` table.  The
  generator tests check the constructors' arities against their constants and
  the `ENUM` entry's cases, field names, mutabilities and canonical field
  types.
- The differential suite gains `match`: a constructor match, a literal match
  with alternatives and a binding, a guard, `as`, a tuple with a constructor
  in it, a nested `match`, the scalar literals, a subject forced by a wildcard
  clause (the effect happens where the match stands in both engines), and a
  program where both units compile a match over their own enumeration.  The
  generator tests check the forced subject, the case and literal tests, the
  field descent, the guard's jump and the `PAT` table with the index each
  `MATCH` names.
- Recursion compiles, direct and mutual.  A declaration is admitted together
  with the declarations it calls: the candidate set starts at every
  declaration and the pass drops the ones whose callees are not admitted, so a
  recursive group keeps all its members and a group that reaches a call the
  machine cannot run loses all of them.  Purity is computed the other way
  round, because a function is only safe to run before the interpreter would
  run it when it is sure to produce a value: a cyclic declaration is never
  pure, and the exclusion cascades to its callers.  A call to a recursive
  callee in a delayed position therefore takes the deferred form, and
  `val never = spin 0; sayn 'lazy'` prints `lazy` in both engines.  A partial
  application of a recursive function compiles as any other partial: it only
  builds a closure, so the callee has to be a block the closure can name, not
  a pure function.
- A call in a syntactic tail position replaces the frame.  The positions are
  the result of a function, an `if` branch, a block and the accepting clause
  of a `match`; each is generated as a tail block, so its last expression is a
  tail expression and a call there is a `TAILCALL`.  The callee takes the
  caller's return slot, so a loop of 300000 steps and mutual recursion keep
  the frame stack flat, exactly as the interpreter's own tail calls do (Q7 c,
  Q53 i); a call anywhere else is an ordinary `CALL` and stacks a frame, which
  is what the interpreter's continuation does.  A match in tail position ends
  its unreachable clause fall-through in a `RETURN` on an empty stack instead
  of running into the next block.
- `pred` joins the whitelisted natives, so the guide's and `long_loop`'s loops
  compile.
- The differential suite gains `recursion`: a factorial whose recursive call
  is an argument of `*` (an ordinary `CALL`), a 5000-step tail loop, mutual
  recursion, enumeration recursion through a `match` on both sides of the tail
  rule, and a recursive binding that is never forced.  The generator tests
  check that the recursive declaration and its caller compile and that both
  tail positions emit `TAILCALL` rather than `CALL`.

## 0.2.9.0-beta - 2026-12-07

The second stage of the `0.2.9.0` series.  It adds no syntax, no typing rule
and no effect row, and the observable surface stays the interpreter's: a
compiled program prints the same bytes, reports the same errors and exits the
same way (Q24 a).  The version banner and the `compilerVersion` of `ilyn` and
BAMSE artifacts are `0.2.9.0-beta`.

- TROLL, the BAMSE evaluator, runs a compiled unit's entry block.  It executes
  the instruction stream inside the interpreter's own `Interp` monad, so
  constants, calls and natives allocate and apply the same `Address` cells
  instead of a second store (AB1, Q52).  A frame holds the block's slots, the
  operand stack and a return index; `CALL`, `TAILCALL`, `RETURN`, `JUMP*`,
  `JUMPIF*`, `CLOSURE`, `NATIVE` and `PERFORM` are implemented.
- The beta code generator compiles total, scalar functions that never perform
  an effect earlier than the interpreter: `Int`, `Float`, `Boolean`, `String`
  and `()`, literals,
  parameters and `val`/`imm` bindings, `if`, parenthesised blocks, saturated
  calls to a same-unit function, to a declaration of another unit and to a
  whitelisted native.  A call to another module of the same unit is a local
  block; a call to another unit is a symbol import the linker resolves.  When
  the callee was compiled the call becomes a block call; otherwise the
  interpreter answers it.  A call in a delayed position keeps the interpreter's
  call-by-need order, so an imported call bound to a `val` is not performed
  until the binding is forced.  A declaration whose eager evaluation would
  perform an imported call or an operation earlier than the interpreter does --
  directly, or by forcing a value that still holds a deferred call -- stays
  interpreted, so the boundary cannot reorder effects.  Lambdas,
  collections, records, enums, `match`, handlers, `with`, `var`, division,
  partial application and recursion stay with the interpreter.
- `run` reads the tree `build` wrote under `.marran/bamse`, checks each unit's
  source hash against the current sources, and asks for `build` (E0024) when
  the tree is missing or stale.  A program is still loaded and checked first,
  because the interpreted declarations the image falls back to live in its
  module environments.  `--interpreter` needs no artifacts.
- The linker assembles the units into one executable image: it merges the
  tables, rebases every table operand and continuation, patches a compiled
  import to the callee's block, and keeps an interpreted import as a boundary
  reference with a fallback slot.  An exported symbol is answered by a block or
  by the interpreter's declaration, per declaration (AB8).
- `run` and `test` use TROLL when the entry unit's `main` was compiled and fall
  back to the interpreter otherwise.  `build` lists every declaration it left
  to the interpreter and ends with `declarations: N interpreted, M compiled`,
  so a normal run stays silent (AO1).
- `--interpreter` selects the interpreter for `run` and `test`;
  `--vm-trace` writes the TROLL instruction trace to standard error and
  reports a fallback there.  Neither changes standard output.
- `--help`/`-h` print the usage and exit 0, including after `run` and `test`.
- The linker orders units by their imports, rejects a missing unit, a missing
  name, a kind mismatch, a duplicate export and a cycle, and checks every unit
  against the index before returning it.
- BAMSE constants gain `CBoolean` (tag 6) and `CNil` (tag 7).  `PERFORM` names
  an operation in the concatenation of the `EFF ` tables, so the reader now
  checks that operand against the operation count rather than the effect
  count, and the generator deduplicates repeated operations.
- BAMSE `formatVersion` is 2.  The instruction word's upper half is a flag
  word, and bit 0 marks a delayed call; a reader rejects any other bit and a
  flag on an opcode that has no delayed form.  `CLOSURE`'s operand names either
  a block of the unit or, with bit 31 set, a `SYM ` import; the linker patches
  a compiled import to a block index and keeps an interpreted one.

## 0.2.9.0-alpha - 2026-12-07

The first stage of the `0.2.9.0` series, and a tooling-only one.  It adds no
syntax, no typing rule, no effect row and no observable behaviour: `run`
still uses the interpreter, and a program's stdout, stderr and exit code do
not change.  The version banner, the `compilerVersion` of `ilyn` sidecars and
the `compilerVersion` of BAMSE units are all `0.2.9.0-alpha`.

- The BAMSE archive format is written, read and disassembled: a fixed 32-bit
  instruction word, a section table, canonical tables, a validating reader
  that reports a corrupt, stale or unsupported archive as `E0024`, and a
  deterministic writer.
- `build [FILE]` writes one symbol-only `.bamse` unit per checking unit and
  the `marr.bamse` index under `.marran/bamse/`, plus the `ilyn` sidecars.
  A unit carries `META`, `FILE`, `STR `, the embedded sources and the export
  table, but no code; every export is marked "not compiled" and the command
  lists each declaration that stays with the interpreter.  Rows are exported
  too (kind 8), so the symbol table mirrors `ilyn`, even though a row has no
  run-time representation.
- `dump bamse [--check] [FILE|DIR]` disassembles a unit or a whole tree, and
  with `--check` validates the index, every unit and the hashes that tie them
  together.
- The `.marran/bamse` index is canonical Av, sorted by unit key, with
  `sourceHash`, `interfaceHash` and `payloadHash` per unit.

## 0.2.8.6 - 2026-12-06

The trampoline release.  It adds no syntax, no typing rule, no effect row and
no observable semantics: a tail call now returns to a driver loop instead of
keeping a Haskell frame, so tail recursion runs in constant space.  The
measurements are in `design/bench-0.2.8.6.md`.

- A function body in tail position returns a transient `VTailCall` cell;
  `chaseValue` is a driver loop in the underlying monad that applies it after
  the previous continuation chain is gone.  A call made from ordinary code, or
  from a native, follows `VTailCall` cells with `resolveTail`, which does not
  force a plain thunk, so `if` and block branches stay lazy exactly as before.
- The cells of the chain that reached a call are pointed at the cell the call
  returned (a `VIndirect` forwarding cell) instead of being carried as a
  growing list.  Shared accumulators stay shared and the live set does not grow
  with the loop.
- A tail call that would close a forwarding loop -- a value that needs itself,
  such as `val a : Int = f a` with `f x = x` -- is reported as the existing
  `E0020` blackhole diagnostic instead of hanging.
- The 1 600 000-step tail-call probe drops from 427 MB of live data to 0.39 MB;
  200 000 steps from 56 MB to 0.39 MB.  Time and allocation remain linear and
  the per-step allocation is slightly lower than before.
- `src/IntInterpreter.hs` is folded into `src/Interpreter.hs` (the module is
  now just `Interpreter`).  This is a source layout change with no API change.
- The realistic workloads are unchanged within run-to-run noise except
  `encoding`, which allocates 28% more and runs about 30% slower because every
  function body is now evaluated in tail position and pays one transient call
  cell.  `grep` is within 3% of 0.2.8.5; without the forwarding cells it did
  not finish in 300 s on the same input.
- `bench/run.py` selects `bench/data-<profile>` for a non-default profile; it
  used to reuse an already generated `bench/data` and measure the default
  inputs under a tiny label.

## 0.2.8.5 - 2026-12-05

The performance release.  It adds no language syntax: the interpreter and the
standard library get the fixes found by measuring realistic workloads at
`-O2`.  The full report is `design/bench-0.2.8.5.md`.

- The interpreter keeps the thunk-forcing bookkeeping in `IntSet`s updated in
  place instead of immutable maps, moves the hot state into `IORef`s, and
  writes a chased chain back into a bounded prefix instead of rebuilding it.
- A native operation forces its argument to weak head normal form, not deeply;
  a native array loop (`map`, `filter`, `foldl`, `foldr`, `zip`) no longer
  builds one continuation per element.
- New native `Arrays.prepend` and `Arrays.append` add one element to the front
  or the back of an array and copy it.  `List.to_array` is pure Mårran again
  and gathers the result in chunks of 64, so converting a list is linear;
  `Array` re-exports the two new functions.
- New native `Input.read_all_lines`; `Io.read_lines` is now a wrapper over it
  and keeps no interpreter frame per line.  Reading 300 000 lines (8 MB) drops
  from 16.7 GB of allocation, 12.4 s and 649 MB of live data to 0.17 GB,
  0.42 s and 43 MB, and the smallest heap that passes falls from 512 MB to
  256 MB.
- `Regex.search` is a single pass: every NFA thread carries its start
  position, so the engine no longer restarts at every position, and
  `find_all`/`replace` advance a cursor over the suffix.  `grep` on the
  9.6 KB corpus drops from 160 s to 50 s; the dialect, the API and
  leftmost-longest matching are unchanged.
- The standard library stops rebuilding immutable arrays one element at a
  time: `Text.lines`, `Encoding`, `Csv`, `Json`, `Text.repeat`, `Text.fill`
  and `Iter.to_array` build linearly, and `List.length` is tail-recursive.
- Measured on the workloads in `bench/`: `utf8` on 8 KB falls from 289.6 GB
  of allocation and 45.3 s to 8.9 GB and 3.9 s; `weblog` from 4.22 GB and
  5.4 s to 1.53 GB and 0.62 s; `events` from 21.1 GB and 19.2 s to 2.65 GB
  and 1.02 s; `walk` from more than 600 s to 0.94 GB and 0.54 s.

## 0.2.8.4 - 2026-12-05

The standard-library audit.  Group 7c fixes the defects found across the
thirty-three source modules, moves the remaining hot paths onto the native
operations, and completes the HTTP, `Test`, `Regex` and `Iter` surfaces.  The
release adds no new language syntax; the contiguous array representation
uses the `vector` package, the one new dependency.

- Native arrays are now contiguous vectors instead of linked lists.  `alen`,
  `at`, `head`, `tail`, `take` and `drop` are O(1); `map`, `filter`, `concat`,
  `zip` and `reverse` still copy.
- `Array.head` and `Array.tail` perform the catchable `Error` on an empty
  array, matching `last` and `at`; `Array.any` and `Array.all` short-circuit.
  `Array.reverse`, `find`, `find_index` and `index_of` are available.
- `Numbers` gains the pure `quot` and `rem`.  Integer `/` and `%` both perform
  `Error` on a zero divisor; float arithmetic stays pure (`/.` keeps IEEE
  `Infinity`/`NaN`, and `%.` returns `NaN` on a zero divisor).
- Text files, standard streams and process text are pinned to UTF-8 instead of
  the host locale.
- New native operations: `Strings.is_empty`/`starts_with`/`ends_with`/
  `index_of`, `Bytes` `append`/`find`/`split`/`starts_with`,
  `Net.recv_all`/`recv_line`, `File.is_file`/`is_dir`/`walk` and
  `Random.seed`.  `Net.send_text` now sends the whole text and returns
  `Either[String; ()]`; `send_bytes`/`send_all` keep the partial primitive.
- `Process` gains `run_bytes`, `run_bytes_in` and `run_with_stdin`.
- `Map.lookup`/`member` and `Set.member` use the sorted invariant with a
  binary search; `of_array` sorts once and removes adjacent duplicates;
  `delete` descends instead of filtering.  `Map.map` stops rebuilding the map
  with one insert per entry.
- `Test.Case` is row-polymorphic (`Case R`), so a case may perform `File`,
  `Net`, `Env` or `Process`; `run` and `run_main` carry the same row.
- `Http` is redesigned: bodies are `Bytes` with `body_text`/`request_text`
  helpers, handlers are `Request -> {R} Response`, `Limits` replaces the fixed
  caps, and `serve_n`/`close` stop a server.  URLs gain fragments and
  bracketed IPv6 hosts and reject credentials; requests reject
  `Transfer-Encoding`; responses honour `Content-Length`, `chunked` and
  read-until-close; `show_response` never writes both framings.
- `Regex` adds counted repetition `{n}`, `{n,}` and `{n,m}` (capped at 1000)
  and the ASCII classes `\d`, `\w` and `\s`.
- `Iter` adds `iterate`, `cycle`, `enumerate`, `enumerate_from`,
  `take_while`, `drop_while` and `chain`.
- `Format.format` accumulates pieces on a list and joins once, so it is
  linear in the template and the output.
- `app/stdlib/main.marr` is removed from the standard library.
- `docs/stdlib.md` and `docs/guide/16-stdlib.md` are updated for the new
  surfaces, costs and encodings.  The suite passes with 791 examples, adding
  HTTP, Regex, Map/Set model, Iter, Net, File and `Random.seed` coverage.

## 0.2.8.3 - 2026-12-04

Opaque byte strings.  Group 7b replaces the source alias `Bytes = [Int]` with a
native type backed by one contiguous buffer, adds a native `Bytes` module and
moves every byte path in the standard library onto it.  There is no new
language syntax, no scalar `Byte` and no new Haskell dependency.

- `Types` gains `TBytes` and `TABytes`; `Bytes` is a built-in type name next to
  `Int`, `String` and the rest.  The source module re-exports it with
  `type Bytes = Bytes`, so `import bytes [Bytes]` still works and the name is
  not cyclic.
- `Value` gains `VBytes BS.ByteString`.  A byte string is immutable and a
  snapshot shares it; `===` is identity and `==` compares the contents.
  `show`, `describe` and the stringifier print the canonical form with
  lowercase, two-digit hex literals: `[0x00, 0x0a, 0xff]`.
- The native `Bytes` module provides `bytes_empty`, `bytes_length`,
  `bytes_at`, `bytes_slice`, `bytes_concat`, `bytes_repeat`,
  `bytes_of_array`, `bytes_to_array` and `bytes_compare`.  `bytes_at`
  performs `Error` outside the range; `bytes_slice` clamps both ends and
  shares the buffer; `bytes_of_array` performs `Error` on an element outside
  0–255.  There is no `from_array`.
- `app/stdlib/bytes.marr` keeps its API and gains `of_array`/`to_array`.
  `check` keeps its `Either` contract and the exact
  `byte at index i is not in 0..255` message and wraps the one `of_array` call
  in `under Error`, so its public row stays empty.  `is_byte`, `compare`,
  clamping `slice` and `at : {Error}` are unchanged.
- `File`, `Net`, `encoding` and the internal `http` parser move to `Bytes`
  across their interfaces.  `send_all` loops with an O(1) `slice` instead of
  array `drop`; `encoding` packs once when it constructs a new byte string and
  never unpacks its input; `http` scans and splits with `length`/`at`/`slice`
  and accumulates `[Bytes]`.
- `parse with [Bytes]` accepts exactly the `show` form: comma-separated,
  lowercase, two-digit `0x` literals with optional whitespace.  Decimal,
  short and uppercase literals are errors.  `parse with [Int]` is unchanged.
- Ilyn encodes `TBytes`/`TABytes` as `{ tag: "bytes" }` and bumps
  `formatVersion` to `2`.  The reader accepts versions 1 and 2 and rejects a
  newer one; a version-1 document cannot contain the new tag.
- `docs/stdlib.md`, `docs/guide/16-stdlib.md` and `docs/ilyn-schema.md`
  describe the opaque type, the new module and the schema addition.  The suite
  passes with 789 examples, including the binary loopback echo, the canonical
  parse round-trip, the `===` distinction and the Ilyn writer fixtures.

## 0.2.8.2 - 2026-12-04

The network half of the standard library.  Group 7a adds `net` and `http`, the
native `Net` module they need, and the draft structure of the reference
manual.  The release adds no language surface and no new Haskell dependency;
`network` was already in `package.yaml`.

- `app/stdlib/net.marr` wraps blocking TCP as `Either[String; T]`:
  `connect`, `listen`, `accept`, `local_port`, `resolve`, `send_bytes`,
  `send_text`, `send_all`, `recv_bytes`, `recv_text`, `peer_address`,
  `close` and `close_listener`.  `Socket` and `Listener` are transparent
  `#{ val raw Int }` records; `Address` is `#{ val host String; val port Int }`.
  The interpreter keeps a per-run table from the number to the host socket and
  closes anything still open when the program ends.
- The native `Net` module provides the ten raw operations
  `net_connect`, `net_listen`, `net_accept`, `net_local_port`, `net_resolve`,
  `net_send_bytes`, `net_recv_bytes`, `net_peer_address`, `net_close` and
  `net_close_listener`.  They perform `Error` on a host failure and block; a
  stale handle is a diagnostic.  `send_all`, `send_text` and `recv_text` are
  written in Mårran.
- `app/stdlib/http.marr` is HTTP/1.1 over `net`, also in Mårran.  It adds
  `Url`, `Request`, `Response`, `parse_url`/`show_url`, a client
  (`request`, `get`, `post`), case-insensitive `header`, the parser and
  printer for both messages, and a one-connection-at-a-time server
  (`serve_once`, `serve`).  Responses use `Content-Length`, `chunked` or
  read-until-close; header bytes are capped at 64 KiB and a body at 8 MiB.
- The client sends `Host`, `Content-Length` and `Connection: close` unless the
  caller supplied them.  The server reads one request, calls the handler and
  closes.  There is no keep-alive, redirect, cookie jar, compression, HTTPS or
  HTTP/2.
- `docs/reference-manual.md` is the structure of the reference manual: the
  chapter list and the scope of each chapter, with the normative text reserved
  for `0.2.9.9`.
- The reference and the guide gain `net` and `http` sections and a pure
  network example; `design/stdlib-0.2.8.md` records the raw-handle split.
  `test/StdlibSpec.hs` gains a loopback echo server, a loopback HTTP server
  and a Haskell client for `serve_once`.
- The suite passes with the two new modules, the native table check and the
  loopback cases.

## 0.2.8.1 - 2026-12-04

The test and logging half of the standard library.  Group 6 adds `test` and
`log`, the command `marran test`, and the `log.level` configuration field.  No
new native name, effect or dependency is introduced.

- `app/stdlib/test.marr` defines `Case`, `Report`, `test`, the five
  assertions, `run` and `run_main`.  `run` prints `ok name` or
  `FAIL name: message` for every case and keeps going after a failure; the
  returned `Report` carries the counts.  `run_main` adds the `N passed, M
  failed` summary and exits with 1 when a case failed.  `assert_eq` reports
  `expected <x>, got <y>`, `assert_ne` reports that both values are equal,
  `assert_true`/`assert_false` use the caller's message, and `assert_error`
  forces the body so a lazy error cannot escape the handler.
- `marran test [FILE]` runs a test program.  The target is the positional
  file, then `--input-file`, then `tests.marr`; the configured `inputFile`
  names the program rather than the suite and is not consulted.  The per-case
  lines and the summary go to standard output.
- `app/stdlib/log.marr` defines `Level`, `Logger`, `level_from_string`,
  `default`, `enabled` and the four writers.  A writer prints `TAG message`
  to standard error when the message's level is at least the logger's;
  `default` reads `MARR_LOG_LEVEL` and falls back to `Info` when it is unset,
  empty or unknown.
- `marr.av` gains `log { level ... }`.  The command line validates
  `debug`/`info`/`warn`/`error` (any case), exports the value as
  `MARR_LOG_LEVEL` before `run` and `test`, and leaves the caller's variable
  alone when the field is absent.  An invalid value is `E0022`.
- `exit` flushes standard output and standard error before leaving the
  process, so `run_main`'s summary is not lost on a redirected stream.
- The reference and the guide gain `test` and `log` sections and an example;
  `design/stdlib-0.2.8.md` records the implemented formats.  The suite passes
  with the new module, CLI and configuration examples.

## 0.2.8.0 - 2026-12-04

The system half of the standard library.  Group 5 adds `io`, `file`, `path`,
`args`, `env`, `process` and `time`, with the native plumbing they need, the
reference, a guide example and the design record.

- `app/stdlib` gains seven modules.  `io` covers the standard streams and
  `read_line_opt`/`read_lines` stop at EOF instead of turning it into an error;
  `file` wraps text, bytes, directories, rename, size and mtime as
  `Either[String; T]` with a total `exists`; `path` is a pure lexical POSIX
  subset; `args` parses flags, options and positionals over the strings
  `System.args` returns; `env` is a total `Maybe` layer over the environment;
  `process` runs a child directly and captures both streams; `time` adds the
  monotonic and wall clocks, civil-date conversion and ISO 8601/RFC 3339
  formatting.  Every module is embedded in the executable like the earlier
  groups.
- The native modules gain `input_eof` and `read_all` for `Input`, `esay` and
  `esayn` for `Output`, `env_has`, `unset_env` and `env_names` for `Env`,
  byte, rename, directory, size and mtime operations for `File`, and
  `time_monotonic_ms`, `time_unix_ms` and `time_local_offset_minutes` for
  `Time`.  A new native `Process` module provides `process_run` and
  `process_run_in` under a `Process` effect; the command is run without a
  shell and the child inherits the environment without stdin.
- The stdlib wrappers force the native result before building `Right`, so a
  host failure is a `Left` rather than an `Error` hidden in an unforced value.
- The parser accepts the documented `try {() = ...} {msg = ...}` handler and
  parenthesised multi-parameter lambdas, `{(a; b) = ...}`.  Both forms were
  used by the new modules and are now part of the tested grammar.
- `package.yaml` adds the `time` and `network` Haskell packages for the clocks
  and the upcoming socket work.  `Stack` regenerates `Marran.cabal`.
- The reference documents the new native names and the seven source modules;
  `docs/guide/16-stdlib.md` gains a system-module example, and
  `design/stdlib-0.2.8.md` records the accepted D1–D13 decisions.
- The suite passes 761 examples.  The 0.2.6 performance benchmarks remain
  open; they are not part of this release.

## 0.2.7.2 - 2026-12-04

The documentation record for the text and data library.  The eleven modules
keep the code and the signatures of `0.2.7.1`; this increment records the
shipped API and corrects the reference where it described a different
design.

- `design/stdlib-0.2.7.md` now records the shipped surface.  The notes that
  changed: `Float` is an exact decimal, so `JNumber` keeps a long integer and
  `1e400` is finite; `pi`, `e`, `bytes.empty` and `format.empty` are nullary
  functions; `random` defines `checked_random_int` and exports it as
  `random_int`; `regex` exports `matches`; and the rounding functions fail on
  a non-finite value rather than on an `Int` range.
- `docs/stdlib.md` documents release `0.2.7.2` and corrects the `random`
  export names, the `JNumber` integer limit and the `math` conversion limit.
- `docs/guide/16-stdlib.md` gives every new module a sentence in the module
  map, besides the `text`/`json`/`format` example.
- The 0.2.6 performance benchmarks remain open; they are not part of this
  documentation increment.

## 0.2.7.1 - 2026-12-04

The text and data half of the standard library.  The two increments planned as
`0.2.7.0` and `0.2.7.1` ship together; the reference and the guide chapter are
here too.  `0.2.7.2` records the shipped API in the design document, and the
benchmarks remain open.

- `app/stdlib` gains eleven modules: `text`, `bytes`, `encoding`, `parse`,
  `format`, `json`, `csv`, `regex`, `math`, `sort` and `random`.  Every module
  declares its exports, imports only what it uses, and is embedded in the
  executable like the `0.2.6` modules.
- `bytes` is a transparent `[Int]` with values in 0–255, because the language
  has no native byte type yet.  `check` reports the first element outside the
  range and `at` is the array index, so a byte string can always be validated
  at the boundary.
- `encoding` writes and reads UTF-8, hex and base64.  Every decoder is total
  and returns `Either[String; Bytes]` with the byte offset of the problem;
  `decode_utf8` rejects truncated, overlong, surrogate and out-of-range
  sequences.
- `parse` wraps the type-directed native `parse` as `parse_text` and adds
  `parse_int`, `parse_float`, `parse_boolean`, `parse_unit` and `parse_or`.
  The call writes its type argument: `parse_text with [User] text`.
- `format` builds strings from pieces and fills `{}` templates.  `{{` and `}}`
  are literal braces; too few or too many arguments and a lone brace are
  `Error` with the position.  Numeric precision and dates are not part of this
  release.
- `json` defines the `Json` enum with `JNull`, `JBool`, `JNumber`, `JString`,
  `JArray` and `JObject`.  `parse_json` accepts RFC 8259, rejects trailing
  commas, comments, leading zeros and trailing input with an offset, and
  decodes surrogate pairs.  `JNumber` stores a `Float`; an integral finite
  value prints without a fractional part.  The accessors (`field`, `index`,
  `as_*`) return `Either`.
- `csv` parses and prints RFC 4180.  A record ends at CRLF, LF or CR; quoted
  fields may contain commas and newlines and double their quotes.  Malformed
  input is `Left` with the line and column, never a partial result.
- `regex` is implemented in Mårran as a Thompson NFA over a `[Int]` program.
  The subset is literals, `.`, classes and negated classes, ranges, grouping,
  alternation, `*`, `+`, `?` and the `^`/`$` anchors; there are no capture
  groups, backreferences, lookaround or counted repetition.  Matching is
  leftmost-longest and does not backtrack catastrophically.  The design calls
  the predicate `match`; `match` is a keyword, so the module exports it as
  `matches`.
- `math` adds `pi`, `e`, the float functions, `floor`/`ceil`/`round`/`trunc`,
  `clamp` and `sign`.  The constants are nullary functions in this release, so
  the spelling is `pi ()` and `e ()`.
- `sort` provides stable `insertion_sort_by`, `merge_sort_by`, `timsort_by`
  and `radix_sort`, with `sort` and `sort_by` as the defaults.
- `random` adds checked `random_int`, `random_float`, `random_boolean`,
  `random_string`, `choose` and `shuffle`.  A reversed range and an empty
  choice are `Error`; `shuffle` is a Fisher–Yates shuffle over the immutable
  array.
- Functions and lambdas that use a type-directed native on their own type
  parameter are now type-directed themselves, so a wrapper such as
  `parse_text` works with `with` instead of needing a concrete helper.
- `Float` grows a value that keeps `NaN`, `+Infinity` and `-Infinity` distinct
  from finite numbers.  Arithmetic propagates them and `/.` follows IEEE
  division.  `compare_float_total` makes the standard-library order total:
  `NaN` equals itself and sorts after every number, so `Map[Float]` and
  `Set[Float]` accept it.  The native `==` and `==.` keep the IEEE answers and
  still report `NaN` as unequal to itself.
- New natives back the library: `Strings.chars`, `ord` and `chr`, and
  `Numbers.sqrt`, `cbrt`, `pow`, `exp`, `log`, `log2`, `log10`, `sin`, `cos`,
  `tan`, `asin`, `acos`, `atan`, `atan2`, `floor`, `ceil`, `round`, `trunc`
  and `compare_float_total`.
- `docs/stdlib.md` documents all eleven modules with signatures, effect rows,
  semantics and cost, and records the `NaN` order, the `Float` precision of
  `JNumber`, the RFC 4180 choices and the regex subset.  The guide chapter
  gains a text/JSON/format example.

Tests: 751 examples, 0 failures.

## 0.2.6.0 - 2026-12-03

The Mårran standard library, its reference, and the fixes the library needed.
The three parts planned as `0.2.6.0`–`0.2.6.2` ship together.

- `app/stdlib` now holds nine Mårran modules on top of the natives:
  `ordering`, `maybe`, `either`, `prelude`, `array`, `list`, `iter`, `map` and
  `set`.  Every module declares its exports and imports only what it uses, so
  a program can import a module by file name and bring no hidden names.
- `Map` and `Set` are records that store the key comparator in the value.
  `empty`, `singleton` and `of_array` take the comparator and the other
  operations read it.  Because a function field has no structural `show` or
  `==`, both modules export `show` and `equal`, which look only at the sorted
  array.  `Map.union` lets the second map win and keeps its comparator;
  `Set.union` keeps the first set's comparator, while `intersection`,
  `difference` and `subset` test membership with the second one.
- The array conversions are `of_array` and the folds are `foldl` in `array`,
  `list`, `iter`, `map` and `set`; `take` and `drop` with a non-positive count
  agree across `list` and `iter`.
- The standard-library sources are embedded in the executable.  A downloaded
  binary now runs `import map` without an `app/stdlib` next to it; a file on
  disk still wins, so a project can override a module.  The splice reads the
  files at compile time, so editing one rebuilds the library, and the sources
  are listed in `extra-source-files` for the sdist.
- `docs/stdlib.md` documents both layers: the natives and the nine Mårran
  modules with signatures, effect rows, semantics and cost.  The guide chapter
  points at it for both.
- Mårran source is read as UTF-8 regardless of the locale.  A file that is not
  valid UTF-8 is a loader error that names it instead of a decoding exception.
- A `val` or a single-name `let` whose binder has a type annotation may
  mention the name it defines; without the annotation that mention is still
  `E0018`.  Destructuring patterns stay non-recursive.
- An unresolved mention no longer charges `Read` immediately: the declaration
  records a conditional obligation and flushes it at the end, so a type
  parameter or a pure type costs nothing and only a stateful type pays.
- A handler clause runs in the handler's lexical environment, so a helper can
  use the state a `run_state` holds; `resume` still returns to the caller.
- Joining two call rows prefers a rigid tail, so an eta-expanded call reports
  the same row as the direct one.

Tests: 735 examples, 0 failures.

## 0.2.5.3 - 2026-12-02

The first part of the guide, an English standard-library reference, and a fix
to the scope of a `forall` binder.

- The guide now follows the language from installation to a worked program:
  installation, quickstart, the command line, the editor, modules, values,
  bindings, functions, mutation, records, enumerations, arrays, generics,
  effects, handlers, the standard library, diagnostics and one complete
  program.  It is written in English, built with MkDocs Material and deployed
  to GitHub Pages from the integration branch.  The pages use a locale suffix
  (`page.md`, later `page.ru.md`), so adding a translation does not move the
  English source.
- The programs in the chapters are runnable examples under `app/marr/guide`.
  The test suite runs each one and compares its standard output, its
  diagnostic, its standard input and its arguments with the sidecar files, so a
  documented result cannot drift from the compiler.
- `docs/stdlib.md` replaces the Russian standard-library page with an English
  reference.  Its signatures use capital letters for metavariables, not literal
  source; the guide says so where the reference is introduced.
- `TForall` now binds every group it lists.  A row variable in the body is the
  quantified variable instead of a fresh meta, and a backticked effect
  parameter resolves to its binder.  The surface syntax is unchanged: a bare
  name in a row is still a row alias, so a quantified effect or row that
  appears inside a row is written with a backtick.  The examples in
  `docs/syntax.md`, `docs/names.md` and the generics chapter that showed the
  wrong spelling are corrected.
- CI runs on `0.2` and `main`; the integration branch is renamed from `0.2.3`
  to `0.2`, and the release, documentation and CI workflows follow the new
  name.

Tests: 695 examples, 0 failures.

## 0.2.5.2 - 2026-12-01

Fixes to the language server and the editor grammar reported after `0.2.5.1`,
the release pipeline that ships the server, and the `--version` flag.

- The server checks a module whose header is not `module Main` and follows its
  imports, so a library file no longer fails with "a file that is run must say
  `module Main`".  `run` still requires `Main`; the rule belongs to running a
  file, not to reading it.
- Hover resolves a local binder or use through the value scope, so a parameter
  named `pred` no longer shows the built-in `pred`.  A top-level name shows its
  declared scheme instead of the type the checker instantiated at that use, so
  a polymorphic built-in such as `id` no longer reads as a row of internal
  metas.  A `val` or `let` binder with no typed use takes its type from the
  bound expression.  The reported range is the exact name token.
- A name is scanned up to a following string quote: an apostrophe starts a
  string and is not part of a name.
- A parse failure keeps the span of the token that caused it, so the editor
  marks that token instead of the start of the file.
- An inferred type variable keeps the spelling the source wrote, and a
  declaration's parameters stay in the order it names them: `funct either
  [A B C] ...` reads `forall [A B C] ==> ...`, not `forall A C B`.  Only an
  internal checker meta or generated skolem, which has no source name, prints
  as a hole `_` (with the type variable sigil, ``` `_ ```).
- Hovering a module's own name in `module Either` describes the module, not the
  `enum Either` of the same spelling, and go to definition does not jump to the
  enum.
- A hover is wrapped in a Markdown code span whose delimiter is longer than any
  backtick run in the type, so the type variable sigil appears literally and a
  trailing backtick no longer leaks out or breaks selecting the text.
- The compiler publishes one `marran-exe` asset per platform and a
  `server-manifest.json` from `.github/workflows/server-release.yml`.  A stable
  tag attaches them to that release; a push to a development branch updates the
  rolling `server-latest` prerelease.
- The VS Code extension downloads the matching server from that manifest into
  its global storage, checks the SHA-256, installs it atomically, and offers to
  restart when a newer build is ready.  `marr.serverExecutable` still overrides
  the managed server, and `marr.serverChannel` selects `stable` or `nightly`.
- `marran-exe --version` and `-V` print the compiler version, so an installed
  server can be identified without starting it.
- The server workflow also builds `linux-arm64` and, after publishing, runs a
  smoke test that downloads the published manifest, checks the SHA-256 and
  executes `--version` on the released Linux server.
- A handler type prints its real clauses without the synthetic identity `then`
  clause, and a clause lambda is flattened: `under Math to add 5 (sub 3 2)
  handle  | add x y => true`.
- Hover and go to definition ignore a word inside a comment or a string; only a
  lexer name token is a name.  A string literal still hovers as its own type.
- A document symbol's range is the whole declaration and its selection range is
  the name token; go to definition returns the name token too, so choosing
  either lands on the name rather than highlighting the whole declaration.
- The VS Code grammar highlights the built-in types (`Int`, `Float`,
  `Boolean`, `String`, `Nothing`), effect and row constructors, and the
  operation at the head of a handler clause.  `Nil` is a constructor of the
  list enum, not a built-in type, and is no longer coloured as one.  Word-based
  selection follows the lexer's names, including names made of operator
  characters.

Tests: 672 examples, 0 failures.

## 0.2.5.1 - 2026-12-01

References, rename, code actions and a bounded analysis cache.

- `textDocument/references` finds every use of the top-level or local name under
  the cursor and includes the declaration only when the client asks for it.
- `textDocument/prepareRename` returns the exact name token, and
  `textDocument/rename` edits only that token in every file of the checked
  program.  A parameter, `val`, match pattern or handler argument shadows a
  top-level name of the same spelling, and a rename respects that scope.  In an
  import that renames the name with `as`, the imported spelling is renamed and
  the local alias is left alone.  A built-in has no editable declaration and is
  refused.
- Code actions for `E0007` offer the did-you-mean replacement the diagnostic
  already carries, and an import of a name that another module in the checked
  program publishes.  The import names the single declaration and is inserted
  after the last import line.  A module reached under another directory is not
  offered, because its import needs the directory form.
- A program that fails type checking keeps its elaborated declarations, so
  references, rename and code actions still work on the file being edited.
- The server keeps up to eight whole-program analyses.  A hit requires the
  document text and every imported source to be unchanged, so a stale program
  is never served; a save or a reopen of the same text skips the check.
- Latency was measured in-process with an optimised build: about 0.10–0.12 s
  for a 1,000-line file and about 0.28–0.32 s for a 2,000-line file.  The
  300 ms target is met at one thousand lines and reached at two, so interfaces
  are not cached and modules are not rebuilt incrementally in this release.
  Lexing a file once for both the parse and the name index cut the cost of the
  occurrence table by about a third.
- `docs/cli.md` describes the new requests, the cache and the measured latency.

Tests: 652 examples, 0 failures.

## 0.2.5.0 - 2026-11-30

The language server MVP and the first editor client.

- `marran-exe lsp` speaks the Language Server Protocol over stdin/stdout.  It
  takes no arguments, switches to the workspace folder from `initialize`, and
  keeps the compiler's tracing on stderr so the protocol stream stays clean.
- Diagnostics cover the open document and the files it imports.  A change
  rechecks the whole program after a short delay, a newer change cancels a
  pending check, and a check that has been overtaken is not published.
- Hover shows the inferred type; go to definition returns the declaration the
  elaborator resolved; completion offers declarations and builtins; document
  symbols list the top-level declarations.
- Positions are converted between the compiler's character columns and the
  protocol's UTF-16 code units, including non-BMP characters and CRLF input.
- The server answers `textDocument/semanticTokens/full` with an empty token
  set, because the `lsp` package advertises the capability unconditionally.
  Semantic highlighting itself is not implemented; the TextMate grammar
  remains the source of colours.
- The VS Code extension `Fancryer.marr` 0.1.0 bundles the TextMate grammar and
  a client for `marran lsp`.  It is published from GitHub Actions with
  Marketplace Trusted Publishing, without a long-lived personal access token.
- `docs/cli.md` documents `marran lsp` and the scope of this release.

Tests: 642 examples, 0 failures.

## 0.2.4.2 - 2026-11-30

Configuration, a command line and compiler interfaces for the 0.2.4 line.

- `marr.av` is an Av configuration with `inputFile` and `args`.  The layers,
  weakest to strongest, are the built-in defaults, the user file, the project
  file, `MARR_CONFIG` and the command line.  The project file is `--config
  FILE`, otherwise `./marr.av`, otherwise the nearest `marr.av` above the
  target.  Unknown keys, duplicate keys, wrong types and profile violations
  are `E0022`.
- The command line is `run`, `--run`, `check`, `dump PHASE`, `bench` and
  `--bench-edges`.  `--` passes the remaining arguments to the interpreted
  program; `--format` selects `pretty` or `sexp` for a dump.  Exit codes are
  `0` success, `1` program failure, `2` usage or configuration error and `3`
  a lexer, parser, elaboration or type error.
- `run` and `check` write compiler interfaces to `.marran/ilyn`: one `ilyn`
  file per compilation unit and the `marr.ilyn` project index.  A unit is
  named after its module, or `A+B-<hash>.ilyn` for a cycle.  Keys are paths
  relative to the project root; a source outside it gets `external/<hash>`.
- An interface records the module header, its names, schemas, type, effect,
  row and enum declarations, the support closure of private declarations used
  by a public scheme, source spans and hashes.  A source is hashed after BOM
  and line-ending normalisation.  The public hash covers the interface without
  spans, display hints, the key, the source and the dependencies; a re-export
  from another unit also records that unit's public hash.
- A corrupt, stale or unsupported interface is `E0023`.
- `docs/cli.md` is the English reference for the command line and `marr.av`;
  `docs/av-profile.md` and `docs/ilyn-schema.md` hold the formats.
- The obsolete `app/guess.marr`, `app/infer.marr`, `app/main_ec.marr`,
  `app/main_el.marr` and `app/main_ic.marr` scratch programs are removed.

Tests: 623 examples, 0 failures.

## 0.2.3.2 - 2026-11-28

Syntax freeze for the 0.2 line.  The surface is frozen: only semantics, errors,
warnings and the internal AST may change before `0.3.0`.

- `pattern`, `demands`, `ensures`, `unwinds`, `${` and `<-` are hard reserved
  tokens.  A program that uses one as a name no longer parses; there is no soft
  migration, because no program depends on the old spelling.
- Tuple patterns parse and match pairs.  `a, b` and `(a, b)` are the same
  pattern, and a tuple is irrefutable when both of its components are.
- A `<-|` chain nests to the left: `a <-| b <-| c` is `(a <-| b) <-| c`.
  `|->` remains right-associative, and a comma is looser than either arrow.
- `1e3`, `1e+3` and `1E3` are floats; a decimal point is no longer required for
  an exponent.
- Strings escape `\n`, `\t` and `\r`, as well as `\\` and `\'`.
- Record type and type-argument fields require a `;` between fields.  A
  trailing separator is accepted wherever a separated list already allowed it:
  record types, record literals, arrays, effect operations, type applications
  and effect rows.
- `with` spells its type arguments as a plain `[...]`; `#[...]` is only the
  ordinary type application.
- The unused raw array-block entry is gone; a block entry is a parenthesised
  block.
- `docs/syntax.md` records the frozen grammar, the reserved tokens and the
  accepted quirks; `docs/names.md` records naming, namespaces and qualification.
- Conformance suite v1 (`SYN-001` to `SYN-030`) checks every frozen rule with a
  full module that must parse and one that must not, and
  `test/conformance/manifest.tsv` keeps the rule list in step.  CI runs the
  suite and checks that both documents are present.

Tests: 554 examples, 0 failures.

## 0.2.3.1 - 2026-11-26

Qualified names: `M::x` now works in every namespace a name can occupy --
types, type arguments, effects, rows, values, constructors and effect
operations -- and the loader resolves the spelling against the module the file
actually imported.

- The lexer reads `::` as one token, before the `:` of an annotation.  The
  parser keeps a qualified name as the one string it was written as, in every
  reference position: names, patterns, `val` paths, handler clauses, types,
  type arguments, rows, effect constructors and `flatName`.  A declaration,
  parameter or field is still a plain name.
- The module part of `M::x` is either the name in the imported file's header
  or the base name of its file (`Lib` and `lib` both name `lib.marr`).  The
  declaration has to be exported by that module and brought in by the import
  list: qualification is disambiguation, not a way around the module system.
- Types, effects, rows and type arguments are rewritten to the local spelling
  the import gave them, so `import lib [enum Colour as Shade]` makes
  `Lib::Colour` mean `Shade` in a signature.  An operation keeps its own name
  and is reachable only when its effect is imported; a constructor pattern is
  rewritten to the declared constructor name, because the tag a value carries
  is the one the enumeration declared.
- A qualified value or constructor becomes a binding of its own
  (`ModuleHeader.mhQualified`): a local `let` cannot shadow it, while a
  top-level declaration that shadows the import makes the qualified use a
  diagnostic.  `IntInterpreter` binds the alias to the same address as the
  local name.
- `import @native` is the whole native scope, and each builtin now keeps the
  module that declares it as its origin.  `Output::sayn` and
  `Conv::parse with [Int]` therefore resolve, `Numbers::sayn` is refused as a
  name `Numbers` does not offer, and `import @native Output` leaves `Conv`
  unreachable.  The same change makes `@native` and `@native M` one
  declaration of a name rather than two.
- A type-directed native is recognised by the name its binding declares, not
  by the spelling the file writes, so a renamed or qualified `parse` still
  takes its type argument at the call site.
- Diagnostics say which module is missing, list the imports the file actually
  wrote, name a declaration that is private ("declared in `Lib` but not
  exported"), distinguish a name the import list did not bring, report a
  shadowed import, and suggest a module or a qualified name one edit away.
- `src/Qualified.hs` is the single walk that reports every use with the
  namespace its position implies and rewrites it on the way back; `QualifiedSpec`
  covers both module spellings, native names, renamed imports, types and type
  arguments, constructors and patterns, effects and operations in handlers,
  row aliases, the diagnostics, `Pretty`/`Sexp` and the walk itself.

Tests: 514 examples, 0 failures.

## 0.2.3.0 - 2026-11-24

The two P0 items of the 0.2 line are closed: the `Cell` analysis no longer
lets a block carry mutable storage out of itself unannounced, and `freeze` now
reaches every value a snapshot can hold.  Both were holes in the model of
`imm`, not in its implementation.

- `Cell` is charged for state that escapes through a declared enumeration.
  `canHoldState` became the monadic `canHoldStateIn`, which looks the fields of
  an enum up in its declaration (`Scope.findEnum`) instead of reading them off
  the type, and substitutes the type arguments for the parameters.  An enum
  declared with a `var` field therefore carries state by construction.
- The last arrow of a constructor with a `var` field now carries `Var; Cell`
  (`Types.constructorTyp`): applying the constructor creates a mutable binding
  and the value owns that cell.  The charge sits on the type, so an aliased
  constructor (`val c = MkBox; c 1`) and one passed to a function
  (`apply2 MkBox`) pay it exactly as `MkBox 1` does; a program that builds a
  `var`-field enum must declare `Cell`, as it already had to for a record
  literal with a `var` field.
- Recursive enums terminate both questions (`canHoldStateIn`, `typeHoldsCell`)
  through a visited set; a cycle without a `var` field holds no cell.
- `freezeTyp` descends into the type arguments of an enum through the new
  `freezeTypeArgExcept` (`TAArray`, `TAPair`, `TAFunct`, `TARecord` with its
  mutabilities, `TAEnum`), so a record inside an enum becomes frozen too.
- A partially applied native or constructor is now a run-time value of its
  own (`VPartial`): the arguments it already received are addresses, not
  hidden inside a Haskell closure.  `share`ing such a value used to leave a
  snapshot aliasing live cells -- `val f = MkBox r; imm g = f; r@n := 10`
  read `10` through `g` and now reads the frozen `0`.  `applyValue`,
  `applyPartial`, `nativeN`, `makeEffectClosure` and `makeConstructor` build
  and apply it; `freezeCell` copies its arguments.
- `freezeCell` also copies the target of a `with` (`VTypeApp`).
- The checker refuses a snapshot of a function that applies a constructor with
  a `var` field (`imm f = {(n) = MkBox n}`), and `freezeCell` refuses a
  snapshot of the constructor itself: a constructor is a native, so freezing
  cannot rewrite its code, and applying the frozen value would allocate a
  fresh cell behind a type that no longer says `Cell`.  The value such a
  constructor builds is ordinary data and freezes normally: the `imm` builds
  it where its right-hand side already charges `Cell`, then snapshots the
  value (`imm s = MkBox 2`, also through a `val` binding).
- Assigning a field whose mutability is not `Var` is now a run-time error
  instead of a silent write into a frozen copy.  This is the backstop for the
  one case the frozen type cannot spell: a state-bearing record used as an
  enum's type argument stays a `TAVar`, because `TypeArg` has no effect row to
  carry the record's, so the static check still admits `w@v@n := 5` and the
  interpreter refuses it.

Tests: 496 examples, 0 failures.

## 0.2.2.0 - 2026-11-23

Explicit type application and the first type-directed native arrive together:
`with` now works without a `forall` in the type, and `parse` uses it to know
the type it has to build.  Imports gain a re-export rule, so a module can say
which of its names an importer sees.

- `with` no longer requires a `TForall`: `TypedIR.TEWith` carries a `TypeRep`,
  and the checker resolves the scheme of the name, substitutes the explicit
  arguments and instantiates the rest.  Names and effect operations take type
  arguments; the old path stays for non-names.  `with [T]` and `with #[T]` are
  the same, and the argument is attached to the name, so `parse with [Int] s`
  is `(parse with [Int]) s`.
- `parse` is the first type-directed native (`Conv@parse`).  It reads Int,
  Float, Boolean, String, `()`, arrays, pairs, records and enums from text.
  The checker sees a polymorphic scheme and requires `with`; a type it cannot
  build is a static error, and a type variable is a run-time `E0020`, because
  the interpreter no longer has the type.
- The parser backtracks a `nil` in a type argument, so `with [(Int, String)]`
  parses as a pair type.  `as` is a keyword.
- A file without an export list offers what it declares and what it imported
  from another file.  The native names it imported for itself are not passed
  on: `import @native` is how a file gets `sayn` and `map` for itself, not a
  promise to pass them to an importer, which names what it wants to share.
- The checker reads a lambda argument against the arrow it is passed to, so
  `map {i = i@price}` sees the fields of the element before the array is
  known.
- `Pretty TRecordProp` prints a property as `val name : type` instead of its
  `Show` form.
- `app/modules.marr` is removed.  It was marked deprecated, and the module
  system replaces it.

Known limitations of the 0.2 line were recorded in the working notes at the
time; the `0.2.9.9` list is in
[Known limitations and deprecations](limitations.md).

Tests: 483 examples, 0 failures.

## 0.2.0.0 - 2026-11-14

The 0.2 line drops the paper and the talk from the project and concentrates on
the language and its interpreter. This release collects everything that the
0.1 branch had in progress.

- The front end and the diagnostics no longer rely on partial functions:
  `Parser.tok` replaces `fromJust` with a case split whose impossible branch
  reports an internal error through Megaparsec, `ErrorContext.lineAt` uses
  `drop` instead of `!!`, and the lexer folds over literal digits instead of
  calling `read`.  `Benchmark.generateTree` walks the levels with `zip` rather
  than indexing them.
- `Suggest.distance` builds its table with `scanl`/`zip5` instead of indexing
  lists of lists.  The result is unchanged (a property test compares it with
  the previous implementation), and the cost drops from O(n²·m²) to O(n·m).

- `freezeTyp` keeps the lacks constraints it adds while freezing the body of a
  `TForall`.  Constraints on the quantified variables still move into the
  `forall`'s own maps, but constraints on variables that the `forall` does not
  bind now stay in the surrounding scope.  Previously they were dropped, so a
  frozen value could later have an open row tail instantiated with `Read`.
- Property-based tests for the unifier (`test/UnifyPropertySpec.hs`): equality
  after a successful unification, symmetry, replay, occurs checks for types and
  rows (including indirect cycles), subset semantics of `subsumesEffRow`, and
  shared effect-row tails.  For `freeze` (`test/FreezePropertySpec.hs`):
  mutation effects and `var` fields are gone, every surviving row or effect
  variable is constrained, freezing is idempotent, aliasing preserves the
  constraints, and expression freezing removes `var` bindings and rebinds.

- Aggregate types have their pending row: `[T]@R`, `(T1, T2)@R` and
  `#{...}@R`.  The syntax reuses the existing effect-row parser, so a row
  variable, a row alias and a sugared row all work; an aggregate written
  without `@R` means `@{}`, as in the paper.  `Typ` grew the row for `TArray`,
  `TPair` and `TRecord`, `Ast.TPending` and `Elaborator.elaborateType'` place
  the row, and a `TPending` in type-argument position is rejected instead of
  being silently dropped.
- T-Array, T-Pair, T-Rec and T-Prop are implemented with those rows: an
  aggregate charges a fresh row variable that is only required to bound the
  rows of its components and their mentions, and `t@l` charges the record's
  pending row plus `Read` when the field is `var`.  The row is printed only
  when it is not empty, so `[Int]` keeps reading as `[Int]`, while
  `[Int]@{Read}` survives into diagnostics and the typed IR.
- A declared `@R` is an upper bound, not an equation: T-Pair and T-Rec say
  "any such bound", so a value whose components need less than the annotation
  fits.  The new `subsumesType` (recursive, through nested aggregates and
  record fields) checks the return type of a function and the annotation of a
  `val`, `var`, `imm` and of a record field by inclusion of the aggregate's
  row; everything else is still an ordinary unification, because the paper has
  no subtyping.
- `freeze` follows `freeze(T)`: `freeze([T]@R) = [freeze(T)]@freeze_Row(R)`,
  and likewise for pairs and records, so a snapshot does not keep a mutable
  row on an aggregate it froze.
- The interpreter forces the right-hand side of a `let` before it matches a
  *destructuring* pattern, and only then: `let (a, b) = p` and `let #{...} = r`
  used to report that the value is an unevaluated expression whenever the
  right-hand side was a thunk rather than a literal pair or record.  A name
  pattern still binds the address itself, so `let` stays non-strict.
- `ExamplesSpec` gained seven more regressions for `let`: the hole above, the
  same program once the arrow names `Read`, a pair pattern whose row must not
  be empty, a `let` that reads inside its body without leaking the row, an
  `imm` snapshot of a closure that reads through a `let` alias (it keeps the
  old value while a `val` sees the new one), and the two destructuring forms
  whose right-hand side is a `val`.
- Property tests, `UnifySpec` and `FreezeSpec` generate aggregate rows and
  canonicalise them through `canonRow`; `ExamplesSpec` gained eight
  regressions for the pending rows of aggregates, from an empty row that
  rejects an element reading a `var` to a row-variable copy and the printed
  form, and `UnifySpec` nine unit tests for `subsumesType` itself (a smaller
  row fits, a larger one does not, the relaxation is recursive through a
  nested aggregate and a record field, and a record with a different field
  set or mutability is rejected).  `stack test`: 315 examples, 0 failures.
- Local `val`, `var` and `imm` bindings carry a pending row: `XVar` charges
  the effect of forcing the delayed computation, a `var` gets a fresh row
  variable that every assignment extends, and `imm` freezes its row.  A
  closure `{y}` where `val y = x` and `x` is a `var` now has row `{Read}`, so
  `funct make () : ... () -> {Read} Int = ... {y}` is accepted and the same
  closure annotated with a pure arrow is rejected.  Parameters of functions and
  lambdas carry the latent row of their arrow, and aggregates carry `@R`.
- A `let` name is an alias of the value its right-hand side computes — the
  interpreter binds the very same address — so it carries that row as its
  pending row, just as a `val` does.  Before this the hole was still open in
  one place: `funct make () : {Var} () -> {} Int = var x = 5; let y = x in {y}`
  type-checked, and forcing the returned closure read `x` while the event
  checker declared the run licensed.  The pattern type of a pair or a record
  also had the empty row hard-coded, which the unification with a reading
  right-hand side then reported as a missing `Read`; both now take a fresh row
  variable.  The row given to a destructured name is the row of the whole
  right-hand side, not of its component: that is the same over-approximation
  as T-Prop charging the record's row for any field, and it is the direction
  the paper's "upper bound of the components" allows.
- `subsumesEffRow` grows a shared open tail when only the left row has extra
  effects.  A rebinding such as `x := + x 1` requires
  `Read ∪ ρ ⊆ ρ`; the old code treated the shared tail as a unification and
  rejected every counter with `E0005`.  Equality (`unifyEffRows`) still rejects
  a shared tail with different explicit effects, because there the two rows
  must denote the same set.
- Freezing an `imm` expression no longer adds lacks constraints to row
  variables that the environment controls, namely those occurring in pending
  rows or in the types of visible bindings.  The snapshot copies their current
  values, and a later rebinding may legally extend the same row with `Read`;
  constraining it made the `quote` example fail after the pending rows of
  bindings became visible.  Rows owned by the frozen value itself (quantified
  tails and rows created inside the expression) are still constrained.
- `test/ExamplesSpec`: regressions for a closure over a local alias of a
  `var`, and for a pure arrow annotation that tries to hide that `Read`.
- `stack test`: 285 examples, 0 failures.

- A handler forces the body of its `under` block to weak head normal form
  while the handler is still installed, so the body no longer needs an
  explicit `force` for its effects to be handled.
- New builtin `whnf` with the same type as `force`: it forces one step
  (weak head normal form) instead of forcing deeply.
- `resume` is one-shot: resuming the same continuation twice is a runtime
  error instead of replaying the rest of the handled computation.  A
  continuation also dies with its handler: resuming it after the handler has
  returned is an error, and a snapshot that reaches a continuation refuses to
  freeze it.
- Two effects in one row that declare the same operation name are rejected
  with `E0018`; an operation resolved through the handler stack is an error
  when more than one effect on the stack provides its name.
- The `then` clause of a handler now contributes its latent row to the
  handler's row, and its argument and result types are unified with the body's
  type.  Previously the row was taken from `inferLambda`'s empty evaluation
  row, so a `then` that read, rebound or created state reported none of it,
  and the clause could accept or return a value whose type the handler's own
  type did not describe.
- `typeOfTypedExpr` gives an array literal the type `[T]` instead of the
  element type `T`.  A non-empty array could not be annotated with its array
  type (`funct f () : [Int] = [5]` failed with a unification error); only the
  empty array slipped through because its element type `Nothing` unifies with
  anything.
- The escaping-state analysis treats the elements of an array and the
  components of a pair as delayed computations.  The interpreter stores them
  as thunks, so `[x]` and `(x, 1)` keep a local `var x` reachable even though
  the component type is `Int`; such blocks now report `Cell` instead of
  `Var`.  The implementation has no pending-row annotation on aggregates, so
  this is the sound approximation; the change only refines `Cell` versus
  `Var`, not whether an effect is reported.
- A parenthesised type such as `(Int, Int)` parses as a pair type.  The `()`
  alternative used to consume the opening parenthesis and the parser reported
  the first token inside as unexpected instead of trying the parenthesised
  type.
- The unused `handlerCreatesCell`/`introducesLocalState` helpers were removed:
  the rows of handler clauses and of `then` already enter the handler's row.

## 0.1.0.1 - 2026-11-12

- Spans at the AST, IR and TypedIR levels (`src/Span.hs`); every node parsed
  from source carries a position, and `SpanSpec` checks that every example
  program is fully spanned.
- Diagnostics in the Rust style: `error[CODE]: message`, a `--> file:line:col`
  header, a gutter with the offending source line and carets, and `= note`
  lines for the frame stack. `ErrorContext` renders them; `docs/errors.md`
  documents the format and every code.
- Syntax errors are reported by the same renderer: `Parser` converts
  Megaparsec bundles into `ParseErrorInfo` at the boundary, so an unexpected
  token, keyword or end of input comes out as `E0013` with a caret of the
  right width.
- `E0001` was split by kind: `E0014` duplicate definitions, `E0015` records,
  `E0016` handlers, `E0017` application and arity, `E0018` inference
  limitations. `E0001` now means an internal invariant only.
- The interpreter reports runtime errors through `ExceptT InterpError` instead
  of `error`, so a failed `read_*` or an unreachable binding is a diagnostic
  with a span rather than a crash.
- `Pretty ExprNode` covered neither arrays, records, `with`, `let` nor native
  lambdas, so a diagnostic that mentioned one of them killed the process; all
  five are rendered now.
- A new example, `app/marr/quote.marr`: `imm` freezes a unit price together
  with the code that reads it, so a quote taken before a price change keeps
  the old price while a later `val` sees the new one.
- "Did you mean?" suggestions (`Suggest`): optimal string alignment distance,
  a threshold of `max 1 (length / 3)`, and silence on a tie. They are attached
  to `E0007` for an unknown value, to `E0015` for an unknown record field, and
  to an unknown type or row alias in the elaborator. `SuggestSpec` covers both
  the hits and the cases where nothing must be suggested.
- Top-level declarations carry a span (`Ast.TopLevelStat`,
  `Types.TopLevelStat`), so `E0014` for a function or an effect defined twice
  points at the second declaration instead of printing without a location.
- A suggestion is carried as a message frame on the error stack. The renderer
  prints it after the trace, uncapped and never merged with a neighbouring
  frame, and the location of a diagnostic comes from the innermost frame that
  actually has one.

## 0.1.0.0 - 2026-11-11

- A single interpreter (`IntInterpreter`); `Interpreter` is a compatibility
  re-export. The heap, the table of copies and the table of code are
  `IntMap`s, and a snapshot is 1.5–3.9 times faster than with `Map`s.
- Freezing of types and effect rows (`freezeTyp`, `freezeRowMutIn`) with
  row-lacks constraints for open rows; generalisation and instantiation carry
  the constraints.
- The executable runs the example programs of the paper and checks their
  output; the same checks are part of `stack test`.
- The unused `--always-strict` and `--forbid-memo` options were removed:
  memoisation of pure closures is always on and there is no strict mode.
- Debug tracing removed from the parser and the type checker.
