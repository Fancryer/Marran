# The `0.3.0.x` release series: plan and settled decisions

Status: planning record, 2026-12-22; all decisions settled.  This file records
the numbering decision for `0.3.0.x` and the decisions that freeze the series.
Nothing here changes the `0.2.9.9` surface or implements a `0.3` feature.  The
fine-grained implementation checklist is in `design/0.3.0-plan.md`; the
`0.3.0.1` checklist is in `design/0.3.0.1-plan.md`, the `0.3.0.2` checklist
is in `design/0.3.0.2-plan.md`, the `0.3.0.4` checklist is in
`design/0.3.0.4-plan.md`, the `0.3.0.7` checklist is in
`design/0.3.0.7-plan.md` and the `0.3.0.8` checklist is in
`design/0.3.0.8-plan.md`.

## 1. Numbering

Decided 2026-12-22: variant A.  `0.3.0.x` is a milestone series inside the
`0.3.0` theme, as `0.2.9.x` was inside the `0.2.9` theme.  Language and
library changes may land in its milestones; strict PVP patch semantics begin
after `1.0`.

## 2. Release split

The split below records the settled scope; the decisions are in §3.

| Release | Theme | Scope |
|---|---|---|
| `0.3.0` | FFI and opaque types | The fixed FFI work (C ABI, `libffi`, dynamic loading, declaration-level trust boundary, allowlist/manifest, opaque types, native effect handler, `using`, pure callbacks, synchronous calls), negative literals and `rec` (`design/rec-0.3.md`). |
| `0.3.0.1` | The command `marran` | Executable component, `tools/marran-exe`, documentation, release assets, smoke job and the VS Code extension; `marran-exe` is not kept as an alias, and all callers use `marran`. |
| `0.3.0.2` | Imports and packages | `design/morko-0.2.9.1.md` §15 qualified-only imports, `[_]`, `@p`, `p::m::d`, `@native` as a scope marker, on-demand loading; §11 `@package` imports, the `ImportDir` slash fix and §13 removal of `#`; migration diagnostics and updates to parser, resolver, formatter, LSP, examples, stdlib and guide; `README.md` refresh from the 0.2 line. |
| `0.3.0.3` | Top-level constants and provisional stdlib | Constant form, migration of `Bytes.empty ()`, `Math.pi ()`, `Math.e ()`, `Format.empty ()`, `Path.separator ()`, `Http.default_limits ()` and native `bytes_empty`; the `Random.random_int` check; `net` opaque `Socket`/`Listener` and `format` opaque `Builder`.  `net`, `http`, `format`, `path`, `bytes` and `math` become stable for the rest of `0.3`; larger work (TLS/UDP, HTTP/2, Windows paths) moves beyond `0.3`. |
| `0.3.0.4` | Stabilization and documentation | Documentation-site audit: remove or merge pages that repeat each other almost verbatim and clarify the guide/reference boundaries; a Release notes page generated from `CHANGELOG.md`; native module and standard-library name cleanup (`length` for sequences, `size` for collections, `neg.`/`abs.`/`min.`/`max.`, eager `and`/`or`, removal of the equality specializations in favour of `Conv::==`/`!=`, with a migration note); optional migration leftovers, removal of old spellings after the warning window and deprecation notes.  The optional migration scope may close earlier. |
| `0.3.0.5` | `morko` index-check patch | Patches `morko index check --build` to skip entries whose `marr` range excludes the checking compiler, so one index can hold historical `0.2.9.5` entries and `0.3.0.4` entries; the index workflow moves to the new compiler. |
| `0.3.0.6` | Collection constructors and literals | `array`/`list`/`iter` `init` and `make` constructors; array comprehension `[ expr | pattern1 in arr1 [if pred1] | ... ]`; finite range literal `[start, step; bound]` for `Int` and `Float`; array spread `...expr` in array literals.  No infinite arrays and no record spread. |
| `0.3.0.7` | Hover and documentation comments | Structured hover for native and declared functions, effects, row aliases and types, plus control-flow/clause targets (`if`/`else`, `match`/`handle`, patterns, `=>`, `to`, handler operation/arguments): canonically formatted signature code block tagged `marr`, `Defined in`, full description, native `Examples`, `Source` link (`design/hover.md`); documentation comments attached to declarations, cases, operations, record fields and module headers, carried in the `ilyn` interface (version 4) and shown in hover (`design/doc-comments.md`); `morko doc` and the registry site consume the same structure; CI Stack caches keyed by toolchain. |
| `0.3.0.8` | Record patterns and infix names | Record patterns in `match … to` clauses: field destructuring with nested patterns, matching/typing, exhaustiveness, interpreter and TROLL/BAMSE support, hover and documentation; qualified names as backticked infix names (`M::op`, `p::M::op`).  Exact grammar and semantics are settled before implementation. |
| `0.3.0.9` | Release candidate, versioned documentation and stdlib refresh | The release candidate for the `0.3.0` theme; documentation versioning is introduced with it, hover signatures are formatted into lines with explicit breaks instead of relying on editor soft-wrap, and a small standard-library refresh lands before the `0.3.1` graphics work (§3.10). |

The fixed order after `0.3.0.x` remains `0.3.1` graphics, `0.3.2` opaque
containers, `0.3.3` contracts, `0.3.4` protocols, `0.3.5` refactorings, then
`0.3.x` for TUI/concurrency, formal semantics, the C runtime/GC and compact
values.  The `0.3.0.4` and `0.3.0.5` scopes were assigned on 2026-12-25: the
documentation-site review is part of `0.3.0.4`, while structured hover and
documentation comments are a separate `0.3.0.5` milestone.  The Release notes
page and the versioning milestone were settled on 2026-12-26 (§3.6).
Collection constructors and literals were assigned to `0.3.0.6` on
2026-12-28 (§3.7), and structured hover and documentation comments moved to
`0.3.0.7` when `0.3.0.5` became the `morko` index-check patch.  Tuutikki, the
compiler toolchain manager and compiler-aware package resolution, is scheduled
for `0.3.1.1` after `0.3.1` (`design/tuutikki.md`).

## 3. Settled decisions

### 3.1 For `0.3.0`

- [x] **FFI declaration syntax, `unsafe`, `release`/`with`, manifest and
  allowlist.**  Settled 2026-12-22 (surface spelling; the semantic decisions
  remain those of `design/ffi-interop.md`, F1–F13, S-1 and S-2).
  - Decided 2026-12-22: the handle lifetime does not reuse `with`; the new
    keyword is `using`.
  - Decided 2026-12-22: the declaration form is a `foreign effect` block with
    the same layout as `effect`; the logical library name is a string literal
    before `effect`, and the effect has its own name:

    ```marr
    foreign 'sqlite_logical_name' effect Sqlite
      'sqlite3_open'  as open  : String -> Db;
      'sqlite3_close' as close : Db -> CInt32;
      'sqlite3_exec'  as exec  : (Db, String) -> CInt32
    end
    ```

    Formatting may break the header before `effect`; the two forms are
    equivalent:

    ```marr
    foreign 'sqlite_logical_name'
    effect Sqlite
      ...
    end
    ```

    One block is one library; the source names only the logical library name.
    A foreign effect has no type parameters, must contain at least one
    operation and cannot be handled by a user handler.  It is an ordinary
    declaration for imports and exports.  A missing library, a denied library
    or an ABI-version mismatch is a static error.  An operation takes a tuple
    argument and returns one value.  The mapping is
    `'c_symbol' as op : ...` with a mandatory string literal and a mandatory
    `as`: the left side is the C symbol to resolve and is not a Mårran
    binding; the right side is the Mårran operation name introduced into
    scope.  The string form handles C symbols that collide with Mårran
    keywords or are not valid identifiers.  The logical library string is a
    manifest key, not a binding either.
  - Decided 2026-12-22: no separate `unsafe` keyword is introduced.  The
    declaration-level trust boundary is `foreign effect` itself; `unsafe`
    would only consume a keyword and duplicate the marker.
  - Decided 2026-12-22: foreign operations return raw C values and do not
    carry an implicit error mapping.  C status codes and `errno` are checked
    in ordinary Mårran wrappers, which charge `Error` in their own row; a
    foreign operation has no `{Error}` row of its own.
  - Decided 2026-12-22: C headers are not part of the runtime model.  The
    manifest maps the logical library name to the library file and the ABI
    version; header names are not needed and are at most optional metadata.
  - Decided 2026-12-22: the handle lifetime construct is
    `using name = acquire in body`; `using` is a new keyword and `in` is the
    existing keyword.  Release comes from the handle's `foreign type`
    declaration and runs on every exit from the body, including `Error`; the
    finalizer remains a safety net.
  - Decided 2026-12-22: the allowlist is project-level (`marr.av`) plus the
    command-line `--allow-foreign=NAME`.  A package in `morko.av` declares the
    libraries it depends on but cannot grant its own permission.  The allowed
    name is the logical library name, never a file path; the CLI flag is
    repeatable, one logical name per occurrence.
- [x] **Opaque types and the unrestricted operations.**  Settled
  2026-12-22 (declaration forms; placeholder printing; identity `==` for
  foreign handles, type error for opaque aliases outside; `parse` rules).
  - Decided 2026-12-22: `opaque type Name[params] = representation` hides an
    existing Mårran representation; the right-hand side is mandatory.  There
    is no separate opaque enum form: `opaque type OColor = Color` wraps an
    enum or another representation.  The representation is visible inside
    the defining module and hidden outside it; outside the opaque type is
    abstract and not interchangeable with its representation.
  - Decided 2026-12-22: foreign handles use a separate declaration
    `foreign 'library_logical_name' type Name close` (no `end`): the library
    is named by its logical string, the type has no Mårran representation,
    and the declaration carries exactly one mandatory release operation
    `close`, which must be an operation of a `foreign effect` of the same
    library with a suitable `(Name) -> ...` signature.  Settled 2026-12-24:
    if several visible foreign effects of that library provide a matching
    `close`, checking fails as an ambiguous release operation rather than
    choosing one.
  - Decided 2026-12-22: outside the defining module, `show`, `say`, `sayn`,
    `trace`, `esay` and `esayn` print a placeholder and never descend into
    the representation (for example `<Map>` for an opaque alias; foreign
    handles use the form of `design/ffi-interop.md` M-1).  Inside the
    defining module the representation is visible.  The functions keep their
    unrestricted `A` type until protocols supply `Show`.
  - Decided 2026-12-22: `==` on a foreign handle compares table entry and
    generation (M-1 identity).  On an opaque alias outside its defining
    module `==` is a type error; the module's exported equality function is
    used instead (protocols later).  Inside the defining module `==` works
    structurally on the representation.
  - Decided 2026-12-22: `parse with [T]` on an opaque alias outside the
    defining module is a static type error; inside the module it may work on
    the visible representation.  `parse with [ForeignType]` is always a
    static type error because there is no Mårran representation; a protocol
    parser may supply one later.
- [x] **`rec` in `0.3.0`.**  Settled 2026-12-22: `rec` and the
  annotation-rule change ship in `0.3.0`.
  - Decided 2026-12-22: `rec` and the annotation-rule change ship in
    `0.3.0`.
  - Decided 2026-12-22: the one-release migration diagnostic is
    `` `f` mentions itself in an annotated binding, which is no longer
    recursive in 0.3.0; add `rec` `` with a help line `write \`val rec f : T
    = ...\`` (or the corresponding `let rec` form).
- [x] **Negative literals.**  Settled 2026-12-22.
  - Decided 2026-12-22: the spelling is a signed numeric literal (`-1`,
    `-3.5`, `-0x10`) with no space between the minus and the number; `- 1`
    remains partial application of `-`.  It ships in `0.3.0` with FFI.

### 3.2 For imports (`0.3.0.2`)

- [x] **Module aliases and re-exports.**  Settled 2026-12-22.
  - Decided 2026-12-22: module alias spelling is `import m as M` (and
    `import @p m as M`; package-qualifier details are settled with `p::m::d`).
    The alias replaces the module qualifier from that import, like an item
    rename replaces an imported name; `as` inside `[...]` remains an item
    rename.
  - Decided 2026-12-22: there are no implicit re-exports.  A module without an
    export list exports only its own declarations, not imported names.
    Re-exporting an imported name requires an explicit export list;
    `import B [_]` sees only B's export table.
- [x] **Types, effects and enum constructors.**  Settled 2026-12-22.
  - Decided 2026-12-22: `import m` gives every export qualified (`m::T`,
    `m::Effect`, `m::op`, `m::Some` and `#m::Some`, `m::Row`).  A selective
    list `[Maybe]`, `[effect Output]` adds unqualified names (an enum also
    brings its constructors, an effect its operations, as before); `[_]` adds
    every export unqualified.  Item renames keep the existing rules: an enum
    alias renames only the type and an effect alias does not rename its
    operations.
- [x] **`import @native [_]`.**  Settled 2026-12-22.
  - Decided 2026-12-22: the shortcut does not exist; `[_]` applies only to a
    named module (`import @native Numbers [_]`).
- [x] **Native prefixes and provisional status.**  Settled 2026-12-22.
  - Decided 2026-12-22: native prefixes such as `bytes_`, `file_`, `net_`,
    `process_` and `time_` are removed in the same `0.3.0.2` release.
    Native modules with renamed operations become provisional in chapter 10
    for the `0.2.9.9` manual.
- [x] **`p::m::d`.**  Settled 2026-12-22.
  - Decided 2026-12-22: a three-segment name requires a package import
    (`import @p` or `import @p m`); without it `p::m::d` is not resolved.
    `import @p` provides `p::m::d` for the package's modules with on-demand
    loading; `import @p m` provides both `m::d` and `p::m::d`.  The parser
    reads a chain of `::` segments, and the resolver accepts two segments
    (`m::d`) or three (`p::m::d`); longer chains are an error.
  - Decided 2026-12-22: a package alias `import @p as T` replaces the package
    qualifier from that import, giving `T::m::d` and not `p::m::d`.  Both
    spellings require separate imports if both are wanted.
  - Decided 2026-12-22: a module alias in a package import replaces the
    module segment in both spellings: `import @p m as M` gives `M::d` and
    `p::M::d`, while `m::d` and `p::m::d` are unavailable from that import.
  - Decided 2026-12-22: package and module aliases may be combined in one
    import: `import @p as T m as M` gives `M::d` and `T::M::d`.
- [x] **Removal of `#`.**  Settled 2026-12-22.
  - Decided 2026-12-22: §13 lands in the same `0.3.0.2` release as §15,
    with one migration note and syntax-error help for the old `#` spelling.
- [x] **Built-in row aliases.**  Settled 2026-12-25.
  - Decided 2026-12-25: `Mutation`, `Io` and `Main` are row aliases visible
    by default in every module, with `Main` carrying the open tail `` `R ``:
    `row Mutation = {Var; Cell; Read; Rebind}`, `row Io = {Input; Output}` and
    `row Main = {... Mutation; ... Io | `R}`.  A local row declaration with the
    same name shadows the built-in alias.

### 3.3 For constants (`0.3.0.3`)

- [x] **Top-level constant form.**  Settled 2026-12-22 (syntax, kinds and
  restrictions: purity, absence of `var`, which types and aggregates are
  allowed).
  - Decided 2026-12-22: the declaration is `module val name : T = expr`
    (`module val`, no new keyword), and the import/export kind is `val`.
  - Decided 2026-12-22: the initializer is any pure expression (empty effect
    row), evaluated once at module initialization.  `Output`, `Error`, `File`,
    `Cell` and other effects are rejected; pure function and pure native calls
    are allowed (so `native_empty ()` can initialize `Bytes.empty`).
  - Decided 2026-12-22: constants are first-order data only (`Int`, `Float`,
    `String`, `Boolean`, `()`, `Bytes`, tuples, arrays, records with
    `val`/`imm` fields, enums of such data); lambda and function values are not
    constants.
  - Decided 2026-12-22: constants are monomorphic; `module val` takes no type
    parameters.
- [x] **Globals.**  Settled 2026-12-22.
  - Decided 2026-12-22: each `module val` is an immutable `GLOB` entry with
    an `initBlock` run once at startup; reads use `LOADGLOBAL`, no
    `STOREGLOBAL` is emitted, and the symbol table has the `val` export/import
    kind targeting the `GLOB` index.  `GLOB` becomes the table of top-level
    cells, some immutable.
  - Decided 2026-12-22: all constants are initialized before `main` in module
    dependency order; reading a constant, directly or through a pure function
    call, initializes it first; a direct or indirect initialization cycle is
    reported as an initialization diagnostic rather than looping.
- [x] **Standard-library migration.**  Settled 2026-12-22.
  - Decided 2026-12-22: the public constants are `math.pi`, `math.e`,
    `format.empty`, `path.separator`, `http.default_limits` and
    `bytes.empty`; the private helpers `path.no_parts` and
    `encoding.alphabet` may become private `module val` as well.  Nullary
    functions with effects remain functions.
  - Decided 2026-12-22: native modules can export constants, so
    `Bytes::empty` is a constant of type `Bytes` with the empty byte value;
    its import/export kind is `val`.
  - Decided 2026-12-22: old call spellings such as `math.pi ()` are rejected
    in `0.3.0.3` with a dedicated diagnostic pointing to the constant without
    `()`; there is no compatibility window.
- [x] **Record literal shorthand.**  Settled 2026-12-26.
  - Decided 2026-12-26: in a record literal only, a field written as a plain
    unqualified name `name` is shorthand for `name = name`; the qualifier may
    be omitted (`#{foo}`) or written (`#{val foo}`, `#{var foo}`, `#{imm foo}`).
    Shorthand is rejected in a record update, cannot carry a type annotation,
    and names no qualified variable.  The formatter preserves written versus
    expanded form; a field rename expands the shorthand to `bar = foo`, and a
    variable rename expands it to `foo = bar`.
- [x] **Qualified export groups.**  Settled 2026-12-26.
  - Decided 2026-12-26: an export list may re-export declarations from a
    qualified import with `M [entries]` or `@P M [entries]`, where the entries
    use the import-list syntax (kind before the name, `as` aliases).  The
    qualifier must be an imported qualified module; package-qualified
    `p::m` is allowed.  The group does not add names to the exporting
    module's unqualified scope, naming an enum brings its constructors, and
    two exports of one name in one namespace are an explicit error unless
    renamed with `as`.  The syntax is preserved by the formatter and resolved
    by the loader, LSP and warnings.
- [x] **Omitted `val` field qualifier.**  Settled 2026-12-26.
  - Decided 2026-12-26: in field positions `val` is the default and may be
    omitted; `var` and `imm` remain explicit.  This applies to enum constructor
    fields, record types, record type arguments, record literals and updates,
    and record `let`-pattern fields.  Block bindings keep the required
    qualifier, and pattern `val expected` is unchanged.
  - Decided 2026-12-26: in a record update an omitted qualifier always means
    `val`; updating a `var` field writes `var`.
  - Decided 2026-12-26: the AST records whether a field qualifier was written,
    and the formatter preserves that choice.  A missing qualifier elaborates as
    `val`.

### 3.4 For the command `marran` (`0.3.0.1`)

- [x] **`marran-exe` alias.**  Settled 2026-12-22.
  - Decided 2026-12-22: `marran-exe` is not kept as an accepted alias after
    the rename to `marran`.  Release assets, the smoke job and the VS Code
    extension use `marran`; `morko` already prefers `marran`.

### 3.5 For the other themes

- [x] **`0.3.1` graphics.**  Settled 2026-12-22.
  - Decided 2026-12-22: the package name is `graphics`; `gfx` references are
    corrected.
  - Decided 2026-12-22: initial supported targets are `linux-x64` and
    `win32-x64`; `linux-arm64`, `darwin-x64` and `darwin-arm64` are added
    later in later package versions.
  - Decided 2026-12-22: `morko.av` gains a `native` table mapping each logical
    library to its ABI and per-target artifact entries (`file`, `sha256`);
    a package with no `native` table is platform-independent and available
    everywhere.  Old `std.*` and third-party entries need no update.
  - Decided 2026-12-22: the registry index entry carries the resulting target
    support, checked against the tarball manifest by `morko index check`.
    Resolution takes the current target triple as an explicit input (in
    `0.3.1` the host platform; no cross-compilation yet), filters candidates
    by target support, reports unsupported targets clearly, and backtracks
    through dependencies; `morko add` does not keep a dependency that cannot
    resolve for the target.  A lock resolved on another target is diagnosed
    by `morko check`/`fetch`.  Native artifacts are distributed inside the
    package tarball.
  - Decided 2026-12-22: the package name is `graphics`; `gfx` references are
    corrected.
  - Decided 2026-12-22: `morko.av` gains a `native` table mapping each logical
    library to its ABI and per-target artifact entries (`file`, `sha256`);
    a package with no `native` table is platform-independent and available
    everywhere.  Old `std.*` and third-party entries need no update.
  - Decided 2026-12-22: the registry index entry carries the resulting target
    support, checked against the tarball manifest by `morko index check`.
    Resolution takes the current target triple as an explicit input (in
    `0.3.1` the host platform; no cross-compilation yet), filters candidates
    by target support, reports unsupported targets clearly, and backtracks
    through dependencies; `morko add` does not keep a dependency that cannot
    resolve for the target.  A lock resolved on another target is diagnosed
    by `morko check`/`fetch`.  Native artifacts are distributed inside the
    package tarball.
  - Decided 2026-12-30: `0.3.1.x` dogfoods `graphics` with one simple desktop
    game, chosen later.  The game is an acceptance exercise for the package:
    window, renderer, primitive drawing, text, keyboard/window events and
    timing; it should build and run on the supported targets.  The exact game
    and any later audio/network/asset requirements are not part of this
    decision.
- [x] **`0.3.3` contracts.**  Settled 2026-12-22.  Collected in
  `design/contracts.md`.
  - Decided 2026-12-22: contract clauses stand between the signature and
    `=`, in the fixed order `demands`, `ensures`, `unwinds`; each is optional
    and occurs at most once.  `demands` and `ensures` take a pure `Boolean`
    expression (a block is allowed); the body follows `=`.
  - Decided 2026-12-22: a colon is mandatory before every contract
    expression:
    `demands ['message'] : expr`, `ensures ['message'] [name] : expr`,
    `unwinds [err] : expr`.  The optional diagnostic string stands immediately
    after `demands`/`ensures`; `ensures` and `unwinds` may name their bound
    subject (the result or the error) before the colon.  When the name is
    omitted, the subject is available as `.`.  Example:
    ```marr
    funct ratio (a Int) (b Int) : Int
      demands 'b must not be zero' : b `!=` 0
      ensures 'the division must be exact' : (`.` `*` b) `==` a
      unwinds err : fallback err
    =
      a `/` b
    ```
    With an explicit result name the clause is
    `ensures 'message' result : (result `*` b) `==` a`; with an explicit error
    name it is `unwinds err : expr`.
  - Decided 2026-12-22: `unwinds` catches only `Error` from a failed
    `demands` or `ensures`, not `Error` raised by the body; the bound error is
    the diagnostic `String`, the expression has the function's result type,
    and the handled contract `Error` leaves the function's effect row while a
    body `Error` stays in it.
  - Decided 2026-12-22: `demands` or `ensures` may stand without `unwinds`;
    `unwinds` without either is a static error.
  - Decided 2026-12-22: the `unwinds` expression may have effects; its row
    other than `Error` joins the function's row, an `Error` raised by it is
    charged to the caller, and it is evaluated only when a check fails.
  - Decided 2026-12-22: `marr.av` has `contracts` (default `on`);
    `contracts: off` parses and type-checks clauses but emits no runtime
    checks or handler, leaving signatures and effect rows unchanged.
  - Decided 2026-12-22: all contract clauses see the function parameters and
    the outer scope; `ensures` also sees the result (explicit name or `.`),
    `unwinds` also sees the error (explicit name or `.`) but not the result.
    Clause expressions allow ordinary local bindings and nested shadowing;
    an explicit result/error name may shadow a parameter without a special
    `E0009` rule.  Type/effect/row parameters and the function's own name are
    in scope in its clauses as in its body; recursion through a contract is
    ordinary nontermination.
  - Decided 2026-12-22: a supplied diagnostic string is the `Error` message
    verbatim; otherwise the message is `<name>: demands failed` or
    `<name>: ensures failed` with the declared function name.
  - Decided 2026-12-22: clauses are checked at full application; partial
    application runs no check and returns a function type carrying the
    declaration's effect row.
  - Decided 2026-12-22: clauses are allowed on every `funct`, private or
    exported, and run at each call inside the function; lambdas, foreign
    operations and native primitives have none, while Mårran `funct` stdlib
    functions may use them.
- [x] **`0.3.4` protocols.**  Settled 2026-12-22.
  - Decided 2026-12-22: member calls use the dedicated `#` token:
    `#show x` and the protocol-qualified `Show#show x`.  Backticked infix
    names accept the same member forms and path prefixes:
    ``x `#foo` y``, ``x `Foo#foo` y``, ``x `m::d` y`` and
    ``x `p::m::d` y``.
  - Direction 2026-12-22: when protocols land, native `show`, `==` and `!=`
    are removed and replaced by `Show`/`Eq` members with standard-library
    implementations for the built-in types.  `===`/`!==` stay native, as
    decided below.
  - Decided 2026-12-22: `Show` and `Eq` for records and enums are
    automatically derived structural instances, usable when the component
    types have the needed instances.  `Show` for function types is also
    automatic, printing the function name, `<lambda>` or `<partial: name>`
    as the native renderer does today.  `Eq` for function types is also
    automatic and keeps the current native `==` behaviour: it compares the
    function value by identity (the same function value/cell), not structure;
    separate lambdas and partial applications are unequal.
  - Decided 2026-12-22: `Ord` is not automatically derived for records or
    enums.  The standard library provides implementations for built-in types;
    enums and named types get an explicit `impl Ord`; records have no `Ord`
    unless wrapped in a named type.
  - Decided 2026-12-22: `Eq` has one member `==`, called as `#==` /
    `Eq#==` (infix ``a `#==` b``).  `!=` is an ordinary standard-library
    function constrained by `A <: Eq`, defined as `not (#== a b)`, so it keeps
    its ordinary call spelling ``a `!=` b``.  Default member bodies are
    deferred to the backlog (`design/protocols.md` §15 item 16); a later
    default body for `Eq`'s `!=` derived from `==` is the motivating case.
  - Decided 2026-12-22: `===` and `!==` stay native built-in functions of
    type `A -> A -> Boolean`, not protocol members; they compare references
    of one type, which user code cannot express.
  - Decided 2026-12-22: at `0.3.4` the native structural renderer is removed
    from `show`, `say`, `sayn`, `esay`, `esayn` and `trace`; they become
    `Show`-constrained standard-library functions implemented through `#show`.
    An opaque type without a `Show` instance cannot be printed (type error);
    `parse with [T]` is unchanged because `Parse` is not in MVP.
  - Decided 2026-12-22: native `show`, `==` and `!=` are removed in `0.3.4`
    with no compatibility aliases.  Old `show`/`==` calls get a migration
    diagnostic pointing to `#show`/`#==` and the `Show`/`Eq` constraint; `!=`
    is an ordinary constrained function, so an old call without `Eq` gets the
    ordinary missing-constraint error.  Guide and examples are updated in the
    same release.
- [x] **Provisional standard-library modules.**  Settled 2026-12-22.
  - Decided 2026-12-22: `0.3.0.3` closes the local provisional changes:
    `net` makes `Socket` and `Listener` opaque; `format` makes `Builder`
    opaque and migrates `format.empty`; `path` migrates only
    `path.separator`; `http` migrates only `http.default_limits`; `bytes`/
    `math` migrate their constants and `Random.random_int` gains its check.
    After `0.3.0.3`, `net`, `http`, `format`, `path`, `bytes` and `math` are
    stable for the rest of `0.3`; larger work (TLS/UDP, HTTP/2, Windows
    paths) moves beyond `0.3`.
  - Decided 2026-12-22: `regex` keeps its whole rework for `0.3.x`
    (opaque `Regex` and the new syntax together); `time` moves its IANA
    time-zone database and historical offsets to `0.3.x`; `process` moves
    with the concurrency work.  These three remain provisional until their
    themes.
- [x] **Unnumbered `0.3.x` work.**  Settled 2026-12-22.
  - Decided 2026-12-22: TUI/concurrency, formal semantics and the C
    runtime/GC with compact values stay under `0.3.x` without release numbers
    for now.  A number (`0.3.6` and onward) is assigned when a theme is ready
    for its own release; the topics may overlap or span several releases, and
    a theme may later split into `0.3.x.y` milestones.

### 3.6 For documentation (`0.3.0.4`, `0.3.0.9`)

- [x] **Release notes page.**  Settled 2026-12-26.
  - Decided 2026-12-26: `0.3.0.4` adds a Release notes page to the
    documentation site, generated from `CHANGELOG.md` so the site and the
    GitHub release pages share one source.
- [x] **Versioned documentation.**  Settled 2026-12-26; implemented
  2027-01-02.
  - Decided 2026-12-26: documentation versioning is introduced in `0.3.0.9`
    together with the release candidate.  Versions follow the `0.x.y` line;
    finer `0.x.y.z` milestones update that line's documentation in place and
    receive their own documentation version only when an unexpected change
    requires it.
  - Implemented with `mike`: the build derives the documentation version from
    `package.yaml` (`0.x.y.z` becomes `0.x.y`), deploys it to the
    `docs-archive` branch with the `latest` alias and a root redirect, and
    assembles the GitHub Pages artifact from that branch.  Pull-request builds
    run the strict site build without deploying; the Material version selector
    reads `versions.json` from the archive.
- [x] **Formatted hover signatures.**  Recorded 2027-01-01 for `0.3.0.9`;
  implemented 2027-01-02.
  - Decided 2027-01-02: hover signatures are laid out with explicit line
    breaks in the language server's structured hover data, using canonical
    width 90 and the formatter's type and declaration break rules.  The
    extension does not post-process hover Markdown; LSP hover, `morko doc` and
    the registry site receive the same formatted signatures.
  - Decided 2027-01-02: declaration, record-field, enum-constructor and
    effect-operation signatures use source spelling, so local type aliases stay
    named instead of the elaborated record shape expanding in hover; the
    elaborated fallback is used only when the source spelling is unavailable.
  - Decided 2027-01-02: the VS Code extension opts into interactive aliases
    through `initializationOptions.interactiveHover`.  The server then renders
    a signature with transparent type-alias references as HTML using theme
    colour variables (`--vscode-symbolIcon-*Foreground`) and
    `marr.expandAlias` command links carrying the current expanded id list;
    the extension fetches the next rendering and updates the hover in place,
    supplying it through a one-shot decoration hover message so VS Code's
    synchronous hover pass replaces the content without hiding the old hover
    first; the matching asynchronous LSP request is suppressed.  One click
    expands only that occurrence by one level, type arguments are substituted,
    nested aliases stay clickable, and clicking an expanded alias collapses it.
    After each toggle the whole signature is laid out again with the canonical
    width and explicit line breaks, so the expanded hover does not become a
    single horizontally scrolled line, and one inline-block code background
    covers the whole signature block, padded to a stable width (at least 80
    columns and at least the collapsed signature width) so it does not
    shrink-wrap when aliases expand.  The Marran language default
    @editor.hover.above = false@ opens hovers below the anchor so an expansion
    grows downward in place instead of flipping from above to below; a user's
    explicit setting still wins.  Other clients keep the fenced `marr` block,
    and a signature without an expandable alias keeps it even in VS Code.

- [x] **`0.3.0.5` morko index-check patch.**  Settled 2026-12-28.
  - Decided 2026-12-28: `morko index check --build` validates pages, tarballs and
    manifests for every entry, but compiles only entries whose `marr` range
    admits the checking compiler; historical entries for another compiler line
    stay in the index.  The index workflow moves to `0.3.0.5` after the patch
    release, and the published `std.*`/`range` PRs are merged after that.

### 3.7 For collection constructors and literals (`0.3.0.6`)

The full decision record is
[`design/collection-literals-0.3.0.6.md`](collection-literals-0.3.0.6.md).

- [x] **Constructors `init` and `make`.**  Settled 2026-12-28; refined
  2026-12-29.
  - Decided 2026-12-28: `array`, `list` and `iter` gain `init n x` and
    `make n f`.  `n <= 0` gives an empty result; `init` evaluates `x` once
    and shares that value/cell in every element, not copies it; copies are
    built with `make`.  `make` calls `f` with indices `0 .. n - 1` left to
    right and forces each result to WHNF; the callback's effect row `` `R ``
    is carried in the result row.  `iter::make` and `iter::init` are lazy and
    compute elements on demand; `array` and `list` are eager.
  - Decided 2026-12-29: the public names live in the Mårran modules `array`,
    `list` and `iter` only (`@native Arrays` gains no `init`/`make`);
    `array::init`/`make` must not leak `Error` from the fallible range
    functions.  `iter::init` forces `x` on the first demanded element and
    shares it thereafter.
- [x] **Array comprehension.**  Settled 2026-12-28; refined 2026-12-29.
  - Decided 2026-12-28: the syntax is
    `[ expr | pattern in arr if pred ]`, with the guard optional.  `pattern`
    is a `let_pattern` (irrefutable: names, `_`, `()`, pairs and record
    patterns), a required element expression and an optional Boolean guard.
    The `|`/`in` spelling avoids the split-arrow tokens `|->`/`<-|` and the
    reserved `<-`.  The source is evaluated once; elements and guard run left
    to right; the effect rows of the source, element and guard enter the
    result row.  The result is a new array; there is no reverse modifier, and
    generator order is explicit left to right.  The first cut has one
    generator; multiple generators may be added with the same explicit-order
    rule.
  - Decided 2026-12-29: the source is an array only, not `List` or `Iter`,
    and evaluation is eager: for each source element, pattern binding, guard
    and then the element expression run during construction; a false guard
    skips the element expression.
  - Decided 2026-12-30: a comprehension has one or more generators
    `[ expr | p1 in s1 [if g1] | ... | pn in sn [if gn] ]`.  The result stays
    first.  Each generator has its own optional `if` after its source; it sees
    its own pattern and all earlier patterns.  Generators run as nested loops
    left to right: each later source is evaluated per surviving combination of
    earlier binders, can read those binders, and is skipped when an earlier
    guard is false.  All source rows and pending rows, all guards and the
    element row enter the comprehension row.
- [x] **Finite range literal and native range functions.**  Settled
  2026-12-28; refined 2026-12-29.
  - Decided 2026-12-28: the syntax is `[start, step; bound]`.  The second
    expression is the step, `bound` is inclusive, and `start`, `step` and
    `bound` are evaluated once left to right and must all have the same type,
    `Int` or `Float`.  A positive step walks up while `value <= bound`; a
    negative step walks down while `value >= bound`; a direction mismatch is
    empty, and `start == bound` gives one element.  `step = 0` and `NaN` are
    rejected.  Array literals stay finite: non-finite bounds are rejected
    rather than making a lazy array; infinite sequences belong to `Iter`.
  - Decided 2026-12-29: `Arrays::range : Int -> Int -> Int -> {Error} [Int]`
    and `Arrays::range. : Float -> Float -> Float -> {Error} [Float]` are
    native functions; `array` re-exports both.  `step == 0` and, for `Float`,
    `NaN`/`±Infinity` in any operand, perform a catchable `Error` when the
    result is forced.  The range literal is sugar for the corresponding call,
    so it has the same `{Error}` row and runtime checks; there is no separate
    static rejection of constant invalid ranges.
- [x] **Array spread.**  Settled 2026-12-28; refined 2026-12-29.
  - Decided 2026-12-28: `... expr` is allowed as an entry of an array literal
    and requires `expr : [T]`.  It is a shallow, one-level insertion; nested
    arrays need an explicit inner spread (`... [... b, c]`).  Sources are
    evaluated once left to right, empty spreads contribute nothing, and
    element laziness and effect rows stay those of an ordinary array literal.
    There is no spread in patterns and no record spread: record update
    literals already cover single-base copying, and multi-record merging
    would need its own duplicate-field and mutability rules.
  - Decided 2026-12-29: `... expr` consumes a full expression up to the next
    comma or `]`.  The source is forced to WHNF when the array literal is
    evaluated to WHNF, while its elements remain delayed and shared; the
    source's pending row enters the result array's pending row.

### 3.8 For hover and documentation comments (`0.3.0.7`)

The full decision record is [`design/doc-comments.md`](doc-comments.md).

- [x] **Documentation comments.**  Settled 2026-12-14; refined 2026-12-30.
  - Decided 2026-12-14: a run of adjacent `//|` line comments or a single
    `/| … |\` block comment immediately above a declaration is its
    documentation; a blank line breaks the attachment; comments elsewhere are
    ordinary.  The `doc` field is carried in the `ilyn` interface, excluded
    from `publicHash`, and follows the declaration through re-exports; adding
    the field bumps `formatVersion`, while older versions read as no docs.
  - Decided 2026-12-30: enumeration cases and effect operations may carry
    their own documentation by the same attachment rule, stored per case or
    operation in the interface and shown in hover.  A line-comment run and a
    block comment are never combined: the nearest single group attaches.
- [x] **Structured hover.**  Scope recorded in §2 and `ROADMAP.md`; the
  presentation, coverage table and improvements are in
  [`design/hover.md`](hover.md).
  - Settled 2026-12-30: hover is a structured result rendered as Markdown in
    fixed order: canonically formatted signature code block (no ANSI colour;
    revised 2027-01-01: the fence names `marr` so editors highlight it with the
    Mårran grammar), `Defined in ...` (module, plus package and version for a
    package declaration), the full attached doc as description, optional `Examples`
    as ordered code/text blocks (in `0.3.0.7` only native declarations, from
    the native table), and an optional clickable `Source` link to the
    declaration location.  The same structure is used by LSP hover, `morko
    doc` and the registry site, all included in `0.3.0.7`.  Examples for
    ordinary modules and clickable `Documentation` links are deferred until
    the comment-markup design or a separate structured field.
  - Coverage extends from declared declarations to imported/re-exported
    declarations, enum constructors, effect operations, record fields, module
    headers, natives and language builtins; local binders, expressions and
    type fallbacks stay code-only.  Attached docs, origin and escaping follow
    the declaration chain.  Documentation attachment also covers record
    fields and module headers.
  - Control-flow and clause syntax also has hover targets: `if`/`then`/`else`,
    `match`, `handle`/`under`, `let`/`in`, `using`/`in`, guard `if`, patterns,
    clause `=>`, handle `to`, and handler operation/argument/`then` names
    highlight their own range and show its type (`design/hover.md` §2.1).
    Path expressions answer per segment (including left of `:=`), and pending
    rows are never dropped from hover types (`design/hover.md` §2.2–§2.3).
    Branch-start `|` hover waits for first-class patterns.
  - Settled 2026-12-30: `ilyn` baseline is version `3`; adding `doc` writes
    version `4` and reads versions `1`–`4`, correcting the stale manual claim
    that the writer emits `2`.
- [x] **CI Stack cache.**  Settled 2026-12-30.
  - The `.stack-root` and `.stack-work` cache keys in CI and the release
    workflow carry an explicit cache schema/toolchain version, so a cache built
    with a different GHC build is not restored, and the first build saves a
    fresh cache containing Stack's precompiled packages and snapshot.  After
    that, unchanged dependencies must be reused on Linux, macOS and Windows
    instead of being rebuilt on every run.

### 3.9 For record patterns and infix names (`0.3.0.8`)

- [x] **Record patterns in `match`.**  Settled 2026-12-30: assigned to
  `0.3.0.8`.  `match … to` clauses must support record patterns, which exist
  for `let` today.  Grammar, field subset and matching/typing semantics are
  recorded in [`design/0.3.0.8-plan.md`](design/0.3.0.8-plan.md); nested
  qualifiers are omitted in `match`, `...` marks a partial pattern, and
  `#{...}` with no named field is an error.  Exhaustiveness is conservative
  (deep coverage hints are `0.3.x` backlog); artifacts keep their format
  versions unless BAMSE needs a new opcode/flag, and documentation follows
  the full scope in the plan.  The implementation adds the `PatternRecord`
  pattern kind and the `FIELDGET.box` flag, so BAMSE `formatVersion` is `4`;
  record-pattern hover answers with the field's documentation and pending
  rows; a runnable guide example covers partial, exact, nested and mutable
  field patterns (`app/marr/guide/10-records/patterns.marr`).
- [x] **Enumeration `var` field mutation.**  Settled 2027-01-01: a `match`
  binder of an enumeration `var` field is mutable and `x := e` updates the
  field; no new syntax.  Reading it adds `Read`, assignment adds `Rebind`,
  `_` declines the field without a read, and alternatives must agree on binder
  mutability.  Match record patterns follow the same rule for `var` fields.
- [x] **Qualified infix names.**  Settled 2026-12-30: backticked infix names
  accept qualified references (`M::op`, `p::M::op`), matching ordinary
  qualified names and the future protocol member spellings.  Record-field
  paths as infix (`a `r@f` b`) are not part of `0.3.0.8`.

### 3.10 For the standard library (`0.3.0.9`)

- [x] **`time` validators and parsers.**  Settled 2027-01-02: `time`
  (`std.system::time`) gains public validators `validate`, `validate_date`,
  `validate_clock`, `is_leap` and `days_in_month` (which returns `Maybe[Int]`,
  with `None` outside 1–12), and parsers `parse_iso8601` and `parse_rfc3339`
  returning `Either[String; DateTime]`.  The parsers are strict inverses of
  the formatters: ISO 8601 accepts `YYYY-MM-DDTHH:MM:SS.mmm` with optional
  negative year and no zone; RFC 3339 accepts the same form followed by `Z` or
  the formatter's signed `±HH:MM` offset.  Both validate the parsed fields;
  `validate` also requires `offset_minutes` to lie in ±23:59 (RFC 3339).
  `time` remains provisional until its `0.3.x` theme, and additions do not
  change that classification.
- [x] **Small module additions.**  Settled 2027-01-02 for `0.3.0.9`:
  `bytes::ends_with`, `is_empty` for `array`, `map` and `set`,
  `list::find_index` and `list::index_of`, and `file::copy` (bytes only,
  replacing an existing target).  `random::shuffle` assigns independent random
  keys and sorts them, replacing the O(n²) list-removal walk with O(n log n)
  comparisons while keeping its signature.  `args` short options are not part
  of `0.3.0.9`.
- [x] **Numeric precision in `format`.**  Settled 2027-01-02: `format` gains
  the builder `fixed : Int -> Float -> Builder`.  It writes a finite `Float`
  with exactly `digits` decimal places, rounding halves away from zero; a
  non-positive count means no fractional digits, and `NaN`, `Infinity` and
  `-Infinity` keep their `show` spelling.  Template format specifiers such as
  `{:.2}` are not part of `0.3.0.9`.  Because the standard library is split
  into packages, affected `std.*` package versions and exact dependencies move
  with the release, and the interface, documentation and tests are updated
  together.

### 3.11 For exact rational `Float` (`0.3.2.1`)

- [ ] **Exact rational division and special values.**  Settled 2027-01-02 for
  `0.3.2.1`, after `0.3.2` opaque containers and before `0.3.3` contracts.
  Finite `Float` values keep exact decimal values and exact rational
  quotients; `/.` no longer rounds finite quotients to fifteen decimal places,
  so `(a /. b) *. b == a` holds for finite non-zero `b`.  Equality remains
  exact: `1.0 /. 3.0` does not equal `0.333333333333333`.  Printing and JSON
  serialization show at most 15 significant digits, rounded half away from
  zero, with exponent notation for very small or large values; JSON uses the
  same rounded decimal text.  Division special values are handled explicitly
  rather than through `Double`, including the sign of a finite divisor
  (`+Infinity /. -2.0 = -Infinity`); a finite value divided by an infinity is
  zero, and `-0` is not represented.  `math` functions remain approximate
  through `Double`; more accurate approximations may be added later in the
  standard library.  Both engines, `format`, JSON, FFI conversions, tests and
  documentation are updated together.
