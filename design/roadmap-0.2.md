# Roadmap: the 0.2 line

Status: archived history.  The 0.2 line closed at `0.2.9.9` on 2026-12-21.
The current roadmap is [`ROADMAP.md`](../ROADMAP.md).

State as of 6 December 2026. Horizon: 0.2.3.2 to 0.2.9.9. The working task
list and implementation details live in `TODO.md`; this file records only
release themes, ordering and exit criteria.

## Decisions behind the plan

- The configuration file is `marr.av`, a permissive Av document.  `ilyn` is
  the canonical interface format; `marr.ilyn` is the project index and
  distribution bundle, never the configuration.
- The 0.2.6 standard-library API is fixed by `design/stdlib-0.2.6.md`.  The
  containers have a transparent representation (D3) and store the comparator
  in the value (D13): `empty`/`singleton`/`of_array` take it and the other
  operations read it.  A function field has no structural `show`/`==`, so
  `Map`/`Set` export `show`/`equal`; other types keep structural `show`/`==`.
  Opaque types at `0.3.0` hide the representation, and `Map`/`Set` become
  opaque at `0.3.2`, so the fields stop being part of the API; the stored
  comparator and `show`/`equal` stay.
- The 0.2.7 standard-library API is recorded by `design/stdlib-0.2.7.md`.
  `bytes` is `[Int]`, every decoder returns `Either`, `JNumber` is the exact
  decimal `Float`, and `regex` is a Mårran Thompson NFA.  The shipped names
  are part of the record: `matches` because `match` is a keyword,
  `checked_random_int` exported as `random_int`, and the nullary `pi ()`,
  `e ()` and `empty ()`.
- The surface is frozen from `0.2.3.2` until `0.3.0`.  Opaque types and
  protocols are new declaration forms, so they cannot land in the 0.2 line;
  their placement after `0.2.9.9` is fixed in "Language surface after the
  freeze".
- The user guide is English first.  The English page is the default file
  (`docs/page.md`); a translation is added next to it with a locale suffix
  (`docs/page.ru.md`), so the sources do not move when a language is added.
  The Russian reference pages are translated as they move into the guide.
- `Either` replaces `Result`; `Result` is not introduced even as an alias.
- The full standard library is eight packages (`design/stdlib-0.2.9.5.md` §1):
  1. `std.core`: `prelude`, `maybe`, `either`, `ordering`;
  2. `std.containers`: `array`, `list`, `map`, `set`, `iter`, `sort`;
  3. `std.text`: `text`, `bytes`, `encoding`, `parse`, `format`, `json`, `csv`;
  4. `std.regex`: `regex`;
  5. `std.math`: `math`, `random`;
  6. `std.system`: `io`, `file`, `path`, `args`, `env`, `process`, `time`, `log`;
  7. `std.test`: `test`;
  8. `std.net`: `net`, `http`.
  `concurrent` and `sync` are not part of the split: they do not exist yet.
- The exit criterion for 0.2 is closed P0 items. Everything else may move to
  0.3.x without blocking 0.2.9.9.
- FFI stays in 0.3.0. Graphics that needs SDL comes after FFI or remains a
  native-backed stretch release.
- The native backend is a **C code generator over BAMSE** with a standalone
  runtime and its own GC: the artifact is a native executable and a C-ABI
  library, not Haskell and not Haxe.  WASM/JS wait until after `1.0`; Haxe is
  a future cross-target layer, not a backend.  See `design/native-backend.md`.
- `0.2.9.0` is the virtual machine, not Mörkö.  The VM is **TROLL**
  (*Trampoline Runtime Of Lifted Lambdas*); it executes **BAMSE** (*Bytecode
  Archive for Mårran Stack Evaluation*) modules.  Mörkö, the package manager,
  moves to `0.2.9.1`; TUI, concurrency and graphics move to `0.3.x`.
- `0.2.8.5` and `0.2.8.6` close the interpreter: `0.2.8.5` measures and
  removes the worst standard-library work, `0.2.8.6` replaces the CPS
  continuation chain with defunctionalized continuations and a driver loop.
  Neither changes the surface or the semantics.
- The interpreter remains the reference implementation of TROLL.  The VM is
  accepted only if the differential tests, the conformance suite and the
  examples produce the same output; the interpreter stays as the fallback.

## Principles

1. **Correctness first.** The P0 items (`Cell`, `freeze`) are closed before
   the standard library, the LSP and the guide: one does not build a library
   or document a language on an unsound analysis.
2. **The syntax freezes at 0.2.3.2.** After that, only errors and semantics
   change, not the surface of the language. This is the precondition for the
   LSP, the guide and the specification.
3. **Documentation ships with the feature.** The guide is not written in one
   push at the end: every standard-library group and every capability gets
   its chapter and tested examples in the same release.
4. **Package boundaries from the start.** From 0.2.9.5 each standard-library
   group lives as a separate package under `packages/`, and the same eight are
   published in the index: the split is a repackaging as well as a publication.
   Before it, `app/stdlib/` was one directory and Mörkö had no library to
   serve.
5. **No dead options.** A configuration field exists only when something
   reads it; a flag exists only when it changes something.
6. **One trunk, tags on releases.** After 0.2.2, releases come from one
   integration branch (`0.3`) rather than a branch per version number.

## Versions, branches and CI

- The version is PVP `0.2.x.y`; the tag is `v0.2.x.y`. Before 1.0, patch
  numbers are milestones within a theme; strict PVP patch semantics begin
  after 1.0.
- One release, one theme. Patch milestones within a theme may ship more
  often.
- CI: Linux and Windows, `stack build`/`stack test`, `mkdocs build --strict`,
  doc-example checks, the conformance suite and a link check.
- Every release closes the same way: tests, documentation, changelog, a
  synchronised reference for `marr.av`, `ilyn` and the CLI, and no dead flags.

## Release overview

![The 0.2 release roadmap: seven themes from 0.2.3.0 to 0.2.9.9](docs/roadmap.svg)

| Release | Theme | Content | Criterion |
|---|---|---|---|
| 0.2.3.0 | Correctness | P0: soundness of `Cell`, completeness of `freeze`, property tests | P0 closed (released) |
| 0.2.3.1 | Names | `Name::Name` for types, effects, rows, values and enums; import/export/native; diagnostics; `Pretty` and dumps | qualified names work everywhere (released) |
| 0.2.3.2 | Freeze | conformance suite v1; syntax freeze; documentation of names | the 0.2 syntax is frozen |
| 0.2.4.0 | Configuration | `marr.av`: schema, layers, search, errors, unknown keys, `ConfigPatch` | no dead fields (released) |
| 0.2.4.1 | CLI | `run`/`check`/`dump`/`bench`, `--config`, exit codes, `System.args`, `runUntilPhase` | `marran run` honours the configuration (released) |
| 0.2.4.2 | Artifacts | phase dumps, `ilyn` v1 per unit and the `marr.ilyn` index/bundle, config/CLI reference (EN) | interfaces are usable by the LSP and Mörkö (released) |
| 0.2.5.0 | LSP MVP | diagnostics, hover, definition, completion, document symbols | works in VS Code on one file (released) |
| 0.2.5.1 | LSP v1 | references, rename, code actions; bounded analysis cache | a multi-file project |
| 0.2.5.2 | LSP fixes | post-`0.2.5.1` hover, grammar and range fixes; released server assets and extension updates | the extension installs a released server |
| 0.2.5.3 | Guide I | installation, quickstart, the language | chapters covered by doc tests (released) |
| 0.2.6.0 | stdlib: core and containers | groups 1–2: `prelude`, `maybe`, `either`, `ordering`, `array`, `list`, `map`, `set`, `iter` | groups 1–2 are stable (released) |
| 0.2.6.1 | stdlib: docs | reference, guide chapter, doc tests | shipped in `0.2.6.0` |
| 0.2.6.2 | stdlib: benchmarks | performance budgets for strings and containers | deferred; still open after `0.2.7.2` |
| 0.2.7.0 | stdlib: text | group 3a: `text`, `bytes`, `encoding`, `parse`, `format` | shipped in `0.2.7.1` |
| 0.2.7.1 | stdlib: data | group 3b: `json`, `csv`, `regex`; group 4: `math`, `sort`, `random` | groups 3–4 are stable (released) |
| 0.2.7.2 | stdlib: docs | design record, reference, guide chapters; benchmarks stay open | documentation recorded (2026-12-04) |
| 0.2.8.0 | stdlib: system | group 5: `io`, `file`, `path`, `args`, `env`, `process`, `time` | group 5 is stable (released 2026-12-04) |
| 0.2.8.1 | stdlib: test/log | group 6; `marran test`; logging in the configuration | group 6 is stable (released 2026-12-04) |
| 0.2.8.2 | stdlib: network | group 7a: `net`, `http`; reference manual draft | group 7a is stable (released 2026-12-04) |
| 0.2.8.3 | stdlib: bytes | native opaque `Bytes` on a contiguous buffer; native `Bytes` module beside source `bytes`; `net`, `file` and `encoding` use it | group 7b is stable (released 2026-12-04) |
| 0.2.8.4 | stdlib: revision | full standard-library revision: bugs, optimization, missing native operations | audit complete; follow-ups recorded |
| 0.2.8.5 | performance | measured release: interpreter memory, `read_lines`, `regex`, linear-time stdlib | report in `design/bench-0.2.8.5.md` (released 2026-12-05) |
| 0.2.8.6 | trampoline | defunctionalized continuations and a driver loop; no surface change | released 2026-12-06: constant-space tail calls, report in `design/bench-0.2.8.6.md` |
| 0.2.9.0 | TROLL | the VM MVP: `TypedIR` → ANF → CPS → BAMSE → TROLL; the interpreter stays the reference | differential tests green; a measured speedup |
| 0.2.9.1 | Mörkö | manifest, lockfile, index, resolver, GitHub Releases + Pages | a project builds from the registry |
| 0.2.9.2 | Packages | the first real package: `check` reads a library, the index gate builds, `publish` resumes | `range` installs from the registry |
| 0.2.9.3 | Layout | `marran fmt` and the canonical layout; the language server's `textDocument/formatting`; every source under `app/` written in it | `fmt --check app` gates CI (released 2026-12-15) |
| 0.2.9.4 | VM performance | the six places of `design/bench-0.2.9.0-zeta.md` §6, one design and one measurement at a time | each item is measured on an `-O2` build and changes no syntax, effect or observable value (released 2026-12-16) |
| 0.2.9.5 | Packages | the stdlib becomes eight packages, and `marran new` and `morko init` ship the project templates | the stdlib installs through Mörkö (released 2026-12-16) |
| 0.2.9.6 | UX | coloured diagnostics, shell completions, better suggestions, `morko list`, semantic tokens (`design/ux-0.2.9.6.md`) | everyday work without a hand-written skeleton (released 2026-12-17) |
| 0.2.9.7 | Editor fixes | built-in hover, imported `Bytes` colour, standard-library navigation | the editor describes built-ins, paints `Bytes` like `String` and opens a standard-library declaration (released 2026-12-18) |
| 0.2.9.8 | Warnings | opt-in unused-name warnings in ten groups, on the command line and in the language server | a project turns on exactly the unused names it cares about (released 2026-12-19) |
| 0.2.9.9 | RC | re-check P0, conformance, docs, deprecations | the 0.2 line is closed (released 2026-12-21) |

## Language surface after the freeze

The 0.2 releases change errors and semantics, not the surface.  The language
work that needs a new form, or that changes what the existing forms mean, is
tracked here so the roadmap does not pretend the 0.2 line ends the language.
The placement below is the decision of 2026-12-03, rebalanced on 2026-12-06
so that the two heaviest language releases, FFI and protocols, are separated
by graphics, container opacity and contracts.  The internal order of `0.3.x`
still depends on what FFI exposes.

| Thread | State | Why it matters | Depends on |
|---|---|---|---|
| Effect rows in aggregates | Landed for the current line: an array, pair or record carries a pending row, and a pure aggregate cannot be built from a row that is still open.  Eta-expanded and direct calls now report the same row; `Set.map`/`Map.map` build their result through `insert` (2026-12-03). | `map {x = f x} xs` used to typecheck while `map f xs` did not. | — |
| Row join | Open.  `unionEffRows` can name one tail, so joining two open rows drops one.  The immediate case is fixed by keeping a rigid tail over a flexible one; the general case needs a row solver. | Inference completeness: a dropped tail can make an effectful call look pure. | Backlog B; the 0.5 row solver |
| Conditional `Read` | Landed: an unsolved inference variable defers the `Read` charge, and each declaration flushes the obligations at its end. | Deciding `Read` too early rejected programs that later became pure; deciding it too late hid a real read. | — |
| Opaque types | `0.3.0` adds the declaration form together with FFI, so a handle is opaque from the first release that exposes one; `0.3.2` makes `Map`/`Set` opaque.  `Map`/`Set` already store their comparator and export `map::show`/`map::equal` in 0.2.6; the `0.3.2` step hides the record, so callers cannot forge a map or depend on the array inside. | Without opacity, `Map`/`Set` cannot change to a tree or hash representation, and FFI handles stay visible. | A decision on `show`/`==` for opaque types beyond `Map`/`Set` |
| Negative literals | `0.3.x`, with FFI (decision 2026-12-15): a negative numeric literal is admitted.  The spelling — a signed literal versus a unary minus — is not chosen yet; until then `neg n` is the only spelling. | `-1` is the partial application `- 1` today, and inside a `try` handler the resulting type error is confusing. | The FFI release, because that is where the surface opens |
| Top-level constants | `0.3.x` admits limited constants at the top level (decision 2026-12-21); the syntax, kinds and restrictions are still open.  The standard-library nullary constants are functions in `0.2.9.9` and are marked provisional in chapter 10. | `Bytes.empty ()`, `Math.pi ()` and `Math.e ()` are constants written as calls because the `0.2` surface has no top-level constant form. | The `0.3.x` surface opening |
| Qualified-only imports by default | Decided for `0.3.x` (2026-12-21; `design/morko-0.2.9.1.md` §15): `import m` and `import @p m` bring only qualified names, selective lists are additive, `[_]` is the sole-element wildcard, `import @p` gives `p::m::d` with on-demand loading, and `@native` is a scope marker.  It replaces the `import module m` proposal of §12; aliases, re-exports, native renaming and migration diagnostics remain open. | Import syntax becomes uniform and explicit and native prefixes could be removed, but most current examples change meaning and the change is not implemented in `0.2.9.9`. | Surface opening in `0.3.x`, after the package-qualified name questions of §14 |
| Protocols | `0.3.4`, after the container `show`/`equal`.  Proposal (`design/protocols.md`): dictionaries, package-level orphan rule, one implementation per type head.  No syntax, no implementation.  A `Length`/`Measurable` protocol for `alen`/`length`/`slen` is a candidate member after that release (decision 2026-12-15); the three names stay until it exists. | A container library wants `Show`, `Eq`, `Ord` and later `Iter`; the native trio is the only generic dispatch today.  Three length names are three representations with no common entry point. | Opaque types, explicit `map::show`/`map::equal`, the call spelling |

The order is: FFI and the opaque declaration form at `0.3.0`; graphics at
`0.3.1`; container opacity at `0.3.2`; contracts at `0.3.3`; protocols at
`0.3.4` for the MVP members (`funct`, `val`) with only `Show`, `Eq` and `Ord`
native; refactorings at `0.3.5`.  The container `show`/`equal` functions
already exist in `0.2.6`;
`0.3.2` only makes the record opaque.  `Ord` can later supply a default
dictionary to `Map`/`Set`, but the stored comparator stays: it is what allows
two orderings for one key type without a newtype wrapper.

**0.2.3.0. P0.** Closed. The `Cell` analysis follows an escaping value into
a declared enumeration and charges a constructor that allocates a `var` field;
`freeze` reaches enum type arguments, partially applied natives and
constructors, and the target of `with`. One case remains a run-time rather
than a static refusal -- a state-bearing record as an enum's type argument --
because a type argument has no effect row; `rebindPath` refuses the write.
Regressions are in `ExamplesSpec` and `FreezeSpec`.

**0.2.3.1. `Name::Name`.** Released. Qualified names work in every namespace:
types, type arguments, effects, rows, values, enumerations, constructors and
effect operations.  `M` is the imported file's header name or its base name;
the declaration must be exported and brought in by the import list.  Types,
rows, effects and type arguments resolve to the local spelling of the import,
constructors in patterns to their declared names, and values and constructors
to real bindings of their own.  The whole native scope keeps each builtin's
declaring module, so `Output::sayn` works and `Numbers::sayn` is refused.
`QualifiedSpec` covers the resolutions, the diagnostics and the walk.

**0.2.3.2. The freeze.** Conformance suite v1 (one test per language rule),
syntax freeze, documentation of names. The future tokens `pattern`, `demands`,
`ensures`, `unwinds`, `${` and `<-` are hard reserved here: a program that uses
them as a name no longer parses. After this release no other new keywords or
forms are added until 0.3.0.

## 0.2.4 — configuration and artifacts

**0.2.4.0. `marr.av`.** The configuration is an Av document, using the
permissive profile; `marr.ilyn` is not the configuration but the project index
and bundle.  A camelCase schema, a `ConfigPatch` whose fields are all `Maybe`,
and real layers: defaults < user < project < `MARR_CONFIG` < CLI.  The user
layer is always loaded, from `$XDG_CONFIG_HOME/marr/marr.av` or
`~/.config/marr/marr.av` (on Windows, `%APPDATA%\marr\marr.av`).  The project
layer is found by `--config FILE`, then `./marr.av`, then `marr.av` in the
input file's directory and its parents; if none exists, there is no project
layer.  `MARR_CONFIG` names one extra file and is the only environment variable
that affects the configuration.  Unknown keys are errors; configuration errors
are rendered as diagnostics, not `error`.  Logging and limit fields appear only
when they are implemented; until 0.2.8.1 they are absent from the schema.

**0.2.4.1. CLI.** The commands `run`, `check`, `dump` and `bench`; `--run`
remains an alias for `run` during the 0.2 line.  `--config FILE` and
`--input-file FILE` (`-i`) land in 0.2.4.0; the full command set is this
release.  `System.args` comes from the configuration/CLI and reaches
`interpretProgram`.  `runUntilPhase` writes dumps through the existing
`Pretty`/`Sexp`.  Exit codes: 0 for success, 1 for a program error, 2 for a
usage/configuration error, 3 for a type error.

**0.2.4.2. Interfaces.** `ilyn` v1, written per compilation unit (one strongly
connected component; usually one module) into `.marran/ilyn`, plus the
`marr.ilyn` project index and the distribution bundle.  A unit carries its
exports, schemes, type/effect/row definitions, support closure, module
dependencies and a source hash; the index maps module keys to units and public
hashes.  This is the foundation for the LSP, Mörkö and the future compiler.
Plus a reference for the configuration and the CLI in English.

## 0.2.5 — the LSP and the first guide

The LSP comes before the whole standard library because it accelerates
everything after it: writing the standard library, the guide and debugging
examples. It already has the frozen syntax, `Name::Name`, the configuration
and interfaces.

**0.2.5.0.** `marran lsp` over stdio: diagnostics (through the same
renderer), hover with the type and effects, go-to-definition, completion and
document symbols.  Start with a full recheck of the file; references, rename
and code actions follow in 0.2.5.1.

**0.2.5.1.** References, rename, code actions (imports and hints), and a
bounded whole-program analysis cache.  A hit requires the document and every
imported file to be unchanged, so the cache never serves a stale program; it
does not make a change cheaper.  Measured in-process with an optimised build:
about 0.10–0.12 s for a 1,000-line file and about 0.28–0.32 s for a 2,000-line
file, so the 300 ms target is met at one thousand lines and reached at two.
Interfaces are not cached and modules are not rebuilt incrementally, because
the measured latency did not call for it.

**0.2.5.2.** The fixes reported after `0.2.5.1`: hovers keep their names,
parameter order and literal backticks, module headers are not declarations,
and the range of a hover, definition or document symbol is the name token.
The release pipeline also starts here: a compiler release attaches one
`marran-exe` per platform and a `server-manifest.json` to the GitHub release,
and a development-branch push refreshes the rolling `server-latest`
prerelease.  The VS Code extension installs the matching server into its
global storage, verifies the SHA-256 and offers to restart when a newer build
arrives.  Linux builds cover x86-64 and ARM64; `marran-exe --version` reports
the compiler version.

**0.2.5.3.** Guide, part I: installation, quickstart, CLI, the language,
MkDocs Material, English, GitHub Pages, doc examples in the tests, with a
layout that can take translations later.

## 0.2.6 — stdlib: core and containers

The three planned increments shipped together as `0.2.6.0`.

**Group 1.** `prelude`, `maybe`, `either`, `ordering`. The prelude is an
explicit import. `Either` is the main error type: `enum Either[a, b] |
Left (value a) | Right (value b)`.  `Ordering` carries its three
constructors and the comparison functions that produce it.

**Group 2.** `array`, `list`, `map`, `set`, `iter`. `Map` and `Set` are
sorted arrays in a transparent record that stores the key comparator
(D3, D13); `iter` is a step enum, not a record of functions; `list` and
`iter` are productive where the reference says so.  The sources are embedded
in the executable (D11), so a downloaded binary carries the library.

**Documentation.** `docs/stdlib.md` covers both layers by hand, and the guide
chapter points at it.  `test/StdlibSpec.hs` runs a program per module, so a
documented signature and its behaviour are checked together.  Benchmarks and
performance budgets were not part of this release; they are still open after
`0.2.7.2`.

## 0.2.7 — stdlib: text and data

**0.2.7.0. Group 3a.** `text`, `bytes`, `encoding`, `parse`, `format`.
`parse` wraps the type-directed `Conv@parse`; define the error policy
(`Either`), the encodings and the formatting of numbers and dates.
Shipped in `0.2.7.1`.

**0.2.7.1. Group 3b and 4.** `json`, `csv`, `regex`; `math`, `sort`,
`random`. JSON and CSV get round-trip property tests. Regex has an
explicitly bounded subset of syntax; the implementation may be a native
builtin over a Haskell library.  Released on 4 December 2026; regex is
implemented in Mårran as a Thompson NFA rather than as a native builtin.

**0.2.7.2. Documentation.** The design record, the reference and the guide
chapter for the eleven modules.  The reference and the guide shipped with
`0.2.7.1`; this increment records the shipped API in
`design/stdlib-0.2.7.md`, corrects the reference's release line and the notes
that did not match the code, and gives every new module a line in the guide's
module map.  The performance budgets and benchmarks for strings and
containers are still open; they are not part of the documentation increment.

## 0.2.8 — stdlib: system, tests, network

**0.2.8.0. Group 5.** `io`, `file`, `path`, `args`, `env`, `process`,
`time`, recorded by `design/stdlib-0.2.8.md` and released on 4 December 2026.
The group adds small native operations to `Input`, `Output`, `Env`, `File` and
`Time`, and a native `Process` module with the `Process` effect.  `args` parses
the strings `System.args` already returns; it is not a schema for `marr.av`
(D7).  `path` is a pure lexical POSIX subset, and `time` does civil-date
arithmetic in Mårran over the native clocks.  The stdlib wrappers return
`Either[String; T]` for ordinary failures while the native operations perform
`Error` (D4).  Sockets and a native `Net` module follow in `0.2.8.2`; process
streaming and a process handle wait for the concurrency work in `0.3.x`.

**0.2.8.1. Group 6.** `test`, `log`; the command `marran test`, released on
4 December 2026.  A test file is an ordinary program: `Case` values carry a
name and a body, `run` prints `ok`/`FAIL` lines and returns the counts, and
`run_main` adds the summary and exits with 0 or 1.  `marran test` runs
`tests.marr` unless a target or `--input-file` names another file, and it
ignores the configured `inputFile` because that names the program.  Logging
returns to the `marr.av` schema as a working subsystem: `log.level` is read by
the command line and exported as `MARR_LOG_LEVEL`, which `log.default` reads
and falls back to `Info` when it is unset, empty or unknown.  No native name,
effect or dependency is added.

**0.2.8.2. Group 7a.** `net`, `http`. Start with TCP and HTTP/1.1 without
TLS; TLS is a separate decision (a native builtin over a Haskell library or
a post-FFI feature). A draft reference manual: grammar, types, effects,
dynamics, configuration.  The draft is the structure and the section list;
the full text follows in `0.2.9.9`.

**0.2.8.3. Native bytes.** Replace the source alias `Bytes = [Int]` with an
opaque native type backed by a contiguous buffer, so bytes move between the
program, the filesystem and the network without one heap cell per element.
The native primitives live in a `Bytes` module next to the source `bytes`
module; the source module keeps its API and wraps the primitives.  `net`,
`file` and `encoding` consume the new representation.  The scalar `Byte`
(0–255) is wanted for the future FFI and, possibly, graphics; it is not part
of this increment.

**0.2.8.4. Standard-library revision.** A full pass over the standard
library: bugs, avoidable work, places where the native modules are missing an
operation the source modules have to emulate, and places where the API cannot
express the intended use.  The output is a list of fixes and follow-ups, not
new language surface without a decision.

**0.2.8.5. Performance.** The measured release.  The interpreter stops
rebuilding its forcing bookkeeping, native arguments are forced to weak head
normal form, native array loops no longer build a continuation per element,
`Input.read_all_lines` replaces a per-line loop, `Regex.search` runs in one
pass with tagged threads, and the standard library stops rebuilding immutable
arrays element by element.  `design/bench-0.2.8.5.md` records the workloads
and the numbers.  Apart from the native operations the standard library
wraps, there is no surface change.

**0.2.8.6. Trampoline.** Replace the CPS continuation chain with
defunctionalized continuations and a driver loop, so a tail call returns
instead of keeping a frame.  This is an implementation change: the surface,
the effects and the observable semantics do not move.  The interpreter stays
the reference for the VM and is the fallback if the VM is not ready.

## 0.2.9 — the VM and the ecosystem

**0.2.9.0. TROLL.** The VM MVP.  The pipeline is `TypedIR` → ANF → CPS →
BAMSE bytecode → TROLL; the interpreter remains the reference and the
fallback.  `imm` becomes a `freeze(env)` primitive or falls back to the
interpreter; differential tests against the interpreter are mandatory.  The
release targets constant memory for tail calls and a measured speedup; it
does not promise the "2× Haskell" target, which needs compact values and the
native backend.  `design/vm-0.2.9.md` records the names, the pipeline, the
acceptance tests and the decisions that are still open.

**0.2.9.1. Mörkö MVP.** `morko.av`, `morko.lock`, a git registry index, a
semver resolver, checksums and path/git dependencies.  Packages ship source
and the compiler builds BAMSE locally, so nothing in the ecosystem is tied to
one compiler release.  Hosting: tarballs in the authors' GitHub Releases, the
index on GitHub Pages, a mirror on Codeberg; later `ghcr.io`/ORAS.  No server
of our own is needed.  The release carries both binaries of one version,
`marran-exe` and `morko-exe`, and `server-manifest.json` lists the second in a
`morko` section next to `assets`.  The constraints, the decisions D1–D19 and
the open questions are in `design/morko-0.2.9.1.md`.

**0.2.9.2. The first real package.** Publishing `range` through `morko
publish` found the defect the rest of the ecosystem would have hit first: the
index gate checked every module of a package with `marran check`, and `check`
required `module Main`, so no library package could pass at all.  The command
now reads a module, not only a program: `check` and the dump phases up to
`infer` accept a library, while `run`, `test` and `dump interpret` still
require a `Main` header, because the rule belongs to running a file.  The gate
builds each package with `marran build`, which is what a consumer does, and
`morko publish` resumes a run that stopped after uploading the asset or pushing
the branch instead of refusing to continue.  No syntax, static semantics or
evaluated value changes.

**0.2.9.3. Layout.** The canonical layout and the tools that write it:
`marran fmt` for files, standard input and `--check`, the language server's
`textDocument/formatting`, and every source under `app/` brought to the form,
with `fmt --check app` in CI.  The form is fixed at width 90 and is not
configurable; a construct that fits is one line however the author split it,
and the token sequence never changes, so the program does not either.
`marran new` moves to `0.2.9.5`, where `morko init` already lived, because the
package split needs both; coloured diagnostics, shell completions, editor
settings and better suggestions did not fit this release and move to `0.2.9.6`.

**0.2.9.4. VM performance.** The six places the zeta report names as the
remaining cost of the machine: handler bodies on VM frames, the
per-instruction frame copy, `frSlots` as an `IntMap`, the `weblog`
`Map`/`format` path, the `grep` peak RSS and the start-up.  Each gets its own
design and its own measurement, one at a time; an item is kept only if it is
byte-identical to the interpreter, leaves the suite green and does not regress
it outside drift.  The numbers and the outcome of every item go into
`design/bench-0.2.9.4.md`.  Two items were measured on the `0.2.9.0` tree
before the version opened.  Handler bodies on the VM frame list were closed
without code: an install costs 2–3 µs, `events` installs a handler 0.7–1 % of
its CPU time, and the abort escape keeps the body a sub-computation, so the
variant cannot remove the nesting it was meant to remove
(`design/vm-0.2.9.4-handlers.md`).  The per-instruction frame copy was kept:
the running frame's program counter and operand stack became loop arguments,
allocation on the `spin` probe fell from 620 B to 584 B per instruction, and
`grep` (+5.7 % on `small`), `weblog` (+6.8 %) and `events` (+5.3 %) got faster
with no other row moving outside drift (`design/vm-0.2.9.4-frames.md`).  The
flat `frSlots` vector was closed without code: slots are 43 % of the `spin`
probe's instructions but 0.1 % of its allocation, and copying a three-to-nine
word vector on every store costs more than the `IntMap` nodes it removes — 12 %
more `MUT` for 0.1 % less allocation
(`design/vm-0.2.9.4-slots.md`).  The `weblog` `Map` path was kept: `insert`
finds its place by halving the interval and probes with `drop` instead of `at`,
so no handler is installed per step, and `lookup` loses its handler too.
`weblog` falls from 2.21 s to 0.88 s at `small` and `events` to 0.32x, with
every row printing the same bytes (`design/vm-0.2.9.4-weblog.md`).  The
representation stays an array: a tree suits maps in the thousands and waits for
the `0.3.2` opacity, which is where the roadmap puts it.  Start-up was the last
item: `run` and `check` ran the front end twice — once for the program, once
inside `writeIlyn` to obtain the program the emitter reads — and the lexer
built an error object for every failed alternative of its ~40-way `choice` on
every token.  Both commands now hand the checked program to the emitter, and
the lexer dispatches on the first character and re-runs the old choice only to
report an error, so every diagnostic keeps its bytes.  On a 12-unit probe
`run` falls from 762 ms to 385 ms and from 1387 MB to 440 MB, `check` from
701 ms to 322 ms and 1329 MB to 381 MB, and a 20 000-token lexer probe from
785 MB to 87 MB (`design/bench-0.2.9.4.md` §3.4).  Elaboration and type
checking are untouched; `design/frontend-cache.md` proposes a per-unit cache
for them.

One observable change comes with the second front end's removal: `check` of a
library now succeeds and writes its interfaces, as `docs/cli.md` and `0.2.9.2`
already promised.  The refusal was an artefact of that second front end, which
re-read the entry as a program after checking it as a module.

One change in this release is not a performance item: the canonical layout
revises D7 (`design/fmt-0.2.9.3.md`), so `$` keeps the operator on the line
that carries its left operand, and a chain that does not fit is chopped one
operand per line with the operator ending the line.  The released `0.2.9.3`
calls the reformatted files non-canonical, so the revision and the reformat of
`app/` ship together here; the token sequence does not change, so neither does
the program.

TUI, concurrency and graphics are not part of the 0.2 line any more.  They
need Mörkö, and graphics needs FFI, but keeping them here would put the VM
behind another year of ecosystem work; they live in `0.3.x` (see "After
0.2.9.9").  The `tui` package is still the first external package when it
lands.

**0.2.9.5. Packages.** Split the stdlib into eight packages (`std.core`,
`std.containers`, `std.text`, `std.regex`, `std.math`, `std.system`,
`std.test`, `std.net`), publish them in the index and add `marran new`,
`morko init` and a project template.  `sort` moves to the containers package,
which is what makes the graph acyclic; `regex` is its own package because it is
the module expected to grow; `log` moves to `std.system`, which keeps
`std.test` on `std.core` alone.  The template carries `morko.av`, the source of
the entry module, a `marr.av` with `inputFile` and a `tests.marr` whose `main`
calls `run_main`, so a fresh project builds and tests as it is, offline.  The
built-in copy becomes the same eight packages instead of a flat module map, so
a downloaded compiler still runs a standard-library import with no project.
This is the first real test of Mörkö.  It was planned for `0.2.9.2`; the first
real package took that number for the fixes it found.  `design/stdlib-0.2.9.5.md`
records the split and the resolution rule; test-only dependencies are left to
`design/dev-dependencies.md` and `0.2.9.7`.  The same release answers what a host failure is:
`Error` stays the panic channel with a `String` payload, and a package that
wants structure returns `Either[FileError; T]` and translates the host's text
once.  A typed abortive channel (`Fail[E]`) is a library whose first consumer
introduces it, not `std`; `design/error-0.2.9.5.md` records both halves and
what a parameterised builtin would cost.

**0.2.9.6. UX.** The everyday-work half `0.2.9.3` was planned to carry and
did not: diagnostics can carry colour, the binary ships shell completions, and
a diagnostic suggests the declaration it was probably meant to name.  The same
release gives `morko` the command that answers "what do I depend on, is it on
disk, and what versions exist": `morko list`, `--registry` for the catalog and
a name for the versions of one package (`design/morko-list.md`).  The editor
gets the other half of the colour theme: semantic tokens for names, so an
identifier is coloured by what it resolved to and not only by what it looks
like, under the standard legend: an effect paints as a `type` and a declared
row as a `typeParameter`, and the extension ships unchanged.  Colour is decided
by `--color` and the `NO_COLOR`/`CLICOLOR` family in both binaries, the
completion scripts are static and generated from one table, and the add-import
action reaches a module that nothing imports yet.  `design/ux-0.2.9.6.md`
records the policy and the costs, including what is deliberately left out: no
warning channel, no structural refactorings, no configuration key.  No syntax,
static semantics, evaluated value or layout changes, and every byte written
through a pipe stays what it is today.

**0.2.9.8. Warnings.** Unused-name warnings, off by default and opt-in per
group: `bindings`, `parameters`, `patterns`, `declarations`,
`effectOperations`, `effects`, `imports`, `typeVariables`, `constructors` and
`fields`.  A project enables them under `warnings.unused` in `marr.av` or one
group at a time with `--warn unused.<group>` / `--no-warn unused.<group>`.
Layers merge per leaf, the command line overrides every file, and an unknown
group is `E0022`.  The command line prints enabled warnings to standard error
for `check`, `run`, `test` and `build` without changing standard output or
exit codes; warnings carry no error code and `dump` prints none.  The language
server reads the same settings and publishes warnings with severity Warning,
tag Unnecessary and source `marran`.  No syntax, static semantics, evaluated
value or layout changes.

**0.2.9.9. RC.** Re-check P0, the full conformance suite, the guide and the
reference, deprecations, and fix the list of known limitations and the 0.3.0
plan.

## Why this order

- **P0 → names → freeze.** Everything else rests on sound semantics and a
  stable syntax.
- **Configuration and interfaces → LSP and Mörkö.** Neither tool is possible
  without them; the LSP also speeds up the standard library and the guide.
- **Core stdlib → text → system → network.** Each later group uses the
  earlier ones: text needs `Either` and list/array, json needs text, io needs
  text/either, http needs io/text.
- **Mörkö after package boundaries.** Splitting the stdlib is not
  repackaging; it is the first content of the registry.
- **TUI and graphics after Mörkö.** They need native artifacts and
  dependency distribution; the TUI exercises Mörkö, graphics exercises FFI.
- **Opaque types before protocols.** Opacity decides what a container's
  `show` and `==` mean, and it moves the comparator into the value.  Protocols
  then have a concrete container to dispatch over instead of a structural
  alias whose representation is part of its public type.
- **Prover before patterns and the native backend.** The prover fixes the
  semantics that the row solver and the compiler are supposed to implement.
  Doing it after them would fix the metatheory last, after both had already
  committed to a reading of it.

## What changed from the first sketch

| Before | Now |
|---|---|
| 0.2.3: configuration + the whole stdlib + `::` + guide | 0.2.3: P0 + `::` + freeze |
| 0.2.4: LSP + specification | 0.2.4: configuration + CLI + interfaces |
| 0.2.5: Mörkö | 0.2.5: LSP + the first part of the guide |
| 0.2.6: TUI | 0.2.6: stdlib, core and containers |
| 0.2.7: graphics | 0.2.7: stdlib, text and data |
| 0.2.8–0.2.9: stdlib split/UX | 0.2.8: performance, system, tests, network; 0.2.9: the VM, Mörkö, packages, UX |
| The guide as one push in 0.2.3 | The guide incrementally, complete by 0.2.9.9 |
| Specification in 0.2.4 | Reference manual in 0.2.8.2/0.2.9.9; formal semantics in 0.3.x and a Lean prover at 0.4.x |
| TUI in 0.2.6, graphics in 0.2.7 | TUI, concurrency and graphics in 0.3.x, after Mörkö |
| The 0.2 line finishes the language | The surface freezes at 0.2.3.2; opaque types land at 0.3.0 and protocols at 0.3.4 |
| `Map`/`Set` representation left to 0.2.6 | transparent record with stored comparator in 0.2.6 (D3, D13); opaque in 0.3.2 |
| The stdlib API is settled while coding | fixed in `design/stdlib-0.2.6.md` before the code, with D1–D15 accepted; D3/D13 revised on 2026-12-03 for the stored comparator |

## After 0.2.9.9

- **0.3.0.x numbering.**  Decided 2026-12-22: `0.3.0.x` is a milestone series
  inside the `0.3.0` theme, as `0.2.9.x` was inside `0.2.9`; language and
  library changes may land in its milestones, and strict PVP patch semantics
  begin after `1.0`.  The open decisions for the series are tracked in
  `design/release-0.3.0.md`.
- **0.3.0 — FFI and the opaque declaration form.** The C ABI, `libffi`,
  dynamic loading, an explicit `unsafe` boundary and pointer lifetime rules.
  The native effect handler as the main extension mechanism.  Opaque types land
  in the same release, because an FFI handle must be opaque from the first
  release that exposes one: a declaration hides a representation outside its
  module, keeps handles out of patterns and `show`, and gives the VM a value it
  does not walk.  `Map`/`Set` stay transparent here, so FFI does not carry a
  breaking container change.  Criterion: a handle crosses the boundary, cannot
  be forged or matched outside its module, and `release`/`with` define its
  lifetime.  See `design/ffi-interop.md`.
- **0.3.0.x — the command is `marran`.**  The executable is `marran-exe` in the
  0.2 line only because hpack names a component `<package>-exe` by default;
  the tool does not require it, and D10 already calls the program `marran`.
  The rename lands in the `0.3.0.x` releases; `marran-exe` is not kept as an
  alias.  It moves the executable component and `tools/marran-exe`, every page
  that spells a command, the release assets and the smoke job, and the VS Code
  extension, which is updated to launch `marran`; `morko` already prefers
  `marran`.  Decided 2026-12-14; alias decision 2026-12-22, in
  `design/morko-0.2.9.1.md` §8.3.
- **0.3.1 — graphics on FFI.** The `gfx` package through SDL2, the test of FFI
  on a real task, and the first package with a native artifact that Mörkö has
  to distribute.  It follows FFI directly because an SDL binding is the honest
  stress test of the boundary.
- **0.3.2 — container opacity.** `Map`/`Set` become opaque and keep the stored
  comparator (`#{val cmp K -> K -> Ordering; val m [K, V]}` behind a
  transparent alias since 0.2.6); `map::show`/`map::equal` and
  `set::show`/`set::equal` become the only interface.  The breaking change
  moves out of 0.3.0, ships with a migration note, and puts the containers in
  the shape protocols dispatch over.  See `design/protocols.md` §1.2.
- **0.3.3 — Contracts (DbC).** `demands` (a pure `Bool` checked before the
  body), `ensures` (a pure `Bool` checked after the body, with the result
  bound) and `unwinds` (an abortive `Error` handler that returns the
  function's result). Desugared to `assert`/`try`: no new runtime, and the
  typing is the existing `assert`/`try` discipline plus a purity check on the
  contract blocks. A failed check raises `Error`, which `unwinds` may catch;
  without `unwinds` the check charges `Error` in the signature, as `assert`
  does. These are runtime checks, not proofs. `old`, `decreases`, `invariant`,
  `variant` and `modifies` are deliberately out of scope: they belong to
  mutation contracts, loops and a future verifier.
  Criterion: a function states a pre- and postcondition and recovers from a
  failed check with `unwinds`.
- **0.3.4 — protocols.** `design/protocols.md` proposes
  dictionaries: a constraint is an implicit dictionary parameter, the orphan
  rule is package-level, one implementation per `(protocol, type head)`, MVP
  members are `funct` and `val`, and only `Show`, `Eq`, `Ord` are native.
  The call spelling is still open.  `Ord` may supply a default dictionary to
  `Map`/`Set`, but the stored comparator stays for per-value orderings.
- **0.3.5 — refactorings.** The language server gains the code actions that
  write code rather than edit a name: extract a function from a selection,
  inline a `val`, move a declaration to another module, rename a module with
  its file and its imports.  They need a printer, and `src/Format.hs` prints
  nothing from a parsed value by design, so the route is a token splice: the
  token ranges of the moved subtree, the tokens of the new header and call, and
  the canonical layout applied to the result, which keeps literals and comments
  on their original spans.  Criterion: a selection becomes a function and the
  file still formats, checks and passes its tests.  `design/ux-0.2.9.6.md` §5
  records why it does not ship in `0.2.9.6`.
- **0.3.x — TUI and concurrency.** The `tui` package (ANSI rendering, the
  `Term` and `Input` effects, raw keys from a native builtin) and
  `concurrent`/`sync` (tasks, channels, mutexes, structured concurrency).
  They need Mörkö and are experimental; keeping them in 0.2 would put the VM
  behind another year of ecosystem work.
- **0.3.x — formal semantics; the runtime and GC; compact values.** The
  native backend is `0.6–0.7`, so this line builds what it cannot invent
  later: the small-step semantics of the current language, in prose, a
  standalone C runtime with its own heap and GC, and the compact value
  representation (unboxed scalars, flat arrays, typed record and enum
  layouts).  The semantics is the input to the `0.4.x` Lean prover.  Whether
  the TROLL VM adopts that runtime or stays on the GHC heap is still open; the
  interpreter remains the reference either way.  See
  `design/native-backend.md`, `design/heap-0.3.md` (the record layout, base
  draft) and `design/prover-0.4.md`.
- Design records written before 2026-12-06 (`design/stdlib-0.2.6.md`,
  `design/stdlib-0.2.7.md`, `design/stdlib-0.2.8.md`) still say `0.3.1` for
  the containers; the opaque declaration form moved to `0.3.0` with FFI and
  the container migration to `0.3.2`.
- **0.4.x — the Lean prover.** The metatheory of the **full language surface
  after `0.3.x`** is mechanized in Lean 4, extending `prover/marr`: the
  declarative typing, effect and row judgments (the declarative system only),
  the small-step semantics that `0.3.x` states in prose, opaque declarations
  and the FFI boundary, contracts, protocols, the concurrency effects,
  handlers and one-shot `resume`, `imm` and snapshots, and the full Appendix A
  (isolation, preservation, effect soundness, the consistency invariant, the
  operational lemmas, referential transparency).  The trusted base is
  `propext` only.  It is a proof development, not a user-facing verifier:
  `demands`/`ensures` stay the runtime checks of `0.3.3`.  A failed proof is a
  bug; if the semantics itself is wrong, it is a language change reported
  rather than patched.  The prover formalizes the row algebra that the `0.5`
  row solver implements.  Criterion: `lake build` checks the full Appendix A
  in CI and `#print axioms` shows only the declared axioms.  The line starts
  at `0.4.0`; the milestones are in `design/prover-0.4.md`.
- **0.5.0 — first-class patterns.** Patterns become runtime values: creatable
  anywhere, passable, storable in variables and data.  A pattern has the
  nominal type `${I; E; R}@ρ`: `I` is the input, `E` the environment it binds,
  `R` the extracted (`then`) type and `ρ` a pending row.  It is a nominal
  former with its own positions, written directly and never as a generic
  application; user declarations use the grouped `vars` below, not a general
  `Arg`.  There is no separate `View`
  type: the erased public interface is the ordinary function type
  `I -> ρ Maybe#[R]`, produced by a stdlib `view` function
  (`view : ${I; E; R}@ρ -> I -> ρ Maybe#[R]`), with `E` hidden in the
  pattern's closure, so no existentials are needed.  `R = Nothing` when there
  is no `then`.  `pattern_def` may appear at the top level; an anonymous
  pattern is the literal `${...}`.  The stages:
  1. named predicates: `pattern ... = ... end` as a value, with statically
     checked exhaustiveness and a mandatory syntactic catch-all alternative
     `| _` when exhaustiveness cannot be proven;
  2. an explicit environment `=> { ... }` as a strict projection; arity
     above two nests pairs; `E` defaults to the full pattern environment and
     `_` ignores it;
  3. `then`, and `view` as the erasure to `I -> ρ Maybe#[R]`; `R = Nothing`
     when there is no `then`;
  4. `<-`: match the named pattern, run its `then`, then match the left
     pattern against the result; the right side is a name or path, not a
     literal;
  5. dispatch over arrays of `I -> ρ Maybe#[R]`, with each pattern's private
     `E` hidden in the closure produced by `view`, so no existentials are
     needed;
  6. parsers and residual input built on `<-`.

  `TypeArg` gains the row fields that `Typ` already has, so it becomes `Typ`
  minus `forall`.  This is needed because the erased interface wraps `R` in
  `Maybe#[R]`, and `R` may carry a pending row (for example `then xs` where
  `xs : [Int]@Read`).  There is no general `Arg`: every declaration, including
  a pattern, has `vars: {types, effects, rows}`, and a nominal application
  supplies the same three groups (`T#[Int]{State | ρ}`).  Effect arguments are
  `EffCons`, row arguments `EffRow`; `TEnum` and `ECons` carry three groups.
  `forall` stays forbidden in `TypeArg`, so the predicative HRP rules are
  unchanged.

  The extension stays first-order: constructors are fully applied, type
  arguments are `forall`-free, aliases are non-recursive, rows are ACUI sets
  with `lacks`, the occurs check spans all sorts, and row inclusion is a
  separate constraint.  The row solver is a prerequisite for this release; the
  current exact-`Eq` matcher is sound but not principal.  Patterns may be
  polymorphic in types, effects and rows through the same `vars`; the surface
  is `[T] {E | r}`.
  The row algebra lands here: `welds` is the plain union of effect rows
  (total and idempotent, `unionEffRows`), `lacks` is the primitive negative
  constraint over effect identities, and `fuses` is deferred; it is not a
  keyword and remains an ordinary identifier.
- **0.6.0–0.7.0 — the native backend: BAMSE → C.** TROLL keeps executing
  BAMSE; this line adds the optimizing compiler and a C code generator behind
  it, linked with the standalone runtime from `0.3.x`.  `0.6.0` is the
  compiling MVP, `0.7.0` the optimizing pass and the performance target.  The
  interpreter remains the reference for tests, and `imm` is a `freeze(env)`
  primitive in the native runtime; the interpreter fallback belongs to TROLL,
  not to the standalone artifact.  Differential tests are mandatory.  The
  artifact is a native executable and a C-ABI library with no GHC runtime
  dependency.  See `design/native-backend.md`.

## Risks

- **The prover is research, not engineering.** It covers the full surface
  after `0.3.x`, including FFI, protocols and concurrency, so it is larger than
  a core calculus.  A failed proof is first a bug; if the semantics itself is
  wrong, the resolution is a language change.  Its duration is uncertain, and
  the chosen order makes it a gate for patterns and the native backend.
- **The runtime and GC are the real cost of the native backend.** A precise
  tracing collector, an explicit stack, one-shot continuations, laziness and
  `Integer`/`Scientific` are all new C code.  A conservative collector is
  cheaper, but it interacts badly with `imm`, finalizers and compaction.  The
  `0.6.0` estimate assumes the `0.3.x` prototype is usable first.
- **A C toolchain on the user's machine.** Mörkö can ship prebuilt binaries
  per platform, but source packages then need a C compiler; MSVC and MinGW
  differ on computed goto and inline assembly.  This is a packaging decision
  as much as a compiler one.
- **Concurrency** may turn out to be a research task: the scheduler, effects
  and `resume`. Keep it experimental and time-boxed.
- **HTTP/TLS**: without TLS, HTTP is limited; TLS is a separate decision and
  should not be pulled into 0.2.8.2 by default.
- **SDL and native artifacts**: packaging for Windows and Linux is work for
  Mörkö, which is why graphics comes after Mörkö in 0.3.1, not in 0.2.
- **Standard-library performance** on the interpreter: `0.2.8.5` measured the
  realistic workloads and removed the pathological cases, but the interpreter
  still allocates about 25 KB per step.  Constant memory for tail calls is the
  `0.2.8.6` trampoline; the rest needs TROLL and compact values.
- **The LSP on a full recheck** may miss the latency target; the interface
  cache is the mandatory fallback.
- **Guide size**: pages and examples are checked by tests, or the guide will
  be stale before it is published.
- **Contracts are runtime checks**, not proofs. The guide and the reference
  must say so, or `ensures` will read as a static guarantee and surprise
  users when `contracts: off` removes the check.
- **First-class patterns** need no general `Arg`, but they do need grouped
  `vars` and rows in `TypeArg`: the erased interface wraps `R` in
  `Maybe#[R]`, and `R` may carry a pending row.  The `TypeArg` change must not
  weaken the predicative HRP rules.  The other risk is the row solver: ACUI
  rows with `lacks` and effect labels that carry arguments need a principal
  solver, not the current exact-`Eq` matcher.  `E` is private and hidden by
  `view`, so the checker must not leak it into the erased type.
- **Row joining** is the sharpest known soundness edge: two distinct open
  rows cannot both survive a union.  The current rule keeps the rigid tail and
  leaves the flexible one to be solved, which fixes eta expansion but does not
  make the analysis principal.  A real solution is the ACUI row solver, which
  is also a prerequisite of the 0.5 patterns.  Until then, new code should not
  rely on a dropped tail being remembered.
- **Opacity and `show`/`==`** are decided for `Map`/`Set`: 0.2 keeps the
  transparent array, 0.3.2 makes the containers opaque and replaces structural
  `show`/`==` with `map::show`/`map::equal`.  The remaining risk is user code
  that printed or compared a `Map` in 0.2: it breaks at 0.3.2, so the 0.2
  reference should say that the transparency of D3 is temporary.
- **One person**: 0.2.9.9 is roughly 15–18 months. If it has to be faster,
  the first candidates to move to 0.3.x are 0.2.9.6 and the second half of
  0.2.9.5.  The `0.4.x` prover is an additional research task; it is the main
  reason the native backend moves to `0.6–0.7`.

## Exit criteria for the 0.2 line

- [x] P0 is closed (0.2.3.0) and re-checked in 0.2.9.9.
- [x] The syntax is frozen from 0.2.3.2; the conformance suite is green.
- [x] The future tokens `pattern`, `demands`, `ensures`, `unwinds`, `${` and
      `<-` are hard reserved at the freeze.
- [x] stdlib groups 1–6 and 7a are ready; 7b is ready or explicitly moved.
- [x] The guide and the reference manual are in English, with examples
      checked in CI.
- [x] `marr.av`, `ilyn` and the CLI are documented; there are no dead fields or
      flags.
- [x] LSP v1 works on a multi-file project.
- [x] TROLL runs the differential and conformance suites against the
      interpreter with the same output.
- [x] Mörkö builds a project from the registry; the stdlib installs as
      packages.
- [x] The 0.3.0 (FFI and opaque types) plan is fixed.

The `0.2.9.9` re-check is recorded in `docs/reference-manual/` and
`docs/limitations.md`: the P0 residual (a state-bearing record as an enum type
argument refused at run time) remains documented together with its
`ExamplesSpec`/`FreezeSpec` regressions.  Guide and manual examples are
checked by `GuideSpec` and `ReferenceManualSpec`.  TROLL and interpreter parity
is enforced by `Strict.strictRun`, `TrollSpec` (plain and
`MARRAN_CHECK_EVENTS=1`), and the accepted conformance programs in
`ConformanceSpec`.  Registry and package installation are covered by
`MorkoProjectSpec`, `MorkoIndexRepoSpec`, `MorkoPublishSpec` and
`StdlibPackagesSpec`.  The fixed `0.3.0` plan is in chapter 14 and in the
language-surface section above.
