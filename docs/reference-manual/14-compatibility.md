# 14. Compatibility and versioning

Status: normative for release `0.3.0`.

This chapter states what a release may change, how deprecations work, the
difference between a language change and a library change, and the support
window for the `0.2` line.

## 14.1. Releases and the freeze

The compiler version is a four-number PVP version `0.2.x.y`; the release tag is
`v0.2.x.y`.  Before `1.0`, patch numbers are milestones within a theme rather
than strict PVP patch increments; strict PVP patch semantics begin after
`1.0`.

The language surface is frozen from `0.2.3.2` until `0.3.0`: after `0.2.3.2`,
releases change errors and semantics, not the surface of the language.  New
declaration forms, keywords and forms that change what existing forms mean
are deferred to `0.3.0` or later.  The reserved tokens `pattern`, `demands`,
`ensures`, `unwinds`, `${` and `<-` stay reserved and have no production in
the `0.2` line.

A patch release within the `0.2` line does not change syntax, static semantics,
the meaning of a well-typed program, or the value it evaluates to, except to
fix a defect.  The `0.3.0` reference manual describes the language and the
artifacts of this release; the formal small-step semantics is deferred to
`0.3.x`.

## 14.2. Language changes and library changes

A **language change** is a change to syntax, typing, effect and row
semantics, evaluation, diagnostics semantics, or the built-in effects and
types.  A **library change** is a change to a native module or a `std.*`
module: adding, removing, renaming or retyping a name, or changing its failure
behaviour.  The split matters because a library change is a source change in a
program that uses the name, while a language change can affect every program.

The compiler version, the `ilyn` `formatVersion`, the BAMSE `formatVersion`,
the BAMSE index `formatVersion` and `builtinVersion`, and the `morko.lock`
`formatVersion` are independent numbers.  A mismatch in an interface or
archive version is a stale or unsupported artifact (`E0023` or `E0024`), not a
language change.  The Av grammar version is `0.2`; a construct from `0.3` is
not accepted.

## 14.3. Deprecation policy

Before `1.0`, language and library changes land in minor releases, not patch
releases.

A name or behaviour to be removed is first documented as deprecated and, when
warnings are enabled, emits a warning for at least one minor release before
removal.  Deprecation warnings are opt-in in the same way as the unused-name
warnings of [chapter 12](12-cli.md) §12.5: they print `warning: ...` to
standard error, carry no diagnostic code, and never change standard output,
exit codes or the result of a command.  Removing a name without the documented
deprecation window is not permitted in the `0.2` line.

Deprecation is a statement about a name, not about its meaning: a deprecated
name keeps its type, effects and behaviour until it is removed.

## 14.4. Support window

`0.2.9.x` receives only bug fixes and security fixes.  The `0.2` line closes
after `0.2.9.9` and is no longer supported after that release.

`0.3` does not promise source compatibility with `0.2`.  `0.3.0` ships the
FFI and opaque-type surface, `using` and the `rec`/signed-literal changes with
migration notes for every breaking change.  `0.3.0.2` makes imports
qualified-only by default, removes the `#` import selector and the native
operation prefixes, and replaces the package path prefix with `@package`, with
dedicated migration diagnostics for the old spellings.  `0.3.0.3` adds
`module val` constants and replaces the nullary standard-library constants
(`Bytes.empty`, `Math.pi`, `Math.e`, `Format.empty`, `Path.separator`,
`Http.default_limits`) with top-level values; calling an old `name ()` spelling
is rejected with a diagnostic pointing to the constant.  `0.3.0.4` is a breaking
library change with no deprecated aliases: sequence lengths use `length`
(`Arrays::length`, `Strings::length`, `Bytes::length`; `array::length`), the
collection length is `size`, `alen`/`slen` and `array.len` are removed,
`Numbers::ieq`/`ineq`/`feq`/`fneq` and `Strings::seq`/`sneq` are replaced by
`Conv::==`/`!=`, `Numbers::fneg`/`fabs`/`fmax`/`fmin` become
`neg.`/`abs.`/`max.`/`min.`, and `Booleans::and`/`or` are eager while `&&`/`||`
stay short-circuiting.  A module that imports two natives exporting `length`
unqualified must alias one with `as`.  The BAMSE `builtinVersion` becomes 2,
so an index or unit built for the old native table is rejected as stale.
`0.3.0.5` is a tooling patch: `morko index check --build` compiles only entries
whose compiler range admits the running compiler, so historical entries stay
in one index.  `0.3.0.6` adds the collection constructors (`init`/`make` in
`array`, `list` and `iter`), array comprehensions with one or more generators
and per-generator guards, finite range literals and the native
`Arrays::range`/`Arrays::range.` functions, and shallow array spread; the
BAMSE `builtinVersion` becomes 3, so an index or unit built for the older
native table is rejected as stale, and the eight standard-library packages
move to `0.3.0.6` with compiler range `>=0.3.0.6 <0.4.0`.  `0.3.0.7` adds
structured hover and declaration documentation comments: documentation is
attached to declarations, enumeration cases, effect operations, record fields
and module headers, stored in the `ilyn` interface as format version 4
(versions 1–3 are still read as having no documentation), and excluded from
`publicHash`; `morko doc`, `morko docs` and the registry site consume the same
structure.  `0.3.0.8` adds record patterns in `match … to` clauses, with
partial and exact field selection, nested field patterns and mutable binders
for `var` record and enumeration fields, and qualified names in backticked
infix positions (`M::op`, `p::M::op`).  The BAMSE `formatVersion` becomes 4
because `PAT ` gains the record kind and `FIELDGET` gains the `.box` flag, so
an archive or index built for an earlier compiler is stale;
`builtinVersion` stays 3, and the `ilyn`, `morko.lock` and documentation
format versions are unchanged.  `0.3.0.9` is the release candidate: hover
signatures are formatted with explicit line breaks, the VS Code extension
expands clickable type aliases in place, documentation is versioned by
`0.x.y` line, and the standard library gains `time` validators and parsers
plus small container, string, file, format and random helpers.  The artifact
format versions stay unchanged; `compilerVersion` is `0.3.0.9`, and the eight
standard-library packages move to `0.3.0.9` with compiler range
`>=0.3.0.9 <0.4.0` and exact `=0.3.0.9` dependency pins.  In particular, the
transparent `Map` and `Set` representation of `0.2` is temporary: `0.3.2`
makes the containers opaque and makes `map::show`/`map::equal` and
`set::show`/`set::equal` the only interface, with a migration note for code
that printed or compared a container structurally.

## 14.5. The fixed `0.3.0` plan

The language work after `0.2.9.9` is fixed as follows.

- **`0.3.0` — FFI and the opaque declaration form.**  The C ABI, `libffi`,
  dynamic loading, the declaration-level trust boundary (`foreign effect` is
  the trust marker), the `marr.av` allowlist and manifest, and the C scalar
  conversions in the native module `FFI`.  The native effect handler is the
  extension mechanism.  Opaque types land in the same release, because an FFI
  handle must be opaque from the first release that exposes one: `opaque type`
  hides a representation outside its module, foreign handles have no Mårran
  representation and print `<handle lib::type #n>`, `==` compares handle
  identity, and `using name = acquire in body` defines the lifetime.  `Map`/`Set`
  stay transparent here, so FFI does not carry a breaking container change.
  `val rec`/`let rec` replace the `0.2` rule where a type annotation marked a
  binding recursive, with a one-release migration diagnostic for an annotated
  self-mention without `rec`; negative numeric literals (`-1`, `-3.5`,
  `-0x10`) are signed literals while `- 1` remains partial application.
- **`0.3.0.1` — the command is `marran`.**  The executable was `marran-exe`
  in the `0.2` line only because the build tool names a component
  `<package>-exe` by default; the program itself is `marran`.  The rename
  lands in `0.3.0.1`, and `marran-exe` is not kept as an alias.
- **`0.3.0.2` — imports and packages.**  Imports are qualified-only by
  default, with additive selective lists and the sole wildcard `[_]`;
  module and package aliases, `@package` imports, three-segment `p::m::d`
  names and on-demand package loading are added.  The `#` import selector,
  the package path prefix and the native `bytes_`, `file_`, `net_`,
  `process_` and `time_` prefixes are removed with migration diagnostics, and
  `Mutation`, `Io` and `Main` are built-in row aliases.
- **`0.3.0.3` — top-level constants and provisional standard library.**
  `module val` declares monomorphic, pure, first-order constants initialized
  before `main` and stored as immutable `GLOB` cells.  `val` is the default
  field qualifier, record literals accept field shorthand, and export lists
  accept qualified re-export groups.  The constants `Bytes.empty`, `Math.pi`,
  `Math.e`, `Format.empty`, `Path.separator` and `Http.default_limits` replace
  their nullary functions, `net.Socket`, `net.Listener` and `format.Builder`
  become opaque, and `net`, `http`, `format`, `path`, `bytes` and `math`
  become stable for the rest of `0.3`.
- **`0.3.0.4` — stabilization and native naming.**  The native modules and
  standard library use `length` for ordered sequences and `size` for
  collections, remove the equality specialisations and the old float names,
  make `and`/`or` eager, and specialise `Conv::==`/`!=` on `Int` to the
  existing `IEQ`/`INEQ` opcodes.  The change is a library change with a
  migration note and no deprecated aliases.
- **`0.3.0.6` — collection constructors and literals.**  `array`, `list` and
  `iter` gain `init` and `make`; array comprehensions accept one or more
  generators `[ expr | p1 in s1 [if g1] | ... ]` with nested left-to-right
  evaluation and per-generator guards; range literals `[start, step; bound]`
  and native `Arrays::range`/`Arrays::range.` build finite inclusive arrays
  with catchable `Error` checks; and array literals accept shallow spread
  `...expr`.  Infinite arrays and record spread remain out of scope.
- **`0.3.0.9` — release candidate.**  Adds formatted hover signatures with
  interactive VS Code alias expansion, versioned documentation, `time`
  validators and strict ISO 8601/RFC 3339 parsers, and small standard-library
  additions (`bytes::ends_with`, `is_empty`, `list::find_index`/`index_of`,
  `file::copy`, `format::fixed`, O(n log n) `random::shuffle`).  The eight
  standard-library packages move to `0.3.0.9` with compiler range
  `>=0.3.0.9 <0.4.0`; no artifact format version changes.
- **`0.3.1` — graphics on FFI.**  The `graphics` package through SDL2, the test
  of FFI on a real task, and the first package with a native artifact that Mörkö
  distributes.
- **`0.3.2` — container opacity.**  `Map`/`Set` become opaque and keep the
  stored comparator; `map::show`/`map::equal` and `set::show`/`set::equal`
  become the only interface.  The breaking change ships with a migration note.
- **`0.3.3` — contracts (DbC).**  `demands` (a pure `Bool` checked before the
  body), `ensures` (a pure `Bool` checked after the body, with the result
  bound) and `unwinds` (an abortive `Error` handler that returns the
  function's result), desugared to `assert`/`try` with the existing typing
  plus a purity check on the contract blocks.  These are runtime checks, not
  proofs; `old`, `decreases`, `invariant`, `variant` and `modifies` are out of
  scope.
- **`0.3.4` — protocols.**  Dictionaries with a package-level orphan rule, one
  implementation per `(protocol, type head)`, MVP members `funct` and `val`,
  and only `Show`, `Eq` and `Ord` native.  The call spelling is still open;
  `Ord` may supply a default dictionary to `Map`/`Set`, but the stored
  comparator stays.
- **`0.3.5` — refactorings.**  The language server gains code actions that
  write code: extract a function, inline a `val`, move a declaration, rename a
  module with its file and imports, implemented as token splices followed by
  the canonical layout.
- **`0.3.x` — TUI and concurrency.**  The `tui` package (ANSI rendering, the
  `Term` and `Input` effects, raw keys from a native builtin) and
  `concurrent`/`sync` (tasks, channels, mutexes, structured concurrency).
- **`0.3.x` — formal semantics, runtime and GC.**  The small-step semantics of
  the current language in prose, a standalone C runtime with its own heap and
  GC, and the compact value representation.  Whether TROLL adopts that runtime
  or stays on the GHC heap is open; the interpreter remains the reference
  either way.
- **`0.4.x` — the Lean prover.**  The metatheory of the full language surface
  after `0.3.x` is mechanized in Lean 4.

Negative numeric literals are signed literals: `-1`, `-3.5` and `-0x10` have
the sign in the token and no space after the minus; `- 1` is the ordinary `-`
operator partially applied.

## 14.6. Compatibility of artifacts

The interface and archive formats state their supported versions:

- `ilyn` `formatVersion` 1–4 are read; 4 is written; any other version is
  refused (`E0023`).  Versions 1–3 have no documentation fields and read as
  having no documentation.  The compiler writes interfaces but does not read
  them back as a cache, so a stale interface does not skip checking.
- BAMSE `formatVersion` 4 is the archive format; any other version is refused
  (`E0024`).
- `marr.bamse` index `formatVersion` 1 and `builtinVersion` 3 are the index
  format; a mismatch is `E0024`.  `builtinVersion` 1 names the table before
  `0.3.0.4`, 2 names the table of `0.3.0.4`–`0.3.0.5`, and 3 names the table
  of `0.3.0.6` with the range natives.
- `morko.lock` versions 1 and 2 are read; 2 is written.
- `compilerVersion` records the compiler that wrote an artifact.  A mismatch
  makes the artifact stale for a consumer that checks it (BAMSE checks it and
  reports `E0024`); it is not a compatibility promise across compiler
  releases.

## 14.7. Conformance

An implementation of this chapter must follow the deprecation window and
support window stated here, report the version numbers it writes and accepts
in the formats of [chapter 13](13-artifacts.md), and reject unsupported format
versions with the specified diagnostic codes.  The `0.3.0` plan is a
statement of the scheduled work; later milestones are not provided by
`0.3.0`.  A consolidated list of the known limitations and current deprecation
status of the release is in
[Known limitations and deprecations](../limitations.md).
