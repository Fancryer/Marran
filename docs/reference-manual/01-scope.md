# 1. Scope and conformance

Status: normative for release `0.3.0`.

This manual specifies the Mårran language and the parts of its toolchain that
are part of the language boundary: the source syntax, static and dynamic
semantics, the standard-library interface, diagnostics, configuration, the
command line, and the artifact and package formats.  It describes release
`0.3.0` of the reference implementation.

## 1.1. Normative status

The manual is normative once complete.  Where it and the user guide under
`docs/guide/` disagree, the manual wins.  The design records under `design/`
explain why a rule exists, and the existing reference notes under `docs/`
describe the same surface from another angle; neither is a substitute for this
manual, although this manual may refer to them for examples or historical
detail.

Every rule in this manual is one of two kinds:

| Label | Meaning |
|---|---|
| **required** | A conforming implementation must satisfy the rule.  A program that obeys the rule has the described meaning. |
| **recommended** | An optimization or other detail that does not change the meaning of a program. |

There are no `undefined` or implementation-defined behaviours in Mårran.
Where the `0.3.0` implementation has a known limitation, the limitation is
stated as the discipline the implementation enforces in this release; it is not
left as a permitted arbitrary choice.

## 1.2. Releases covered

This manual describes the `0.3.0` line of the language and its reference
implementation.  The `0.3.0` surface adds `opaque type`, `foreign` effects and
types, `using`, C scalar types with the `FFI` conversions, `val rec`/`let rec`
and signed numeric literals to the language described by the `0.2` line.
`0.3.0.1` names the command `marran`, `0.3.0.2` makes imports
qualified-only by default, adds module and package aliases, `@package` imports
and three-segment `p::m::d` names, removes `#` import selectors and the native
operation prefixes, and makes `Mutation`, `Io` and `Main` built-in row aliases,
`0.3.0.3` adds `module val` constants, record shorthand, omitted `val`
field qualifiers and qualified export groups, and stabilizes the provisional
`net`, `http`, `format`, `path`, `bytes` and `math` modules, and `0.3.0.4`
cleans up the native and standard-library names with a migration note.
Later `0.3.x` milestones (graphics, contracts, protocols and the rest of the
plan of [chapter 14](14-compatibility.md) §14.5) are outside this manual.  In particular `pattern`, `demands`, `ensures`, `unwinds`,
`${` and `<-` remain reserved tokens without a production.

The differences between `0.2.9.9` and `0.3.0`, the deprecation rules, and the
support window are specified in [chapter 14](14-compatibility.md).

## 1.3. What a conforming implementation does

A conforming implementation accepts every program that satisfies this manual's
lexical, grammatical, typing and effect rules, and rejects every program that
violates a required static rule with a diagnostic.  For a well-typed program
it produces the observable behaviour this manual defines: the value, standard
output, standard error, exit status and diagnostics.

The standard library and the built-in effects are part of the language
definition; [chapter 10](10-standard-library.md) specifies the module
interface.  The configuration file `marr.av`, the compiler command line, the
`ilyn` interface artifacts, the BAMSE bytecode archives and the package
formats are specified in chapters [12](12-cli.md) and [13](13-artifacts.md).

An implementation may choose any evaluation strategy that preserves the
observable behaviour required by [chapter 9](09-evaluation.md).  The reference
implementation executes a compiled program through TROLL and falls back to the
interpreter for declarations outside the compiled subset; the two engines have
the same observable behaviour.

## 1.4. Conformance suite

The repository's executable conformance suite currently covers syntax only:
30 rules, `SYN-001` through `SYN-030`, in `test/conformance/manifest.tsv` and
`test/ConformanceSpec.hs`.  It does not yet cover static semantics, evaluation
dynamics or the standard library.  The manual does not imply that those areas
are covered by the syntax suite; its rules are checked by the test suite and by
the reference implementation.

## 1.5. Diagnostics and code space

Diagnostic codes `E0001` through `E0024` identify front-end, configuration,
interface and runtime conditions as listed in
[chapter 11](11-diagnostics.md).  A diagnostic code is part of the diagnostic
interface.  Warnings carry no code and do not affect success or failure.
Future or unsupported profile versions and unknown artifact fields are rejected
with the documented diagnostic rather than accepted silently.

## 1.6. How the chapters relate

- Chapters [2](02-lexical.md) and [3](03-grammar.md) define the accepted
  source text.
- Chapter [4](04-names.md) defines names, bindings, modules and imports.
- Chapter [5](05-types.md) defines the type and effect-row system.
- Chapter [6](06-expressions.md) defines expression and pattern semantics,
  including the exhaustive-match rule.
- Chapter [7](07-declarations.md) defines top-level declarations.
- Chapter [8](08-effects.md) defines effects and handlers.
- Chapter [9](09-evaluation.md) defines evaluation order, sharing, mutation
  events and snapshots.
- Chapter [10](10-standard-library.md) defines the standard-library interface.
- Chapter [11](11-diagnostics.md) defines the rendering and meaning of
  diagnostics.
- Chapter [12](12-cli.md) defines the command line and `marr.av`.
- Chapter [13](13-artifacts.md) defines `ilyn`, BAMSE, packages and registry
  files.
- Chapter [14](14-compatibility.md) defines compatibility, deprecation and
  versioning.
- Chapter [15](15-index.md) is the index.
