# Reference manual coverage map for `0.2.9.9`

Final coverage record for the `0.2.9.9` RC.  The normative manual is
`docs/reference-manual.md` with the fifteen chapters under
`docs/reference-manual/`.  Every chapter carries the line
`Status: normative for release \`0.2.9.9\`.`.

The manual is implementation-bound: every `required` rule holds in the
`0.2.9.9` reference implementation, and known limitations are recorded as
limitations or current discipline rather than future promises.  The only
status labels are `required` and `recommended`; the language has no
`undefined` or implementation-defined behaviour.

## Status of the existing sources

| Source | Status in `0.2.9.9` | Relation to the manual |
|---|---|---|
| `docs/reference-manual.md` and `docs/reference-manual/01`–`15` | normative for `0.2.9.9` | the manual itself |
| `docs/syntax.md` | frozen at `0.2.3.2` | historical syntax reference; chapters 2–3 are normative for `0.2.9.9` |
| `docs/names.md` | frozen at `0.2.3.2` | historical name reference; chapter 4 is normative for `0.2.9.9` |
| `docs/errors.md` | reference for `0.2.9.9` | descriptive companion to chapter 11 |
| `docs/cli.md` | reference for `0.2.9.9` | descriptive companion to chapter 12 |
| `docs/av-profile.md` | reference for `0.2.9.9` | descriptive companion to chapter 13 |
| `docs/ilyn-schema.md` | reference for `0.2.9.9` | descriptive companion to chapter 13 |
| `docs/stdlib.md` | reference for `0.2.9.9` | descriptive companion to chapter 10 |
| `docs/morko.md` | reference for `0.2.9.9` | descriptive companion to chapters 12–13 |
| `docs/morko-formats.md` | contract for `0.2.9.9` | descriptive companion to chapter 13 |
| `docs/limitations.md` | reference for `0.2.9.9` | consolidated limitations and deprecation status |
| `docs/patterns.md` | design for `0.5` | future surface, not part of `0.2.9.9` |
| `docs/guide/01`–`18` | tutorial | examples checked by `GuideSpec`; the manual wins on disagreement |
| `design/*.md` | design records | rationale, not specification |
| `test/conformance/manifest.tsv` | executable rules | 30 `SYN-001`–`SYN-030` syntax rules |
| `app/marr/reference/` | checked examples | complete examples with sidecars, checked by `ReferenceManualSpec` |

The descriptive pages were brought to the `0.2.9.9` label and the stale
`compilerVersion: "0.2.8.3"` examples were updated to `"0.2.9.9"`.  The
standard-library packages remain at version `0.2.9.5`; the manual states that
snapshot explicitly.

## Chapter coverage

| Chapter | Status | Sources and checks | Recorded limits |
|---|---|---|---|
| 1. Scope and conformance | written, normative | `reference-manual/01-scope.md`, conformance manifest, CI | conformance suite covers 30 syntax rules only |
| 2. Lexical structure | written, normative | `syntax.md`, `names.md`, lexer, `SYN-*` | character literals do not exist and are not planned; reserved tokens have no production |
| 3. Grammar | written, normative | `syntax.md`, parser, `SYN-*`, example `03-grammar` | accepted surface rules recorded as current grammar |
| 4. Names, bindings and modules | written, normative | `names.md`, `syntax.md`, loader/scope, example `04-names` | `val`/`var`/`imm` and module rules consolidated in chapter 4 |
| 5. Types | written, normative | `syntax.md`, `ilyn-schema.md`, `av-profile.md`, types/infer, example `05-types` | all non-native types transparent; non-principal row matcher is a temporary limitation |
| 6. Expressions and patterns | written, normative | `syntax.md`, guide, parser, exhaustiveness checker | future `0.5` patterns remain out of scope |
| 7. Declarations | written, normative | `syntax.md`, guide, parser | duplicate declarations and namespaces stated explicitly |
| 8. Effects and handlers | written, normative | `syntax.md`, guide, stdlib, infer, example `08-effects` | checker-added marker effects cannot be handled (`E0016`) |
| 9. Evaluation dynamics | written, normative | interpreter, TROLL, BAMSE, tests, example `09-evaluation` | formal small-step semantics deferred to `0.3.x`; residual runtime refusals in `docs/limitations.md` |
| 10. Standard library | written, normative | `stdlib.md`, package sources, example `10-stdlib` | provisional names listed in chapter 10; all other names stable |
| 11. Diagnostics | written, normative | `errors.md`, `cli.md`, tests, example `11-diagnostics` | uncoded elaborator errors stated explicitly |
| 12. Configuration and CLI | written, normative | `cli.md`, `av-profile.md`, `morko.md` | package tool commands scoped with Mörkö |
| 13. Artifacts and formats | written, normative | `av-profile.md`, `ilyn-schema.md`, BAMSE schema, `morko-formats.md` | format versions and compatibility stated in chapter 14 |
| 14. Compatibility and versioning | written, normative | `ROADMAP.md`, chapter 14, `docs/limitations.md` | fixed `0.3.0` plan is scheduled work, not a `0.2.9.9` feature |
| 15. Index | written, normative | diagnostic, syntax and term indexes | hand-maintained; chapter sources are the reference |

## Settled decisions recorded in the manual

- Chapter 1: only `required` and `recommended` status labels; no `undefined`
  or implementation-defined behaviour; the manual is implementation-bound.
- Chapter 2: `<-`, `${`, `pattern`, `demands`, `ensures` and `unwinds` are
  reserved with no production; `|->` and `<-|` are implemented split-arrow
  pattern syntax; character literals do not exist and are not planned.
- Chapter 5: all types except native types are transparent; native types are
  `Int`, `Float`, `Boolean`, `String`, `Bytes`, `()` and the other built-in
  types; the exact-label row matcher is sound but not principal.
- Chapters 5–6/11: `with`/binder discipline and exact exhaustiveness checking
  are stated as the `0.2.9.9` rules.
- Chapters 8–9: `Var`, `Read`, `Rebind` and `Cell` are checker-added marker
  effects and cannot be handled (`E0016`); `var` creates a delayed cell,
  assignment does not read the target, and path assignment reads traversed
  fields; `let` is non-recursive except for a single annotated name; `imm`
  copies and freezes the reachable graph and rejects a function that applies a
  constructor with a `var` field.
- Chapter 9: call-by-need with guaranteed sharing; effect order follows
  evaluation and demand order as implemented; `force` and `whnf` are ordinary
  native `Memory` functions; `var` events and `imm` snapshots are normative.
- Chapter 10: the complete interface of the eight packages is normative; the
  provisional table lists names that may change in `0.3`, and every other
  name is stable with no breaking change planned for `0.3`.
- Chapter 13: the manual includes BAMSE artifacts, package formats and other
  details; BAMSE archive `formatVersion = 2`, `marr.bamse` index
  `formatVersion = 1`, `ilyn` writer emits `2` and reads `1` and `2`, and
  `morko.lock` reads `1`/`2` and writes `2`.  The compiler does not read
  `ilyn` back as a cache or recheck modules incrementally, and `GLOB` is
  always empty because there is no top-level `var` declaration.
- Chapter 14: deprecation policy A (changes in minor releases before `1.0`;
  deprecation documented and warned for at least one minor release before
  removal) and support window A (`0.2.9.x` bug/security fixes only; `0.2`
  closes after `0.2.9.9`; `0.3` ships changelog and migration notes).
- TROLL/interpreter alignment: assignment failures are `rtError`; deferred
  block calls and delayed handlers freeze captures without counting
  `EvSnapRead`; `CASEFIELD` bit 1 is the `read` flag and logs `EvRead` for a
  touched `var` field; `val name = lambda` capturing mutable bindings is
  deferred in `BamseGen`.

- Snapshots of enumerations: `imm` refuses to freeze any enum whose content
  contains mutable state (own `var` field, field type or type argument
  reaching one, nested unfreezable enum, abstract type argument).  Enums with
  only freezable `val`/`imm` fields keep their static type and snapshot
  normally.  Static refusal is `E0001`; runtime copy refusal is `E0020`.

## Remaining limitations and deferred work

These are documented in `docs/limitations.md` and in the relevant chapters:

- Row unification is sound but not principal; arbitrary ACUI row equations
  are reported as `E0018`, not solved.
- P0 residual: a state-bearing record used as an enum type argument has no
  effect row of its own.  Snapshots of an enumeration whose content contains
  mutable state are forbidden: the visible case is `E0001`, hidden values are
  refused at run time (`E0020`), and writes through an indirectly reached
  frozen record are refused at run time by `rebindPath`.
- A snapshot cannot capture `resume`, and a continuation resumed after its
  handler returned is a run-time `E0020`; the checker rejects the statically
  visible cases.
- Negative numeric literals are not in the `0.2.9.9` surface; `neg` is the
  spelling until `0.3.x`.
- User types are transparent; `Map`/`Set` become opaque in `0.3.2`.
- Reserved future spellings and first-class patterns are not implemented.
- The formal small-step semantics is deferred to `0.3.x`.
- The conformance suite covers syntax rules `SYN-001`–`SYN-030`; static
  semantics, dynamics and the standard library are checked by the test suite.
- There is no interface cache or incremental rebuild: every command checks
  the sources it is given and rewrites interfaces; a missing or stale BAMSE
  index is not rebuilt by scanning unit files.
- `GLOB` is empty and `LOADGLOBAL`/`STOREGLOBAL` are never emitted; TROLL has
  no execution case for them.
- Standard-library provisional names are listed in chapter 10; all other
  names are stable, though a change to a stable name in `0.3` still carries a
  migration note.
- Complete manual examples cover chapters 3, 4, 5, 8, 9, 10 and 11; the
  remaining chapters contain illustrative fragments and normative prose.

## Verification

- `test/ReferenceManualSpec.hs` checks the status line of all fifteen
  chapters, checks each complete example in `app/marr/reference/` verbatim
  against its chapter's `marr` fence, and runs it through the differential
  harness against its `.out` or `.err` sidecar.
- `test/GuideSpec.hs` checks the guide examples with their sidecars.
- `test/Strict.hs` differential-runs every strict program through TROLL and
  the interpreter; `test/TrollSpec.hs` runs every differential case plain and
  with `MARRAN_CHECK_EVENTS=1`; `test/ConformanceSpec.hs` differential-runs
  accepted conformance programs through both engines.
- `mkdocs build --strict` validates the manual navigation and links.
- `marran-exe fmt --check app packages` validates the canonical layout,
  including the reference examples.
