# Roadmap: the 0.3 line

State as of 2 January 2027.  Horizon: `0.3.0` to `0.3.5`, then the
unnumbered `0.3.x` themes and the lines that follow.  The 0.2 line is complete
and archived in [`design/roadmap-0.2.md`](design/roadmap-0.2.md); this file
records the 0.3 themes, ordering, settled scope and exit criteria.  Settled
decisions for the `0.3.0.x` series are in
[`design/release-0.3.0.md`](design/release-0.3.0.md); the fine-grained
implementation checklists are in [`design/0.3.0-plan.md`](design/0.3.0-plan.md),
[`design/0.3.0.1-plan.md`](design/0.3.0.1-plan.md),
[`design/0.3.0.2-plan.md`](design/0.3.0.2-plan.md),
[`design/0.3.0.4-plan.md`](design/0.3.0.4-plan.md),
[`design/0.3.0.7-plan.md`](design/0.3.0.7-plan.md) and
[`design/0.3.0.8-plan.md`](design/0.3.0.8-plan.md).

## Release overview

![The 0.3 release roadmap: 0.3.0 to 0.3.5 and the themes after them](docs/roadmap.svg)

| Release | Theme | Scope | Criterion |
|---|---|---|---|
| `0.3.0` | FFI and opaque types | `foreign` effects and types, `opaque type`, `using`, C scalars and `FFI` conversions, libffi runtime, allowlist and manifest, pure callbacks, strict `close` resolution; `rec` and signed literals; formatter, LSP, extension grammar and documentation | released 2026-12-24 |
| `0.3.0.1` | The command `marran` | executable component `marran`, tools, documentation, release assets, smoke job and VS Code extension; `marran-exe` is not kept as an alias | callers use `marran` |
| `0.3.0.2` | Imports and packages | qualified-only imports, `[_]`, `@p`, `p::m::d`, `@native` as a scope marker and on-demand loading; `@package` imports, the `ImportDir` slash fix and removal of `#`; built-in row aliases `Mutation`, `Io` and `Main`; migration diagnostics and parser/resolver/formatter/LSP/examples/stdlib/guide updates; `README.md` refresh from the 0.2 line | old import spellings migrate with diagnostics |
| `0.3.0.3` | Top-level constants and provisional stdlib | `module val` constants and `GLOB` initialization; omitted `val` field qualifiers in records and enums; record literal shorthand and qualified export groups; `Bytes.empty`, `Math.pi`, `Math.e`, `Format.empty`, `Path.separator`, `Http.default_limits`; `Random.random_int`; opaque `net.Socket`/`Listener` and `format.Builder`; `net`, `http`, `format`, `path`, `bytes` and `math` become stable for the rest of 0.3 | no provisional changes left in those modules |
| `0.3.0.4` | Stabilization and documentation | documentation-site audit: remove or merge pages that repeat each other almost verbatim and clarify guide/reference boundaries; a Release notes page generated from `CHANGELOG.md`; native module and standard-library name cleanup (`length` for sequences, `size` for collections, `neg.`/`abs.`/`min.`/`max.`, eager `and`/`or`, removal of the equality specializations in favour of `Conv::==`/`!=`); optional migration leftovers, removal of old spellings after the warning window, deprecation notes | documentation pages have distinct roles and no near-duplicate pages; the site has a Release notes page; native names migrated; released 2026-12-28 |
| `0.3.0.5` | `morko` index-check patch | `morko index check --build` compiles only entries whose `marr` range admits the checking compiler; historical entries stay in the index and are still checked for pages, tarballs and manifests; the index workflow moves to the new compiler | the index accepts historical and `0.3.0.4` package entries and compiles the compatible ones; released 2026-12-28 |
| `0.3.0.6` | Collection constructors and literals | `array`/`list`/`iter` `init` and `make` constructors; array comprehension `[ expr | pattern1 in arr1 [if pred1] | ... ]`; finite range literal `[start, step; bound]` for `Int` and `Float` with native `Arrays::range`/`Arrays::range.`; array spread `...expr` in array literals; no infinite arrays and no record spread (`design/collection-literals-0.3.0.6.md`) | constructors, comprehension, range literal and array spread work in the interpreter and TROLL/BAMSE; no infinite array or record spread; released 2026-12-30 |
| `0.3.0.7` | Hover and documentation comments | structured hover for native and declared functions, effects, row aliases and types, plus control-flow/clause targets (`if`/`else`, `match`/`handle`, patterns, `=>`, `to`, handler operation/arguments): canonically formatted signature code block tagged `marr`, `Defined in ...`, full description, optional native `Examples` with code/text blocks, and optional clickable `Source` (`design/hover.md`); documentation comments attached to declarations, cases, operations, record fields and module headers, carried in the `ilyn` interface (version 4) and shown in hover (`design/doc-comments.md`); `morko doc` and the registry site consume the same structure; CI Stack caches keyed by toolchain so precompiled dependencies are reused on Linux, macOS and Windows | hover shows the structured sections and docs for declarations, constructors, operations, natives and builtins; doc comments survive interfaces and re-exports; `morko doc` and site rendering work; control-flow/clause hover ranges and types work; a second unchanged CI/release run reuses precompiled packages on every platform; released 2027-01-01 |
| `0.3.0.8` | Record patterns and infix names | record patterns in `match … to` clauses: field destructuring with nested patterns, matching/typing, exhaustiveness, interpreter and TROLL/BAMSE support, hover and documentation; qualified names as backticked infix names (`M::op`, `p::M::op`) (`design/0.3.0.8-plan.md`) | record patterns work in `match` clauses across all engines and examples; qualified infix names parse, format and resolve; exact grammar and semantics settled before implementation; released 2027-01-01 |
| `0.3.0.9` | Release candidate, versioned documentation and stdlib refresh | the release candidate for the `0.3.0` theme; documentation versioning is introduced with it; hover signatures are formatted into lines with explicit breaks instead of relying on editor soft-wrap (in the language server's structured hover data, shared by LSP, `morko doc` and the registry site), and VS Code expands one clickable type alias at a time in hover with theme-coloured HTML; small standard-library improvements and additions land before `0.3.1` graphics, starting with public validators and string parsers for `time` (`design/release-0.3.0.md` §3.10) | documentation versions follow `0.x.y` lines; the RC ships with them; hover signatures break cleanly without soft-wrap and VS Code aliases expand one level on click; the settled stdlib additions are documented and tested; released 2027-01-02 |
| `0.3.1` | Graphics on FFI | the `graphics` package through SDL2; `morko.av` native tables, target support and native artifacts in package tarballs | first native-artifact package; supported targets resolve; a simple desktop game on `graphics` builds and runs on supported platforms (game chosen later) |
| `0.3.1.1` | Tuutikki toolchain manager | compiler toolchain listing/installation/selection and project compiler pin; compiler-aware package re-resolution and editor integration (`design/tuutikki.md`) | Tuutikki installs and selects compiler toolchains; a project pin switches compilers and Mörkö re-resolves packages for the selected compiler |
| `0.3.2` | Opaque containers | `Map` and `Set` hide their representation; `map::show`/`map::equal` and `set::show`/`set::equal` are the only interface | containers cannot be forged or depended on structurally |
| `0.3.2.1` | Exact rational Float | finite `Float` values keep exact rational division (`(a /. b) *. b == a` for finite non-zero `b`) and exact equality; printing and JSON emit at most 15 significant digits with half-away-from-zero rounding and exponent notation for very small or large values; division special values are handled explicitly with the sign of a finite divisor; `math` stays approximate for now | `1.0 /. 3.0` is an exact rational, `(1.0 /. 3.0) *. 3.0 == 1.0`, special values follow the explicit table, and both engines agree; scheduled after `0.3.2` and before `0.3.3` |
| `0.3.3` | Contracts (DbC) | `demands`, `ensures`, `unwinds`, pure Boolean clauses, `contracts` configuration; runtime checks, not proofs | a function states and recovers from a failed check |
| `0.3.4` | Protocols | `proto`/`impl`, constraints and dictionaries, `Show`/`Eq`/`Ord`, coherence and package-level orphan rule, `#` member calls and native `show`/`==`/`!=` migration | MVP members and instances |
| `0.3.5` | Refactorings | LSP code actions that write code: extract a function, inline a `val`, move a declaration, rename a module with its file and imports, through token splices | a selection becomes a function and still formats, checks and passes tests |
| `0.3.x` | TUI, concurrency, semantics, runtime | TUI and concurrency packages; formal small-step semantics in prose; standalone C runtime and GC; compact values; `regex`, `time` and `process` keep their provisional surfaces until their themes | unnumbered until a theme is ready; a number is assigned when scoped |

The order after `0.3.5` is `0.4.x` (Lean prover), `0.5.0` (first-class
patterns), `0.6.0–0.7.0` (native backend BAMSE → C), then `1.0+` (WASM/JS and
Haxe).  These are described below and in the linked design records.
`0.5.0` also carries effect/row parameters on types, effects and rows, with the
grouped application form `T#[t1; ...; tn] {e1; ...; en | r1; ...; rn}` (also
`T {e1; ...; en | r1; ...; rn}` and `T#[t1; ...; tn]`; at least one group is
required), once the principal ACUI row solver with `welds` and `lacks` lands
(`fuses` stays deferred).

## Decisions behind the 0.3 line

- **`0.3.0.x` is a milestone series.**  `0.3.0.x` milestones belong to the
  `0.3.0` theme, as `0.2.9.x` belonged to `0.2.9`; language and library
  changes may land in its milestones.  Strict PVP patch semantics begin after
  `1.0`.  The split and settled scope are in
  [`design/release-0.3.0.md`](design/release-0.3.0.md) §2–§3.
- **FFI is declared and checked statically.**  A `foreign 'lib' effect` block
  names one logical library and maps C symbols to Mårran operations; a
  `foreign 'lib' type` declares an opaque handle and its mandatory release
  operation.  The trust boundary is the declaration itself; there is no
  `unsafe` keyword.  The project allowlist and manifest live in `marr.av`, with
  repeatable `--allow-foreign=NAME`; the ABI version is `1`.  Operations
  return raw C values and have no implicit `Error` row.  A `close` matching
  several visible foreign effects of the same library is an ambiguous release
  operation, not a silent choice.
- **Opaque types and handles.**  `opaque type Name[params] = repr` hides its
  representation outside its module; outside it, printing is a placeholder,
  `==` and `parse with [T]` are type errors, and inside it the representation
  is visible.  Foreign handles have no Mårran representation, print
  `<handle lib::type #n>`, compare by table entry and generation, and preserve
  identity through `imm`.  `using name = acquire in body` releases on every
  exit, including `Error`, handler aborts and early `resume`; a leaked handle
  is closed once at shutdown as a safety net.
- **`rec` and signed literals.**  `val rec`/`let rec` replace annotation-driven
  recursion with a one-release migration diagnostic for annotated
  self-mentions without `rec`.  `-1`, `-3.5` and `-0x10` are signed literals;
  `- 1` remains partial application of `-`.
- **The command is `marran` from `0.3.0.1`.**  The rename is complete and
  `marran-exe` is not kept as an alias; release assets, scripts, the smoke
  job and the VS Code extension use `marran`.  `morko` already prefers it.
- **Imports become qualified-only in `0.3.0.2`.**  `import m` and `import @p m`
  bring qualified names; selective lists are additive, `[_]` is the
  sole-element wildcard, `@native` is a scope marker, and `p::m::d` requires a
  package import.  Aliases replace the qualifier they rename; there are no
  implicit re-exports.  `#` import selectors are removed in the same release
  with one migration note and syntax-error help.
- **Top-level constants are `module val`.**  They are pure, first-order,
  monomorphic, initialized once in module dependency order, immutable `GLOB`
  entries, and cycles are initialization diagnostics.  The standard-library
  constants migrate in `0.3.0.3`; `regex`, `time` and `process` remain
  provisional until their `0.3.x` themes.  TLS/UDP, HTTP/2 and Windows paths
  move beyond `0.3`.
- **Later 0.3 themes keep their settled designs.**  `Map`/`Set` opacity and
  `Show`/`Eq`/`Ord` protocols are separated at `0.3.2` and `0.3.4`;
  contracts are runtime checks; protocols use `#` member calls and remove the
  native `show`/`==`/`!=` in `0.3.4` with migration diagnostics; graphics uses
  the `graphics` package and Mörkö native tables with Linux x64 and Windows x64
  first.  TUI/concurrency, formal semantics and the C runtime/GC remain under
  `0.3.x` without assigned numbers until each theme is ready.
- **One trunk, tags on releases.**  Releases come from branch `0.3`; the tag
  `v<version>` matches `package.yaml` and `Marran.cabal`.  Every release closes
  with tests, documentation, changelog, a synchronized reference for
  `marr.av`/`ilyn`/CLI, and no dead flags.

## Principles

1. **Correctness first.**  A new surface is accepted only with its checker,
   runtime, differential tests and failure modes.  FFI handles, opaque
   boundaries, `using` cleanup and row inference are tested before release.
2. **Settled decisions before implementation.**  Language and library changes
   have a design record with settled syntax and semantics; later milestones
   do not slip into an earlier release.
3. **Documentation ships with the feature.**  Every release updates the guide,
   reference manual, error catalogue, CLI/configuration reference and
   changelog; the VS Code grammar and language server follow the same surface.
4. **One package boundary, one owner.**  Native artifacts and logical foreign
   libraries are declared in manifests; Mörkö resolves, fetches and validates
   them; the compiler never hides a file path in source.
5. **No dead options.**  A configuration field exists only when something
   reads it; a flag exists only when it changes something.
6. **Small milestones, stable contracts.**  `0.3.0.x` may change language and
   library surface when a settled decision requires it; after `1.0`, PVP
   patch semantics apply.  The interpreter remains the reference for TROLL.

## Versions, branches and CI

- The version is `0.3.<n>`; a milestone in the `0.3.0` theme is
  `0.3.0.<n>`.  The tag is `v<version>`.
- The integration branch is `0.3`.  Compiler release tags publish the
  `marran` and `morko-exe` assets and `server-manifest.json`; extension
  tags `vscode-v*` publish the Mårran VS Code extension, `av-v*` publish the
  Av syntax extension, and neither is a compiler release.
- CI runs Linux and Windows builds, `stack test`, canonical `fmt --check`,
  the conformance suite, the separate `marran-ffi-test` suite and the
  documentation build.  The language server and extension have their own
  release tags.
- Every release closes the same way: full tests green, documentation and
  examples checked, changelog dated, reference manual and companion pages
  synchronized, package version bumped, and the tag pushed intentionally.
- Documentation is versioned from `0.3.0.9` (the release candidate).  A
  documentation version corresponds to a `0.x.y` line; `0.x.y.z` milestones
  update that line's documentation in place and receive their own version only
  when an unexpected change requires it.  The `0.3.0.4` documentation audit
  adds the site's Release notes page generated from `CHANGELOG.md`.

## Risks

- **FFI ABI and safety.**  The C ABI is fixed at version 1: scalars, booleans,
  by-value string/byte slices with boundary copies, handles as `uint64_t`
  tokens, and pure callbacks valid only for the call.  Records, enums, effectful
  callbacks and returned/nested callbacks remain outside the 0.3.0 boundary;
  a wrong manifest or ABI version is a static error.
- **The `marran` rename is breaking.**  Scripts, release assets, the smoke job
  and the extension must move together in `0.3.0.1`; there is no compatibility
  alias.
- **Import migration is broad.**  Qualified-only imports, aliases, package
  qualifiers and removal of `#` touch every example and standard-library
  module; diagnostics and the guide must make the migration mechanical.
- **Constants touch initialization and both engines.**  `module val` needs
  immutable `GLOB` entries, startup order, cycle diagnostics and TROLL/BAMSE
  parity; native and source constants must agree.
- **Native artifacts are packaging work.**  Graphics and later native libraries
  need per-target manifests, checksums, target filtering and a C toolchain on
  the host; Linux and Windows are first, other targets follow.
- **Contracts are runtime checks, not proofs.**  The guide and reference must
  say so, including that `contracts: off` removes the checks while keeping the
  signatures and effect rows.
- **Protocols change generic dispatch.**  Coherence, the package-level orphan
  rule, `#` member syntax, derived `Show`/`Eq`, and the removal of native
  `show`/`==`/`!=` need migration diagnostics and updated examples.
- **The prover and native runtime are research-heavy.**  The Lean prover at
  `0.4.x` covers the full surface after `0.3.x`; the standalone C runtime with
  precise GC, laziness, `Integer`/`Scientific`, one-shot continuations and
  `imm` is the main cost of the `0.6–0.7` backend.
- **First-class patterns need a row solver.**  `0.5.0` depends on ACUI rows
  with `lacks`, a principal solver and rows in `TypeArg`; the current
  exact-`Eq` matcher is sound but not principal.
- **Fused Float/String comparisons are in the backlog.**  `0.3.0.4` specialises
  `Conv::==`/`!=` on `Int` with the existing `IEQ`/`INEQ` opcodes; `Float` and
  `String` comparisons stay on the generic native call until fused opcodes are
  added to BAMSE (and the schema/format version is reviewed).
- **Concurrency may be research.**  The scheduler, effects and `resume` stay
  experimental and time-boxed under `0.3.x`.

## Exit criteria for the 0.3 line

- [x] `0.3.0` FFI, opaque types, `using`, C scalars, `rec` and signed literals
      are implemented, documented and released.
- [x] The formatter, LSP, VS Code grammar and documentation cover `0.3.0`.
- [x] The `0.2` line is complete and archived.
- [x] `0.3.0.1` makes the command `marran` with no alias.
- [x] `0.3.0.2` makes imports qualified-only and removes `#`.
- [x] `0.3.0.3` adds `module val` constants and stabilizes the provisional
      standard-library modules.
- [x] `0.3.0.4` audits the documentation site, adds the Release notes page and
      removes or merges near-duplicate pages.
- [x] `0.3.0.5` ships the `morko index check` compatibility patch.
- [x] `0.3.0.6` ships collection constructors, array comprehensions, finite range literals and array spread.
- [x] `0.3.0.7` ships structured hover, declaration documentation comments and reusable Stack caches on all platforms.
- [x] `0.3.0.8` ships record patterns in `match` clauses and qualified infix names.
- [x] `0.3.0.9` ships the release candidate, versioned documentation, formatted hover signatures, interactive aliases and the small stdlib refresh.
- [ ] `0.3.1` ships graphics on FFI, native package artifacts, and a simple desktop game dogfooding `graphics`.
- [ ] `0.3.1.1` ships the Tuutikki toolchain manager and compiler-aware package resolution.
- [ ] `0.3.2` makes `Map` and `Set` opaque.
- [ ] `0.3.2.1` ships exact rational `Float` division, exact equality and 15-significant-digit printing and JSON.
- [ ] `0.3.3` ships runtime contracts.
- [ ] `0.3.4` ships protocols and migrates `show`/`==`/`!=`.
- [ ] `0.3.5` ships the code-writing LSP refactorings.
- [ ] `0.3.x` ships TUI/concurrency, formal semantics and the C runtime/GC
      with compact values.

## Backlog

- **Deep match-pattern coverage hints.**  The checker stays conservative for
  record and other nested patterns in `0.3.0.8`; report missing nested
  values (for example `#{kind = #B; ...}`) for every `match` pattern form in a
  later `0.3.x` milestone.
- **Branch-start `|` hover in `match`.**  Deferred until first-class patterns
  and their branch environments exist; hover on `|` should then show the
  branch environment (`design/hover.md` §6).
- **Canonical layout for syntax added after `0.2.9.3`.**  Decisions are
  recorded in `design/fmt-0.3.0.md`; record-pattern layout in `match` was
  settled and implemented in `0.3.0.8`.

The 0.2 history is in [`design/roadmap-0.2.md`](design/roadmap-0.2.md); the
released `0.2.9.9` record is also in `CHANGELOG.md` and the reference manual.
