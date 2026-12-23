# Known limitations and deprecations

Status: reference for `0.2.9.9`.

This page consolidates the known limitations of the `0.2.9.9` reference
implementation, the current discipline the implementation enforces in their
place, and the deprecation status of the release.  It complements the
normative rules in the [reference manual](reference-manual.md); a limitation
is not a licence to behave arbitrarily.  Where the manual states a discipline,
the reference implementation follows it and a program that relies on another
outcome is not conforming.

## Known limitations

### Row unification is sound but not principal

The exact-label row matcher handles the common cases and rejects arbitrary
ACUI row equations; it does not solve them.  A non-principal row constraint is
reported as `E0018` rather than guessed.  This is a limitation of the
`0.2.9.9` implementation; a general row solver belongs to later work.  See
[chapter 5](reference-manual/05-types.md) §5.4/§5.8 and
[chapter 8](reference-manual/08-effects.md) §8.6.

### P0 residual: a state-bearing record as an enum type argument

The `0.2.3.0` correctness work closed the `Cell` and `freeze` holes and is
re-checked for `0.2.9.9`.  A state-bearing record used as an enumeration type
argument has no effect row of its own, so its type argument may stay an
unresolved `TAVar` in the checker.  `0.2.9.9` forbids freezing any enumeration
whose content contains mutable state, including a mutable record reached
through a type argument or a nested enumeration; the checker rejects the
visible case as `E0001`, and a value hidden behind polymorphism or a closure
is refused at run time by the copy as `E0020`.  Writing through such a path
remains refused at run time by `rebindPath` when a frozen record is reached
indirectly.  Regression coverage is in `test/ExamplesSpec.hs`,
`test/FreezeSpec.hs`, and the TROLL differentials.  See
[chapter 9](reference-manual/09-evaluation.md) §9.6 and §9.9.

### `resume` and snapshots

A handler continuation is one-shot.  A snapshot cannot capture `resume` (the
attempt is refused at run time with `E0020`), and a continuation resumed after
its handler has returned is likewise a run-time `E0020`.  The checker rejects
the statically visible cases; the remaining cases keep the run-time refusal
instead of an undefined result.  See [chapter 8](reference-manual/08-effects.md)
§8.4.

### Transparency of user types

Type aliases, enumerations and records are transparent, and `Map`/`Set` remain
transparent records with the stored comparator.  `map::show`/`map::equal` and
`set::show`/`set::equal` are available, but structural `show` and `==` still
observe the representation.  Opaque declarations are available in `0.3.0`;
the container migration to opaque types is `0.3.2`, and code that depends on
the transparent shape of a container breaks at `0.3.2`.  See
[chapter 5](reference-manual/05-types.md) §5.2 and
[chapter 14](reference-manual/14-compatibility.md) §14.4.

### Polymorphic equality can still observe opaque values

Direct `==` and `!=` on a value whose type contains a hidden opaque type are
rejected statically outside the defining module.  A polymorphic function that
compares a type variable, such as
`funct eq [T] (a T) (b T) : Boolean = == a b`, is checked against the rigid
variable `T` and can still be instantiated with a hidden opaque type; equality
then compares the representation.  This is a known limitation of `0.3.0`: the
checker has no equality constraint before the `Eq` protocol in `0.3.4`.
Programs must not use generic structural equality on opaque values outside the
module that defines them; the defining module exports an equality function
instead.  Until then only the direct and nested visible uses are rejected.

### Future surface reserved but not implemented

`pattern`, `demands`, `ensures`, `unwinds`, `${` and `<-` are hard-reserved
and have no production in `0.2.9.9`.  In particular character literals do not
exist and are not planned.  The reserved contract spellings belong to
`0.3.3`; first-class patterns and the general row solver belong to later
releases.  See [chapter 2](reference-manual/02-lexical.md) §2.3 and
[chapter 14](reference-manual/14-compatibility.md) §14.5.

### Evaluation dynamics and formal semantics

The manual describes the implemented call-by-need dynamics, effect order,
mutation events and `imm` snapshots.  The formal small-step semantics is
deferred to `0.3.x`; there is no `undefined` or implementation-defined
behaviour in the language.  See [chapter 9](reference-manual/09-evaluation.md).

### No interface cache or incremental rebuild

The compiler writes `ilyn` interfaces for `run`, `test`, `check` and `build`,
but `0.2.9.9` does not read them back as a cache and does not recheck only
changed units: every command checks the sources it is given and rewrites the
interfaces.  A missing or stale BAMSE index is not rebuilt by scanning unit
files; it is `E0024` and the message asks for `marran-exe build`.  The format
records `sourceHash`, `publicHash` and `deps` so a later compiler can add
incremental checking.  See [chapter 13](reference-manual/13-artifacts.md)
§13.2.2 and §13.2.4.

### Global cells are reserved but unused

The language has no top-level `val` or `var` declaration, so `0.2.9.9` writes
`GLOB` with `count = 0`.  `LOADGLOBAL` and `STOREGLOBAL` are in the opcode set
and pass validation, but the generator does not emit them and TROLL has no
execution case for them.  See [chapter 13](reference-manual/13-artifacts.md)
§13.3.3 and `design/bamse-schema.md` §4.9.

### Conformance suite scope

The executable conformance suite covers 30 syntax rules (`SYN-001`–`SYN-030`)
only.  Static semantics, evaluation dynamics and the standard library are
checked by the test suite and the reference implementation, not by the syntax
conformance manifest.  See [chapter 1](reference-manual/01-scope.md) §1.4.

### Standard-library stability classification

[Chapter 10](reference-manual/10-standard-library.md) lists the provisional
names of the standard library.  A provisional name is normative for
`0.2.9.9`, but a breaking change to it is planned or considered likely in
`0.3`; every other name is stable and no breaking change to it is planned for
`0.3`.  The classification is a plan rather than a guarantee: a change to a
stable name still ships with a migration note in `0.3` per chapter 14 §14.4.
The eight packages remain at version `0.2.9.5` while the compiler release is
`0.2.9.9`.

### Guide and manual examples

The guide examples are complete programs with expectation sidecars checked in
CI by `GuideSpec`.  The reference-manual examples live under
`app/marr/reference/` with expectation sidecars and are checked by
`ReferenceManualSpec`, which also requires each example to appear verbatim in
its chapter of the manual.  Snippets that are fragments rather than complete
programs remain illustrative; the normative rules are in the prose and tables.

## Deprecations

The `0.2.9.9` surface contains no names marked deprecated.  The deprecation
policy and support window are in
[chapter 14](reference-manual/14-compatibility.md) §14.3–§14.4: before `1.0`,
language and library changes land in minor releases; a name to be removed is
documented as deprecated and warns for at least one minor release when
warnings are enabled before removal.  `0.2.9.x` receives only bug and security
fixes, and the `0.2` line closes after `0.2.9.9`.
