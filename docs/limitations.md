# Known limitations and deprecations

Status: reference for `0.3.0`.

This page consolidates the known limitations of the `0.3.0` reference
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
`0.3.0` implementation; a general row solver belongs to later work.  See
[chapter 5](reference-manual/05-types.md) §5.4/§5.8 and
[chapter 8](reference-manual/08-effects.md) §8.6.

### P0 residual: a state-bearing record as an enum type argument

The `0.2.3.0` correctness work closed the `Cell` and `freeze` holes and is
re-checked for `0.3.0`.  A state-bearing record used as an enumeration type
argument has no effect row of its own, so its type argument may stay an
unresolved `TAVar` in the checker.  `0.3.0` forbids freezing any enumeration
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

### FFI in `0.3.0`

Foreign interop in `0.3.0` is synchronous and flat.  Only C scalars,
`Boolean`, `String`, `Bytes`, foreign handles and pure callbacks cross the
boundary; there is no `repr(C)` record or enum layout, no borrowed slice
lifetime, no effectful callback or re-entrant request protocol, and no foreign
thread attach/detach.  A pure callback argument is invoked through a libffi
closure; a callback returned as an operation result or passed to a nested
callback is a run-time diagnostic in `0.3.0`.  `String` and `Bytes` are copied in both directions and
the returned buffer is valid only during the call.  Handle identity is the
M-1 rule: `==` compares the table entry and generation, `show` prints
`<handle lib::type #n>`, and an `imm` snapshot shares the handle reference.
The runtime table retains live entries until an explicit `close`, `using`
release, or the shutdown finalizer safety net; a mutable foreign object is
therefore visibly shared.  FFI functions, `using` and opaque boundaries stay
in the interpreted subset of BAMSE/TROLL and are reached through the import
fallback rather than compiled; a BAMSE unit with FFI is platform-specific.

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
and have no production in `0.3.0`.  In particular character literals do not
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
but `0.3.0` does not read them back as a cache and does not recheck only
changed units: every command checks the sources it is given and rewrites the
interfaces.  A missing or stale BAMSE index is not rebuilt by scanning unit
files; it is `E0024` and the message asks for `marran build`.  The format
records `sourceHash`, `publicHash` and `deps` so a later compiler can add
incremental checking.  See [chapter 13](reference-manual/13-artifacts.md)
§13.2.2 and §13.2.4.

### Module constants are immutable first-order data

The only top-level constant form is `module val`: it is monomorphic, pure and
limited to first-order data (no function values and no `var` fields; opaque
types are allowed when their representation is first-order data).  There is no top-level mutable `var` declaration, so `STOREGLOBAL` is
not emitted; a `module val` is an immutable `GLOB` entry initialized before
`main`.  See [chapter 7](reference-manual/07-declarations.md) §7.9 and
[chapter 13](reference-manual/13-artifacts.md) §13.3.3.

### Conformance suite scope

The executable conformance suite covers 30 syntax rules (`SYN-001`–`SYN-030`)
only.  Static semantics, evaluation dynamics and the standard library are
checked by the test suite and the reference implementation, not by the syntax
conformance manifest.  See [chapter 1](reference-manual/01-scope.md) §1.4.

### Standard-library stability classification

[Chapter 10](reference-manual/10-standard-library.md) lists the provisional
names of the standard library.  A provisional name is normative for
`0.3.0`, but a breaking change to it is planned or considered likely in
`0.3`; every other name is stable and no breaking change to it is planned for
`0.3`.  The classification is a plan rather than a guarantee: a change to a
stable name still ships with a migration note in `0.3` per chapter 14 §14.4.
The native `File`, `Process` and `Time` modules are provisional for the rest
of `0.3` because their operation prefixes were removed in `0.3.0.2`; the
unprefixed names are normative for `0.3.0.2`.  `net`, `http`, `format`,
`path`, `bytes` and `math` are stable from `0.3.0.3` on.  From `0.3.0.9` on
the eight packages carry version `0.3.0.9` and the compiler range
`>=0.3.0.9 <0.4.0`; the `0.3.0.6`, `0.3.0.4` and `0.2.9.5` packages remain
older snapshots for their compilers.

### Guide and manual examples

The guide examples are complete programs with expectation sidecars checked in
CI by `GuideSpec`.  The reference-manual examples live under
`app/marr/reference/` with expectation sidecars and are checked by
`ReferenceManualSpec`, which also requires each example to appear verbatim in
its chapter of the manual.  Snippets that are fragments rather than complete
programs remain illustrative; the normative rules are in the prose and tables.

### Migration to native and standard-library names

`0.3.0.4` is a breaking library change with migration notes and no deprecated
aliases.  Ordered sequences use `length`: `Arrays::length` replaces `alen`,
`Strings::length` replaces `slen`, `array::length` replaces `array.len`, and
`bytes::length` returns the length of a `Bytes` value; collections keep `size`
(`map::size`, `set::size`, `file::size`).  `Numbers::ieq`, `ineq`, `feq`, `fneq`
and `Strings::seq`/`sneq` are removed; use `Conv::==` and `Conv::!=`.  The
integer `Conv::==`/`!=` compile to `IEQ`/`INEQ`; `Float` and `String` comparisons
stay on the generic native call.  The float unary and min/max names are
`neg.`, `abs.`, `max.` and `min.`.  `Booleans::and` and the new
`Booleans::or` force both arguments left to right; `&&` and `||` remain
short-circuiting.  A module that imports both `Strings` and `Arrays`
unqualified now has two `length` names and must alias one with `as`.
`builtinVersion` becomes 2, so rebuild a `marr.bamse` tree written for the old
native table.  Separate `Length` and `Size` protocols are planned for `0.3.4`.

`0.3.0.6` adds collection constructors, array comprehensions, range literals
and functions, and array spread.  The new surface is additive; the BAMSE
`builtinVersion` becomes 3 for the range natives, so a `marr.bamse` tree
written for an older native table must be rebuilt.

### Migration to module constants

`0.3.0.3` replaces the nullary standard-library functions `bytes.empty ()`,
`math.pi ()`, `math.e ()`, `format.empty ()`, `path.separator ()` and
`http.default_limits ()` with top-level values; the old `name ()` call is
rejected with a diagnostic naming the constant.  The wrapper renames are
`either.of_maybe`, `time.of_unix_ms`, `log.level_of_string`,
`format.sayf`/`sayfn` and `array.len`; `text.slice` and `text.of_chars` are
removed in favour of `text.sub` and `text.concat`.

### Migration from the 0.2 import surface

`0.3.0.2` makes imports qualified-only, removes the `#` import selector,
replaces the package path prefix with `@package`, and removes the native
`bytes_`, `file_`, `net_`, `process_` and `time_` operation prefixes.  The old
`#` spelling is a syntax error naming the bracket form; the old package path
prefix is a loader error naming the `@package` form.  An unqualified use of a
qualified-only import is reported with the qualified spelling and the
bracket-list or `[_]` fix.  There is no compatibility alias for these old
spellings in the `0.3` line.

## Deprecations

The `0.3.0` surface contains no names marked deprecated.  The optional
migration scope of `0.3.0.4` is closed: the native and standard-library renames
are an immediate breaking library change with migration notes and no deprecated
aliases, and no old spelling waits for a warning window.  The deprecation
policy and support window are in
[chapter 14](reference-manual/14-compatibility.md) §14.3–§14.4: before `1.0`,
language and library changes land in minor releases; a name to be removed is
documented as deprecated and warns for at least one minor release when
warnings are enabled before removal.  `0.2.9.x` receives only bug and security
fixes, and the `0.2` line closes after `0.2.9.9`.
