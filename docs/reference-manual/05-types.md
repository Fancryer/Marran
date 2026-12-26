# 5. Types

Status: normative for release `0.3.0`.

This chapter defines the type language, which types are transparent or opaque,
the binder and instantiation discipline, and the `with` form.  The grammar of
type expressions is in [chapter 3](03-grammar.md) §3.3.  Effect-row semantics
are in [chapter 8](08-effects.md).

## 5.1. Base and built-in types

The primitive and built-in types are:

| Type | Meaning |
|---|---|
| `Int` | arbitrary-precision integer |
| `Float` | exact decimal floating-point value (with `NaN`, `Infinity`, `-Infinity`) |
| `Boolean` | `true` or `false` |
| `String` | Unicode text |
| `Bytes` | opaque built-in byte buffer |
| `CInt8` .. `CInt64`, `CUInt8` .. `CUInt64`, `CSize` | C boundary integer scalars |
| `CFloat`, `CDouble` | C boundary IEEE floating scalars |
| `foreign 'lib' type Name` | opaque foreign handle type |
| `()` | unit type and unit value |
| `[T]` | array of elements of type `T` with a pending row |
| `(A, B)` | pair of `A` and `B` with a pending row |
| `A -> B` | function from `A` to `B`, with an effect row |
| `#{val f : T; ...}` | structural record with named fields |
| `Name#[...]` | applied enumeration or opaque type |
| `` `T `` | type variable |
| `forall ... ==> T` | polymorphic type |

`Int`, `Float`, `Boolean`, `String`, `Bytes` and `()` are the native base
types.  `Bytes` is opaque: its values are inspected and built only through the
operations of the native and source `bytes` modules, never by structural
inspection.  `Nothing` is the bottom-like type name in the type grammar; user
code normally uses `()` and the `Maybe`/`Either` standard types instead.

## 5.2. Transparency

Type aliases, records and enumerations are transparent:

- a type alias is an abbreviation; using it and writing its expansion are the
  same type;
- a record type is structural: two records with the same field names,
  mutabilities, types and pending row are the same type, whether or not an
  alias names one of them;
- an enumeration is nominal with transparent structure: two declarations named
  differently are different types even if their cases match, and the
  declaration's constructors and field types are visible to every module that
  imports it.

An opaque type is nominal, and its representation is visible only inside the
module that declares it:

- inside the defining module, the opaque name and its representation are the
  same type; unification, structural `==`, `show`/`say` and `parse with [T]`
  see the representation;
- outside the defining module, the opaque type is abstract: it is not
  interchangeable with its representation, with another opaque type, or with
  a type variable instantiated to either;
- outside the defining module, `show`, `say`, `sayn`, `esay`, `esayn` and
  `trace` print `<Name>` and do not descend into the representation; a nested
  opaque wrapper prints the first hidden wrapper's placeholder;
- outside the defining module, `==` and `!=` on a value whose type contains a
  hidden opaque type are a static type error; the defining module exports an
  equality function instead.  Inside the defining module `==` works
  structurally on the representation;
- outside the defining module, `parse with [T]` on an opaque type is a static
  type error; inside the defining module it parses the visible representation;
- an opaque type has no constructors or structural pattern of its own; the
  representation's constructors and fields are reachable only where the
  representation is visible.

The native built-in `Bytes` remains opaque and is inspected only through its
operations.  A declared foreign handle type is also opaque and has no Mårran
representation at all; [chapter 7](07-declarations.md) defines both declaration
forms.  A foreign handle prints as `<handle lib::type #n>` and compares `==`
by its runtime table entry and generation, not by contents.  `parse with [T]`
on a foreign type is always a static type error, and an `imm` snapshot of a
handle preserves its identity.

The eleven C scalar types are distinct from `Int` and `Float` and carry exact
values in the range of their C type.  They cross the FFI boundary directly;
converting to and from Mårran `Int`/`Float` is explicit through the `FFI`
module (`cint32_of_int`, `int_of_cint32`, `cdouble_of_float`,
`float_of_cdouble`, and the analogous names for every C scalar).
[Chapter 7](07-declarations.md) §7.8 and [chapter 10](10-standard-library.md)
§10.2.19 list the declarations and conversions.

### 5.2.1. Foreign boundary types

A `foreign effect` operation takes one tuple argument and returns one value.
The allowed boundary types on both sides are:

- any C scalar, `Boolean`, `String` or `Bytes`;
- a named foreign handle type;
- an `opaque type` whose representation resolves to an allowed boundary type
  (the opaque wrapper is removed or re-sealed at the boundary);
- a pure callback `A -> B` whose effect row is empty, where `A` and `B` are
  themselves allowed boundary types.

`Int`, `Float`, records, enumerations, arrays, `()`, pairs outside the
operation's tuple argument, polymorphic types and callbacks with a non-empty
row are rejected with a static type error.  A tuple argument may be nested;
its leaf components become the C arguments in order.  `String` and `Bytes`
cross as `{ const uint8_t *ptr; size_t len; }` with a boundary copy in each
direction, `Boolean` as `uint8_t`, each C scalar as its corresponding C type,
and a foreign handle as a `uint64_t` token from the runtime table.  Pure
callbacks cross as libffi closures valid only for the duration of the call;
a callback error is reported after the C call returns and is never allowed to
unwind through C.  A callback returned as an operation result, or a callback
passed to another callback, is reported as a run-time diagnostic in `0.3.0`.
Calls are synchronous.

## 5.3. Type applications and arguments

A type application is written with `#[...]`:

```marr
Maybe#[Int]
Map#[Int; String]
```

Type arguments are separated by semicolons.  A comma inside one argument builds
a pair type; an arrow builds a function type; an array is written `[T]`.

A declaration receives the parameters its name declares, in declaration order.
An enumeration, opaque type, type alias and row alias declare type parameters
in `[...]`; an effect declares type parameters in `[...]`; a function declares
type parameters in `[...]` and effect/row parameters in `{E | R}`.  A constructor is applied
with the enumeration's type parameters, not further arguments.

Type arguments are monotypes.  A `forall` is not accepted as a type argument
atom.  An alias applied to the wrong number of arguments, or used without its
required arguments, is rejected during elaboration.  A type constructor is
fully applied; partial application of a type constructor is not part of the
type language.

## 5.4. Function types and effect rows

A function type is written `A -> B`, with the arrow right-associative; a
non-empty effect row appears before the result type, as in `A -> {Output} B`,
`A -> Console B` for a row alias, or ``A -> `R B`` for a row variable.  The
row names the effects the call may perform when it is evaluated; a function's
*latent* row is part of its type even if the function is not called.  A value
of a function type is not applied and its latent row is not charged until the
function is applied.

An effect row is a finite set of effect identities with an optional tail
variable:

- the empty row is `{}` or omitted;
- `{E; F}` is a closed row with the effects `E` and `F`;
- ``{E; F | `R}`` is an open row with effects `E` and `F` and tail `` `R ``;
- `` `R `` alone is a row variable;
- a row alias expands to its row;
- `...Row` spreads another row in a braced list inside a signature;
- an effect constructor may take type arguments, as in `Loop#[Int]`.

Row order does not matter and duplicate effects are absorbed: rows are sets.
An effect variable before `|` in an effect-parameter binder (`{E | R}`) is an
effect variable, while names after `|` are row variables.  A bare name in a
row is an effect constructor or row alias; a row or effect variable used in a
row is backticked.

A function signature may leave a row variable unbound.  The elaborator
generalizes unbound effect and row variables implicitly in declaration order;
at a call an ordinary polymorphic function instantiates them implicitly.  A
callback parameter written ``A -> `R B`` carries the callback's latent row into
the function's result row when the result row names `` `R ``.  If the result
row is empty and the parameter's row variable occurs nowhere else, it is
solved to the empty row, so the function accepts only a pure callback and an
effectful callback is reported at the call site.

**Current limitation (required discipline in `0.3.0`):** unification of
rows uses an exact-label matcher and is sound but not principal (it does not
solve arbitrary ACUI row equations).  A non-principal row constraint is
reported as an inference error rather than solved by a principal row unifier.
This is an acknowledged implementation limitation; a general row solver is
planned for `0.3.x`/`0.5`.

## 5.5. Pending rows on aggregates

An array, pair or record type carries a pending row, written with `@` after the
type atom:

```marr
[Int]@`R
(Int, String)@`E
#{val x Int}@`R
```

The pending row records effects that may be performed when the aggregate's
elements or fields are forced.  A pure aggregate has an empty pending row.  An
aggregate literal whose element/field expressions carry a row receives that
row as its pending row; the aggregate cannot be given a closed pure row if an
element still has an open row that may perform effects.  A record update and a
record literal follow the same rule.  Writing `@` with a row on a type atom
other than an array, pair or record is rejected during elaboration.

The pending row of a field projection (`e@field`) or a pair component
(`fst`, `snd`) is part of the expression's effect row: forcing the component
pays the component's pending row.  This is why a record with a `var` field
carries the state effect when accessed.

## 5.6. Records and enumeration fields

A record type is structural:

```marr
#{val x : Int; var count : Int}
```

Each field has a qualifier `val`, `var` or `imm` and a type.  `val` may be
omitted in a field position and is the default; `var` and `imm` must be
written.  A record value's fields have the same names, mutabilities and types.
A record literal/update field's qualifier must match the base field's
mutability for an update; changing `val` to `var` or vice versa is `E0015`.
`imm` fields freeze the field value on construction and are immutable.

An enumeration declaration introduces one nominal type `Name` and its
constructors; each constructor field has a qualifier `val`, `var` or `imm`,
with `val` optional and the default.  A constructor is a value function whose
argument types are the field types and
whose result is the enumeration applied to its type parameters.  Constructors
are fully applied in the sense of the declaration's field arity (they are
ordinary curried functions in the value language).  Recursive enumeration
types are allowed.  An enumeration whose fields or type arguments contain
mutable state cannot be frozen by `imm`; see
[chapter 9](09-evaluation.md) §9.6.

## 5.7. Bindings, generalization and `with`

Binders in a declaration signature are introduced explicitly or implicitly:

- Explicit type parameters are `[T]`; explicit effect/row parameters are
  `{E | R}` on a `funct` declaration (and on a `forall`).  A binder is plain at
  its declaration.
- An ordinary polymorphic call instantiates all of a binding's type, effect
  and row binders implicitly with fresh inference variables.  `with` is needed
  only where explicit arguments must be supplied (type-directed natives and
  explicit instantiation).
- A type-directed native (currently `parse` family) consumes a runtime type
  argument.  `with` on a type-directed value requires exactly the number of
  type arguments the value abstracts over and accepts no effect or row
  arguments:

  ```marr
  parse with [Int] '42'
  ```

  If the type-directed native cannot build a value of the requested type, the
  application is rejected.  In particular, `parse with [T]` rejects a foreign
  handle type everywhere, rejects an opaque type outside its defining module,
  and rejects a recursive opaque type; inside the defining module it parses
  the visible representation.  A type-directed binding inherits the property
  from the value it stores; an alias of a type-directed name inherits it too,
  and a use that has already consumed its type arguments is an ordinary
  function.
- `with` on a parameterized effect operation takes exactly the effect's type
  parameters as type arguments and no effect or row arguments:

  ```marr
  loop with [Int] 5
  ```

  The type arguments substitute into the operation's type and into the effect
  identity the use charges.
- `with` on an ordinary binding accepts a prefix of each binder list (type,
  effect, row) and fills the remaining binders with fresh inference variables.
  Type arguments are written `[T]`; effect arguments go inside `{...}` as
  effect constructors or `...row` spreads (which must describe a closed row),
  and row arguments follow `|` in the same braces.  In particular, `{E}` is an
  effect argument, not a row variable.  Supplying more arguments than the
  binding abstracts over is `E0017`; it is not a partial application of a
  forall.
- `with` on any other expression requires the expression's type to be a
  `TForall` and requires exact argument counts for all three groups (type,
  effect, row).  A count mismatch is `E0017`.

A `forall` in an annotation is accepted and binds its type, effect and row
groups.  In `0.3.0`, a `val` annotated with a `forall` cannot be inferred
from an ordinary lambda and `forall` does not type an ordinary higher-rank
lambda/application; higher-rank values arise from `with`/schemes in the
documented ways.  This is the current typing discipline, not a guarantee that
`forall` types can be used as first-class values.

## 5.8. Unification and inference limits

The type checker is predicative and first-order:

- a metavariable binds only a monotype; `forall` never enters a type argument
  and `unifyTypes` never sees `TForall`;
- the occurs check spans all sorts: a type variable cannot occur in its own
  solution, nor inside an effect/row argument of an effect it solves; a row
  variable cannot occur inside a type argument of an effect in its own
  solution;
- effect and row arguments are grouped by sort; a type argument cannot be
  passed where an effect is expected;
- an opaque type expands to its representation only inside its defining
  module; outside it unifies only with the same opaque type and arguments;
- effect-row subsumption checks that a body's row does not exceed its declared
  row.  The row matcher is sound but not principal in `0.3.0` (see §5.4).

An inference failure that is an occurs-check failure, an escaping rigid
variable, a failed instantiation, a forbidden effect in a constrained row, or
an operation name provided by two effects in the same row is reported as
`E0018`.

## 5.9. Example

The following complete program uses a generic enumeration, a record alias, a
record update and `parse` with an explicit type argument.  Its expected output
is checked in CI from `app/marr/reference/05-types.out`.

```marr
module Main
import @native Numbers [+]
import @native Conv [parse]
import @native Output [sayn]

//| A generic enumeration, a record alias, an update and `parse`.
enum Box [T] | Empty | Full (val value T)
type Point = #{val x Int; val y Int}

funct shift (p Point) (dx Int) : Point = #{p | val x = + p@x dx}

funct main () : {Output; Error} () =
  val p = #{val x = 1; val y = 2};
  sayn (shift p 10);
  sayn (Full 7);
  sayn (parse with [Int] '42')
```
