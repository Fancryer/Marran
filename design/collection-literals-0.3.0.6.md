# Collection constructors and literals (`0.3.0.6`)

Status: **decision record**, 2026-12-29, refined 2026-12-30; implemented and
released in `0.3.0.6` on 2026-12-30.  All decisions below are settled.  The
release scope is also recorded in `design/release-0.3.0.md` §3.7 and
`ROADMAP.md`.

The release adds three related pieces of the collection surface:

- `init` and `make` constructors for `array`, `list` and `iter`;
- array comprehensions;
- finite range literals and the native `Arrays::range` / `Arrays::range.`
  functions;
- array spread in array literals.

Out of scope: infinite arrays, record spread, spread in patterns, a reverse
modifier for comprehensions, and comprehensions over `List` or `Iter`.
Infinite sequences remain the business of `Iter` (`repeat`, `iterate`,
`cycle`).

## 1. Constructors `init` and `make`

### 1.1 Names and signatures

The constructors are ordinary exports of the Mårran modules:

```marr
array::init : Int -> A -> [A]
array::make : Int -> (Int -> `R A) -> `R [A]

list::init  : Int -> A -> List[A]
list::make  : Int -> (Int -> `R A) -> `R List[A]

iter::init  : Int -> A -> Iter[A]
iter::make  : Int -> (Int -> `R A) -> `R Iter[A]
```

The argument order is `n` first and then the value `x` or the callback `f`.
`make` carries the callback's row `` `R `` in the result row, as `map` does.
`init` has no callback row.  `init` and `make` are total and do not introduce
`Error`.

The public names live only in `array`, `list` and `iter`; `@native Arrays` does
not gain `init` or `make`.  `array` remains the facade over `Arrays` and
re-exports the new native range functions (§2.4).

### 1.2 Evaluation

All three constructors take `n` lazily and force it once when the constructor
result is forced to weak head normal form.

- **`n <= 0`** gives an empty result: `[]`, `Nil` or `Done`.  Neither `x` nor
  `f` is evaluated in this case.
- **`init n x`** evaluates `x` once, to weak head normal form, and puts the
  same value/cell in every element.  Elements share that cell; there is no
  per-element copy.  A mutation through one mutable element is therefore
  visible through all the others.  Distinct copies are built with `make`, not
  with `init`.
- **`make n f`** calls `f` with indices `0 .. n - 1` from left to right and
  forces each result to weak head normal form before moving to the next index.
  The callback's effects happen during construction in that order.  Each
  element is the result of its own call, so `make` is the way to build
  distinct values (including mutable copies).

`array` and `list` are eager:

- when the result is forced to WHNF, `n` is forced and then the elements are
  produced as described above; by the time the constructor returns WHNF the
  callback has run for every index (or `x` has been evaluated once);
- an array result is a contiguous vector; a list result has its elements
  already produced.  A very large finite `n` may exhaust memory (`E0019`), but
  there are no infinite arrays or lists.

`iter` is lazy:

- when the iterator is forced to WHNF, `n` is forced and the result is `Done`
  for `n <= 0` or a `Yield` otherwise;
- `iter::make` calls `f i` only when the `i`-th item is demanded, in order
  `0, 1, ...`; stopping after a prefix never calls `f` for the remaining
  indices;
- `iter::init` forces `x` when the first item is demanded and reuses that one
  evaluated value/cell for every later item; if the iterator is never demanded
  past `Done`, `x` is not evaluated;
- the callback row `` `R `` is preserved as for the other productive `iter`
  operations.

The implementation must keep `array::init`/`make` and `list::init`/`make` free
of `Error`.  They must not leak the fallible `Arrays::range` row: use a total
internal path or a direct strict implementation, not an unhandled call to the
fallible range functions.

## 2. Range functions and range literals

### 2.1 Native functions

The native `Arrays` module gains two functions:

```marr
Arrays::range  : Int -> Int -> Int -> {Error} [Int]
Arrays::range. : Float -> Float -> Float -> {Error} [Float]
```

The arguments are `start`, `step`, `bound`; `bound` is inclusive.  The dotted
spelling `range.` follows the existing naming convention for `Float`
operations (`neg.`, `max.`, `+.`).

Both functions are available in the interpreter and in TROLL/BAMSE, in the
builtin table, the checker and the interpreter environment.  `array`
re-exports them as `range` and `range.`, like the other native `Arrays`
functions.

### 2.2 Validation and evaluation

When the result is forced to WHNF, `start`, `step` and `bound` are evaluated
once from left to right and the checks run before the result array is built.
The checks are catchable `Error` operations:

- for `Int`, `step == 0` is an error; `Int` is arbitrary precision, so there
  is no overflow or non-finite value;
- for `Float`, any of `start`, `step` or `bound` being `NaN`, `Infinity` or
  `-Infinity` is an error, and `step == 0` (including `-0.0`) is an error;
- `Float` is the language's exact decimal type, so a non-zero finite step
  always advances and cannot stall at the ULP.

A valid range uses the sign of `step`:

- a positive step walks upwards while `value <= bound`;
- a negative step walks downwards while `value >= bound`;
- a direction mismatch is empty (for example `[5, 1; 0]`);
- `start == bound` gives exactly one element;
- the result is a finite array, evaluated eagerly as a range literal; an
  enormous finite length may exhaust memory (`E0019`).

There is no separate static rejection of constant invalid ranges.  Like
`/ 1 0`, the literal `[0, 0; 5]` is checked when it is evaluated, so
`try [0, 0; 5]` can catch the `Error`, just as `try (Arrays::range 0 0 5)`
can.  An uncaught `Error` reaches the bottom handler and becomes `E0020`.

### 2.3 Range literal

The literal syntax is:

```marr
[start, step; bound]
```

The three expressions must all have the same type, either `Int` or `Float`;
mixed types or another type are a static type error.  The literal is
sugar for the corresponding native call:

- `Int` operands call `Arrays::range start step bound`;
- `Float` operands call `Arrays::range. start step bound`.

The literal therefore has the result type `[T]`, carries the union of the
three operand rows plus `Error`, and uses the same evaluation order, checks and
runtime behaviour as the explicit call.  A function that contains a range
literal must name `Error` in its row (or handle it), even when the operands
happen to be valid.  There are no range literals in patterns.

### 2.4 Finite-only rule

Range literals and the range functions produce finite arrays only.  Non-finite
`Float` operands and zero steps are rejected with `Error` rather than
producing an infinite or lazy array.  Infinite sequences are built with
`Iter`, not with array syntax.

## 3. Array comprehension

### 3.1 Syntax

```marr
[ expr | p1 in s1 [if g1] | p2 in s2 [if g2] | ... | pn in sn [if gn] ]
```

There is at least one generator.  The result expression comes first, followed
by generators separated by `|`; each generator is `pattern in source` with an
optional `if guard` attached to that generator.  A guard sees its own
generator's pattern and every earlier generator's pattern.  `pattern` is a
`let` pattern, i.e. the irrefutable subset already accepted by `let`: names,
`_`, `()`, parenthesised patterns, comma pairs and record patterns.  It does
not accept literals, constructor patterns or `val` patterns.  Each generator
binds its pattern in a nested `let` scope; duplicate names inside one pattern
are rejected and a later generator may shadow an earlier binder as nested
`let` bindings do.

`|` separates clauses, and `in` separates the pattern from the source.  The
generators are evaluated as nested loops from left to right.  There is no
reverse modifier.

### 3.2 Typing and scope

- Every `source` must have an array type `[A_i]`; `List` and `Iter` are not
  accepted as comprehension sources in `0.3.0.6`.
- The first source is checked in the enclosing scope.  Each later source is
  checked in a scope that includes the binders of all previous generators, so
  an inner generator can depend on an outer pattern.
- The pattern of generator `i` is checked against `A_i`; its binders are in
  scope in the guard of generator `i`, in every later source and guard, and in
  the element expression.
- Every guard, when present, has type `Boolean`.
- The element expression has type `B`; the result is a new `[B]`.
- The comprehension's evaluation row is the union of all source rows and
  pending rows, all guard rows and the element row.  It introduces no new
  effect.
- The first source is evaluated once.  Each later source is evaluated once per
  combination of previous generator values that passed the previous guards.
  An empty source produces no combinations and never evaluates sources to its
  right, while the element type is still inferred from the element expression
  or the expected type.

### 3.3 Evaluation

Comprehension is eager and follows nested loops:

1. Evaluate the first source once to an array.
2. Visit its elements from left to right.  For each value:
   - bind the generator's pattern to the value (a destructuring `let` pattern
     forces the parts it inspects, as in ordinary `let`);
   - if the generator has a guard, evaluate it to a Boolean;
   - if the guard is `false`, skip the rest of this iteration: no later
     generator source is evaluated and no element is produced;
   - otherwise continue with the next generator, evaluating its source to an
     array once for this combination, or in the last generator evaluate the
     element expression to WHNF and append the result.
3. Return a new array containing the results in outer-to-inner order.

Effects run per combination in the order pattern forcing, guard, next source,
... and finally the element expression.  A false outer guard skips inner
sources; a false inner guard skips only the element for that combination.
Because each pattern is a `let` pattern it cannot fail to match; there is no
"skip on pattern mismatch" rule.  The result is a new array, not a lazy view
of the source.

## 4. Array spread

### 4.1 Syntax and typing

An array literal entry may be a spread:

```marr
array-entry ::= '...' expr | expr
```

The expression after `...` is a full expression up to the next comma or `]`;
`[... f x]` spreads `f x`, not `(... f) x`.  Parentheses group a shorter
expression when needed.  A trailing comma remains allowed.

The spread expression must have type `[T]`; the containing array also has
element type `T`.  Spread is shallow and one level only: it inserts the
elements of its source array.  A nested array needs an explicit inner spread
(`... [... b, c]`).

### 4.2 Evaluation and laziness

- Spread sources are evaluated once, left to right, when the array literal is
  evaluated to WHNF.  This is necessary to know the resulting length and
  positions; a source expression's own effects happen at that point.
- The source is forced to WHNF, but its elements are not forced.  Their cells
  are inserted into the result array unchanged and shared; the result array is
  a new vector, not an alias of the source.
- An empty spread contributes nothing.
- Ordinary array elements remain delayed cells; the spread does not change
  the ordinary element-laziness rule.  The result array's pending row includes
  the source's pending row, so forcing an inserted element pays the same costs
  as forcing it through the source.
- There is no spread in patterns and no record spread.  Record update literals
  remain the way to copy one base record; multi-record merging would need its
  own duplicate-field and mutability rules.  Spread is allowed only in array
  literals, not in comprehension or range syntax.

## 5. Documentation, examples and tests

The implementation updates:

- `docs/reference-manual/03-grammar.md` for the new array entries,
  comprehension and range literal;
- `docs/reference-manual/06-expressions.md` for typing and rows;
- `docs/reference-manual/09-evaluation.md` for eager constructors, lazy
  iterators, comprehension order, range checks and spread source forcing;
- `docs/reference-manual/10-standard-library.md` for `Arrays::range`,
  `Arrays::range.`, and the `array`/`list`/`iter` constructors;
- `docs/guide/12-arrays.md` and `docs/guide/16-stdlib.md` for usage examples;
- `design/release-0.3.0.md` §3.7 and `ROADMAP.md` to point at this record.

Tests must cover, in the interpreter and TROLL/BAMSE where applicable:

- `init` sharing one cell and `make` building distinct values, `n <= 0`,
  callback order and callback effects, `iter` demand behaviour;
- comprehension guards, empty sources, pattern binding, effect order and
  eager results;
- multiple generators, dependent inner sources, per-generator guards, skipped
  inner sources after a false outer guard and outer-to-inner result order;
- range literals and native range functions for `Int` and `Float`: inclusive
  bound, direction mismatch, single-element range, zero step, `NaN` and
  infinities, and catchability with `try`/`under Error`;
- spread: shallow insertion, multiple spreads, empty spread, source
  evaluation order, shared delayed elements and pending rows;
- static rejection of mixed range operand types and non-array comprehension
  sources;
- no infinite arrays and no record spread.
