# Standard library 0.2.6 — API proposal

Status: accepted design for `0.2.6.0` and `0.2.6.1`, with the decisions in §20
settled on 2026-12-02 and the `Map`/`Set` representation revised on
2026-12-03.  The implementation of the nine modules is written by the
maintainer; this document fixes the surface and the signatures.  The one
compiler-side piece, the native `Strings.compare`, is implemented.  `Map` and
`Set` now store the comparator in a record; §12, §13 and D3 record that shape.

One native addition was accepted with the design: `Strings.compare`, the string
comparison primitive that `Ordering.compare_string` needs.  Its collation is
code-point, case-sensitive order (§6).

The proposal covers group 1 (`prelude`, `ordering`, `maybe`, `either`) and
group 2 (`array`, `list`, `map`, `set`, `iter`).  Text, data, system and
network groups stay out of scope; the roadmap places them in `0.2.7` and
`0.2.8`.

## 1. Two layers, and a correction to the documentation

The standard library has two layers:

- **Native modules** are primitives compiled into `marran-exe`.  They are
  listed in `src/Builtins.hs` and type-checked by `src/Scope.hs`: `Numbers`,
  `Strings`, `Booleans`, `Functions`, `Arrays`, `Pairs`, `Conv`, `Memory`,
  `Output`, `Input`, `Random`, `Time`, `Env`, `File`, `System`, `Error`.
- **The standard library** is Mårran source in `app/stdlib`.  It imports
  native modules and other stdlib modules.  Group 1 and most of group 2 live
  here.

The current sentence in `docs/stdlib.md` and `docs/guide/16-stdlib.md` —
"the standard library is a set of native modules, not a file written in
Mårran" — is false under this design and must be replaced.  The native
modules are the primitive layer, not the library.

One consequence is unavoidable: **arrays are primitive**.  `array.marr` can
only be a facade over `Arrays` plus a few Mårran functions; the array type,
literals, indexing and the existing collection functions cannot be
reimplemented in Mårran.  Everything else in groups 1 and 2 is ordinary
Mårran code.

## 2. Constraints the design has to respect

These are properties of `0.2.5.3` that shape the API.  Some of them are
language decisions for later releases; the API below works with the frozen
surface.

1. **The surface is frozen until `0.3.0`.**  No new syntax.  In particular
   there is no module alias (`import maybe as M`) and no qualified-only
   import.
2. **Imports are explicit and import-time conflicts are errors.**  Two
   imports that bring the same name in the same namespace are rejected at the
   import statement, not at the use:
   ```
   import @native                 //| brings Arrays::map
   import maybe [Maybe Some map]  //| error: two imports bring `map`
   ```
   The fix is `as` in one import list:
   ```
   import maybe [Maybe Some map as maybe_map]
   ```
   A qualified use such as `Maybe::map` also requires `map` to be imported
   under some spelling first; it is not a way to avoid the import.
3. **No type classes.**  A container that must order keys stores an explicit
   comparator in the value; the constructors take it and the other operations
   read it.  Nothing is overloaded by type.
4. **Evaluation is lazy.**  Recursive enums are productive; `take` on an
   infinite list or iterator terminates.  Effects inside a value are
   performed when the value is demanded, so an effect handler around a lazy
   constructor does not catch effects stored in its fields (see §16.3).
5. **`show` and `==` are structural, but a function field is not.**  `Map`
   and `Set` store their comparator, so `==` on the record compares closures
   and `show` leaks the function.  They therefore provide `show`/`equal`
   functions; structural `==` is not supported for these two containers in
   `0.2.6`.  The sorted array inside is still printable and comparable.
6. **`Error` is an effect; `Either` is a type.**  They are not the same
   mechanism.  `try` and `under Error` return the type of the handled body;
   they do not turn an `Exception` into an `Either` automatically (§16.3).
7. **Explicit type parameters are mandatory in polymorphic signatures.**
   An implicitly bound backticked type variable in a value that is put into
   an array, pair or record is treated as a value that may hold a cell, so
   the body is charged `Read`:
   ```marr
   funct pair (x `T) : (`T, `T) = (x, x)       //| E0005: Read
   funct pair[T] (x T) : (T, T) = (x, x)       //| accepted
   ```
   Every signature in this document therefore writes `[A B]` explicitly.
   Row variables may stay implicit (``` `R ```), which is how the current
   `apply` example is written.
8. **One namespace for values.**  A module may declare a function and a type
   with one spelling; constructors are values.  The type names below are
   chosen so the type-level names do not collide; the function names do
   collide and are handled by explicit imports (§5.6).

## 3. Layout, headers and imports

```
app/stdlib/
  prelude.marr    module Prelude
  ordering.marr   module Ordering
  maybe.marr      module Maybe
  either.marr     module Either
  array.marr      module Array
  list.marr       module List
  iter.marr       module Iter
  map.marr        module Map
  set.marr        module Set
```

`main.marr` next to them is a small example program, not a module of the
library.

- The file name is what `import` writes: `import maybe` reads `maybe.marr`.
  The header name is what qualified diagnostics and spelling quote: `module
  Maybe`.  Both spellings resolve to the same file.
- Every module has an explicit export list.  Naming an enum also exports its
  constructors, which is how `import maybe [Maybe]` brings `Some` and `None`.
- A module imports only what it uses.  The stdlib itself should not use
  `import @native` wholesale; it should name modules, so a change to the
  native interface is visible in the import line.
- Dependency graph (no cycles):

  ```
  ordering  -> Conv, Numbers, Strings
  maybe     -> Booleans, Error
  either    -> Booleans, Error, maybe
  list      -> Arrays, Numbers, Conv, Booleans, maybe
  iter      -> Arrays, Numbers, Booleans, maybe
  map       -> array, Pairs, Conv, ordering, maybe
  set       -> array, Conv, Booleans, ordering
  prelude   -> ordering, maybe, either
  array     -> Arrays, Numbers, Conv, maybe
  ```

- `app/lib/` is scratch, not part of the library.  Its drafts can be moved to
  `app/stdlib` after the API is accepted; `app/lib/main.marr` is a program,
  not a module of the library.

### 3.1 Loader and packaging

`Loader.searchCandidates` looks next to the importer, then `.`, then the
bundled directories, and `app/stdlib` is now first in that bundled list.  A
program outside the repository finds `import ordering` when the compiler runs
from the repository root; the test suite runs with that working directory.

This is enough while the compiler runs from the repository, but **it is not
enough for a released single-file `marran-exe`**: the release assets contain
one executable, and `app/stdlib` does not travel with it.  Before `0.2.6.0`
the sources must reach the installed binary.  The options are in §19; the
choice is a release decision, not an API decision.

## 4. Conventions

1. **Argument order.**  Comparator first for constructors (`empty cmp`,
   `of_array cmp xs`), function next, container last: `map f xs`,
   `foldl f z xs`.  Operations on `Map`/`Set` read the stored comparator
   instead of taking it.  This matches the native modules (`map f xs`,
   `foldl f z xs`).
2. **Type parameters.**  Explicit `[A B]`.  Use `A B C` for element types,
   `K V` for map keys and values, `L R` for `Either` sides.  A row-polymorphic
   function declares its row as `{| R}` and uses `` `R `` on the arrow and the
   result, e.g. `funct map [A B] {| R} (f A -> `R B) …`.
3. **Rows.**  A function that applies a user function has the row of that
   function on its arrow and on its result:
   ```marr
   funct map[A B] (f A -> `R B) (xs [A]) : `R [B]
   ```
   A comparator is pure: `K -> K -> Ordering`, never effectful.
4. **Partiality.**  A total function that can fail returns `Maybe`.  A
   function whose failure is a program-level contract (an out-of-range index,
   an `unwrap`) performs `Error` and says so in its row.  `List.head` and
   `List.tail` are total and return `Maybe`; `Array.at` stays native and
   performs `Error`; `Array.last` follows `at`.
5. **Constructors.**  Constructors are written `Some 1`, `Left e`,
   `Cons x xs`, `Yield x rest`; patterns write `#Some x`, `#Left e`,
   `#Cons x xs`, `#Yield x rest`.
6. **Naming policy.**  The proposal keeps the natural names (`map`,
   `filter`, `fold`, `empty`, `insert`, ...) in each module, and relies on
   explicit import lists with `as` when two names collide.  The alternative —
   prefixing every stdlib name (`maybe_map`, `list_map`, `map_insert`, ...) —
   is in §20, decision D5.
7. **Export lists.**  Every module lists its functions and types explicitly,
   so adding a helper does not silently enlarge the public surface.

## 5. `prelude`

```marr
module Prelude [
  Maybe Some None is_none is_some
  Either Left Right is_left is_right either
  Ordering LT EQ GT compare_int compare_float compare_string
  is_lt is_eq is_gt
]

import ordering [Ordering LT EQ GT compare_int compare_float compare_string is_lt is_eq is_gt]
import maybe [Maybe Some None is_none is_some]
import either [Either Left Right is_left is_right either]
```

`prelude` is a convenience for the types and the small, unambiguous
eliminators.  It deliberately does **not** re-export `map`, `filter`,
`unwrap`, `expect`, `and_then`, `or_else` or `flatten`:

- `map` and `filter` collide with native `Arrays` and with `List`/`Iter`;
- `unwrap`/`expect` exist in both `Maybe` and `Either` under different
  meanings;
- `and_then`/`or_else` exist in both `Maybe` and `Either`.

A file that wants those names imports the module selectively, with `as`
where needed:

```marr
import prelude [Maybe Some is_none]
import maybe [map as maybe_map unwrap]
import either [map as either_map]
```

`compare_string` is part of `0.2.6`.  It is the only ordering comparator that
is not ordinary Mårran: it wraps the native `Strings.compare` (§6).  The native
primitive ships in the same release, so the prelude can list `compare_string`
unconditionally.

`import prelude` does not make `Maybe::map` available: a qualified spelling
needs the name imported from the defining module.  The prelude is a type and
predicate import, not a namespace.

## 6. `ordering`

```marr
module Ordering [
  Ordering
  compare_int compare_float compare_string
  is_lt is_eq is_gt
  chain reverse
]

import @native Numbers [<]
import @native Strings [compare]
```

```marr
enum Ordering
| LT
| EQ
| GT
```

| Name | Signature | Effects | Meaning |
|---|---|---|---|
| `compare_int` | `Int -> Int -> Ordering` | none | three-way `Int` order |
| `compare_float` | `Float -> Float -> Ordering` | none | three-way `Float` order; NaN policy is D2 |
| `compare_string` | `String -> String -> Ordering` | none | lexicographic, case-sensitive; wraps native `compare` (D1a) |
| `is_lt` | `Ordering -> Boolean` | none | `LT` only |
| `is_eq` | `Ordering -> Boolean` | none | `EQ` only |
| `is_gt` | `Ordering -> Boolean` | none | `GT` only |
| `chain` | `Ordering -> Ordering -> Ordering` | none | first non-`EQ`, else the second; for lexicographic keys |
| `reverse` | `Ordering -> Ordering` | none | `LT <-> GT`, `EQ` unchanged |

`chain` is the building block for multi-field comparators:

```marr
funct compare_point (a Point) (b Point) : Ordering =
  chain (compare_int a@x b@x) (compare_int a@y b@y)
```

`compare_int` is ordinary Mårran (`if < a b then LT else if < b a then GT
else EQ`).  `compare_float` uses `feq`/`<.`; the NaN case has no total answer
without a native `is_nan`, so the release must either document NaN as
unsupported in ordered containers or add a native total comparison (D2).

`compare_string` is the accepted exception (D1).  The current `String` module
offers `seq`/`sneq`, `slen`, `sub`, `++`, `split`, `join`, `trim`, `upper`,
`lower`, `contains` and `replace`, but no character codes and no way to order
two one-character strings, so lexicographic order cannot be written in Mårran.
The accepted fix is one native primitive:

```text
Strings.compare : String -> String -> Int     -- -1, 0 or 1
```

`ordering` wraps it:

```marr
funct compare_string (a String) (b String) : Ordering =
  val o = compare a b;
  if < o 0 then LT else if < 0 o then GT else EQ
```

The contract, now fixed:

- **D1a (accepted):** compare by Unicode code point, case-sensitive.  It is
  total, stable and locale-independent; no case folding and no normalization.
  `"é"` composed and `"e" + combining acute` are different strings and compare
  unequal.  This is the order `[Char]` has.
- The result is `-1` when `a` sorts before `b`, `0` when they are equal, and
  `1` otherwise.
- The native is implemented in `src/Builtins.hs` (name table), `src/Scope.hs`
  (scheme), `src/Interpreter.hs` (implementation), the native reference in
  `docs/stdlib.md`, and a runtime test in `test/ExamplesSpec.hs`.  It is
  compiler work, not stdlib work.

## 7. `maybe`

```marr
module Maybe [
  Maybe
  is_none is_some
  map map_or map_or_else
  and_then or_else flatten filter
  unwrap unwrap_or unwrap_or_else expect
  to_array
]

import @native Booleans [not]
import @native Error [error]
```

```marr
enum Maybe[T]
| None
| Some (val value T)
```

```marr
is_none        : Maybe[A] -> Boolean
is_some        : Maybe[A] -> Boolean

map            : (A -> `R B) -> Maybe[A] -> `R Maybe[B]
map_or         : B -> (A -> `R B) -> Maybe[A] -> `R B
map_or_else    : (() -> `R B) -> (A -> `R B) -> Maybe[A] -> `R B

and_then       : (A -> `R Maybe[B]) -> Maybe[A] -> `R Maybe[B]
or_else        : (() -> `R Maybe[A]) -> Maybe[A] -> `R Maybe[A]
flatten        : Maybe[Maybe[A]] -> Maybe[A]
filter         : (A -> `R Boolean) -> Maybe[A] -> `R Maybe[A]

unwrap         : Maybe[A] -> {Error} A
expect         : String -> Maybe[A] -> {Error} A
unwrap_or      : A -> Maybe[A] -> A
unwrap_or_else : (() -> `R A) -> Maybe[A] -> `R A

to_array       : Maybe[A] -> [A]
```

Semantics:

- `map f None` is `None` and does not call `f`; `map f (Some x)` is
  `Some (f x)`.  In a lazy language the field is not forced until demanded.
- `map_or d f` is `f x` on `Some x` and `d` on `None`.  `map_or_else` takes
  the default as a thunk, so it can perform the row `R` and is not evaluated
  on `Some`.
- `and_then f` chains a fallible step; `or_else d` replaces `None`.
- `flatten` removes one layer; `filter p` turns `Some x` into `None` when
  `p x` is false.
- `unwrap`/`expect` perform `Error`; `expect msg` uses `msg` as the error
  text.  `unwrap` uses the fixed text `cannot unwrap None`.
- `to_array` is `[x]` or `[]`.

The field name `value` is part of the printed form?  No: `show` prints
`Some 5`, not the field name.  The name is documentation and is used by
record-style projection only; it is fixed here for consistency with
`Either`.

## 8. `either`

```marr
module Either [
  Either
  is_left is_right
  map map_left map_right map_left_or map_right_or
  and_then or_else flatten
  either bimap swap
  unwrap_left unwrap_right expect_left expect_right
  unwrap_left_or unwrap_right_or
  to_maybe to_maybe_left from_maybe
]

import @native Booleans [not]
import @native Error [error]
import maybe [Maybe]
```

```marr
enum Either[L R]
| Left  (val value L)
| Right (val value R)
```

```marr
is_left         : Either[L; R] -> Boolean
is_right        : Either[L; R] -> Boolean

map             : (R -> `E C) -> Either[L; R] -> `E Either[L; C]
map_left        : (L -> `E C) -> Either[L; R] -> `E Either[C; R]
map_right       : (R -> `E C) -> Either[L; R] -> `E Either[L; C]
map_left_or     : C -> (L -> `E C) -> Either[L; R] -> `E C
map_right_or    : C -> (R -> `E C) -> Either[L; R] -> `E C

and_then        : (R -> `E Either[L; C]) -> Either[L; R] -> `E Either[L; C]
or_else         : (L -> `E Either[C; R]) -> Either[L; R] -> `E Either[C; R]
flatten         : Either[L; Either[L; R]] -> Either[L; R]

either          : (L -> `E C) -> (R -> `E C) -> Either[L; R] -> `E C
bimap           : (L -> `E C) -> (R -> `E D) -> Either[L; R] -> `E Either[C; D]
swap            : Either[L; R] -> Either[R; L]

unwrap_left     : Either[L; R] -> {Error} L
unwrap_right    : Either[L; R] -> {Error} R
expect_left     : String -> Either[L; R] -> {Error} L
expect_right    : String -> Either[L; R] -> {Error} R
unwrap_left_or  : L -> Either[L; R] -> L
unwrap_right_or : R -> Either[L; R] -> R

to_maybe        : Either[L; R] -> Maybe[R]
to_maybe_left   : Either[L; R] -> Maybe[L]
from_maybe      : L -> Maybe[R] -> Either[L; R]
```

Semantics:

- `Either` is right-biased: `map` is `map_right`.  The explicit `map_left` and
  `map_right` stay for readers who do not want the bias hidden.
- `either on_left on_right` is the eliminator; `bimap` maps both sides.
- `and_then f` continues on `Right`; `or_else f` continues on `Left`;
  `flatten` collapses `Either[L; Either[L; R]]`.
- `swap` exchanges the sides; `flatten` is the only operation that requires
  both sides to have the same error type.
- `to_maybe` discards the left value; `to_maybe_left` discards the right;
  `from_maybe err` maps `None` to `Left err`.
- `unwrap_left`/`unwrap_right` use fixed error texts; `expect_*` takes one.
- `unwrap_*_or` returns the default without effects.

**No `attempt`/`catch` in `0.2.6`.**  A combinator
`(() -> {Error} A) -> Either[String; A]` cannot be written soundly with the
current handler semantics: the handler catches only the effects performed
while the body is forced, and `Right (f ())` does not force `f ()`.  The
probe in §21 shows the error escaping as `E0020`.  If the library wants such
a bridge, the semantics of forcing must be decided first (D8).  `Either` is
for values a function returns explicitly; `Error` is for the effect a
function raises.

## 9. `array`

`array` is a facade.  It re-exports the native array functions under a
documented module name and adds the few functions that are missing and can be
written in Mårran.

```marr
module Array [
  alen empty head tail
  map filter any all
  foldl foldr concat zip
  at take drop
  last find find_index index_of
]

import @native Arrays [
  alen empty head tail
  map filter any all
  foldl foldr concat zip
  at take drop
]
import @native Numbers [- +]
import @native Conv [==]
import maybe [Maybe]
```

```marr
last        : [A] -> {Error} A
find        : (A -> `R Boolean) -> [A] -> `R Maybe[A]
find_index  : (A -> `R Boolean) -> [A] -> `R Maybe[Int]
index_of    : A -> [A] -> Maybe[Int]
```

Semantics:

- The re-exported names keep their native signatures and native behaviour.
  `head`/`tail` are partial on an empty array (`E0020`); `at` performs
  `Error`; `take`/`drop` clamp; `map` is eager; `any`/`all` visit every
  element in this release.
- `last xs` is `at xs (alen xs - 1)`; an empty array performs `Error` with
  `at`'s message.  A `Maybe`-returning `last_or_none` is possible, but it
  duplicates `last`; the native convention is `Error` for an out-of-range
  access.
- `find p xs` returns the first element satisfying `p`, or `None`.  It is
  O(n) and visits elements until the first match.  `find_index` returns the
  index.  `index_of x xs` uses structural `==`.
- `find`/`find_index` preserve the row of the predicate.  They can be
  implemented with `foldl` or recursion over `alen`/`at`; the `at` row would
  add `Error`, so an implementation should use `foldl` with a `Maybe`
  accumulator and stop at the first match, or add a native `find`.  If the
  implementation uses `at`, its signature needs `{Error}` and the API changes;
  this is a point for the implementation review.

The alternative is **no `array` module**: document the native `Arrays` module
directly and add `reverse`/`find` natively when they are needed.  The facade
has a real cost: it duplicates import spellings, it collides with `List` and
`Iter` on `map`/`filter`/`foldl`/..., and it cannot make arrays
implementation-independent.  Decision D9.

## 10. `list`

```marr
module List [
  List
  is_empty cons singleton
  head tail length
  map filter foldl foldr
  append concat reverse
  take drop zip
  any all find elem
  to_array of_array
]

import @native Arrays [concat as array_concat]
import @native Numbers [+ - <]
import @native Conv [==]
import @native Booleans [&& ||]
import maybe [Maybe]
```

```marr
enum List[T]
| Nil
| Cons (val head T) (val tail List#[T])
```

```marr
is_empty   : List[A] -> Boolean
cons       : A -> List[A] -> List[A]
singleton  : A -> List[A]

head       : List[A] -> Maybe[A]
tail       : List[A] -> Maybe[List[A]]
length     : List[A] -> Int

map        : (A -> `R B) -> List[A] -> `R List[B]
filter     : (A -> `R Boolean) -> List[A] -> `R List[A]
foldl      : (B -> A -> `R B) -> B -> List[A] -> `R B
foldr      : (A -> B -> `R B) -> B -> List[A] -> `R B

append     : List[A] -> List[A] -> List[A]
concat     : List[List[A]] -> List[A]
reverse    : List[A] -> List[A]

take       : Int -> List[A] -> List[A]
drop       : Int -> List[A] -> List[A]
zip        : List[A] -> List[B] -> List[(A, B)]

any        : (A -> `R Boolean) -> List[A] -> `R Boolean
all        : (A -> `R Boolean) -> List[A] -> `R Boolean
find       : (A -> `R Boolean) -> List[A] -> `R Maybe[A]
elem       : A -> List[A] -> Boolean

to_array   : List[A] -> [A]
of_array   : [A] -> List[A]
```

Semantics:

- `head`/`tail` are total and return `Maybe`; `head Nil` is `None`, `tail Nil`
  is `None`.
- `length`, `append`, `concat`, `reverse`, `to_array` and `foldl` are strict
  in the spine and diverge on an infinite list.  `map`, `filter`, `take`,
  `drop` and `zip` are productive; `take n` on an infinite list terminates.
- `foldl f z xs` is `f (... (f z x1) ...) xn`; `foldr f z xs` associates to
  the right.  Both preserve the row of `f`.
- `append` is O(length of the left list); `reverse` is O(n); `to_array` is
  O(n).  The natural definitions build a new list; no destructive update is
  promised.
- `zip` stops at the shorter list.
- `take n` with `n <= 0` is `Nil`; `drop n` with `n <= 0` is the original
  list.  This matches `Iter`.
- `elem` uses structural `==`.  A comparator-based membership belongs to
  `Set`, not to `List`.
- `of_array` is lazy in the array elements: it walks the array and builds
  the list.  An empty array is `Nil`.
- `show`/`==` on a list are structural.  On an infinite list both diverge;
  this is documented, not prevented.

## 11. `iter`

```marr
module Iter [
  Iter
  of_array repeat
  map filter take drop zip
  to_array
  foldl any all find
]

import @native Arrays [concat as array_concat]
import @native Numbers [- <]
import @native Booleans [&& ||]
import maybe [Maybe]
```

```marr
enum Iter[T]
| Done
| Yield (val item T) (val rest Iter#[T])
```

```marr
of_array   : [A] -> Iter[A]
repeat     : A -> Iter[A]

map        : (A -> `R B) -> Iter[A] -> `R Iter[B]
filter     : (A -> `R Boolean) -> Iter[A] -> `R Iter[A]
take       : Int -> Iter[A] -> Iter[A]
drop       : Int -> Iter[A] -> Iter[A]
zip        : Iter[A] -> Iter[B] -> Iter[(A, B)]

to_array   : Iter[A] -> [A]
foldl      : (B -> A -> `R B) -> B -> Iter[A] -> `R B
any        : (A -> `R Boolean) -> Iter[A] -> `R Boolean
all        : (A -> `R Boolean) -> Iter[A] -> `R Boolean
find       : (A -> `R Boolean) -> Iter[A] -> `R Maybe[A]
```

Semantics:

- `Iter` is a lazy stream: `Yield x rest` carries the value and the rest of
  the stream; `Done` ends it.  `repeat x` is infinite and is the standard
  laziness test: `take 3 (repeat 7)` is finite.
- `of_array` walks the array; it is finite.
- `map`, `filter`, `take`, `drop` and `zip` are productive.  `take n` on an
  infinite stream terminates; `drop n` is strict in `n` and lazy in the
  stream.  With `n <= 0`, `take n` is `Done` and `drop n` is the original
  stream.
- `to_array`, `foldl`, `all` (when every element is true) and `find` (when no
  element matches) diverge on an infinite stream.  `any` and `find` can
  terminate early.
- The protocol is a **step enum**, not a record of functions.  A record with
  a `next : () -> ...` field would hide the row of the step, would break
  `show`/`==`, and would need mutable state or a closure to advance.  The
  enum is pure, structural, and works with the lazy evaluator.  Decision D4.
- **Effectful generators are not in `0.2.6`.**  A stream that reads input
  would have to carry a pending row (`Iter[A]@R`) and would need every
  combinator to preserve it.  That is a separate type-system question; the
  first release covers pure streams built from arrays and `repeat`.
  Decision D10.

## 12. `map`

```marr
module Map [
  Map
  empty singleton
  insert lookup member delete
  size keys values
  to_array of_array
  map filter fold
  union
  show equal
]

import @native Pairs [fst snd]
import @native Conv [== != show as show_value]
import ordering [Ordering]
import maybe [Maybe map as map_maybe is_some]
import array [find alen concat map foldl filter]
```

```marr
type Map[K V] = #{
  val cmp K -> K -> Ordering;
  val m [K, V]
}
```

The representation is a **sorted array of pairs plus the key comparator**,
ascending by `cmp`, with no duplicate keys.  The comparator is stored in the
value; the constructors take it and the other operations read it.  `Map` is a
transparent alias in this release, so a caller can still see the record
fields; `0.3.1` makes it opaque.  A function field has no structural `show`
or `==`, so those two operations are the functions below, and `show` prints
the sorted array of pairs without the comparator.  A balanced tree can
replace the array later behind the same signatures (D3).

```marr
empty       : (K -> K -> Ordering) -> Map[K; V]
singleton   : (K -> K -> Ordering) -> K -> V -> Map[K; V]

insert      : K -> V -> Map[K; V] -> Map[K; V]
lookup      : K -> Map[K; V] -> Maybe[V]
member      : K -> Map[K; V] -> Boolean
delete      : K -> Map[K; V] -> Map[K; V]

size        : Map[K; V] -> Int
keys        : Map[K; V] -> [K]
values      : Map[K; V] -> [V]

to_array    : Map[K; V] -> [(K, V)]
of_array    : (K -> K -> Ordering) -> [(K, V)] -> Map[K; V]

map         : (K -> V -> `R W) -> Map[K; V] -> `R Map[K; W]
filter      : (K -> V -> `R Boolean) -> Map[K; V] -> `R Map[K; V]
fold        : (B -> K -> V -> `R B) -> B -> Map[K; V] -> `R B

union       : Map[K; V] -> Map[K; V] -> Map[K; V]

show        : Map[K; V] -> String
equal       : Map[K; V] -> Map[K; V] -> Boolean
```

Semantics:

- `empty cmp` is `[]`; `singleton cmp k v` is `[(k, v)]`.
- `insert k v m` replaces the value if `m@cmp k k2` is `EQ`; otherwise it
  inserts in order.  The comparator decides key identity; structural `==` is
  not used for keys.
- `lookup` returns `Some v` or `None`; `member` is `is_some (lookup ...)`;
  `delete` is a no-op when the key is absent.
- `keys`, `values`, `to_array` and `fold` visit keys in ascending order.
  `size` is `alen m` and is O(1).
- `of_array cmp ps` inserts every pair, so the last duplicate wins; it is
  O(n²) with this representation.  `to_array` is the identity on the sorted
  array.
- `map f m` applies `f` to every value and keeps the key order; the stored
  comparator is the key comparator, so the result stays sorted.  `filter p`
  keeps pairs whose predicate is true; `fold f z` folds in ascending key
  order.  All three preserve the row of their function.  `map` and `filter`
  build the result through `insert`, because a `Map` has pure elements: the
  effects of `f`/`p` are paid at the call, not deferred into the pairs.
  O(n²).
- `union a b` starts from `b` and inserts every pair of `a` that is not
  already present, so `b` wins on a duplicate key and the result keeps
  `b@cmp`.  If the two maps use different comparators, the result uses
  `b@cmp`.  O(n²); a merge over two sorted arrays is a later optimisation
  behind the same signature.
- `lookup` is written as a linear scan to keep the signature pure.  Binary
  search would be O(log n) but `at` performs `Error`; a native
  `at`-without-error or a recursive array-pattern walk would be needed.  The
  API does not promise a complexity until the implementation decides.
- `show r` is `show_value r@m`, e.g. `[(1, a), (2, b)]`; `equal a b` compares
  the arrays structurally and ignores the comparators.  Do not use `==` on a
  `Map` value: it compares the function field and is false for otherwise
  equal maps.
- `parse with [Map#[Int; String]]` would parse an array of pairs and would
  not check the ordering; do not advertise `parse` for `Map` in this release.

## 13. `set`

```marr
module Set [
  Set
  empty singleton
  insert member delete
  size
  to_array of_array
  union intersection difference subset
  map filter fold
  show equal
]

import @native Conv [== show as show_value]
import @native Booleans [not &&]
import ordering [Ordering]
import array [filter foldl alen concat]
```

```marr
type Set[T] = #{
  val cmp T -> T -> Ordering;
  val ts [T]
}
```

The representation is a sorted array plus the comparator, ascending by `cmp`,
with no duplicates.  `Set` is the key-only counterpart of `Map`; the same
reasoning about the stored comparator and the `show`/`equal` functions
applies.

```marr
empty       : (T -> T -> Ordering) -> Set[T]
singleton   : (T -> T -> Ordering) -> T -> Set[T]

insert      : T -> Set[T] -> Set[T]
member      : T -> Set[T] -> Boolean
delete      : T -> Set[T] -> Set[T]

size        : Set[T] -> Int

to_array    : Set[T] -> [T]
of_array    : (T -> T -> Ordering) -> [T] -> Set[T]

union       : Set[T] -> Set[T] -> Set[T]
intersection: Set[T] -> Set[T] -> Set[T]
difference  : Set[T] -> Set[T] -> Set[T]
subset      : Set[T] -> Set[T] -> Boolean

map         : (U -> U -> Ordering) -> (T -> `R U) -> Set[T] -> `R Set[U]
filter      : (T -> `R Boolean) -> Set[T] -> `R Set[T]
fold        : (B -> T -> `R B) -> B -> Set[T] -> `R B

show        : Set[T] -> String
equal       : Set[T] -> Set[T] -> Boolean
```

Semantics:

- `insert x s` is a set union of one element; a duplicate is a no-op.
- `union a b` starts from `a` and inserts every element of `b`, so the
  result keeps `a@cmp`.
- `intersection a b` and `difference a b` filter `a` by membership in `b`
  using `b@cmp`; the result keeps `a@cmp`.  `subset a b` checks every element
  of `a` against `b` using `b@cmp`.  This keeps the operations meaningful
  when the two sets were built with different comparators.
- `of_array cmp xs` inserts every element, so duplicates collapse; O(n²).
- `map cmpU f s` can collapse values: `f` may map two distinct inputs to the
  same `U`, and the result is a set, so the duplicate disappears.  The
  comparator for `U` is required because the result must stay sorted.
- `filter p` builds the result through `insert`, so the effects of `p` are
  paid at the call; it preserves the sorted order.  O(n²).  `fold` visits in
  ascending order.
- `show s` is `show_value s@ts`, e.g. `[1, 2, 3]`; `equal a b` compares the
  arrays structurally and ignores the comparators.  Do not use `==` on a
  `Set` value: it compares the function field.

## 14. Effects and rows at a glance

| Module | Pure | Row-polymorphic | `Error` |
|---|---|---|---|
| `ordering` | all | — | — |
| `maybe` | `is_none`, `is_some`, `unwrap_or` | `map`, `map_or*`, `and_then`, `or_else`, `filter`, `unwrap_or_else` (default) | `unwrap`, `expect` |
| `either` | `is_left`, `is_right`, `flatten`, `swap`, `unwrap_*_or`, `to_maybe*`, `from_maybe` | `map*`, `and_then`, `or_else`, `either`, `bimap` | `unwrap_*`, `expect_*` |
| `array` | re-exported native names as documented | `find`, `find_index` | `last`, native `at` |
| `list` | constructors, `head`, `tail`, `length`, `append`, `concat`, `reverse`, `take`, `drop`, `zip`, `elem`, `to_array`, `of_array` | `map`, `filter`, `foldl`, `foldr`, `any`, `all`, `find` | — |
| `iter` | constructors, `of_array`, `repeat`, `take`, `drop`, `zip` | `map`, `filter`, `foldl`, `any`, `all`, `find` | — |
| `map` | constructors, `size`, `keys`, `values`, `to_array`, `of_array`, `show`, `equal` | `map`, `filter`, `fold` | — |
| `set` | constructors, `size`, `to_array`, `of_array`, `union`, `intersection`, `difference`, `subset`, `show`, `equal` | `map`, `filter`, `fold` | — |

No group-1 or group-2 function performs `Output`, `Input`, `File`, `Random`,
`Time`, `Env` or `System`.  Those modules are imported by the caller when a
callback needs them; the row variable carries the effect through
`map`/`filter`/`fold`.

## 15. Strictness and complexity

| Function group | Strict in | Diverges on an infinite input |
|---|---|---|
| `List.map`, `filter`, `take`, `drop`, `zip` | the demanded prefix | no |
| `List.length`, `append`, `concat`, `reverse`, `to_array`, `foldl` | the whole spine | yes |
| `List.foldr` | depends on `f`; a strict `f` is strict | yes for a strict `f` |
| `Iter.map`, `filter`, `take`, `drop`, `zip` | the demanded prefix | no |
| `Iter.to_array`, `foldl`, `all` | the whole stream | yes |
| `Iter.any`, `find` | until the first answer | no, when an answer is found |
| `Map`/`Set` operations | the whole container | the container is finite |

Complexities under the sorted-array representation:

| Operation | Cost |
|---|---|
| `Map.empty`, `singleton`, `size`, `to_array` | O(1) |
| `Map.lookup`, `member` | O(n) in the linear scan (O(log n) with binary search) |
| `Map.insert`, `delete` | O(n) |
| `Map.of_array`, `union` | O(n²) |
| `Map.map`, `filter` | O(n²) through `insert` |
| `Map.fold`, `keys`, `values`, `show`, `equal` | O(n) |
| `Set` insert/member/delete | O(n) |
| `Set` union/intersection/difference | O(n²) with the simple implementation |
| `Set.of_array` | O(n²) |
| `Set` map/filter | O(n²) through `insert` |
| `Set` fold, `show`, `equal` | O(n) |

A balanced tree or a merge-based implementation can improve these later
without changing the signatures, as long as the observable `show`/`equal`
behaviour is acceptable (D3).

## 16. Implementation notes and pitfalls

### 16.1 Explicit type parameters

Use `[A B]`, never a bare backticked type variable in a generic signature.
The checker treats an implicitly bound type variable as possibly holding a
cell; putting such a value into an array or pair charges `Read`, and the
declared pure row rejects the body.  This was verified with the `0.2.5.3`
binary:

```marr
funct pair (x `T) : (`T, `T) = (x, x)   //| E0005: the body performs Read
funct pair[T] (x T) : (T, T) = (x, x)   //| accepted
```

Row variables are different: `` `R `` in `` f A -> `R B `` is implicitly bound
and works with explicit type parameters.

### 16.2 Building arrays

There is no `push` and no in-place append.  A recursive function that builds
an array prepends with `Arrays::concat [[x], rest]`, which is O(n) per step.
For `List.to_array`, `Map.keys` and `Map.values` this is acceptable for
`0.2.6`; a native `concat`-based builder or a native `cons` is a later
optimisation.  Do not promise linear time for these functions.

### 16.3 Handlers, `try` and lazy constructors

`try` catches effects performed while the handled body is forced.  It does
not catch an effect stored in a lazy field:

```marr
funct bad () : {Error} Int = / 1 0

//| This does not catch the division: `Right (bad ())` is a constructor.
funct attempt[T] (f () -> {Error} T) : Either[String; T] =
  try {u = Right (f ())} {msg = Left msg}
```

`show (attempt bad)` surfaces `E0020` at the division, outside the handler.
A bridge to `Either` would need `force` (which is over-strict and cannot
force functions) or a change to handler semantics.  This is why `attempt` is
not part of the API (D8).

### 16.4 Negative literals

`-1` parses as the partial application `- 1`, not as a negative literal.  In
the library write `neg 1` or `0 - 1`.  The probe hit this in a `try` handler
and produced a confusing type error.

Decision 2026-12-15: negative numeric literals are admitted in `0.3.x`
together with FFI.  The spelling — a signed literal versus a unary minus — is
still open and belongs to the language owner; this section describes `0.2`,
where `neg n` remains the only form.

### 16.5 Import collisions

Every module here exports `map`, `filter`, `insert` or `empty` under a
natural name, and those names collide with native `Arrays` and with each
other.  The library's own modules must import selectively:

```marr
import @native Arrays [concat as array_concat]
import maybe [Maybe]
```

and the documentation must show the same style.  A file that writes
`import @native` and then imports a stdlib module with `map` must rename it:

```marr
import @native
import maybe [Maybe Some map as maybe_map]
```

This is the strongest argument for the alternative naming policy (D5).

## 17. Documentation changes

1. `docs/stdlib.md`: replace "the standard library is a set of native
   modules" with the two-layer statement.  Add a "Native modules" section for
   the existing tables; add a "Standard library" section for the Mårran
   modules with signatures, effects, strictness and examples.
2. `docs/guide/16-stdlib.md`: the map of the library, the import style, and
   one worked example per group.  Keep the native layer described as the
   primitive layer.
3. `docs/guide/05-modules.md`: add the `as` idiom and the import-time
   collision rule; show `import maybe [Maybe map as maybe_map]`.
4. `docs/index.md`: mention that the guide's library is written in Mårran and
   that the native modules are primitives.
5. `docs/stdlib.md` and the guide must not claim `Map`/`Set` are O(log n) or
   that `attempt`/`catch` exists.  State the stored-comparator/sorted-array
   cost, the `show`/`equal` functions, and the absence of the `Error` bridge.
6. `ROADMAP.md` and `TODO.md`: mark the API frozen after the decisions in
   §20, and record the packaging decision.
7. Every signature in the reference should be checked against the source by
   a test; the roadmap's "generated and checked against `Builtins.names`/
   `Scope`" sentence applies to native modules.  For Mårran modules the
   compiler itself checks the signatures when the doc examples are compiled.

## 18. Tests

- `test/StdlibSpec.hs` (or extend `ExamplesSpec`): compile a small `Main`
  per module and assert stdout, in the style of `GuideSpec`.
- `Maybe`/`Either`: map, default, chaining, `None`/`Left` paths, `Error`
  messages from `expect`.
- `List`/`Iter`: `to_array (of_array xs) == xs`; `take 3 (repeat 7)`;
  `map`/`filter` on an infinite stream; `zip` with unequal lengths.
- `Map`/`Set`: sorted invariant, duplicate replacement/collapse, delete
  absent key, `of_array` duplicates, `union` precedence (`b` wins for `Map`,
  `a` keeps its comparator for `Set`), different comparators for the two
  operands, `map`/`filter`/`fold` order.
- `show`/`equal` for `Map`/`Set`, and `show`/`==` for every new type:
  `Some 5`, `Left x`, `Cons 1 Nil`, `[(1, a)]`, `[1, 2]`.  Do not add
  `show` tests for infinite values.  Do not compare `Map`/`Set` with `==`.
- Property tests: `Map` lookup after insert, `Set` membership after union,
  `List` round trip, `Iter` prefix.
- Doc tests: every `marr` block in the new reference is compiled and run.
- Performance: a benchmark per container once the representation is fixed;
  the roadmap now schedules them with `0.2.7.2`.

## 19. Packaging

The release assets are single executables.  A stdlib under `app/stdlib`
will not be found by a downloaded `marran-exe` unless one of these is done:

1. **Embed the sources in the executable.**  Read `app/stdlib/*.marr` at
   build time into a `Map FilePath Text` and let `readGraph` fall back to it.
   This preserves the single-file distribution and needs no runtime layout.
   It adds a build step or a Template Haskell dependency; the loader change
   is small.
2. **Ship a directory next to the executable.**  Change the release archive
   to contain `marran-exe` and `lib/marran/*.marr`, and resolve the directory
   relative to the executable.  This changes the release asset layout and the
   smoke test.
3. **Data files plus `Paths_Marran`.**  Good for `stack install`/Cabal
   installs, but not for a bare downloaded executable.  Combined with (2) it
   covers both.

Accepted: (1).  The current distribution is one binary per platform, and the
embedded map keeps it that way.  The build step and the loader fallback are
part of `0.2.6.0`, not a later release.  Revisit only if the release grows an
archive anyway.

The implementation is `src/StdlibSources.hs`.  A Template Haskell splice reads
`app/stdlib` at compile time, registers every file with `addDependentFile` so
editing a module rebuilds the library, and embeds a `Map FilePath Text`.  The
files are listed in `extra-source-files`, so an sdist carries what the splice
reads; `template-haskell` is a library-only dependency.  `src/Loader.hs` looks
in the map only after the search on disk finds nothing, so a file next to the
program or in a bundled directory still wins.

## 20. Decisions (accepted 2026-12-02; D3/D13 revised 2026-12-03)

The maintainer chose every row below.  D1, D3, D4, D5, D9 and D11 were chosen
explicitly; the rest keep the proposal's default and can still be revisited
without changing the accepted surface.  D1a is the one point left open.  The
2026-12-03 revision moved the `Map`/`Set` comparator into the value and
replaced structural `show`/`==` for those two containers with `show`/`equal`;
D13 now records the stored comparator instead of the parameter.

| # | Decision | Accepted |
|---|---|---|
| D1 | String ordering | Add one native `Strings.compare : String -> String -> Int` returning `-1`, `0` or `1`; `Ordering.compare_string` wraps it. Unblocks `Map[String V]`, `Set[String]` and a later `sort`. |
| D1a | String collation | Code point, case-sensitive, no normalization; total and locale-independent. |
| D2 | Float/NaN ordering | Document NaN as unsupported in ordered containers for `0.2.6`; `compare_float` is not advertised as total on NaN. Revisit with a native total comparison. |
| D3 | `Map`/`Set` representation | Record with the comparator and a sorted array behind a transparent alias (`#{val cmp ...; val m/ts ...}`); `show`/`equal` functions instead of structural `==`; O(n) operations. `0.3.1` makes the type opaque. A tree can replace the array behind the same signatures. |
| D4 | `Iter` protocol | Step enum `Done`/`Yield`; no record of functions. |
| D5 | Naming policy | Natural names + selective imports with `as`. No prefixes. |
| D6 | `prelude` scope | Types, constructors, predicates, comparators, `either`; no `map`/`unwrap`/`and_then`. |
| D7 | `List.head`/`tail` | `Maybe`; `Array.head`/`tail` stay native and partial as documented. |
| D8 | `Error` → `Either` bridge | Postponed. `Either` is explicit; `Error` is the effect. Revisit with forcing semantics. |
| D9 | `array` module | Facade over native `Arrays`, adding `last`/`find`/`find_index`/`index_of`. |
| D10 | Effectful iterators | Pure streams only in `0.2.6`; pending-row streams later. |
| D11 | Packaging | Embed the stdlib sources in the executable (§19), part of `0.2.6.0`. |
| D12 | `Map`/`Set` operation set | The set in §12/§13. Add more only with a use case. |
| D13 | `Map`/`Set` comparator | Stored in the container.  The constructors (`empty`, `singleton`, `of_array`) take one; `insert`/`lookup`/`member`/`delete`/`filter`/`fold` read it.  `Map.map` keeps the key comparator; `Set.map` takes the result comparator; `Map.union` keeps `b@cmp`; `Set.union` keeps `a@cmp`. |
| D14 | `compare_bool`/`compare_pair` | Not in `0.2.6`; `chain` covers multi-field records. |
| D15 | File/module spelling | Lowercase file, capitalised header (`maybe.marr`, `module Maybe`). `import` uses the file spelling. |

### The 0.3.1 direction

The comparator is already stored in `0.2.6`; `0.3.1` only makes `Map` and
`Set` opaque:

```marr
// the representation, private behind the opaque type
type MapRep[K V] = #{val cmp K -> K -> Ordering; val m [K, V]}
```

The API then stops exposing the record fields, so callers cannot forge a map
or depend on the array inside.  The signatures stay as in §12/§13, including
`show`/`equal`; the constructors (`empty cmp`, `of_array cmp`) keep taking the
comparator.  `Ord` at `0.3.3` may supply a default dictionary
(`empty_ord`), but the stored comparator stays, because it allows two
orderings for one key type without a newtype wrapper.

## 21. Probe evidence

The signatures and the risky constructs were compiled with the `0.2.5.3`
binary in a temporary directory (not part of the repository):

- multi-parameter aliases and enums (`type Map[K V] = #{val cmp K -> K -> Ordering; val m [K, V]}`,
  `enum Either[L R]`) parse and type-check;
- explicit type parameters avoid the `Read` charge; implicit backticked ones
  do not;
- a `Prelude` that re-exports `Maybe`/`Either`/`Ordering` and their
  constructors works, including `import prelude [Maybe Some]`;
- `Array` re-exporting native names works, and `last` adds a Mårran function;
- `Iter` with `repeat` and `take` is productive: `[7, 7, 7]`;
- `Map`/`Set` with the stored comparator work: `of_array` sorts, `insert`
  replaces or inserts in order, `union` lets the second map win, `filter`
  pays its effects at the call, and `show`/`equal` ignore the comparator
  field; the probes printed `[(1, a), (2, B), (3, c)]`, `Some B`, `None`,
  `3`, `[1, 2, 3]` and `[(2, R), (5, E), (6, F)]` for the union;
- two imports that bring `map` are a hard import-time error, even with the
  native scope;
- `try` catches a division in a forced numeric result but not an effect
  stored in a lazy `Right` field; the error escapes as `E0020`;
- `Strings.compare` did not exist in `0.2.5.3`; it was added with this design
  and is covered by a runtime test.  The test includes a pair whose code-point
  order differs from UTF-16 code-unit order, so the collation is pinned.

## 22. Suggested implementation order

1. ~~Native `Strings.compare`: name table, scheme, interpreter, docs and a
   unit test.~~  Done (§6).
2. `ordering`: the type, `compare_int`, `compare_string`, predicates,
   `chain`, `reverse`; tests.  D2 decides what the reference says about NaN.
3. `maybe`: type and functions; tests including `Error` paths.
4. `either`: type and functions; tests.
5. `prelude`: re-exports; test with a small program.
6. `list`: type and functions; laziness tests.
7. `iter`: type and functions; infinite-stream tests.
8. `map` and `set` (one representation, shared review of the comparator
   calls and the sorted invariant); property tests.
9. `array` facade (D9).
10. Documentation and doc tests (`0.2.6.0`); benchmarks moved to `0.2.7.2`.
11. Packaging (D11) and the `0.2.6.0` release.

The API can be frozen after steps 2–5 (group 1); group 2 can still change its
representation behind the signatures until the benchmarks in `0.2.7.2`.
