# Arrays and the collection functions

An array is an ordered, homogeneous collection.  Its type is `[T]`, and its
elements are indexed from zero.  Arrays are values: the collection functions
return a new array rather than changing the one they were given.

## 1. Literals and types

```marr
val xs = [1, 2, 3, 4];   //| [Int]
val words = ['one', 'two'];
val none = [];           //| [T] for whatever T the context needs
```

The empty array is polymorphic until the context fixes its element type.  A
literal may have a trailing comma.  Elements are separated by commas, and every
element must have the same type; `[1, 'two']` is a type error.

Three forms build arrays directly.  A comprehension filters and transforms an
existing array eagerly:

```marr
val evens = [ x | x in [1, 2, 3, 4, 5, 6] if == 0 (% x 2) ];  //| [2, 4, 6]
val pairs = [ (x, y) | x in [1, 2] | y in [3, 4] ];           //| [(1, 3), (1, 4), (2, 3), (2, 4)]
```

With several generators, each `|` introduces another nested loop from left to
right.  A generator's optional `if` belongs to that generator and sees its own
pattern and all earlier patterns; a false guard skips the rest of that
iteration, including later sources:

```marr
val filtered = [ y | x in [1, 2, 3] if x `<` 3 | y in [x, x `*` 10] if y `>` 1 ];
//| [10, 2, 20]
```

A spread inserts the elements of another array shallowly, sharing their cells:

```marr
val joined = [... [1, 2], ... [3, 4]];   //| [1, 2, 3, 4]
```

A range literal `[start, step; bound]` builds a finite inclusive sequence of
`Int` or `Float` values; it is sugar for `Arrays::range` / `Arrays::range.`
and carries `Error`:

```marr
val up = [0, 2; 6];          //| [0, 2, 4, 6]
val down = [4, -1; 0];       //| [4, 3, 2, 1, 0]
val halves = [0.0, 0.5; 1.0]; //| [0.0, 0.5, 1.0]
```

The three operands of a range literal are evaluated once from left to right
and checked when the literal is forced.  A zero step performs `Error`; a
`Float` range also rejects `NaN`, `Infinity` and `-Infinity` with `Error`, so
`try` and `under Error` can catch invalid ranges.  There are no infinite
arrays: infinite sequences belong to `Iter`.

## 2. The example

```marr
--8<-- "app/marr/guide/12-arrays/arrays.marr"
```

```text
--8<-- "app/marr/guide/12-arrays/arrays.out"
```

The lines exercise the whole array module:

| Call | Result |
|---|---|
| `length xs` | `4` |
| `at xs 1` | `2`, the element at index 1 |
| `map {x = * x 2} xs` | `[2, 4, 6, 8]` |
| `filter {x = == 0 (% x 2)} xs` | `[2, 4]` |
| `foldl + 0 xs` | `10`, left to right |
| `foldr + 0 xs` | `10`, right to left |
| `zip xs ['a', 'b']` | `[(1, a), (2, b)]` |
| `fst (1, 'one')` | `1` |
| `take 2 xs` | `[1, 2]` |
| `drop 2 xs` | `[3, 4]` |
| `concat [[1], [2, 3]]` | `[1, 2, 3]` |
| `head xs` | `1` |
| `tail xs` | `[2, 3, 4]` |
| `empty []` | `true` |
| `[x | x in xs if == 0 (% x 2)]` | `[2, 4]` |
| `[... [1, 2], ... [3, 4]]` | `[1, 2, 3, 4]` |
| `[0, 2; 6]` | `[0, 2, 4, 6]` |
| `range 0 1 3` | `[0, 1, 2, 3]` |
| `init 3 'a'` | `[a, a, a]` |
| `make 4 {i = * i i}` | `[0, 1, 4, 9]` |

`map`, `filter`, `any` and `all` take a function.  A lambda infers its
parameter from the array, so `{x = * x 2}` is enough; a named function works
too, as in `map show`.

## 3. Folds

`foldl f z xs` applies `f` from the left:

```text
f (f (f z x1) x2) x3
```

`foldr f z xs` applies it from the right:

```text
f x1 (f x2 (f x3 z))
```

For addition the two agree.  For subtraction or string building they do not,
and the choice is part of the algorithm.  `foldl` is the usual choice for a
left-to-right accumulator; `foldr` matches a recursive definition that
consumes the head first.

On an empty array, `any` is `false` and `all` is `true`, as in the usual
quantifier convention.  Both stop as soon as the answer is known -- `any`
after the first `true`, `all` after the first `false` -- so a predicate with
an effect runs only for the elements up to that point.

## 4. Indexing and bounds

`at xs i` is zero-based.  An index outside the array is reported through the
`Error` effect:

```text
`at`: index 5 is out of range for an array of 1 element
```

A program can catch it with `try` or `under Error`, or let it reach the
bottom handler and become diagnostic `E0020`.  The `Error` effect is part of
`at`'s type, so a caller that uses `at` names `Error` in its row even when the
index is known to be in range.

`head` and `tail` report an empty array through `Error` as well, with the
messages `` `head` of an empty array `` and `` `tail` of an empty array ``.
The effect is part of their type, so a row that uses either one names `Error`
even when the array is known to be non-empty; a caller may catch the failure
or let it reach the bottom handler.  Test with `empty` or match on `[]` when
an empty array is expected and no failure should be reported.

`take n xs` and `drop n xs` clamp: a negative count is treated as zero, and a
count past the end takes or drops everything.  They return a new array.

## 5. Building arrays

There is no `push` and no in-place append.  Build the result with the functions
that return arrays:

```marr
val doubled = map {x = * x 2} xs;
val evens = filter {x = == 0 (% x 2)} xs;
val all = concat [doubled, evens];
```

`prepend x xs` and `append x xs` add one element to the front or the back and
return a new array.  Both copy the array, so growing a result one element at a
time costs a copy per element.  When a loop builds a large array, collect the
elements in a `List` and convert once with `List.to_array`.

`zip` stops at the shorter input, so `zip [1, 2, 3] ['a']` has one pair.
`concat` expects an array of arrays; a mismatched element type is a type error.

The `array` module also has two constructors.  `init n x` repeats one value `n`
times eagerly and stores the same value/cell in every element, so a mutation
through one mutable element is visible through all of them; `make n f` calls
`f` with `0 .. n - 1` from left to right and builds a distinct result for each
index.  Both are total: `n <= 0` gives `[]` without evaluating `x` or `f`:

```marr
import array [init make]

val sevens = init 3 7;                 //| [7, 7, 7]
val squares = make 4 {i = * i i};      //| [0, 1, 4, 9]
```

`list` and `iter` export the same `init` and `make` constructors.  The list
constructors are eager like the array ones; the iterator constructors are
lazy and call `f` or evaluate `init`'s shared value only when an item is
demanded.

## 6. Effects in elements

An array may contain values whose evaluation performs effects.  The element row
is part of the array type, and `map` charges the row of the function it applies:

```marr
funct print_all (xs [Int]) : {Output} () =
  map sayn xs
```

`map sayn []` performs nothing, because there is no element to apply `sayn` to.
Chapter 14 explains the rows; chapter 16 lists the signatures.

## 7. Next

Chapter 13, *Generics and row polymorphism*, generalises the functions and
types used so far.
