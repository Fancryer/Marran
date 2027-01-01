# Enumerations and pattern matching

An enumeration declares a fixed set of constructors.  A value carries one
constructor and, optionally, fields.  `match` inspects the constructor and
binds the fields; it is the only way to take an enumeration apart.

## 1. Declaring an enumeration

```marr
enum Maybe [a] | None | Some (value a)
```

`Maybe` takes one type parameter.  `None` has no fields; `Some` has one field
called `value` of type `a`.  A constructor field's `val` qualifier is optional
and the default; write `var` or `imm` when the field needs another mutability.
A constructor is used like a function in an expression:

```marr
Some 5 //| a Maybe#[Int]
None //| a Maybe#[Int], if the context fixes the parameter
```

The `#` is not part of a constructor expression; it belongs to the pattern that
matches one.  A type argument uses `#[...]`: `Maybe#[Int]`, `Box#[String]`.

An enumeration type is recursive when a field mentions the enumeration itself,
as `Expr` does in chapter 18.  The checker accepts the recursion and the
interpreter builds values of any finite depth.

## 2. Matching

```marr
funct from_default (m Maybe#[Int]) (d Int) : Int =
  match (m) to | #Some x => x | #None => d
```

The clauses are checked from top to bottom.  A constructor pattern names the
constructor after `#` and gives a pattern for each field.  A clause without a
wildcard is a claim that it covers a value; a `match` that leaves a
constructor out is `E0021`.

A field declared `var` is mutable through its pattern binder:

```marr
match b to | #MkBox x => (x := 3; ())
```

After this clause the field of `b` holds `3`, so another match on `b` sees it.
Reading `x` costs `Read` and assigning it costs `Rebind`; the right-hand side of
an assignment sees the old value, as `var` does.  A binder of a `val` field is
immutable, and assigning it is `E0008`.  When a pattern destructures a `var`
field, an alias around the pattern keeps the mutable field binding: in
`#MkBox ((a, b) as whole)` the name `whole` can be assigned to replace the
field.  A record pattern field follows the same rule; chapter 10 §5 shows
`#{count; ...}` updating a `var` field.

The example combines two enumerations:

```marr
--8<-- "app/marr/guide/11-enums/maybe.marr"
```

```text
--8<-- "app/marr/guide/11-enums/maybe.out"
```

`Some 5` prints as `Some 5`, `None` as `None`.  `from_default` returns `7` for
`Some 7` and `0` for `None`.

## 3. The pattern language

`match` supports more than constructor patterns.  This example uses the common
forms:

```marr
--8<-- "app/marr/guide/11-enums/matching.marr"
```

```text
--8<-- "app/marr/guide/11-enums/matching.out"
```

The parts are:

| Pattern | Matches |
|---|---|
| `0` | that literal value |
| `1 2 3 as small` | any of the alternatives, binding the matched value to `small` |
| `n if < n 0` | any `n` for which the guard is true |
| `_` | anything, binding nothing |
| `(n, label)` | a pair, binding both components |
| `[]` | the empty array |
| `[x]` | an array of exactly one element |
| `[x y]` | an array of exactly two |
| `[x; rest]` | at least one: `x` is the head, `rest` the tail |
| `#{x; y = p; ...}` | a record with the named fields; exact without `...`, partial with `...` |
| `val expected` | a value structurally equal to `expected` |

Record patterns are described in chapter 10 §5: a field is `name` or
`name = pattern`, the exact form requires all fields, and a trailing `...`
makes the pattern partial.  A `var` field binder is a mutable alias of the
field; `_` declines a field without a read.

Alternatives in one clause must bind the same names; `as` gives the whole
matched value a name.  A guard runs after the pattern has matched, so it can
use the bound names.  Order matters: the first matching clause wins, which is
why the literal cases come before the wildcard.

`val expected` is the reason a `match` can compare without a guard: it uses
`==`, the structural comparison, so it works for pairs, arrays and records as
well as numbers.  The last two lines of the example show the same function
returning `true` for `4` and `false` for `5`.

## 4. Exhaustiveness

The checker knows the constructors of the subject's type.  A clause set that
can fall through is `E0021`; a wildcard or a variable pattern is the explicit
catch-all.  A guard does not count as coverage, so a clause such as
`| n if < n 0 => ...` still needs a following clause for the other numbers.

The check is structural rather than clever: nested patterns are covered by the
constructors they name, and a variable pattern covers everything at that
position.  A record pattern covers every value only when all its field patterns
are irrefutable; a refutable field such as `x = 0` makes the whole pattern
refutable and needs another clause.  When in doubt, write the wildcard clause.

The diagnostic prints the alternatives that are still missing, with a wildcard
for every field, so the clause can be pasted into the match as it stands:

```text
= missing: #Green, #Blue, #Shade _
```

A `Boolean` names the missing literal, and an array points out the empty
pattern and the tail pattern that together cover every length.

## 5. Printing and equality

An enumeration value prints its constructor and its fields, using the same
renderer as `sayn`: `Some 5`, `Full 7`, `Add (Lit 2) (Lit 3)`.  `==` compares
constructors and fields structurally, so two separately built `Some 5` values
are equal.  `===` compares identity, not structure; chapter 16 has the details.

## 6. Opaque types

An `opaque type` declares a nominal type whose representation is visible only
inside the module that declares it:

```marr
opaque type Id = Int
```

Inside the defining module the representation is the same type: `Id` can be
used wherever `Int` is expected, and `show` and `==` see the `Int`.  Outside
that module the representation is hidden.  Values of `Id` are created and
inspected only through functions the module exports, `show`/`sayn` print
`<Id>` without descending into the value, and `==` and `parse with [Id]` are
type errors.  A module that wants structural comparison exports an equality
function instead.

Opaque types take optional type parameters in `[...]` and accept any type as
their representation: `opaque type Box [T] = [T]`.  Two opaque types with the
same representation are still distinct outside the module that declares them.
The native built-in `Bytes` is opaque in the same way.

The exact rules are in [chapter 5](../reference-manual/05-types.md) §5.2 and
[chapter 7](../reference-manual/07-declarations.md) §7.7.

## 7. Next

Chapter 12, *Arrays and the collection functions*, works through the array
type and the higher-order functions that consume it.
