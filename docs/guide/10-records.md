# Records and field access

A record groups named fields under one type.  A field is `val` (immutable),
`var` (mutable) or `imm` (a frozen snapshot).  In field positions `val` is the
default and can be left out; `var` and `imm` are written explicitly.  Records
are structural: two record types with the same field names, mutabilities and
types are the same type, whether or not one of them has an alias.

## 1. A record type and a literal

```marr
type Point = #{x Int; y Int}

val p = #{x = 1; y = 2};
```

`x` and `y` are `val` fields because `val` was omitted.  Writing
`#{val x Int; val y Int}` and `#{val x = 1; val y = 2}` says the same thing;
the formatter keeps whichever spelling was written.  `val p = #{val x = 1;
val y = 2}` also has the shorthand `val p = #{x; y}`, where a bare field name
means `name = name` from the surrounding scope.  Shorthand is only for
literals, not updates, and cannot carry a type annotation.  The type alias makes the
signature shorter, but the literal does not name it.  `p` has the structural
type `#{val x Int; val y Int}`, and the alias is an abbreviation for that
type.  Fields are separated by `;`; a trailing `;` is allowed.

Read a field with `@`:

```marr
sayn p@x; //| 1
```

## 2. The example

```marr
--8<-- "app/marr/guide/10-records/records.marr"
```

```text
--8<-- "app/marr/guide/10-records/records.out"
```

`shifted` takes a `Point` and a shift and returns a new record.  The update
form

```marr
#{p | x = + p@x dx}
```

starts from `p`, replaces `x`, and keeps every other field.  An omitted
qualifier in an update means `val`; changing a `var` field needs an explicit
`var`.  It is a new value; `p` itself does not change.  The result prints as
`#{val x = 11; val y = 2}`.

`Counter` has a mutable field.  `var c = #{var n = 0}` declares a record with
one mutable field; `c@n := + c@n 1` assigns through the path.  The output
`1` is `c@n` after the increment.  Because a record with a `var` field carries
state, `main`'s row includes `Cell`, just as it did for a closure that
captures state.

A record with a `var` field prints like any other record: each field keeps its
marker and the renderer shows the value the cell holds at that moment.

```marr
sayn c; //| #{var n = 1}
sayn #{n = c@n}; //| #{val n = 1}
```

## 3. Record update

The base before `|` must be a record.  Every field after `|` must exist in the
base and keep its mutability: a `val` field stays `val`, a `var` field stays
`var`.  Changing the mutability is `E0015`, because a caller that holds the
base must not suddenly get a different shape.

A field that the update does not mention keeps its value.  Updates are not
in-place; the old record is still available.

## 4. Structural types

Two record values have the same type when their fields match.  There is no
nominal tag to forget, and no constructor to call:

```marr
funct origin () : #{x Int; y Int} = #{x = 0; y = 0}
```

The alias `Point` and the written type are interchangeable.  Record equality
is structural as well: `==` compares every field.  `===` compares the values
themselves, which is rarely what a record program wants; chapter 16 explains
the difference.

## 5. Record patterns in `match`

A `match` clause can take a record apart without naming every field first.  A
record pattern is `#{field; field = pattern; ...}`: a bare field name binds
that field, and `field = pattern` matches the field against any match pattern.
Without `...` the pattern is exact and the record must have exactly the named
fields; a trailing `...` after `;` makes it partial and ignores the other
fields.  `...` may only be last, and `#{...}` with no named field is a syntax
error.  Fields in a `match` record pattern carry no `val`/`var`/`imm` or type
annotation; the record type decides their mutabilities and types.

```marr
--8<-- "app/marr/guide/10-records/patterns.marr"
```

```text
--8<-- "app/marr/guide/10-records/patterns.out"
```

`sum_point` uses the exact form `#{x; y}` and requires a `Point` with both
fields; `x_of` uses the partial form `#{x; ...}` and ignores `y`.  `label_of`
nests a record pattern inside a field and uses a literal pattern (`x = 0`) in
the first clause, so the second clause is the catch-all.  `bump` binds the
`var` field `count`: assigning `count` updates the record's field, and the
right-hand side sees the old value.  The `_` wildcard declines a field without
a read.  Matching a `var` field with anything else adds `Read`, which is why
`bump` needs `{Read; Rebind}`; `main` also carries `Var` and `Cell` because it
declares `var c` and stores a record with a `var` field.

## 6. Next

Chapter 11, *Enumerations and pattern matching*, introduces types with a fixed
set of constructors and the `match` expression that inspects them.
