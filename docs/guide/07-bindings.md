# Bindings, scope and blocks

A binding gives a value a name.  The name is visible in the rest of the block
where it is declared, and a nested block may reuse a name without disturbing
the outer one.  This chapter writes a few bindings and shows which one a use
means.

## 1. `val`

`val` is the ordinary binding:

```marr
val x = 1;
val y = + x 1;
sayn (+ x y);
```

Bindings are sequential: `y` can use `x` because `x` is declared before it.  A
binding is not a definition that is visible everywhere in the block; a use
before the declaration is an unknown name.

The name is immutable.  `x := 2` on a `val` is `E0008`, and so is the same
assignment to an `imm` binding.  Chapter 9 introduces `var` for the cases that
really need mutation.

A `val` may refer to the name being defined when it is marked `rec`.  The
marker stands immediately before the name; the type annotation is only a type
and does not make a binding recursive:

```marr
val rec fact : Int -> Int =
  {(n Int) = if == n 0 then 1 else * n (fact (- n 1))};
sayn (fact 5);   //| 120
```

`rec` also works without an annotation: the name is inferred at a fresh
metavariable and the binding is generalised like an ordinary `val`, which
gives monomorphic recursion.  Without `rec`, a mention of the name in its own
right-hand side means an outer binding of that spelling, or is an unknown name
when there is none.  For one release, an annotated binding that mentions its
own name without `rec` reports a migration diagnostic asking for `rec`.

Only `val` and `let` may be recursive.  `var rec` would have to read a cell
before it has a value, and `imm rec` would have to snapshot a value that does
not exist yet; both are rejected.

## 2. Scope

The example uses a binding, a nested block and a `let` expression:

```marr
--8<-- "app/marr/guide/07-bindings/scope.marr"
```

```text
--8<-- "app/marr/guide/07-bindings/scope.out"
```

The first three lines are the outer `x`, its use in `y`, and their sum.  The
`if` branch is a block in parentheses.  Its `val x = 100` is a new binding in
a new scope, so `sayn x` inside the branch prints `100`.  When the branch ends,
that binding is gone and the next `sayn x` prints the outer `1` again.

`double x` passes the outer value to a function.  A parameter is its own
binding: the `x` inside `double` is not the `x` of `main`, even though both
spell the same name.  The result is `2`.

A `let` expression binds for its body only:

```marr
sayn (let x = 20 in + x 1);   //| 21
sayn x;                       //| 1
```

`let` accepts a small pattern: a name, `_`, `()`, a tuple of patterns, or a
record pattern.  A record pattern's fields default to `val` when the qualifier
is omitted.  It does not accept literals or constructor patterns; those belong
to `match`, which chapter 11 covers.

A single name may be marked `rec`, exactly as a `val` is:

```marr
sayn (let rec fact : Int -> Int =
        {(n Int) = if == n 0 then 1 else * n (fact (- n 1))} in
      fact 5);   //| 120
```

`let rec x = e` where `e` does not mention `x` is an ordinary `let x = e`: the
binding aliases the cell of `e`.  Without `rec`, a mention of that name in the
right-hand side reads an outer binding of that spelling, or is an unknown name
when there is none.  For one release, an annotated single-name `let` that
mentions itself without `rec` reports the same migration diagnostic as a
`val`.  A destructuring pattern is never recursive; a use of a name it binds
refers to an outer binding of that spelling.

## 3. Blocks and their value

A block is zero or more statements separated by `;` and one final expression.
The final expression is the value of the block.  Parentheses turn a block into
an expression:

```marr
val result = (val a = 2; val b = 3; * a b);   //| 6
```

A function body is a block too, so `funct main () : ... = <block>` is the
general form.  The final expression of `main` is usually `()`, which is why
the examples end with either a `sayn` that already returns unit or an explicit
`()`.

An `if` is an expression in the same way.  Both branches must have the same
type, and `else` is required:

```marr
val label = if < n 0 then 'negative' else 'not negative';
```

If a branch is used only for its effect, it returns `()` like any other block.

## 4. One scope, one name

Two bindings of one name in the *same* scope are rejected:

```text
error[E0009]: `x` is already bound in this scope; use a different name
```

A nested block or a `let` introduces a new scope, so it may shadow the outer
name.  That is what the example does.  The rule keeps a long block from
silently replacing a value halfway through; when a new name is what you mean,
give it a new spelling.

A function parameter, a `match` pattern and a handler argument are bindings
too, with their own scope.  A local binding shadows a top-level function or a
built-in of the same spelling inside its block.

## 4.1. `using` bindings

A `using name = acquire in body` expression binds a foreign handle for the
duration of `body` and releases it on every exit through the handle type's
`close` operation.  The name is immutable and visible only inside `body`; the
effect row includes acquisition, body and close.  Nested and sequential
`using` scopes close innermost first, a runtime close failure on normal exit
is an ordinary `Error` (a non-zero C return value is discarded), a body error
wins over a close failure, and handles that
escape without `using` are released once at shutdown as a safety net.  A
handle prints as `<handle lib::type #n>`, compares `==` by identity, and an
`imm` snapshot preserves that identity.

## 5. Module constants

A `module val` declaration defines a top-level constant.  It has a mandatory
type annotation, takes no type parameters, and its initializer must be pure
first-order data:

```marr
module val answer : Int = + 40 2
module val empty : Bytes = Bytes::empty
```

All constants are initialized before `main`, in module dependency order; a
constant may call a pure function or read another constant.  A direct or
indirect cycle in initialization is reported as `E0020` instead of looping.
Constants are immutable, live in the value namespace, and are imported and
exported under the kind `val`; `Bytes::empty` is a native constant of the same
kind.  Calling a constant as if it were a function, such as `answer ()`, is
`E0017` and points to the constant without `()`.

## 6. Next

Chapter 8, *Functions and closures*, turns blocks into functions and shows how
a function remembers the bindings where it was written.
