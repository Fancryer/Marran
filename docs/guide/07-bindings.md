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

A `val` may refer to the name being defined when it carries a type annotation.
The annotation is what distinguishes a recursive definition from a reference to
an outer binding of the same spelling:

```marr
val fact : Int -> Int =
  {(n Int) = if == n 0 then 1 else * n (fact (- n 1))};
sayn (fact 5);   //| 120
```

Without the annotation a mention of the name in its own right-hand side is
rejected; the checker will not guess whether recursion or the outer binding was
meant.  Only `val` is recursive.  `var` would have to read a cell before it has
a value, and `imm` would have to snapshot a value that does not exist yet.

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
record pattern.  It does not accept literals or constructor patterns; those
belong to `match`, which chapter 11 covers.

A single name with a type annotation is recursive, exactly as a `val` is:

```marr
sayn (let fact : Int -> Int =
        {(n Int) = if == n 0 then 1 else * n (fact (- n 1))} in
      fact 5);   //| 120
```

Without the annotation a mention of that name in the right-hand side is
rejected rather than read as an outer binding.  A destructuring pattern is
never recursive; a use of a name it binds refers to an outer binding of that
spelling.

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

## 5. Next

Chapter 8, *Functions and closures*, turns blocks into functions and shows how
a function remembers the bindings where it was written.
