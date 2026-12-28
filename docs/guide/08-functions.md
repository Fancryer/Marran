# Functions and closures

A function is a value with parameters and a result type.  Functions are
curried: a function of two arguments is a function of one argument that
returns another function.  This chapter writes declarations, recursive
functions, lambdas and partial applications.

## 1. Declarations

A declaration names the function, its parameters and its result:

```marr
funct add (a Int) (b Int) : Int = + a b
```

Every parameter is one parenthesised group, even when there is only one.  The
colon before a parameter type is optional: `(a Int)` and `(a : Int)` mean the
same.  There are no commas between parameters.  The body is a block, and its
final expression is the result.

The row after the colon is the effect row.  A function that only computes has
an empty row and the row may be left out, as in `add`.  A function that prints
names `{Output}`, and so on; chapter 14 is about effects.

## 2. Recursion

A function may call itself by name.  The example computes a factorial:

```marr
--8<-- "app/marr/guide/08-functions/functions.marr"
```

```text
--8<-- "app/marr/guide/08-functions/functions.out"
```

`fact 5` is `120`.  The recursive call is ordinary application; a top-level
`funct` declaration calls itself by name without a marker.  `rec` marks a local
`val rec` or `let rec` binding (chapter 7).  The `if` returns `1` at the base
and multiplies on the way back.  A recursive function that never reaches its base does not terminate;
the interpreter has no automatic step limit, so a mistaken base is a program
that runs forever rather than a diagnostic.

## 3. Lambdas

Braces introduce a lambda.  The head is a parameter list and an optional
result type, followed by `=`; the body is a block:

```marr
val twice = {x = * 2 x};
val inc   = {(x Int) : Int = + x 1};
```

`twice` infers `Int -> Int` from its use.  `inc` states the parameter and the
result.  A lambda with no head is a thunk: `{42}` is a function of unit that
returns `42`, and `(f ())` runs it.

The body of a lambda is a block, so a multi-statement lambda uses `;` in the
usual way:

```marr
val bump = {(x Int) = val y = + x 1; y * 2};
```

## 4. Closures

A lambda may use a binding from the block where it is written.  The function
value keeps that binding, so it still works after the block has returned:

```marr
val base = 10;
val offset = {x = + x base};
sayn (offset 5);   //| 15
```

This is a closure.  It captures the binding, not a copy of the source text.
Chapter 9 shows what happens when the captured binding is mutable and how
`imm` takes a snapshot.

## 5. Partial application and `$`

Function application is left-associative, and every function takes one
argument at a time.  Supplying fewer arguments returns a new function:

```marr
val add_two = add 2;
sayn (add_two 40);   //| 42
```

`$` is a low-precedence application operator: `f $ x` is `f x`, and it
associates to the right.  It removes the trailing parentheses of a nested
call:

```marr
sayn $ add_two 41;        //| 43
sayn $ length $ args ();  //| the same as sayn (length (args ()))
```

A backtick pair writes a function infix: ``a `add` b`` is `add a b`.  It is
useful for a two-argument function whose name is not an operator, and it is
how the examples write `` `++` `` for string concatenation.

## 6. Function types

A function type is written with `->`:

```marr
Int -> Int                 //| one Int, returning an Int
Int -> String -> Boolean   //| curried: Int, then String, then Boolean
(Int, String) -> Boolean   //| one pair, not two arguments
```

The arrow is right-associative.  An effect row goes before the result type:
`Int -> {Output} Int` is a function that prints while computing its result.
An array of functions, a pair of functions and a function returning a
function are all ordinary types; chapter 13 adds type variables to them.

## 6.1. Foreign calls and callbacks

A `foreign 'lib' effect E ... end` block declares C-backed operations that are
called like ordinary functions with one tuple argument: `open 'file'` or
`exec (db, 'sql')`.  The declaration has no `Error` row; wrappers check C
statuses and convert values explicitly through the `FFI` module.  A boundary
parameter or result may be a C scalar, `Boolean`, `String`, `Bytes`, a
foreign handle, or a pure callback `A -> B` with an empty row.  A callback is
passed to C as a libffi closure for the duration of the call; an error in a
callback is reported after the C call and never unwinds through C.  `Int` and
`Float` do not cross directly; use `cint32_of_int`, `cdouble_of_float` and the
other conversions in guide chapter 16.

## 7. Next

Chapter 9, *Mutation, blocks and snapshots*, introduces `var`, assignment and
`imm`.
