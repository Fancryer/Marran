# Effects and handlers

An effect is a declared set of operations.  A function that performs one names
the effect in its row; a handler installed with `under ... handle` supplies the
meaning of the operations.  This chapter declares an effect, performs it, and
handles it in one place.

## 1. Declaring an effect

```marr
effect Math
  add : Int -> Int -> Int;
  scale : Int -> Int -> Int
end
```

An operation is a name and a type.  `add` takes two `Int`s and returns an
`Int`; `scale` does the same.  Operations are separated by `;`, and `end`
closes the declaration.  An operation may name its own effect row in the
result position if performing it can perform another effect, but the simple
form has none.

An effect name is a type in a row, not a value.  `Math` by itself is not a
function; `add` and `scale` are the functions the declaration creates.

## 2. Rows and row aliases

A function signature has an effect row before its result type:

```marr
funct pure_add (a Int) (b Int) : Int = + a b

funct calc (n Int) : {Math} Int =
  + (add n 3) (scale 2 n)
```

`pure_add` is pure: its row is empty and is left out.  `calc` performs `Math`,
so a caller must provide a handler for `Math`, or name `Math` in its own row.
The braces are the row syntax; a row can be a variable (`` `R ``), an alias, or
a list with a tail.

A row alias names a row:

```marr
row Console = {Output}

funct report (label String) : Console () =
  sayn label
```

`Console` is not a new effect; it is a spelling for `{Output}` that keeps a
long signature readable.  Rows are sets: `{Output; Output}` is the same row as
`{Output}`.

## 3. Handling an effect

`under` runs a block with a handler for one effect:

```marr
under Math to calc 4
handle
| add a b => resume (pure_add a b)
| scale a b => resume (* a b)
```

The clause name is the operation, and its arguments are the operation's
arguments.  `resume e` continues the handled computation with `e` as the
result of the operation.  A clause may also choose not to resume; chapter 15
shows that form.

The example is the whole program:

```marr
--8<-- "app/marr/guide/14-effects/effects.marr"
```

```text
--8<-- "app/marr/guide/14-effects/effects.out"
```

`report 'before'` prints before the handler runs.  `calc 4` computes
`(4 + 3) + (2 * 4)`, so the handled value is `15`.  `report 'after'` prints
after the `under` expression has finished.  The handler's clauses do not
print; they only give `add` and `scale` their meaning.

`Math` is discharged by the `under`.  The row of `main` is `{Output}`, not
`{Math; Output}`, because the handler is inside `main` and `calc` never escapes
it.  If `main` returned the unhandled `calc 4`, its row would have to name
`Math`, and the program would have no meaning for the operations.

## 4. Effects compose

A function may perform several effects, and a handler removes exactly one of
them:

```marr
funct both (n Int) : {Math; Output} Int =
  sayn 'computing';
  add n 1
```

Handling `Math` leaves `{Output}`.  Handling `Output` instead would not remove
`Math`.  The rows are checked at every call, so a pure function cannot call
`both` without naming both effects in its own row.

A function can also be polymorphic in a row instead of naming every effect.
Chapter 13's `apply` is the form the examples use:

```marr
funct apply (f `A -> `R `B) (x `A) : `R `B = f x
```

The backtick `R` is a row variable.  At a call it is instantiated with the row
of the function argument, so the same `apply` works for a pure function and
for one that prints.  A row alias such as `Console` is the opposite tool: it
gives one concrete row a short name.

## 5. `resume` and the shape of a handler

`resume` is not a return from the whole handler.  It passes a value back to the
point where the operation was called and lets the surrounding computation
continue.  A handler therefore observes each operation rather than only the
final result.  Chapter 15 shows a handler that transforms the answer, one that
aborts, and one that post-processes the final value with `then`.

A handler must provide a clause for every operation it is expected to handle.
If an operation reaches a handler that does not define it, the program is
rejected with `E0016`; the row says the effect is handled, so a missing clause
is a mistake in the handler rather than an unhandled effect.

## 6. Next

Chapter 15, *Handlers in depth*, compares resuming, aborting and the `then`
clause, and connects them to the built-in `Error` effect.
