# Handlers in depth

A handler clause sees an operation and decides what the rest of the
computation sees.  It may resume with a value, resume with a transformed
value, or not resume at all.  After the handled block finishes, an optional
`then` clause can transform its result.  This chapter compares those three
shapes.

## 1. A small effect

```marr
effect Ask
  ask : String -> Int;
  abort : Int -> Int
end
```

`ask` takes a label and returns an `Int`; `abort` takes an `Int` and also
returns an `Int`.  The operations are the interface; the handler chooses their
meaning.

The example calls them in two functions:

```marr
--8<-- "app/marr/guide/15-handlers/handlers.marr"
```

```text
--8<-- "app/marr/guide/15-handlers/handlers.out"
```

`sum_asked` asks twice and adds the answers.  `guarded` asks once, then calls
`abort`, then tries to add the two results.

## 2. Resuming with a transformed value

The first handler resumes with `length label` instead of the number the
operation nominally returns:

```marr
| ask label => resume (length label)
```

`'first'` has five characters and `'second'` six, so the two calls resume with
`5` and `6`, and `sum_asked` returns `11`.  The handler is free to ignore the
operation's declared shape and supply any `Int`, because `resume` continues at
the operation's type.

This is the usual way to interpret an operation.  A `read` effect can resume
with a line from a file, a test can resume with a fixed answer, and a logging
effect can resume with unit after recording the message.

A clause runs in the environment where the handler is written, not in the
environment of the function that performs the operation.  It can therefore
use the handler's parameters and the names around it, even when the operation
is performed deep inside a helper function.  The helper does not have to pass
those names through.

## 3. Aborting

The second handler defines `abort` without `resume`:

```marr
| abort n => n
```

When `guarded` reaches `abort 0`, the handler returns `0` as the value of the
whole `under` expression.  The rest of `guarded` — the addition — never runs.
The final line is `0`, not `4` or some combined value.

An abort is how an effect implements an early exit.  `break` in a loop effect
and an exception-like failure both use it.  The handler's return type must
still match the handled block's result type, because it replaces that result.

A clause that resumes and a clause that aborts can live in one handler, as they
do here: `ask` resumes, `abort` stops.

## 4. `then`

The third call adds a `then` clause:

```marr
| then x => * x 100
```

`then` runs after the block has finished normally, with the block's value.  The
two `ask` operations resume with `1` each, so the block returns `2`, and `then`
turns it into `200`.  Without `then`, the identity continuation is supplied:
the value passes through unchanged.

`then` is not an operation clause.  It cannot resume or abort; it is an
ordinary function of the final result.  When a handler has operation clauses
but no `then`, the identity is inserted, which is why the first two handlers in
the example do not write one.

## 5. `resume` once

`resume` may be used at most once per operation call.  A clause that resumes
twice would duplicate the rest of the computation and is rejected with
`E0011`; a clause that resumes zero times aborts, as above.  The checker
enforces the count statically.

`resume` is only meaningful inside a handler clause.  Using it elsewhere is
`E0010`.

`resume` is a transfer of control, not a value.  Evaluating it in any position
-- in the tail, under an `if`, as an argument, as the right-hand side of a
`let`, or in the body of a lambda the clause applies -- passes control to the
operation's continuation and continues the handled computation with the
argument; the rest of the clause does not run.  A clause that returns without
evaluating `resume` supplies its value as the one resumption.  The value is
computed before the return becomes the resumption, so a `resume` inside that
value takes control first.

A continuation is one-shot and dies with its handler.  Storing `resume` in a
lambda or a cell does not turn it into a value: calling it after the handler
has returned is an error, because the handled computation it would re-enter is
gone.  Calling it a second time is a run-time error even when the checker
cannot see the second call, because the continuation is held as a value.

## 6. The built-in `Error` effect

`Error` is declared by the standard library rather than by the program.  Its
operation is `error`, which takes a message and never returns; its result can
stand for any type, and the row names `Error`.  A zero divisor of `/` and a failed `assert` also perform it.

There are two ways to handle it.  The explicit form is ordinary `under`:

```marr
under Error to risky ()
handle
| error msg => 'failed: ' `++` msg
```

The convenient form is `try`:

```marr
val text = try (eval_text expr) {msg = 'error: ' `++` msg};
```

`try body on_error` runs `body` under an `Error` handler.  A normal result is
returned unchanged; an `error` calls `on_error` with the message.  The handler
argument is an ordinary function, not a handler clause, so the result has the
same type as the body.  Chapter 18 uses `try` to turn a division by zero into a
printed report.

An uncaught `Error` reaches the bottom handler and becomes diagnostic `E0020`;
the program stops instead of printing a result.  That is appropriate for a
mistake the program cannot recover from, and `try` is the tool for the cases
where it can.

## 7. Next

Chapter 16, *The standard library*, maps the native modules and points at the
complete reference page.
