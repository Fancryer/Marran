# Diagnostics

The compiler reports a problem as a diagnostic: a stable code, a source
location, the offending line with carets, and a chain of notes.  A program
that reaches the interpreter can also fail at run time; that failure has a
code too and stops the program.

## 1. The shape of a diagnostic

A front-end error has four parts:

```text
error[E0003]: cannot unify the type `String` with the type `Int`
 --> type_error.marr:5:9
  |
5 |   sayn (+ 1 'one')
  |         ^^^^^^^^^
  |
  = + 1 'one'
  = (+ 1 'one') at type_error.marr:5:8
  = sayn (+ 1 'one') at type_error.marr:5:3
  = funct main at type_error.marr:5:3
```

The header names the code and gives a one-line description.  The `-->` line
is the position; the next block repeats the source line and underlines the
region.  The `=` lines are the expression chain the checker walked: the note
closest to the mistake comes first, and the outermost frame is `funct main`.
They are a trace, not a second error.

The process exit code for a rejected program is `3`.  A program that fails
while running exits with `1`; a usage or configuration mistake exits with `2`.
A successful run exits with `0`.  The full table is in the
[command line reference](../reference-manual/12-cli.md#126-exit-codes).

## 2. A type error

The first example adds an `Int` and a `String`:

```marr
--8<-- "app/marr/guide/17-diagnostics/type_error.marr"
```

The compiler answers with the full diagnostic shown above.  The example's
expectation sidecar records its stable part, the code and the message:

```text
--8<-- "app/marr/guide/17-diagnostics/type_error.err"
```

`E0003` is a unification failure.  `+` has type `Int -> Int -> Int`, so the
second argument must be an `Int`; `'one'` is a `String`.  The caret run covers
the application `+ 1 'one'` because that is the expression whose type cannot be
made consistent.

The same code covers two record types with an incompatible field, two
functions whose argument types disagree, and an `if` whose branches have
different types.

## 3. A missing effect

The second example declares `{Output}` but reads a mutable binding:

```marr
--8<-- "app/marr/guide/17-diagnostics/effect_error.marr"
```

Its sidecar records the code and the sentence that names the missing effects:

```text
--8<-- "app/marr/guide/17-diagnostics/effect_error.err"
```

`E0005` says the body performs `Read` and `Var`, which the declared row
`{Output}` does not allow.  The fix is either to add the effects to the
signature:

```marr
funct main () : {Output; Var; Read; Rebind} () =
```

or to remove the mutable binding.  Adding `Cell` is not needed for this
program: no state escapes.  A reader who sees `E0005` should look at the row
first, then at the operation that introduced the missing label.

## 4. The codes

| Code | Meaning |
|---|---|
| `E0001` | an internal type error; reaching the user means a gap in the checker |
| `E0002` | a type-argument error |
| `E0003` | two types cannot be unified |
| `E0004` | two type arguments cannot be unified |
| `E0005` | two effect rows cannot be unified, or the body performs effects the signature does not declare |
| `E0006` | two effects cannot be unified |
| `E0007` | a name is not in scope |
| `E0008` | assignment to a `val` or `imm` binding |
| `E0009` | a binding shadows another binding in the same scope |
| `E0010` | a handler-related error, such as `resume` outside a clause |
| `E0011` | a handler clause resumes more than once |
| `E0012` | an unimplemented construct reached the checker |
| `E0013` | a syntax error reported by the lexer or grammar |
| `E0014` | a duplicate definition |
| `E0015` | a record error: unknown field, non-record base, changed mutability |
| `E0016` | a handler error: unknown or missing operation, marker effect, empty effect |
| `E0017` | an application or arity error |
| `E0018` | an inference limitation: occurs check, escaping variable, ambiguous row, or a non-data `module val` type |
| `E0019` | the program exhausted memory |
| `E0020` | the program failed at run time: uncaught `error`, failed `assert`, uncaught zero divisor of `/` or `%`, zero divisor of `quot`/`rem`, unreadable value, or a constant initialization cycle |
| `E0021` | a `match` does not cover every value of its subject |
| `E0022` | a configuration file is invalid, or a warning group is unknown |
| `E0023` | an interface file is invalid or stale |
| `E0024` | a BAMSE archive is invalid or stale |

The full descriptions, including the module and import errors that have no
code, are in the [diagnostics chapter](../reference-manual/11-diagnostics.md).

## 5. Warnings

Warnings are separate from the numbered error codes.  The compiler's unused
binding warnings are opt-in, off by default, and do not fail a check, run,
test or build.

Enable them in `marr.av` under `warnings.unused`, or override one group on the
command line with `--warn unused.<group>` and `--no-warn unused.<group>`:

```av
warnings {
  unused {
    bindings true
    imports true
  }
}
```

Each leaf is a group: `bindings`, `parameters`, `patterns`, `declarations`,
`effectOperations`, `effects`, `imports`, `typeVariables`, `constructors` and
`fields`.  A group not set in any layer is false, and layers merge per leaf;
the command line overrides the configuration files.  An unknown group is
`E0022`.  The full list of what each group checks is in the
[command line reference](../reference-manual/12-cli.md#125-unused-warnings).

With a group enabled, `check`, `run`, `test` and `build` print `warning: ...`
lines to standard error; standard output and exit codes stay unchanged, and
`dump` prints no warnings.  In the editor the language server reads the same
`marr.av` settings and publishes each warning as a diagnostic with severity
Warning, tag Unnecessary (`DiagnosticTag.Unnecessary`) and source `marran`.

## 6. Run-time diagnostics

A run-time failure uses the same renderer but is not a type error.  It happens
after the program has started, so output printed before the failure has already
appeared, and `(done)` is not printed:

```text
error[E0020]: `at`: index 5 is out of range for an array of 1 element
 --> program.marr:8:9
  |
8 |   sayn (at xs 5)
  |         ^^^^^^^
  |
```

The position is the call that performed the failing operation.  It is
`at xs 5` here, not the `sayn` statement around it and not the declaration
of `at`.  The same rule holds in a tail position: a function whose whole body
divides by zero reports the division, even though nothing follows it.  Every
run-time diagnostic carries such a position, and a compiled program reports
the same one as the interpreter.

`at` reports its out-of-range index through the catchable `Error` effect, so a
program that handles `Error` never reaches this diagnostic.  An uncaught
`error`, a failed `assert`, an uncaught zero divisor of `/` or `%`, a zero
divisor of `quot` or `rem`, and `head`/`tail` of an empty array take the same
route.  `E0019` is the memory variant: the heap or the stack ran out while
`main` was running.

A malformed standard-input line is a run-time diagnostic as well, because the
`read_*` operations cannot return a value they could not parse.  A program that
wants to recover should read a string and parse it itself, where the failure is
visible in the type.

## 6.1. Foreign declarations and FFI failures

A `foreign` declaration is checked against the project's allowlist and
manifest before the program runs.  A logical library that is not allowed, has
no `foreign.libs` entry, or declares an ABI other than the compiler's FFI ABI
version is rejected with a static diagnostic naming the library.  A foreign
operation with an unsupported boundary type (`Int`, `Float`, a record, an enum,
a pair outside the tuple argument or an effectful callback) is rejected at its
declaration; a Mårran `under` handler for a foreign effect is `E0016`, and
`using` a non-handle or a type without a valid close is a type error.

At run time a missing library file, a load failure, a missing C symbol, a
stale or mismatched handle, an invalid UTF-8 `String` result, a malformed
`{NULL, non-zero}` buffer or a callback boundary error is reported as a
diagnostic naming the operation/library and symbol; it does not call the
program's `Error` handler unless a `using` close fails at run time on a normal
exit, in which case that failure is an ordinary `Error` that `try` or `under
Error` can catch; a non-zero value returned by close is discarded.  Body errors
in `using` win over close failures, and all remaining nested/sequential closes
still run before the chosen error is propagated.

## 7. Next

Chapter 18 puts the pieces together in one larger program.
