# Contracts (0.3.3)

Status: **design record**, 2026-12-22.  The clause surface, runtime semantics
and configuration key are settled.  Nothing is implemented yet.  `ROADMAP.md`
records the working proposal (checks desugar to `assert`/`try`, runtime
checks rather than proofs).

## 1. Clause surface

Contract clauses stand between the function signature and `=`.  They occur in
the fixed order `demands`, `ensures`, `unwinds`; each is optional and appears
at most once.

```marr
funct ratio (a Int) (b Int) : Int
  demands 'b must not be zero' : b `!=` 0
  ensures 'the division must be exact' : (. `*` b) `==` a
  unwinds err : fallback err
=
  a `/` b
```

The forms are:

```text
demands [ string ] ':' expr
ensures [ string ] [ name ] ':' expr
unwinds [ name ] ':' expr
```

- The colon before every contract expression is mandatory.
- The optional diagnostic string is a single-quoted string literal placed
  immediately after `demands` or `ensures`.
- `demands` and `ensures` take a pure `Boolean` expression; a block is
  allowed, as in the body.  The body follows `=`.
- `ensures` may name the result with an arbitrary identifier before the
  colon: ``ensures 'message' result : (result `*` b) `==` a``.
- `unwinds` may name the error before the colon: `unwinds err : expr`.
- When the name is omitted, the bound subject is available as `.`:
  ``ensures 'message' : (. `*` b) `==` a``, and `unwinds : expr` for an
  unnamed error.  The dot is an ordinary operator name used as an expression
  atom; infix operators still need backticks.

## 2. Settled semantics

- Decided 2026-12-22: `unwinds` catches only `Error` produced by a failed
  `demands` or `ensures`, not `Error` raised by the body.  The bound error is
  the diagnostic `String`; the expression has the function's result type and
  is returned when a check fails (for `demands`, without running the body;
  for `ensures`, the body's result is discarded).  The handled contract
  `Error` leaves the function's effect row; an `Error` raised by the body
  still propagates and stays in the row.
- Decided 2026-12-22: a function may have `demands` or `ensures` without
  `unwinds`, but `unwinds` without either is a static error.
- Decided 2026-12-22: the `unwinds` expression may have effects.  Its effect
  row other than `Error` is part of the function's effect row; an `Error`
  raised by the `unwinds` expression itself is charged to the caller and is
  not caught by the same function.  The expression is evaluated only when a
  check fails.
- Decided 2026-12-22: `marr.av` has a `contracts` key, default `on`.
  `contracts: off` still parses and type-checks the clauses, but generates no
  runtime checks or `unwinds` handler; function signatures and effect rows
  stay unchanged, so interfaces and caches do not depend on the mode.
- Decided 2026-12-22: all three clauses see the function parameters and the
  outer scope.  `demands` sees neither result nor error; `ensures` also sees
  the result (explicit name or `.`); `unwinds` also sees the error (explicit
  name or `.`) but not the result.  Inside clause expressions, ordinary local
  bindings and nested shadowing apply.  An explicit result or error name is a
  new binding in the clause's nested scope and may shadow a parameter; no
  special same-scope collision rule applies.
- Decided 2026-12-22: the function's type, effect and row parameters and its
  own name are in scope in its clauses as in its body.  A pure function may
  call itself in `demands`/`ensures`; `unwinds` may call it when the effects
  are allowed.  Recursion through a contract is ordinary nontermination, not
  a separate error.
- Decided 2026-12-22: a diagnostic string, when supplied, is used verbatim as
  the `Error` message.  Without a string the message is
  `<name>: demands failed` or `<name>: ensures failed`, with `<name>` the
  declared function name (no module qualification).
- Decided 2026-12-22: clauses are checked at full application, when all
  arguments are present and the body is entered.  Partial application performs
  no check; the resulting function type carries the declaration's effect row.
- Decided 2026-12-22: contract clauses are allowed on every `funct`
  declaration, private or exported, and the check lives inside the function so
  every call runs it.  Lambdas, `foreign effect` operations and native
  primitives have no contract clauses; Mårran stdlib functions declared as
  `funct` may use them.
- Decided 2026-12-22: formatting: with no clauses the function layout is
  unchanged; otherwise each clause is on its own line indented two spaces
  between the signature and `=`, `=` is on its own line, and the body is
  indented two spaces.  A clause line is keyword, optional string, optional
  name, ` : ` and the expression, which follows the ordinary expression
  formatter.

The working proposal in `ROADMAP.md` remains:

- contracts are runtime checks, not proofs;
- `demands` is checked before the body and `ensures` after the body, with the
  result bound;
- a failed check raises `Error`, which `unwinds` may catch;
- without `unwinds`, a failure charges `Error` in the function signature, as
  `assert` does;
- the implementation desugars to the existing `assert`/`try` discipline plus
  a purity check on the contract blocks, adding no new runtime.

