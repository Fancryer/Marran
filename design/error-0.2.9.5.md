# The built-in `Error` effect — design for 0.2.9.5

Status: **decided, not implemented**, 2026-12-15.  A note only: no syntax,
typing, row or runtime change.  It fixes what `Error` is for before the native
library is reviewed in `0.2.9.5`, and records the typed channel the language
does not get now.

## 0. What exists today

`Error` is declared by the compiler, not by a program:

```haskell
-- src/Scope.hs:873
errorEff = EffDef "Error" [] [
    ("error", Funct TString TNothing Eff.empty)      -- error : String -> never
  ]
```

Its payload is fixed in three separate places, and none of them is the effect:

- the operation's own scheme, `String -> never` (`src/Scope.hs:873`);
- `try`'s scheme, `(() -> {Error | R} A) -> (String -> R A) -> R A`
  (`src/Scope.hs:583`);
- every fallible native operation, which carries `Error` in its row
  (`src/Scope.hs:778`–`810`) and raises the host's message.

`assert` (`src/Scope.hs:839`) and a zero divisor of `/` (`divAddr`,
`src/Interpreter.hs:2023`) go through the same channel with text, and an
uncaught `Error` becomes `E0020` (`src/Interpreter.hs:3656`), which prints the
message.

The effect machinery itself is already parametric: `EffCons (ECons name args)`,
`Eff.closedOfFlatWith` (`src/Eff.hs:57`), `under Ask#[Int]` in the tests,
`removeHandledEffect` unifying the arguments (`src/Infer.hs:2318`) and `E0016`
checking their count at a handler (`src/Infer.hs:2119`).  A parameterised
`Error` is therefore not missing machinery; it is a decision nobody has made.

## 1. The decision

`Error` is the panic channel: a computation that cannot produce a value, with a
message for the reader.  Its payload is **always `String`**, and it is not
parameterised.

The reasons, in the order they bind:

1. **A panic has to be printable.**  An uncaught `Error` is `E0020`, and text
   is the only payload that renders without a dictionary.  `assert`, a zero
   divisor and the host all speak text for the same reason: they are the
   places where the program has no value to offer a typed channel.
2. **A host failure is text at the boundary.**  `read_file`, `net_connect` and
   `process_run` learn an errno and a message, not a value of a program's type.
3. **`try` is a one-line convenience on purpose.**  Its shape is what makes
   `try` a single call at the call site, and it is written against text.
4. **Panic and failure are different things.**  A panic unwinds and has no
   result; an expected failure is a value the caller inspects.  The language
   already has that value channel — `Either`, which every module of the
   standard library returns.

Typed, structured failures stay in the value world: a package returns
`Either[FileError; T]`, builds the enum itself, and translates the host's text
once, in the wrapper that calls the native.  `0.2.9.5` is where this becomes
possible without a language change, because the split gives `file`, `net`,
`process` and `http` a place to keep their own error types.

## 2. The deferred option: a library `Fail[E]`

A typed abortive channel can be built today without touching the language:

```marr
effect Fail [E]
  fail : E -> never
end
```

together with `funct try_fail [E A R] (body () -> {Fail[E] | R} A)
(on_error E -> R A) : R A = under Fail#[E] to body () handle | fail e => on_error e`.

It is deferred, not rejected.  It is introduced by its **first consumer**, in
that consumer's package, when all three hold:

1. a failure travels through a **deep pipeline** and threading `Either` is what
   hurts (a parser, a compiler, an HTTP router);
2. the payload is **one enum per module**, not a free `T`;
3. and the handler is installed at one place, so the row stays out of the
   interfaces the caller reads.

What it costs, recorded so the choice is made with open eyes:

- **One handler means one `E`.**  Everything caught under a single
  `under Fail#[E]` has to unify its payload, so a second kind of failure needs
  a constructor in the enum or a second handler.  A free `T` looks general and
  is not: two unrelated failures in one pipeline will not meet.
- **`under` cannot abstract over which effect it handles** — an effect variable
  is rejected as a handler (`src/Infer.hs:2097`), which is why `try` is builtin.
  A library channel therefore gets one helper per effect name, and a second
  error effect in the same project gets a second `try_fail`.
- **It competes with `Either`**, which is what the standard library returns
  everywhere.  Shipping it in `std` rather than in its first consumer would
  recommend an idiom that would then have to be supported next to the
existing one.
- **If a typed builtin ever lands** (§3), the library channel is a near
  duplicate to deprecate.

## 3. Not now: `Error[E]`

A parameterised builtin was considered and is recorded here so that option
stays cheap to evaluate:

```haskell
errorEff = EffDef "Error" ["E"] [("error", Funct (TVar E) TNothing Eff.empty)]
```

with `try : (() -> {Error[E] | R} A) -> (E -> R A) -> R A`.  It is a breaking
change on the 0.2 line, and it is more than a one-line edit:

- every written `{Error}` becomes `{Error[…]}`, every `under Error` becomes
  `under Error#[…]`, and `under Error#[String]` is `E0016` today, so old
  sources do not silently keep their meaning;
- the argument count of an effect is checked at a handler only; a row spelling
  with the wrong count is not diagnosed (`src/Infer.hs:2119` is the sole check),
  so the migration needs the same check on row occurrences;
- the runtime matches effects by label, not by argument
  (`effectLabel (ECons name _) = name`, `src/BamseGen.hs:1743`; `HandlerFrame`
  with `Eff.elabel "Error"`, `src/Interpreter.hs:2543`).  Correctness rests on
  the static unification, so a handler that catches *any* payload would be a
  new wildcard rule that does not exist;
- `E0020` and `assert` would have to choose between `Error[String]` and a
  polymorphic `error` whose payload needs `Show` — i.e. protocols, `0.3.4`.

None of this is impossible; it is a language change, and it belongs to a
release that may break sources, not to a patch series whose syntax is frozen
until `0.3.0`.

## 4. What this note does not change

No syntax, typing rule, row, evaluated value or byte of output moves.

`docs/guide/15-handlers.md` §6 says `Error` is "declared by the standard
library".  It is a builtin, declared next to the other native effects, and a
program may declare its own `effect Error` and shadow it (`src/Scope.hs:860`).
Correcting that sentence, and stating the text-payload contract in the guide,
is a separate documentation change.
