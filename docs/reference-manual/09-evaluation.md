# 9. Evaluation dynamics

Status: normative for release `0.3.0`.

This chapter defines how a well-typed program runs: delayed evaluation,
sharing, weak head normal form and deep forcing, the order in which effects are
performed, mutable cells and their events, snapshots, and failures that arise
at run time.  Typing and effect rules are in [chapter 5](05-types.md) and
[chapter 8](08-effects.md); patterns are in
[chapter 6](06-expressions.md) §6.5.

## 9.1. Call-by-need and values

Mårran is **call-by-need (lazy)**: an expression that is bound or passed as an
argument need not be evaluated until its value is demanded.  When it is
demanded, it is evaluated to a value and the result is stored in the cell, so
the same delayed expression is evaluated **at most once** and every reader
shares the same value.  Sharing is guaranteed, not an optimization; a program
that inspects mutation events or performs an effect in a delayed expression
observes that the effect runs once and at the point of the first demand.

A value is one of:

- an integer, float, Boolean, string, byte string or unit;
- an array, whose elements are cells;
- a pair, whose two components are cells;
- a record, whose fields are cells with their declared mutabilities;
- an enumeration value, whose fields are cells with their mutabilities;
- a closure (a lambda, function or partially applied native/constructor);
- a type argument value waiting to be applied (from `with`).

The **weak head normal form (WHNF)** of an expression is a value at the outer
level: a literal, a closure, or an aggregate whose components may still be
delayed.  Forcing a delayed expression to WHNF evaluates only enough to expose
that outer value.  **Deep forcing** additionally forces every component of an
aggregate, recursively, including record fields, array elements, pair
components and enumeration fields.

Two delayed expressions denote the same cell address after forcing; the
interpreter does not copy an evaluated value for each reader.  A pure closure
may additionally remember the result of applying it to one argument cell; this
memoization is an optimization (**recommended**) and never changes a program's
observable result, because a pure closure performs no effects.

## 9.2. Expression evaluation

Evaluation of an expression proceeds as follows.  Effects run in the order the
corresponding expressions are evaluated or forced:

- A literal, `()`, a lambda or a type argument evaluates to itself.  Forming a
  lambda creates a closure over the current environment and performs no
  effects; its latent row is paid when the closure is applied.
- A name evaluates to the cell of its binding.  Reading a `var` binding logs a
  `Read` event immediately; it does not force the cell.  Reading a `val`,
  `imm`, parameter, pattern binder or top-level name hands out its cell
  without forcing it.
- An array literal `[e1, ..., en]` allocates one delayed cell per element in
  the current environment.  A pair literal allocates delayed cells for both
  components.  No element or component is evaluated while the aggregate is
  built.
- An array literal with a spread entry evaluates its entries left to right:
  an ordinary entry becomes one delayed cell, while a spread source expression
  is evaluated and forced to array WHNF immediately.  Its element cells are
  inserted into the result array unchanged and shared, with no per-element
  copy and no forcing of those elements.  An empty spread contributes nothing;
  the result is a new array, not an alias of the source.  A source's own
  effects happen when the literal's WHNF is demanded, while an ordinary
  element's evaluation stays delayed until that element is forced.
- A range literal `[start, step; bound]` is sugar for the corresponding native
  `Arrays::range` or `Arrays::range.` call.  When its WHNF is demanded, the
  three operands are evaluated once from left to right and checked before the
  result array is built; the check is a catchable `Error` for a zero step, and
  for `Float` also for `NaN` or either infinity in any operand.  A valid range
  walks upwards for a positive step and downwards for a negative step while
  the value is at most or at least the inclusive bound; a direction mismatch
  is empty and `start == bound` gives one element.  The result is a finite,
  eagerly built array; there are no infinite or lazy arrays.
- A comprehension `[ element | p1 in s1 if g1 | ... ]` evaluates its
  generators as nested loops from left to right.  The first source is
  evaluated once to an array; each later source is evaluated once per
  surviving combination of earlier patterns, with those binders in scope.  For
  each element the generator binds its pattern with `let` pattern rules
  (forcing the parts it inspects) and evaluates its optional guard to a
  `Boolean`.  A `false` guard skips the rest of that iteration: no later source
  is evaluated and no element is produced.  A `true` guard continues with the
  next generator, or in the last generator evaluates the element expression to
  WHNF and appends the result.  Effects run per combination in the order
  pattern, guard, next source, ..., element.  The result is a new array of the
  produced elements in outer-to-inner order; it is not a lazy view of the
  source.
- A record literal allocates a delayed cell for each field first; if any field
  is `var`, it logs a `Create` event.  Field initializers stay delayed.
- Field access `r@f` evaluates and forces `r` to WHNF.  It then takes the
  field's cell; if the field is `var`, it logs a `Read` event.  It does not
  force the field's value.  Accessing an unknown field or a non-record is a
  run-time failure (a well-typed program cannot reach it).
- Application `f x` evaluates and forces `f` to a function value.  An atomic
  argument (a literal, unit, name, lambda or nil) is evaluated immediately; any
  other argument becomes a delayed cell in the caller's environment.  The
  function is then applied; if it demands the argument, the delayed cell is
  forced and cached.  An application of a non-function is a run-time failure in
  a well-typed program.
- An annotation `e : T` evaluates exactly `e`.  A `with` expression checks its
  type arguments and either erases them (ordinary polymorphic binding) or
  applies them to a type-directed value; the type-argument expressions are
  resolved in the current environment.
- `if c then t else f` forces `c` to a Boolean value.  The selected branch is
  returned as a delayed cell closed over the current environment; an
  unselected branch is not evaluated.
- `match e to ...` first forces the subject `e` to WHNF, then tries clauses in
  order.  A pattern forces only the parts of the subject it inspects: a
  literal forces the subject value, a constructor/tuple/array/record pattern
  forces the subject shape and matching components, and a name or `_` binds the
  cell without forcing it.  A record pattern requires its named fields; an
  exact pattern also requires the record to have no other fields, while a
  partial pattern with `...` ignores fields not named.  A plain field binder
  aliases the field cell without forcing it; a nested field pattern forces the
  field only when it needs its shape.  Matching a `var` field with anything
  other than `_` reads it; a binder of a `var` field is a mutable alias whose
  assignment replaces the field's current cell (the right-hand side sees the
  old cell), while `_` declines the field without a read.  When a clause
  matches, its guard (if any) is forced to a Boolean; `false` continues with
  the next clause.  The selected clause's block
  is evaluated in a scope holding the pattern binders; alternatives of the
  clause share that scope.  Exhaustiveness is statically proved, so reaching
  the end of the clauses is an interpreter failure in a well-typed program.
- `let p = e in b` evaluates `e` where the `let` stands.  If `p` is a single
  name and (for `let rec`) the right-hand side does not mention it, the binding
  aliases `e`'s cell without forcing it.  A `let rec x = e` whose right-hand
  side mentions `x` binds a delayed cell closed over a scope that already
  contains `x`.  Any other pattern is forced to WHNF to inspect its shape
  before its names are bound; `e` itself is evaluated in the enclosing scope.
  The body `b` then runs in the new scope.
- A `under Effect to body handle ...` handler evaluates its `then` clause
  closure, installs the handler, evaluates `body` to a block result and then
  forces that result to WHNF while the handler is still installed.  It removes
  the handler before applying `then`.  Operations are dispatched as described
  in [chapter 8](08-effects.md) §8.4.

The collection constructors in `array`, `list` and `iter` follow these rules.
All three force `n` once when the constructor result is demanded; `n <= 0`
gives `[]`, `Nil` or `Done` without evaluating `x` or `f`.  `init n x`
evaluates `x` once to WHNF and puts the same value/cell in every element, so a
mutation through one mutable element is visible through all the others; use
`make` for distinct copies.  `make n f` calls `f` with `0 .. n - 1` from left
to right, forcing each result to WHNF before the next index, so the callback's
effects happen in that order and its row `R` is the result row.  `array` and
`list` are eager: producing their WHNF runs every callback (or forces `x`) and
the array/list elements are already produced.  `iter` is lazy: forcing it to
WHNF forces only `n`; `iter::make` calls `f i` only when the `i`-th item is
demanded, and `iter::init` forces `x` when the first item is demanded and
reuses that one evaluated value/cell thereafter.  `array::init` and
`array::make` do not introduce `Error`.

## 9.3. Blocks and statements

A block evaluates its statements in order and then its final expression.  Each
statement is one of:

- `val x = e`, `var x = e`, `imm x = e` (a binding);
- an assignment `x := e` or `r@...@f := e`;
- an expression statement `e;`.

A `val` or `var` binding allocates a delayed cell closed over the environment
before the binding; declaring a `var` logs a `Create` event.  A recursive
`val rec` whose right-hand side mentions the name closes its cell over a scope
that already contains the name; a `val rec` without that occurrence closes over
the outer environment like an ordinary `val`.  A `var` is never recursive, and
`var rec` and `imm rec` are rejected statically.  `imm` takes a snapshot (§9.6).

An **expression statement** `e;` evaluates `e` and then forces it to WHNF; this
is what makes effects in a discarded expression, an `if` branch or a
parenthesised block happen at the statement rather than never.  Its value is
discarded.  A binding statement or assignment statement also produces no value
for the sequence; the block's value is its final expression.

The environment of a block is local: bindings made by its statements are not
visible after the block is left, and closures created earlier do not see
bindings added later.  A function body is a block; the function's result is
the block's final expression, forced by the caller when the caller needs it.

## 9.4. Mutable cells, assignment and path assignment

A `var` binding denotes a cell whose content can be replaced.  Reading the
binding hands out the current cell and logs `Read`; forcing a delayed
expression that mentions a `var` therefore reads the cell as it is at the
moment of forcing, not as it was when the expression was created.

A plain assignment `x := e`:

1. locates the innermost `var` binding `x`;
2. creates a delayed cell for `e` closed over an environment in which `x`
   denotes the **old** cell (so `x := + x 1` reads the old value when forced);
3. replaces the binding's cell with the new cell and logs a `Rebind` event.

A plain assignment does **not** read the target.  Its right-hand side is
delayed; the assignment itself only allocates the new cell and rebinds the
name.  If `e` is later forced, it is forced once and cached like any delayed
expression.

A path assignment `r@f1@...@fn := e`:

1. reads the base name `r` (logging `Read` if `r` is a `var` binding) and
   follows the path through record values, forcing each intermediate record to
   WHNF and reading intermediate `var` fields (logging `Read` for each);
2. requires the assigned field to be a `var` field;
3. builds shallow copies of the traversed records from the inside out, so the
   right-hand side sees the path with the **old** assigned field, while writes
   to other fields through those copies do not affect the original records;
4. allocates a delayed cell for `e` closed over the base name bound to the
   shallow copy and installs it in the innermost target record's field, logging
   a `Rebind` event.

A pattern binder of a record or enumeration `var` field is a mutable alias of
that field: a plain assignment `x := e` replaces the field's current cell, so
subsequent matches and field reads see the new value, while the right-hand side
still sees the old cell.  Reading the binder logs a `Read` and the assignment
logs a `Rebind`.  An alias around a destructuring of a `var` field keeps the
mutable field alias.  A binder of a `val` or `imm` field is immutable and
assigning it is `E0008`.

Assigning to a non-`var` binding or field is rejected statically (`E0008` or
`E0015`); if a snapshot froze a field at run time despite an imprecise type,
the assignment is refused at run time rather than mutating the snapshot.

## 9.5. Recursion and cycles

Recursion through a function is ordinary: the function's closure closes over
its own name, and applying it creates a new environment for the call while the
closure environment is unchanged.  A recursive `val rec` with a self-mention
is evaluated lazily through its cell; forcing it may call itself.

A delayed value that needs itself never obtains a value.  Examples include
`val rec x : Int = + x 1` and the two-cell cycle

```marr
val y = + x 1;
x := + y 1;
```

Forcing a cell that is already being forced is reported as `E0020` ("the
value of this binding depends on itself"), with the position of the delayed
expression that formed the cycle.  This is the release's defined response to a
value whose computation diverges by depending on its own result; it is not an
unspecified behaviour.  A program that simply recurses forever without a
cyclic self-demand is not given a special diagnosis (it does not terminate).

Module constants (`module val`, [chapter 7](07-declarations.md) §7.9) are
initialized once, in module dependency order, before `main`; reading one
during another initializer initializes it on demand.  A direct or indirect
initialization cycle, including one through a pure function call, is reported
as `E0020` ("the constant ... is initialized through a cycle") rather than
looping.  Both the interpreter and TROLL share this rule.

Run-time memory exhaustion (the Haskell heap or stack) is reported as `E0019`
at the body of `main` ([chapter 11](11-diagnostics.md) §11.5).

## 9.6. `imm` snapshots

`imm x = e` takes an **immutable snapshot** at the declaration point.

Statically, the checker freezes the value's type: every `var` record field
reachable in the type becomes `val`, and the explicit marker effects `Var`,
`Read`, `Rebind` and `Cell` are removed from rows that belong to the frozen
value.  Row and effect variables controlled by the surrounding environment are
kept as upper bounds rather than constrained (a later assignment to a captured
`var` is legal even though the snapshot has already been taken).

An enumeration declaration fixes the mutability and types of its fields, so
the checker cannot rewrite an enum field to a frozen representation.  A
snapshot therefore cannot freeze an enumeration whose content contains mutable
state: an enum with a `var` field, an enum whose field type (after substituting
its type arguments) contains a `var` record field, a mutation effect in a
field's function type or a nested unfreezable enum, or an enum whose type
argument carries such a type.  An abstract type variable in an enum's content
is treated as potentially mutable state, because it may be instantiated with
one.  An enumeration whose fields are `val`/`imm` and whose content is
recursively freezable may be snapshotted; its static type is left unchanged
and its contents are copied and frozen.  The visible case is rejected by the
checker as `E0001`; a value hidden behind polymorphism or a closure is refused
at run time by the copy as `E0020`.

A snapshot cannot capture a handler's `resume` continuation, and a function
that applies a constructor with a `var` field cannot be snapshotted: applying
such a constructor allocates a cell on every call, while the frozen function's
row promises no creation.  The snapshot binding's pending row includes the
right-hand side's row and `Read` when the copied expression mentions a binding
whose type carries state (see [chapter 8](08-effects.md) §8.5).

Dynamically:

1. A fresh copy table is opened for the snapshot.  The free variables of `e`
   are found through the environment chain; each `var` binding among them logs
   a `SnapRead` event and is copied.  Native functions, operations and the
   global environment are atoms and stay shared.
2. The copy is transitive through thunks, aggregates, records, freezable
   enumerations, closures and their captured environments.  It preserves
   sharing: two occurrences of one cell in the copied graph map to one copied
   cell.  It also terminates on cycles (such as a recursive function captured
   by the closure) by placing a copy before descending.
3. Copying a record field with mutability `var` logs `SnapRead` and freezes the
   field's mutability to `val`.  An enumeration with mutable content is refused
   before it is copied (see above); an enumeration with only freezable
   `val`/`imm` fields is copied with its field mutabilities unchanged.  A
   closure's captured `var` binding is counted as one `SnapRead` and replaced
   by a copy of its cell.
4. The copied code is rewritten by the freeze: `var` bindings inside it become
   `val`, every assignment inside it becomes evaluation of its right-hand side
   without writing or logging an event, and mutable fields in its code become
   immutable.  A frozen closure therefore runs against its own copied state;
   writes through the original binding do not reach it, and a write inside the
   frozen code does not alter the original or log a `Rebind`.
5. If `e` mentions a constructor that has a `var` field, the snapshot cannot
   leave a delayed constructor application that would allocate after the
   snapshot.  The expression is evaluated now; the resulting enumeration has
   mutable content and is therefore refused as described above.  A delayed
   thunk that mentions such a constructor is likewise forced and refused at
   the snapshot.  Applying such a constructor directly inside a frozen closure
   is refused at run time, and a frozen function that applies one is rejected
   statically as described above.
6. A snapshot capturing `resume` is refused at run time with a diagnostic,
   because a continuation is one-shot and cannot be copied.

The snapshot is bound as an `imm` binding: it cannot be assigned (`E0008`),
and its value is shared and forced lazily like any other cell when the snapshot
was taken lazily.  Taking the snapshot itself reads the state of captured
`var` bindings (`Read`/`SnapRead`) and pays the right-hand side's row; a later
write through the original binding is invisible through the snapshot.

## 9.7. `force` and `whnf`

The native module `Memory` provides two ordinary functions of polymorphic type
`A -> A`:

- `whnf x` forces `x` to weak head normal form and returns the same value; the
  components of an aggregate remain delayed.
- `force x` deeply forces `x` — every component of an array, pair, record or
  enumeration — and returns the same value.

Both preserve the cell identity of the value (they return the value they were
given, now evaluated), and forcing is idempotent: a second force of an
evaluated value has no further effect.  These functions exist so a program can
choose when a delayed computation, and the effects it performs, happens; they
do not change the meaning of a value or make an effectful computation pure.

## 9.8. Observation of effects and event checking

Effects performed by evaluating or forcing expressions happen in the order of
the evaluation and demand points described above.  A delayed expression's
effects happen when the expression is first forced (and are then cached), not
when it is created.  The abstract rules of this chapter fix which points force;
an implementation may choose any evaluation strategy that preserves these
observations.

For testing the mutation discipline, the reference interpreter and the
compiled runner support the environment variable `MARRAN_CHECK_EVENTS`.  When
it is set to any value, the program writes one report line to standard output
after `main` returns:

```text
EVENTS: read=<n> snapshot-read=<n> rebind=<n> create=<n>
```

The counts are the mutation events logged during the run: `Read` (reads of a
`var` binding or a touched `var` field), `SnapRead` (snapshot copies of
`var` state), `Rebind` (plain and path assignments), and `Create` (`var`
declarations and record literals with a `var` field).  The runner then checks
the closed declared effect row of `main`:

- any read or snapshot read requires `Read`;
- any rebind requires `Rebind`;
- any creation requires `Var` or `Cell`;
- if the row licenses every observed event, the next line is
  `EVENTS: licensed`;
- if not, the next line is
  `EVENT-VIOLATION: not in the declared row: <names>`, naming each missing
  entry;
- if the declared row is open or missing (for example in a library entry),
  the line is `EVENTS: declared row is open or missing, not checked`.

This variable is a diagnostic check of the release, not part of the normal
output of a program; without it the report is not printed.  It is enabled in
the test suite so that the effect discipline of every example is checked
against the runtime events.

## 9.9. Run-time failures

A well-typed program can fail at run time only through the defined failures of
the language:

- an uncaught `error` or failed `assert` of the `Error` effect;
- an uncaught zero divisor in `/` or `%` (which perform `Error`);
- a zero divisor in the pure `quot` or `rem`;
- an uncaught `Error` from a library operation such as `head`, `tail` or `at`
  of an empty array, or `parse` of an invalid value;
- a self-dependent value (the cycle of §9.5);
- exhaustion of the heap or stack (`E0019`);
- a run-time refusal of a snapshot construct that the static type could not
  exclude (a frozen `var` field in an enum type argument, or a frozen
  continuation).

The `Error` effect has a bottom handler installed for the whole program: when
a program performs `Error` and no user handler catches it, the bottom clause
turns the message into an `E0020` diagnostic at the performing expression.
A user `under Error to ... handle ...` (or `try`) replaces that bottom handler
for its extent.  Run-time failures raised as `E0020` use the position of the
innermost failing expression; a failure unrelated to a position (`E0019`)
points at the body of `main`.  Diagnostics are described in
[chapter 11](11-diagnostics.md).

## 9.10. Example

The following complete program has a snapshot taken before a write, a mutable
cell, and a delayed computation forced twice with one shared effect.  Its
expected output is checked in CI from `app/marr/reference/09-evaluation.out`.

```marr
module Main
import @native Numbers [+]
import @native Output [sayn]

//| A snapshot, a mutable cell and a shared delayed computation.
funct main () : {Output; Var; Read; Rebind; Cell} () =
  var n = 1;
  imm frozen = n;
  n := 2;
  sayn frozen;
  sayn n;
  var hits = 0;
  val shared = (hits := + hits 1; 7);
  sayn (+ shared shared);
  sayn hits
```

## 9.11. Foreign calls, handles and `using`

A foreign operation call is synchronous: its argument expressions are
evaluated, the boundary conversion copies `String` and `Bytes` in and out,
and the C function runs before the call returns.  Each foreign handle resource
receives a runtime table entry with a monotonically fresh entry number and
generation; the Mårran value carries the library, type, entry and generation,
while the C side sees only the stored `uint64_t` token.  Passing a live handle
reuses its stored token; a returned token matching a live entry of the same
library and type reuses that entry's identity, otherwise a fresh entry is
created.  A stale, released or mismatched handle is rejected before the C
call and produces a diagnostic rather than calling C with an invalid token.
Snapshots copy the handle reference and preserve its identity; `==` compares
entry and generation.

Pure callback arguments are invoked through libffi closures that exist for
the duration of the outer call.  A callback that fails (including a malformed
boundary conversion) stores a diagnostic and causes the outer call to report
it after returning from C; no exception or continuation unwinds through C.
The `using name = acquire in body` form pushes a cleanup record before the
body and removes/closes it on every exit: normal return, catchable `Error`
handled by an enclosing handler, aborting or returning handler clauses, and
`resume` leaving the body or a clause.  Nested and sequential scopes close
innermost first; all remaining closes run before a chosen error propagates.
A runtime close failure on a normal exit is raised as an ordinary `Error`,
while an existing body error wins; a non-zero return value from the close
operation is discarded and is not itself a failure.  At shutdown the runtime closes any still-active
`using` scope and any leaked live handle once, using its stored token, without
double-closing handles already released explicitly.
