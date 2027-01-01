# 8. Effects and handlers

Status: normative for release `0.3.0`.

This chapter defines effect identities, effect rows, effect declarations, the
marker effects of mutable state, and `under` handlers.  The row algebra and
function types are introduced in [chapter 5](05-types.md); operation
signatures of the standard library are in
[chapter 10](10-standard-library.md).

## 8.1. Effects and effect rows

An **effect identity** is an effect name with zero or more type arguments,
written `Name` or `Name#[T; ...]`.  Effects are either built-in or declared by
an `effect` declaration.  The built-in effects with operations are `Input`,
`Output`, `Env`, `File`, `Random`, `Time`, `System`, `Error`, `Process` and
`Net`; the built-in marker effects are `Var`, `Read`, `Rebind` and `Cell`
(§8.5).  The built-in operations and their modules are in
[chapter 10](10-standard-library.md).

An **effect row** is a finite set of effect identities with an optional tail
row variable:

- `{}` or an omitted row is the empty row;
- `{A; B}` is a closed row containing `A` and `B`;
- ``{A; B | `R}`` is an open row containing `A` and `B` and tail `` `R ``;
- `` `R `` alone is a row variable;
- a row alias expands to its row;
- `...Row` in a braced row spreads another row.

Three row aliases are built in and visible in every module:

```marr
row Mutation = {Var; Cell; Read; Rebind}
row Io = {Input; Output}
row Main = {... Mutation; ... Io | `R}
```

`Mutation` and `Io` are closed; `Main` is open with an implicit row tail `R`
whose variable is fresh for each declaration and shared by occurrences of `R`
in that declaration.  A local `row` declaration with one of these names shadows
the built-in alias.

Rows are sets: order is irrelevant and duplicate effect identities collapse to
one.  The union of two rows contains every effect identity of either; if either
row is open, the union is open with the tail of the open row (an implementation
that must keep two distinct open tails represents the union with a fresh tail
constrained by both).  An effect variable before `|` in an effect-parameter
binder `{E | R}` is an effect variable, not a row tail; effect and row
arguments are separate sorts and cannot be interchanged.

A call `f x` charges the latent row of `f`'s arrow type in addition to the
callee's and argument's evaluation rows.  The latent row of a lambda or
function is part of its type and is paid when the function is applied, not when
the function value is formed.

## 8.2. Effect declarations and operations

An effect declaration is:

```marr
effect Math
  add : Int -> Int -> Int;
  scale : Int -> Int -> Int
end
```

It declares a nominal effect `Math` and its operations.  The optional type
parameters `[T]` are rigid in the operation signatures; a use of a
parameterized operation either instantiates them with fresh inference
variables or supplies them with `with [T]`.  Operation signatures are curried
types ending in `-> B`, optionally with an effect row before the result type:
`A -> ... -> B`, `A -> ... -> {Output} B`, or ``A -> ... -> `R B``.

The effect name lives in the type-level namespace and every operation name
lives in the value namespace.  An operation name is in scope when its effect is
in scope, and inside the body of an `under` handler for that effect.  If two
effects in scope declare the same operation name, an unqualified use of that
name is ambiguous (`E0018`); a row naming one of the effects may make its
operation visible for checking an argument, and qualification through the
declaring module resolves the name where the import table allows it.

Using an operation performs the effect identity as well as the operation's own
declared latent row:

```marr
funct f () : {Math} Int = add 1 2
```

The `Math` effect is charged at the use of `add`.  For a parameterized effect,
`ask` of `effect Ask[T]` charges ``Ask#[`m]``, with the same fresh type argument
that instantiates the operation's signature, so a caller whose row names
`Ask#[Int]` binds that argument to `Int`.  A `with [T]` use substitutes `T` in
both the operation type and the charged effect identity:

```marr
funct g () : {Loop#[Int]} Int = loop with [Int] 5
```

A parameterized operation use therefore has the form `op with [T] arg`; it
takes only the effect's type arguments, and supplying effect or row arguments
to that operation use is `E0017`.

An effect with zero operations is accepted syntactically.  Installing a handler
for it is `E0016`: a handler intercepts operations, and a declaration with no
operations provides none.

A **foreign effect** declared by

```marr
foreign 'example' effect Example
  'example_put' as put : (String, String) -> CInt32
end
```

is a declared effect like any other for rows and operation lookup, but its
operations are implemented by the runtime's native FFI handler rather than by
Mårran clauses.  A use of an operation charges `Example` in the caller's row;
a Mårran `under Example ...` handler is rejected (`E0016`).  The operation
signature has no effect row of its own and its argument/result types must belong to the
boundary allowlist of [chapter 5](05-types.md) §5.2.1.  A `using` expression
charges the effects of acquisition, body and the handle type's close operation;
its release runs on every exit path ([chapter 6](06-expressions.md) §6.7).

## 8.3. Handlers

A handler has the form

```marr
under Effect to body
handle | op1 a b => clause1 | op2 x => clause2 | then result => continuation
```

`Effect` is a concrete effect constructor, optionally applied with type
arguments (`Loop#[Int]`); an effect variable cannot be handled.  The body is a
block.  The handler clauses name the operations of the effect, and an optional
final `| then name => block` clause receives the result of the body.  If the
handler has operation clauses and no `then`, the identity continuation
`| then x => x` is supplied; a handler may also have only a `then` clause.

A handler cannot handle a marker effect (`Var`, `Read`, `Rebind`, `Cell`):
those are added by the checker and have no operations, so `under Var ...` is
`E0016`.  The named effect must be declared and in scope; a parameterized
effect must be supplied exactly its declared number of type arguments.

Inside the body, the operations of the handled effect are in scope and the
handled effect is available to perform.  Statically the body's effect row has
the handled effect identity removed; the handler expression's row is the union
of:

- the body's row with the handled effect removed;
- the latent row of the `then` clause;
- the latent rows of all operation clauses.

The handler expression has the type of the body and of the `then` result.
The `then` clause's parameter type and result type are both unified with the
body's result type.  An operation clause must match the operation's argument
types; its result type is unified with the body's result type, and its own
effects are included in the handler expression's row (a clause may perform
the handled effect again, for example a recursive operation).

Every declared operation of the effect must have exactly one clause, and no
clause may name an operation the effect does not declare; a missing or extra
clause is `E0016`, and two clauses for one operation are `E0014`.  A clause
whose body contains no `resume` is a **returning clause**; a clause whose body
contains `resume` must contain it in exactly one syntactic position (a
multiple-`resume` clause is `E0011`).  `resume` is bound in the clause scope
with a function type from `OpResult` to `BodyResult` whose latent row is the
handler body's row with the handled effect removed, where `OpResult` is the
operation's declared result type and `BodyResult` is the handler body's result
type.  A `resume` outside any handler clause is `E0010`; a `resume` that is not
a function is an effect error.

## 8.4. Runtime behaviour of handlers

Installing `under Effect to body handle ...` evaluates the body under the
handler.  The body is evaluated to weak head normal form while the handler is
installed, so a thunk returned by the body cannot escape and perform its
effects after the handler has been removed.  If the body completes with a
value, the handler is removed and the `then` clause is applied to that value;
effects performed by `then` are therefore handled by the enclosing handler, not
by the handler being exited.  A handler with no `then` uses the identity.

Performing an operation searches the handler stack from the innermost handler
outward for a handler of the same effect identity and selects its clause for
the operation.  If no handler is installed for the effect, or the installed
handler has no clause for the operation, execution fails with an uncaught
runtime error (a well-typed program that leaves an effect unhandled reaches
this path; `Error` has a bottom handler that turns an uncaught `Error` into
`E0020`).

An operation clause runs in the handler's lexical environment, not in the
caller's environment, and receives the operation's arguments.  When the
clause runs:

- `resume` is bound to a **one-shot continuation** for the operation call.  It
  continues the handled computation with the value passed to `resume`, in the
  environment of the operation call site (not the clause's environment).  The
  handler stack is left as it is at the time of resumption, so a clause that
  installs a new handler before resuming runs the continuation under that new
  handler.
- Calling `resume` a second time is a runtime error; calling it after its
  handler has returned is a runtime error.  The continuation dies with its
  handler.
- A clause declared without `resume` returns its value to the `then` clause:
  the handler is removed and `then` runs on the clause's value.
- A clause declared with `resume` that returns without taking the `resume`
  branch treats its return value as the single resumption: the handled
  computation continues with that value (and `then` does not run for that
  operation clause).  A clause that calls `resume` must not return afterwards.

The continuation is one-shot by definition; multi-shot resumption is not part
of `0.3.0`.

## 8.5. Marker effects of mutable state

The effects `Var`, `Read`, `Rebind` and `Cell` are marker effects.  They are
not declared with `effect` and have no operations; they are inserted by the
type checker to describe mutable state, and they cannot be handled (`E0016`).

| Marker | Added when |
|---|---|
| `Read` | a `var` binding or a `var` field is read; a path assignment traverses a `var` field; a record or enumeration pattern touches a `var` field with anything other than `_`; reading a pattern binder of a `var` field; a `val` pattern compares a type that holds cells |
| `Var` | a `var` binding is declared, or a block with local `var` bindings finishes without letting their state escape; a constructor or record literal with a `var` field also charges the state creation row on its type |
| `Rebind` | an assignment `x := e` or a path assignment `r@f := e`; assigning a pattern binder of a `var` field (record or enumeration) |
| `Cell` | a value that owns storage is created or escapes: a record literal with a `var` field, a block whose local `var` state is reachable from its result, or an escaping aggregate carrying a `var` field |

More precisely, a block that declares at least one `var` adds `Cell` when its
result type can hold state and the result's free names can reach one of those
local `var` bindings; otherwise it adds `Var`.  A record literal adds `Cell`
when it has a `var` field (through `createsCell`).  A constructor with a `var`
field has a function type whose result arrow performs `Var` and `Cell` when
applied.  An `imm` snapshot of a record freezes copied `var` fields to `val`
and removes the explicit mutation markers from the frozen value's row, while
the snapshot statement itself charges the row of the right-hand side and
`Read` for each captured `var`.  An enumeration whose content contains mutable
state cannot be snapshotted: the visible case is rejected by the checker
(`E0001`) and a hidden value is refused at run time (`E0020`).  An enumeration
with only freezable `val`/`imm` fields may be snapshotted and keeps its static
type (see [chapter 9](09-evaluation.md) §9.6).

A record pattern in `match` forces its subject to WHNF and charges the
record's pending row once.  It adds `Read` when a field pattern other than `_`
touches a `var` field, including a plain binder of that field.  A plain binder
does not force the field value; a nested pattern forces only the field it
needs.  Assigning a `var` field binder adds `Rebind`; a binder of a `val` or
`imm` field is immutable and assigning it is `E0008`.

Reading a `var` binding does not read its value eagerly: the read contributes
`Read` to the expression's row and returns the cell; forcing the cell later
pays the binding's pending row.  A plain assignment `x := e` does not read the
target; a path assignment reads the traversed base and intermediate fields,
charging their pending rows and `Read` for each traversed `var` field, but does
not read the assigned field itself.

## 8.6. Effect checking

A function body's evaluation row and mention row must be included in the
function's declared result row; a body that performs an effect not declared by
its signature is `E0005`.  A function declared with an empty row may not
perform any effect.  An open row variable in a signature can be generalized; a
row variable occurring only in a callback parameter and nowhere in the result
is solved to the empty row when the signature has an empty result row, so such
a function accepts only a pure callback.  A row variable that appears in the
result row carries the callback's effects through the function.

A lambda's parameter has pending row equal to the lambda's latent row; the
body's evaluation row and mention row must be included in that row.  The
lambda's own evaluation row is empty; applying it pays the latent row.

Row matching in `0.3.0` is sound but not principal for arbitrary ACUI row
equations; an unresolved non-principal row constraint is reported as an
inference failure (`E0018`) rather than solved by a general row solver.  This
is the current discipline of the release (see
[chapter 5](05-types.md) §5.4 and §5.8).

## 8.7. Example

The following complete program declares an effect and a row alias, handles the
effect with `resume` and `then`, and returns to the caller.  Its expected
output is checked in CI from `app/marr/reference/08-effects.out`.

```marr
module Main
import @native Numbers [* +]
import @native Output [sayn]

//| An effect, a row alias and a handler with `resume` and `then`.
effect Double
  twice : Int -> Int
end

row Console = {Output}

funct calc (n Int) : {Double} Int = + n (twice n)

funct report (s String) : Console () = sayn s

funct main () : {Output} () =
  report 'before';
  sayn (under Double to calc 4 handle | twice n => resume (* n 2));
  report 'after'
```
