# 6. Expressions and patterns

Status: normative for release `0.3.0`.

This chapter defines the meaning and typing of expressions, blocks and patterns.
The concrete forms are in [chapter 3](03-grammar.md) §3.4–§3.6; evaluation order
and sharing are in [chapter 9](09-evaluation.md).  Effect rows are in
[chapter 8](08-effects.md).

## 6.1. Values, variables and application

The value expressions are integer, float, string and Boolean literals, `()`,
names, arrays, pairs, records, lambdas and enumerations built by applying a
constructor.  An expression has a type and an evaluation effect row.

A name resolves to the innermost binding of that spelling in scope, or to an
imported or qualified declaration.  Reading a `var` binding contributes `Read`
to the expression's row and reads the cell's current value.  Reading a `val`,
`imm`, parameter, pattern binder or top-level function does not by itself force
a delayed computation; forcing it later pays the row recorded in the binding
(see [chapter 9](09-evaluation.md)).

Application `f x` is left-associative.  The callee and the argument are typed
against the function type `A -> B` with its effect row: a closed row such as
`{Output}`, a row variable such as `` `R ``, or the empty row.  The argument's
type must fit `A` and the argument's evaluation row must be included in the
function's row.  The argument's pending row is part of what the function's
latent row licenses.  Applying a value whose type is not a function is
`E0017`.

A bare lambda checked against an expected function type takes its parameter and
result types from the expectation, but its effect row remains its own fresh
row, related to the expectation's row by inclusion.  This lets the body use
the parameter's record or function shape without committing shared row
variables too early.  Other expressions are inferred first and then checked
against the expected type by subsumption.

The low-precedence `$` is application: `f $ e` means `f e`, with the right
operand taking an annotation first, so `sayn $ [] : [Int]` means
`sayn ([] : [Int])`.  A backticked name between two expressions is the infix
form of a two-argument function: `` a `op` b `` means `op a b`.  The name may
be qualified, as in `` a `M::op` b `` or `` a `p::M::op` b ``; resolution is the
same as for the ordinary qualified name.  A record-field path is not accepted
as an infix name.

`with` supplies explicit type, effect and row arguments.  Its accepted forms
and the exact arity discipline are in [chapter 5](05-types.md) §5.7.  On an
ordinary binding it may supply a prefix of each binder list and fills the rest
with fresh inference variables; on a type-directed native it supplies exactly
the native's type arguments; on a parameterized effect operation it supplies
exactly the effect's type arguments.  Too many arguments or a non-polymorphic
target is `E0017`.

## 6.2. Arrays, pairs and records

An array literal `[e1, ..., en]` has type `[T]` with a fresh pending row
`rho`.  Each element is checked at `T`.  The pending row is bounded below by
the union of the elements' evaluation rows and their mention rows: if an
element's code mentions a variable whose type carries pending effects, forcing
the array may force that element and pay them.  The expression's own row is the
union of the element rows; the pending row records what forcing the array
later costs.  An empty array has the type `Nothing`, which is the bottom type
for aggregate inference, and can be refined by an annotation or by the other
branch of `if`/`match`.

An array entry may also be a spread `... e`.  The spread expression must have
type `[T]`; the containing array has element type `T`.  Spread is shallow and
one level only.  A spread source is evaluated and forced to array WHNF when
the literal is evaluated, so its own evaluation row is in the literal's row;
its elements are not forced and their cells are inserted into the result
array unchanged and shared.  Ordinary entries remain delayed cells.  The
literal's pending row is bounded by the ordinary entries' rows and mention
rows and by the pending rows of the spread sources, so forcing an inserted
element pays the same costs as forcing it through its source array.  An empty
spread contributes nothing; the result is a new vector, not an alias of the
source.  There is no spread in patterns, records, comprehensions or range
literals.

A range literal `[start, step; bound]` requires all three operands to have the
same type, `Int` or `Float`.  It has result type `[T]` and is sugar for the
matching native call `Arrays::range start step bound` (for `Int`) or
`Arrays::range. start step bound` (for `Float`).  Its evaluation row is the
union of the three operand rows and `Error`; the literal therefore always
carries `Error`, even when the operands are valid constants, and there is no
separate static rejection of constant invalid ranges.  The operands are
evaluated once from left to right and checked when the literal is forced.

A comprehension `[ element | p1 in s1 [if g1] | ... | pn in sn [if gn] ]`
has one or more generators separated by `|`, each with an optional guard.
Every source must have an array type `[A_i]`; `List` and `Iter` are not
accepted sources.  The first source is checked in the enclosing scope; each
later source is checked with the binders of all earlier generators in scope,
so an inner source may depend on an outer pattern.  Generator `i`'s pattern is
checked against `A_i` with the rules of a `let` pattern; its binders are in
scope in `g_i`, in every later source and guard, and in the element
expression.  Each generator opens a nested `let` scope, so later patterns may
shadow earlier binders as nested `let` bindings do.  Every guard has type
`Boolean`, and the element expression has type `B`; the result is a new `[B]`.

The comprehension is eager and walks the generators as nested loops left to
right: the first source is evaluated once, each later source once per
surviving combination of earlier binders, and the element expression once per
combination that passes every guard.  Its evaluation row is the union of all
sources' evaluation and pending rows, all guard rows and the element row.  An
empty source produces no combinations and skips any sources to its right,
while the element type is still inferred from the element expression or the
expected type.  For each combination, pattern binding, each generator's guard
and the element expression run in order; a false guard skips the remaining
generators for that combination.

A pair `(a, b)` has type `(A, B)` with a fresh pending row, built from the
component rows and their mention rows in the same way.  Its expression row is
the union of the component rows.

A record literal `#{val x = e; ...}` builds a structural record whose field
names, mutabilities and types are the written ones.  A field qualifier may be
omitted, and an omitted qualifier means `val`.  A field written as just an
unqualified name is shorthand for `name = name`; it is not accepted in an
update and takes no type annotation.  Each field's right-hand
side is checked and the record receives a fresh pending row bounded by the
field rows and their mention rows.  A field may carry a type annotation; the
annotation is an upper bound, so a field with a smaller pending row fits it.  A
record literal with at least one `var` field creates storage and adds `Cell`
to its expression row.

A record update `#{base | val x = e; ...}` requires `base` to have a record
type.  An omitted update qualifier also means `val`.  Each written field must
already exist in the base with the same mutability; changing `val` to `var` or
`imm` or vice versa is `E0015`.  Fields not written are inherited from the
base by reading them through the base, and
the result type has the full field set of the base.  The update's pending row
is bounded by the written fields' rows, the base's pending row and the mention
rows.  Adding a field that the base does not have is allowed by the grammar
and elaboration as a new field of the resulting structural record; an existing
field with a different mutability is rejected.  Reading a field of a record
through `r@field` charges the record's pending row, the row of `r`, and `Read`
when the field is `var`.  An unknown field is `E0015` with a suggestion from the
record's fields; projecting from a non-record is `E0015`.

The pending row attached to an aggregate type is described in
[chapter 5](05-types.md) §5.5.  Writing `@` with a row on a non-aggregate type
atom is rejected during elaboration.

## 6.3. Lambdas and blocks

A lambda `{ ... }` is a value of a function type.  Its parameter type is the
annotation if given, otherwise a fresh metavariable; its result type is the
annotation if given, otherwise a fresh metavariable.  The parameter is bound as
a `val` whose forcing row is the lambda's latent row: a use of the parameter
inside the body pays that latent row, and the body's evaluation row and mention
row must both be included in it.  The lambda itself has an empty evaluation
row: its latent effects are paid when it is applied.  A lambda that builds a
value from one of its own type parameters is type-directed and consumes those
type parameters before its ordinary value argument.

A block opens a scope, runs its statements in order and evaluates its final
expression.  Each expression statement is evaluated to weak head normal form
(see [chapter 9](09-evaluation.md)).  The block's result type is the final
expression's type, and the block's evaluation row is the union of the
statements' and final expression's rows, plus a marker effect:

- if the block has no local `var` bindings, no marker is added;
- if it has local `var` bindings and the block's result type can hold state
  that is reachable from one of those variables, the block adds `Cell`;
- otherwise, if it has local `var` bindings, the block adds `Var`.

A block binding is `val`, `var` or `imm` (chapter 3 §3.6; rules in
[chapter 4](04-names.md) §4.5).  The right-hand side of a `val` is delayed.
A `val rec` is recursive: its name is visible in its right-hand side at a fresh
metavariable unified with the binding's type.  The annotation is only a type
and does not make a binding recursive; an annotated self-mention without `rec`
reports a one-release migration diagnostic (`E0018`), while an unannotated
self-mention without `rec` reads an outer binding or is `E0007`.  `var rec` and
`imm rec` are rejected (`E0018`).  A `var` is not recursive: its right-hand
side sees the previous scope, the binding is allocated as a delayed cell and
adds `Var`; reading it adds `Read`; assignment adds `Rebind`.  The row variable of a `var` starts open and
is bounded below by the declaration's right-hand side and every later
assignment.  An `imm` freezes the copied value or closure graph at the
declaration point; the static restrictions on snapshots are in
[chapter 4](04-names.md) §4.5 and [chapter 9](09-evaluation.md) §9.6.

A binding's annotation is checked by subsumption, not equality, so an
aggregate value with a smaller pending row fits an annotated type.  For `imm`
the frozen type and row are what the binding exposes; freezing rewrites
captured `var` bindings to `val`, rejects a function that applies a
constructor with a `var` field (such a constructor allocates storage each time
it is called and the frozen row promises none), and rejects an enumeration
whose content contains mutable state (see [chapter 9](09-evaluation.md) §9.6).

Assignment `x := e` targets a `var` binding and replaces its cell with a
delayed right-hand side that sees the old binding.  Assignment to `val`, `imm`
or a parameter is `E0008`.  A path assignment `r@a@b := e` reads the traversed
records, requires every intermediate field to be a record and the assigned
field to be `var`; the right-hand side sees a shallow copy of the path with the
old field value and is delayed.  A plain assignment does not read the target;
a path assignment reads the base name when it is `var` and each intermediate
`var` field it traverses.

## 6.4. `if`, `let` and `match`

`if c then t else f` requires `c : Boolean`.  Its type is the common type of
the two branches; `Nothing` (the type of an empty array) is bottom, so an empty
array branch takes the other branch's type.  Its row is the union of the
condition's, the two branches' and any `Cell` created by an aggregate or
branch expression that escapes.  At run time the condition is forced to weak
head normal form and the selected branch remains delayed.

`let p = e in b` checks `e` in the enclosing scope and binds the names of `p`
in a new scope around `b`.  The right-hand side is evaluated where the `let`
stands (its effects happen at that point), and a plain-name binding aliases the
value's cell, so forcing the name later costs the right-hand side's row.
`let rec x = e in b` makes the single name `x` visible in `e`; if `x` does not
occur free there, it is an ordinary alias, exactly as `let x = e in b`.
Without `rec`, a self-mention in `e` refers to an outer binding of that
spelling or is `E0007`; for one release an annotated single-name `let` that
mentions itself without `rec` reports the migration diagnostic (`E0018`).  A
destructuring `let` pattern is never recursive and does not accept `rec`: its
names are bound only after the right-hand side is checked, and a mention in the
right-hand side refers to an outer binding.  A destructuring pattern forces the
right-hand side to weak head normal form to inspect it; a plain name pattern
does not force it.  A `let` pattern accepts
names, `_`, `()`, parenthesised patterns, comma pairs and record patterns (with
optional nested let patterns); it does not accept literals, constructor
patterns or `val` patterns.  Duplicate names in one `let` pattern are `E0009`.

`match subject to | p1 ... => block ...` evaluates `subject` to weak head
normal form and tries clauses in order.  A clause has one or more alternative
patterns; the first alternative that accepts the subject supplies the clause's
bindings.  A guard is evaluated only after a pattern matches and must be
`Boolean`; if it is `false`, the next clause is tried.  A clause without a
guard is an unguarded clause for coverage purposes.  Every alternative of one
clause must bind the same names at the same types; otherwise the clause is
rejected.  A pattern may not bind the same name twice, and a pattern binder may
not shadow a binding in the same scope (`E0009`).  Clause bodies share one
result type, joined by `Nothing` as bottom for aggregates, and the match's row
is the union of the subject's, every guard's, every clause body's and every
pattern's row.  A non-exhaustive match is `E0021`.

## 6.5. Patterns

The pattern forms are:

| Form | Accepts | Binds / effects |
|---|---|---|
| literal (`Int`, `Float`, `String`, `Boolean`, `()`) | a value equal to the literal | nothing; forces the subject |
| `_` | every value | nothing |
| name | every value | binds the matched cell; no read |
| tuple `p, q` or `(p, q)` | a pair of exactly two components | component binders and rows |
| constructor `#C p ...` | an enumeration value of case `C` with exactly that many fields | field binders; a binder of a `var` field is mutable, and inspecting a `var` field adds `Read` |
| record `#{name; name = p; ...}` | a record with the named fields; exact without `...`, partial with a trailing `...` | field binders and rows; the subject is forced to WHNF and its pending row is charged once; a `var` field binder is mutable, and touching a `var` field adds `Read` |
| `val path` | a value structurally equal (`==`) to the value of `path` | nothing; adds `Read` when the compared type holds a cell, plus the row of evaluating `path` |
| array `[p ...]`, `[p ...; tail]` | exact prefix, optionally followed by a tail array | prefix and tail binders and rows |
| `p : T` | values accepted by `p` at type `T` | same binders; unifies `T` |
| `p as n` | values accepted by `p` | binders of `p` plus `n` for the whole value |
| `front |-> rest` | a `String` with a split into prefix `front` and suffix `rest` | binders of both sides; first split that satisfies both |
| `rest <-| back` | a `String` with a split into prefix `rest` and suffix `back` | binders of both sides; first split that satisfies both |

A record pattern in `match` writes its fields without qualifiers or type
annotations: `name` binds the field, and `name = p` matches the field against
any match pattern `p`.  Without `...` the pattern is exact and the subject must
have exactly the named fields; a trailing `...` after `;` makes it partial and
ignores fields not named.  `...` may appear only last, and `#{...}` with no
named field is rejected.  A field must exist in the subject's record type
(`E0015` otherwise); a duplicate field or a duplicate binder, and a binder that
shadows another binder in the same pattern scope, are `E0009`.  The subject is
forced to WHNF and its record pending row is charged once.  A plain binder
aliases the field cell without forcing it; a nested pattern forces only when it
needs the value.  A `var` field touched by anything other than `_` adds `Read`;
a binder of a `var` field is a mutable alias whose assignment updates the field
and whose right-hand side sees the old value, while `_` declines the field
without a read.  Record patterns may be alternatives and may carry `as`.
`let` record patterns keep their own form and qualifiers (chapter 3 §3.6).

A bare name pattern binds the cell without reading it; reading the name later
pays its pending row.  A constructor pattern requires the constructor to be in
scope and the subject to be that enumeration; the field count must equal the
constructor's arity (otherwise the type error reports the expected number of
fields).  A bare name that binds a `var` field is a mutable alias of the
field's cell: reading the name adds `Read`, and `x := e` replaces the field's
value (the right-hand side still sees the old value), just as a path assignment
replaces a `var` record field.  A pattern that inspects or destructures a
`var` field reads it when the pattern matches, while `_` declines the component
and costs nothing; an alias around a destructuring such as `(a, b) as whole`
binds `whole` to the mutable field cell and the inner names to its components.
Every alternative of one clause must bind the same names at the same types and
with the same mutability.  A binder of a `val` or `imm` field is immutable;
assigning it is `E0008`.  A `val` pattern evaluates its
path at the pattern's position and compares with structural equality `==`; if
the compared type contains a `var` field or an enumeration with a `var` field,
the comparison adds `Read`.  `|->` and `<-|` require a `String` subject and
infer both sides as `String`; matching tries split positions from left to right
(the first position whose prefix and suffix both match wins).  A tuple pattern
must have exactly two components.

A pattern may be annotated with a type; the annotation is unified with the
subject type.  `as` on a pattern binds the whole matched cell, and in a match
clause an `as` written after all alternatives belongs to the clause (chapter 3
§3.5).

## 6.6. Match exhaustiveness

The checker reports `E0021` when an unguarded set of clauses cannot cover every
value of the subject's resolved type.  The check is intentionally conservative
and examines only top-level patterns of unguarded clauses:

- A clause that contains any irrefutable pattern covers every value, so the
  match is exhaustive.  A top-level pattern is irrefutable when it is a name,
  `_`, a tuple of irrefutable components, a record pattern whose field patterns
  are all irrefutable, or an alias/cast around an irrefutable pattern.  A
  refutable field pattern makes the whole record pattern refutable, so it does
  not cover the subject.
- For an enumeration type, each constructor must appear in some unguarded
  clause as a constructor pattern whose fields are all irrefutable.  A
  constructor covered only by a nested pattern, a literal field or a `val`
  field is not considered covered.  Missing constructors produce the hint
  `missing: #Ctor _ ...` with one wildcard per field.
- For `Boolean`, both `true` and `false` must appear as literal patterns; the
  hint lists the missing literal(s), for example `missing: true, false`.
- For `()`, a `()` literal pattern must appear; the hint is `missing: ()`.
- For an array type, some unguarded clause must have a pattern with an
  irrefutable prefix and an irrefutable tail (covering every length from that
  prefix length onward), and every shorter length from zero to that prefix
  length minus one must be covered by an irrefutable exact array pattern.  If
  not, the hint is ``add `[]` and a `[first; rest]` clause to cover every length``.
- Every other subject type (integers, floats, strings, pairs, records,
  functions and type variables) has no enumerable literals, so it requires an
  irrefutable top-level pattern; the hint is ``add a wildcard `_` `` clause to
  cover the remaining values`.  A record pattern with a refutable field is not
  irrefutable and does not cover the subject.

Guards are ignored by the coverage analysis: a guarded clause never counts as
covering values.  Nested patterns are not analysed recursively; only the
top-level pattern shape and the irrefutability of its immediate components
matter.  Aliases and casts are stripped when deciding coverage.  An
enumeration with a missing definition in scope falls back to the wildcard hint.

## 6.7. `using` lifetimes

`using name = acquire in body` evaluates `acquire`, checks that its type is a
declared foreign handle type, and binds `name` as an immutable binding in the
scope of `body`.  The static effect row is the union of the acquisition row,
the body row and the close operation's effect.  At run time the acquired
handle is released through the handle type's declared `close` operation on
every exit from `body`: normal completion, a catchable `Error` handled by an
outer handler, an aborting or returning handler clause, and a `resume` that
leaves the body or the clause.  A close runs exactly once per `using`; nested
and sequential `using` scopes close innermost first, and every remaining close
runs before a chosen error is propagated.  If the close call itself fails at run time on a
normal exit (for example a missing symbol, stale handle or callback error),
that failure is raised as an ordinary `Error`; the close operation's returned
value is discarded, so a non-zero C status is not treated as a failure unless
a wrapper checks it.  If the body already exits with an error, the body error
wins.  A handle that escapes without `using` is
closed once at shutdown as the finalizer safety net, unless it was already
released, so a handle is never closed twice.

## 6.8. Foreign operation calls

An operation of a `foreign effect` is called like a curried function with its
single tuple argument: `open 'file'` for a single parameter and
`exec (db, 'sql')` for a tuple.  The operation has no implicit `Error` row and
returns the declared raw boundary result.  The logical library name in the
`foreign` declaration is resolved through the project's `marr.av` manifest and
allowlist; a missing, denied or wrong-ABI library is rejected statically, and
a missing file, load failure or missing C symbol is a run-time diagnostic that
names the library and symbol.  A stale or mismatched handle is rejected before
the C call.  A returned handle token is matched to a live table entry of the
same library and type (reusing its identity) or creates a fresh entry with a
fresh generation.  Callback arguments are pure Mårran functions invoked through
libffi closures for the duration of the call; an error in a callback is
returned as a diagnostic after the C call rather than unwinding through C.
