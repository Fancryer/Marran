# `rec` for recursive bindings (0.3.x)

Status: **design record**, 2026-12-10.  R1–R6 are settled.  The implementation
lands with the `0.3.x` language work; `0.2.9.0` keeps the temporary rule that a
type annotation on a `val` marks it recursive.

## 1. The marker

A recursive binding is written

```marr
val rec f = ...;
let rec f = ... in ...
```

`rec` stands immediately before the bound name; a qualifier, if any, stays
first.  There is no `rec val`, and no `and`: one `rec` binds one name.  Mutual
recursion remains a property of unit-level declarations, where it already
works; local mutual recursion is not part of this change.

## 2. The annotation stops signalling recursion

In `0.2.x` a `val` is recursive when it carries a type annotation, and a
self-mention without one is an error.  In `0.3.0` the annotation is only a
type:

- `val f : T = e` is an ordinary binding, recursive only with `rec`;
- a mention of the bound spelling in the right-hand side without `rec` means
  the outer binding of that spelling, or `E0007` when there is none;
- for one release, an annotated self-mention without `rec` reports a
  migration diagnostic that asks for `rec` (`freeOccurs` is the check).

## 3. `rec` without an annotation

`rec` without a type annotation is allowed: the name is bound at a fresh
metavariable, the right-hand side is checked in its scope, and the binding is
generalised like an ordinary `val`.  This is monomorphic recursion.
Polymorphic recursion still requires an annotation; `forall`-annotated values
are not inferred yet (`docs/guide/13-generics.md` §5), so the polymorphic case
is out of scope for this change.

`var rec` and `imm rec` are rejected: a `var` would read the cell before it has
a value, and an `imm` would snapshot a value that does not exist yet.

## 4. A `rec` binding that does not mention itself

`let rec x = e`, where `x` does not occur free in `e`, is exactly `let x = e`:
the binding is an alias of the cell the right-hand side left, and
`let rec x = y in === x y` evaluates to `true`, as `let x = y` does.  For `val rec`
the distinction is unobservable, because a `val` always makes its own cell
(`val x = y` gives `=== x y` -> `false`).

Consequences:

- the interpreter creates the cyclic environment only when the flag is set and
  the name occurs free in the right-hand side; otherwise a `val` closes its
  thunk over the outer environment, as `var` does, and a `let` takes the
  ordinary alias path;
- the generator selects the self-cell plan (`PlanLetBind`/`SELFCLOSURE`, or the
  deferred self cell for a non-lambda right-hand side) under the same
  condition, and the plain plan otherwise;
- the `0.2.x` refusal "an annotated let that does not bind itself" disappears:
  there is no annotated recursive `let` any more, and an unused `rec` is an
  alias.

## 5. Effect on the engines

`rec` selects between two modes that already exist; it adds no third mode and
no opcode:

| Binding | Interpreter | TROLL |
|---|---|---|
| ordinary `val` | a fresh thunk cell over the outer environment | `PlanBind` (fresh cell) |
| ordinary `let` | the cell the right-hand side left | `PELet` (alias) |
| recursive `val` / `let` with a self-mention | a thunk over an environment that already contains the name | `PlanLetBind` + `SELFCLOSURE`, or the deferred self cell |

The generator must select by the flag and the occurrence, not by the presence
of the name in the plan: after the annotation rule is removed, a `val x = + x
1` with an outer `x` is legal and must read the outer binding, while `val rec
x = ...` without a self-mention is an ordinary `val`.

`rec` with a non-lambda right-hand side is covered by the VM work that
generalises `SELFCLOSURE` to a deferred self cell (the `self_recursive_val`
case); forcing such a cell reports the interpreter's `E0020`.

## 6. Not in scope

`rec` does not add recursive record types.  Records are structural
(`docs/guide/10-records.md`), and a cyclic type alias is rejected
("Cyclic type alias").  A record can take part in a cyclic value only through a
nominal enum, and that capability already exists with the `0.2.x` annotation
rule; `rec` changes the spelling, not the type system.  Nominal recursive
records, and the rule for forcing or printing a cyclic value, are separate
decisions.
