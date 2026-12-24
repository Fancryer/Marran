# Mutation, blocks and snapshots

Most values never change after they are built.  A few algorithms are clearer
with a mutable binding, and the language provides one: `var`.  This chapter
shows assignment, the effects a mutable binding costs, and `imm`, which takes
a snapshot of a value or a closure.

## 1. `var` and `:=`

A mutable binding is declared with `var`:

```marr
var x = 1;
x := + x 1;
sayn x;          //| 2
```

`:=` assigns to a name.  The right side is evaluated first; `x := + x 1`
therefore reads the old value and stores the new one.  The final expression of
the block is still its value, so a block can end with an assignment and return
`()`:

```marr
funct clear (r #{var n Int}) : {Var; Rebind; Cell} () =
  r@n := 0
```

Assignment to a field uses a path: `record@field := value`.  Chapter 10 shows
the record form.

The example mixes mutation with a block value:

```marr
--8<-- "app/marr/guide/09-blocks/mutation.marr"
```

```text
--8<-- "app/marr/guide/09-blocks/mutation.out"
```

The first `sayn` reads `1`.  The assignment changes it to `2`.  The third line
is a parenthesised block: `val y = * x 3` binds `6` for that block, and the
block's value is `7`.  The final assignment multiplies the outer `x` by ten,
so the last line is `20`.

## 2. The effects of a mutable binding

Mutation is not hidden.  The checker records it in the effect row:

| Row entry | Added by |
|---|---|
| `Var` | declaring a `var` binding |
| `Read` | reading a mutable binding |
| `Rebind` | assigning to one |
| `Cell` | letting mutable state escape into a closure, record or enum |

A plain `var` that is read and assigned needs `{Var; Read; Rebind}`.  The
example declares exactly those.  `Cell` appears when a mutable cell is stored
somewhere that outlives the block, because a value with a known type must not
quietly keep a hidden reference.  The freeze example below needs it for its
closure; chapter 10 needs it for a record with a `var` field.

An effect row is a promise.  A function with an empty row cannot perform
`Output`, `Input` or `Var`, and a caller that writes `{Output}` cannot call a
function that needs `Var` unless the caller's row names it too.  This is why
`main` in the example lists the mutable entries: the body reads and writes.

A mention copies a binding into a value that is built now: a lambda, an
aggregate, a `val` or an `imm`.  If the binding holds mutable state, the copy
reads it and costs `Read`.  When the binding's type is not solved yet, the
checker waits until the surrounding declaration is finished.  A type parameter
or a pure type then costs nothing; a type that turns out to hold state costs
`Read`.  An accumulator whose element type is still open therefore stays
polymorphic, while the same code with a state-bearing element type is rejected.

## 3. `imm`

`imm` takes a snapshot at the point of declaration.  A later write through the
original binding does not reach the snapshot:

```marr
var n = 1;
imm frozen = n;
n := 2;
sayn frozen;   //| 1
sayn n;        //| 2
```

The same rule applies to a closure.  `imm` freezes the code of the function and
the state it captured, so the snapshot keeps its own copy of that state:

```marr
--8<-- "app/marr/guide/09-blocks/freeze.marr"
```

```text
--8<-- "app/marr/guide/09-blocks/freeze.out"
```

The output is `1`, `2`, `1`, `0`, `2`:

1. `frozen` keeps the value `1`, and `n` becomes `2`.
2. `bump 1` increments the original `count` and returns `1`.
3. `imm snapshot = bump` copies the closure and freezes its captured `count`
   at `0`.
4. `snapshot 10` runs the frozen copy.  Its counter is still `0`; the write
   stays inside the snapshot, so the call returns `0`.
5. `bump 1` continues the original counter, now `2`.

The important part is that the two closures do not share the cell after the
snapshot.  `imm` is not a `val` alias; it is a copy made at that moment, and a
frozen closure does not advance the state it captured.

`imm` also works on a pure value such as a recursive function, where it simply
names the function and its captured bindings.  It does not make an effectful
operation pure: the frozen row is still part of the value's type.

## 4. Blocks and sequencing

Statements in a block run in order.  A statement that produces a value and is
followed by `;` discards that value; the final expression's value is the
block's value.  This is why the examples write:

```marr
sayn 'before';
sayn (compute ());
sayn 'after'
```

and not a list of expressions whose results would be thrown away one by one.
The last line has no semicolon.

A block in parentheses is an expression.  That makes it possible to use a
temporary binding inside a larger expression, as in the mutation example, and
to return a value from a branch without declaring a helper function.

## 4.1. `using` and foreign handles

A `foreign 'lib' type Name close` declaration introduces an opaque handle type
with a release operation `close`.  `using name = acquire in body` binds the
acquired handle for the body and releases it through `close` on every exit:
normal completion, a catchable `Error`, an aborting or resumed continuation.
The acquisition, body and close effects all belong to the enclosing row.  A
runtime close failure on a normal exit is raised as an ordinary `Error`, while
a body error wins over a close failure; a non-zero return value from close is
discarded, and remaining nested or sequential closes still run first.  A handle that escapes without `using` is closed once at shutdown
as a safety net, and a handle released explicitly is never closed twice.
Handles are immutable references: `imm` preserves their identity, `==`
compares their table entry and generation, and printing shows
`<handle lib::type #n>`.

## 5. Next

Chapter 10, *Records and field access*, puts named fields on values and shows
the mutable-field form.
