# Foreign functions and FFI

Mårran calls C through a small, typed boundary.  A project declares the C
functions it wants and the handles it will keep, names the shared library in
its `marr.av`, and calls the operations like ordinary functions.  The boundary
is synchronous: arguments are evaluated, copied into C values, the C call
returns, and the Mårran value is built in the other direction.  Pointers,
struct layouts and the host's calling convention stay behind the boundary;
Mårran code sees only the declared types below.

## 1. Declaring a foreign effect

A `foreign` effect block names one logical library and maps Mårran operation
names to C symbols:

```marr
foreign 'sqlite' effect Sqlite
  'sqlite3_open' as open : String -> Db;
  'sqlite3_exec' as exec : (Db, String) -> CInt32;
  'sqlite3_close' as close : Db -> CInt32
end

foreign 'sqlite' type Db close
```

The string `'sqlite'` is a logical library name, not a file path.  It is the
key that the project's manifest maps to an actual library and that the
allowlist permits.  The block has no type parameters, declares at least one
operation, and may appear once per library in a module.  Operation names and C
symbols are unique within the block.

Each operation takes one argument, which may be a tuple, and returns one
boundary value.  A tuple argument is flattened recursively into the C
parameter list: `exec (db, 'select 1')` passes the handle token and the string
as two C arguments.  The operation has no implicit `Error` row of its own: if a
C function reports its failure with a status code such as `CInt32`, a Mårran
wrapper checks the code and performs `Error` explicitly.

The operation is performed as the effect named by the block.  A function that
calls `open` therefore names `Sqlite` in its row, and the runtime's native
foreign handler is the only handler for that effect.  A Mårran `under` handler
for a foreign effect is rejected with `E0016`; there is no Mårran implementation
of the operation to supply.

## 2. Boundary types and conversions

A foreign operation's parameter and result types are limited to the boundary
allowlist:

- any C scalar: `CInt8`, `CInt16`, `CInt32`, `CInt64`, `CUInt8`, `CUInt16`,
  `CUInt32`, `CUInt64`, `CSize`, `CFloat`, `CDouble`;
- `Boolean`, `String` and `Bytes`;
- a named foreign handle type such as `Db`;
- an `opaque type` whose representation resolves to an allowed boundary type;
- a pure callback `A -> B` whose effect row is empty and whose parameters and
  result are themselves boundary types.

`Int`, `Float`, records, enumerations, arrays, `()`, pairs outside the
operation's tuple argument, polymorphic types and effectful callbacks are
rejected statically.  The C scalar types are distinct from `Int` and `Float`;
no implicit conversion happens at a call.  The native `FFI` module converts
between them explicitly:

```marr
cint32_of_int   : Int -> {Error} CInt32
int_of_cint32   : CInt32 -> Int
cdouble_of_float : Float -> {Error} CDouble
float_of_cdouble : CDouble -> Float
```

The integer converters check the target C range and perform `Error` for an
out-of-range value.  The float converters accept every `Float`, including
`NaN` and the infinities, and round to the selected IEEE type; their `Error`
row is still part of the conversion interface.  Chapter 10's module table
lists all eleven families.

At the C boundary, `String` and `Bytes` cross as a `{ const uint8_t *ptr;
size_t len; }` pair with a copy in each direction, `Boolean` as `uint8_t`,
each C scalar as the corresponding C type, and a foreign handle as a
`uint64_t` token from the runtime's handle table.  A returned string must be
valid UTF-8; a malformed return value is a runtime diagnostic, not a corrupted
Mårran `String`.

## 3. Configuring the library

The logical library must be allowed and mapped in the project-level `marr.av`:

```av
foreign {
  allow ["sqlite"]
  libs {
    sqlite {
      file "libsqlite3.so"
      abi 1
    }
  }
}
```

`file` is resolved relative to the directory containing the `marr.av` that
declares it.  `abi` must equal the compiler's FFI ABI version, which is `1` in
`0.3.0`.  The allowlist and mapping belong to the project layer: a user
configuration may not set `foreign`, and a package in `morko.av` cannot grant
permission.  `--allow-foreign=sqlite` adds a name to the allowlist for one run,
but it does not supply a `libs` entry.

A declaration whose library is not allowed, not mapped, or maps to a different
ABI is rejected statically.  A library that is allowed but missing at run time,
a missing C symbol, a stale handle or a failed boundary conversion becomes a
runtime diagnostic pointing at the call position.  Apart from the `using`
close failure described below, these failures are not catchable through the
`Error` effect.

## 4. Handles and `using`

A `foreign 'lib' type Name close` declaration introduces an opaque handle type
with no Mårran representation.  The named `close` operation must belong to a
`foreign effect` of the same logical library, take exactly one `Name` argument,
and return an allowed boundary result.  If several visible foreign effects of
that library provide a matching `close`, the declaration is rejected as an
ambiguous release operation.

A foreign handle is an immutable reference to a runtime table entry.  Equality
compares the entry and its generation, `imm` preserves the identity, and
printing shows a placeholder such as `<handle sqlite::Db #1>`.  `parse with` on
a foreign type is always rejected, and the handle has no structural pattern of
its own.

`using name = acquire in body` is the normal way to keep a handle:

```marr
funct query (path String) : {Sqlite; Error} CInt32 =
  using db = open path in exec (db, 'select 1')
```

The acquired value must be a declared foreign handle type.  The scope's effect
row is the union of the acquisition row, the body row and the close
operation's effect.  The runtime releases the handle through `close` on every
exit from the body: normal completion, a catchable `Error` handled outside,
an aborting or returning handler clause, and a `resume` that leaves the body.
Nested and sequential scopes close innermost first, and all remaining closes run
before a chosen error is propagated.  A close failure on a normal exit is
raised as an ordinary `Error`; a body error wins over a close failure.  The
close operation's return value is discarded, so a non-zero C status is not a
failure unless the program's `close` wrapper makes it one.

A handle that escapes without `using` is closed once at shutdown by the
finalizer safety net, unless it was already released.  A handle is never closed
twice.  A stale, released or mismatched handle is rejected before the C call.

## 5. Calls and callbacks

Foreign calls are synchronous.  The operation is called like a curried Mårran
function: `open path` for one parameter, `exec (db, query)` for a tuple
argument.  Each argument is forced and converted before the C call; the
returned value is converted and wrapped before the call returns.

A pure callback `A -> B` with an empty effect row may be passed as an argument.
The runtime supplies a libffi closure valid for the duration of the outer
call.  If the callback fails, including a malformed boundary conversion, the
failure is stored and reported after the C call returns; it is never allowed to
unwind through C.  In `0.3.0`, returning a callback as an operation result or
passing a callback to another callback is reported as a runtime diagnostic.

## 6. Where to read more

The normative details are in the reference manual: boundary types in
[chapter 5](../reference-manual/05-types.md) §5.2.1, declarations in
[chapter 7](../reference-manual/07-declarations.md) §7.8, calls in
[chapter 6](../reference-manual/06-expressions.md) §6.8, the manifest in
[chapter 12](../reference-manual/12-cli.md) §12.4.1, and diagnostics in
[chapter 11](../reference-manual/11-diagnostics.md).  The `FFI` conversion
signatures are in [chapter 10](../reference-manual/10-standard-library.md)
§10.2.19, and [Handlers in depth](15-handlers.md) explains why a foreign effect
has no Mårran handler.
