# The BAMSE archive schema

Status: **design record**, 2026-12-06.  This record fixes the archive format
that Q22 (c), Q23 (a), Q26 (b), Q37 (i) and Q49 (i) require, on top of Q1–Q54
in `design/vm-bamse-round2.md` and the ABI in `design/bamse-abi.md`.  BS1–BS11
are decided here; the opcode set is the first closed set.  The format version
is `1`.  The alpha stage writes, reads and disassembles it; beta executes it.
It does not change the language or the observable behaviour.

## 1. Decisions

| # | Decision | Consequence |
|---|---|---|
| BS1 | Instructions are **fixed 32-bit words**: one opcode word plus 0–15 operand words. | Bounds checks and the disassembler are simple; the archive is larger than a varint encoding. |
| BS2 | The container has a **section table** with `{tag, offset, length}`; unknown sections are skipped, required ones are validated. | Tools can add or ignore sections; the header is a little larger. |
| BS3 | A corrupt, stale or unsupported archive is diagnostic **`E0024`**; a stale unit asks for `build`. | BAMSE is distinguishable from an invalid `ilyn` (`E0023`); no Haskell exception escapes. |
| BS4 | The payload is **binary**; `marr.bamse` is an **Av text index**.  Each unit is a sidecar under `.marran/bamse/`. | Tools read the index without decoding code; code stays compact. |
| BS5 | The writer is **canonical**: little-endian, 8-byte alignment, zero padding, no timestamps, sorted tables. | The same input and compiler version produce the same bytes. |
| BS6 | `Int` and the coefficient of a finite float are **canonical sign + length + big-endian magnitude**; a float is the exact `Scientific` value, not IEEE-754. | `show` and `==` keep the interpreter's exact decimal behaviour; `0.1` does not become a binary approximation. |
| BS7 | Strings, constants, types and symbols are **deduplicated and sorted** by their canonical bytes. | Deterministic indices; no hash-map iteration in the output. |
| BS8 | Every code block carries a **frame name table**; the `NAME` section is required. | The interpreter fallback of AB8 can rebuild the same `EnvId` chain and the same `var` cells. |
| BS9 | Effects, operations and natives are stored as **qualified names**; the loader assigns dense ids and patches the code (F4, I4). | Per-unit archives link without per-call string comparison; an unknown name is `E0024`. |
| BS10 | Unit keys and file names mirror `ilyn`: a normalized project-relative key, `A+B-<hash>.bamse` for a cycle, `external/<sha256>` outside the root. | The two artifact trees use one identity rule. |
| BS11 | Versioning is `formatVersion` (schema), `compilerVersion` (writer) and `builtinVersion` (native table); any mismatch is stale or unsupported. | A unit is never silently run against a different compiler or builtin table. |

## 2. Conventions

- A **word** is 32 bits, unsigned, little-endian.
- A **u64** is little-endian.
- A **string** is `u32 length` followed by that many bytes of UTF-8, no NUL.
  A reader validates UTF-8; a length above `0x7fffffff` is invalid.
- An **int** is `u8 sign` (0 non-negative, 1 negative), `u32 length`, then
  `length` bytes of big-endian magnitude.  There is no leading zero; zero is
  `sign = 0, length = 0`.
- A **hash** is the 32 raw bytes of SHA-256; the text form is lowercase
  hexadecimal with a `sha256:` prefix, as in `ilyn`.
- **Alignment**: every section starts at an 8-byte boundary and its length is
  padded with zero bytes to a multiple of 8.  The padding is not part of the
  logical payload.
- **No compression** in the unit.  A distribution bundle may compress the
  whole `.bamse` file as a wrapper, but that is not this format.
- **No timestamps**, no absolute paths, no locale-dependent text.

## 3. File layout

```text
+--------------------------------------------------+
| magic "BAMSE\0\0\0"                 8 bytes      |
| formatVersion                       u32          |
| sectionCount                        u32          |
| sectionTable[sectionCount]         24 bytes each |
|   tag[4] | reserved u32 | offset u64 | length u64|
+--------------------------------------------------+
| section payloads, 8-byte aligned                 |
+--------------------------------------------------+
```

- `magic` is exactly `42 41 4d 53 45 00 00 00`.
- `formatVersion` is `4` for this schema.  Version 2 added the instruction flags
  word (`CALL.delayed`) and the import form of `CLOSURE`; version 3 adds the
  module key to `SYM ` exports and imports so two modules of one merged cycle
  unit can publish the same name; version 4 adds the record pattern kind to
  `PAT ` and the `FIELDGET.box` flag for a linked record `var` field binder.
- `sectionCount` is at most 64.
- `offset` is absolute from the start of the file; `length` is the logical
  payload length.  Sections do not overlap and do not include the preamble.
- `reserved` is zero and is ignored by a reader.
- A tag is four ASCII bytes.  Unknown tags are skipped; duplicate tags are an
  error.
- The canonical writer emits sections in this order:

  `META`, `FILE`, `STR `, `CST `, `TYPE`, `PAT `, `HAND`, `CODE`, `SYM `,
  `GLOB`, `EFF `, `NAT `, `SPAN`, `NAME`, `SRC `, `DBG `.

  The constant table is `CST `, not `CONST`: a tag is exactly four bytes, and
  `CONST` is the mnemonic of the instruction that pushes a constant.

  The reader accepts any order; offsets are the only guide.

Required sections: `META`, `FILE`, `STR `, `CST `, `TYPE`, `CODE`, `SYM `,
`GLOB`, `EFF `, `NAT `, `SPAN`, `NAME`, `SRC `.  `PAT `, `HAND` and `DBG ` are
optional; an absent table is empty.

## 4. Sections

### 4.1 `META`

```text
u32      flags            ; bit 0 runtime unit, bit 1 executable, bit 2 debug
u32      builtinVersion
u32      entryBlock       ; 0xffffffff when not executable
u32      fileCount
[32]byte interfaceHash
string   compilerVersion
string   unitKey
```

`unitKey` is the normalized project-relative unit key, the `external/<sha256>`
key, or `@runtime` for the runtime unit.  `interfaceHash` is the unit's public
hash from `ilyn`; the loader compares it with the current interface.  A runtime
unit has bit 0 set, no entry, no source, `fileCount = 0` and a zero
`interfaceHash`.

### 4.2 `FILE`

```text
u32 count
entry {
  u32      pathString      ; index into STR
  [32]byte sourceHash      ; over the normalized source bytes
  u64      sourceOffset    ; into SRC
  u64      sourceLength
  u32      flags           ; bit 0 external, others reserved
}
```

Source is normalized as in `ilyn`: UTF-8, LF, no BOM.  `pathString` is the
project-relative path, or the logical `external/<sha256>` path.  A path is
spelled with `/` on every platform, so a module has one name in the table
wherever the unit was built.  The source
bytes are stored once in `SRC `; the table points at the range.

### 4.3 `STR `

```text
u32 count
entry: u32 length, then `length` bytes of UTF-8
```

Strings are deduplicated and sorted by their UTF-8 bytes; an index is stable
for a given set.  Every string referenced elsewhere is an index here, except
the inline strings of `META`.

### 4.4 `CST `

```text
u32 count
entry {
  u8 tag
  tag 1: int        { int value }                    ; Int
  tag 2: float      { u8 kind; finite payload? }     ; Float
  tag 3: string     { u32 stringIndex }              ; String
  tag 4: bytes      { u32 length; u8[length] data }   ; Bytes
  tag 5: ctor       { u32 nameString; u32 typeIndex; u32 arity;
                      u8[arity] mutability }
  tag 6: boolean    { u8 value }                      ; Boolean, 0 or 1
  tag 7: nil        { }                               ; ()
}
```

- `tag 2`, float: `kind` is 0 finite, 1 `+Infinity`, 2 `-Infinity`,
  3 `NaN`.  A finite value is `{ int coefficient; i64 exponent }`, the exact
  `Scientific` pair.  It is canonical: trailing zeros are removed from the
  coefficient and the exponent is adjusted; zero is `coefficient = 0,
  exponent = 0`.  This is required because `FloatValue` is exact decimal, not
  IEEE-754; a binary double would change `show` and `==`.
- `tag 5`, constructor or record layout: `nameString` is the constructor or
  record name; `typeIndex` is the record or enum it belongs to, so the runtime
  can recover the `TypeRep` without a separate operand; `arity` is the field
  count; `mutability` is 0 `val`, 1 `var`, 2 `imm` per field, matching
  `Types.Mutability`.

Constants are deduplicated and sorted by their canonical bytes.  `VBottom` is
a runtime value, not a constant; `VType` and `VTypeApp` are built by `TYPEAPP`
from `TYPE`, not by `CONST`.

### 4.5 `TYPE`

The type table is the binary envelope of the `ilyn` type schema
(`docs/ilyn-schema.md` §4–§7).  It does not define a second type expression
grammar: a type entry is the **canonical `ilyn` text**, and the loader runs the
existing `ilyn` reader on it.  Enum definitions and `with` argument tuples are
small binary tables beside it, built from the same canonical types.  This is
what keeps `with`, `parse`, printing and the checker from drifting apart.

```text
u32 typeCount
type {
  u32 length
  u8[length] canonicalType        ; an `ilyn` `type` (§4), UTF-8
}
u32 enumCount
enum {
  u32 nameString
  u32 paramCount
  param[] { u32 binderString }    ; canonical a0, a1, ...
  u32 caseCount
  case[] {
    u32 nameString
    u32 fieldCount
    field[] { u8 mutability; u32 nameString; u32 typeIndex }
  }
}
u32 argTupleCount
tuple { u32 arity; u32 typeIndex[arity] }
```

- A `type` entry is canonical: binders are `a0`, `e0`, `r0`, records are
  sorted by field name, refs are `{module, name}` or `{native, name}`.  It is
  the same text `ilyn` writes.  `forall` is a normal tag here even though the
  runtime erases it: the entry has to round-trip.
- An `enum` entry carries the `EnumDef` a compiled type names: the declaration
  of the constructor that named it, and any declaration of the same unit that a
  type entry mentions -- a constructor's type, or a `with` argument -- even
  when the code never builds a case, because `parse` has to construct the
  value the text describes.  A published type text that mentions an
  enumeration applied as a type argument, as `Outer#[Inner]` does, brings
  `Inner` along, and so does a recursive field that names its own declaration.
  A constructor, or a `with`, whose type would have to name an enumeration of
  another unit is not compiled, so no text here refers to a declaration the
  archive does not hold.  A type entry names an enum by its `ref`; the loader
  resolves it against this table.  A recursive declaration is one entry, not
  an expansion, so a finite table describes a value of any depth.  A field's
  type is rendered on its own with the declaration's parameters seeded first,
  so two fields that name the second parameter both say `a1` instead of each
  numbering from `a0`.
- A `tuple` is the argument list of `with`: `TYPEAPP` references one, and the
  list is a value of the type table, not a run of consecutive indices.
- Types and tuples are deduplicated and sorted by their canonical bytes; enums
  are ordered by name, so two builds of the same unit write the same table.  A
  `typeIndex` in an enum field or a tuple points into the `type` array; a
  `with` instruction points at a `tuple`.

The runtime never re-parses source to rebuild a type: the canonical text is
parsed once at load and interned into the existing `IR.TypeRep`
(`TypeText.decodeTypeText`).  A `record` field's name order is the canonical
sorted order, which is also the interpreter `Env` map order, so the typed
layout of Q13 (b) is the same in both engines.  A record type is written with
a closed empty row: the row of a literal is a fresh variable at every
occurrence and carries nothing the layout needs, and a closed row lets two
literals with the same fields share one entry.

### 4.6 `PAT `

```text
u32 count
entry { u8 kind; u32 length; u8[length] canonicalPattern }
```

The pattern table is for diagnostics and for the pattern id of Q15 (c).  The
decision tree is compiled into the code (tests and jumps); a `MATCH`
instruction names the pattern of the alternative whose tests follow, so the
disassembler and a failure report can describe the clause.  `canonicalPattern` is the pattern as the shared
pretty-printer writes it, in UTF-8; `kind` labels the entry for the
disassembler: literal (int, float, string, unit or Boolean), bind, as, cast,
wildcard, array, tuple, constructor, `val`, starts, ends or record.  A pattern
may be absent from an archive that has no `match`; then the section is empty.

### 4.7 `HAND`

```text
u32 count
entry {
  u32 effectIndex
  u32 thenBlock
  u32 captureCount
  capture[] { u32 depth; u32 index }
  u32 clauseCount
  clause[] { u32 opIndex; u32 arity; u32 block; u32 flags }
}
```

A handler is installed by `HANDLE handlerIndex, bodyBlock, cont`; the body runs
under the handler, `then` runs after the handler is popped, and the clauses are
the effect's operations.  `capture` uses the same `(depth, index)` addressing as
`LOADCAP` to resolve the handler's lexical environment against the current
frame: clauses and `then` run in that environment, which is what `makeClause`
requires (AB5).  A handler with no captures has `captureCount = 0`.  `opIndex`
is the operation's index inside the effect entry; `thenBlock` is a block of
arity 1 applied to the body's WHNF result after the pop.  `flags` bit 0 marks a
clause that mentions `resume`; the dispatcher uses it for the one-shot rule of
AB5/AB6.  Such a clause block takes `arity + 1` parameters: the operation's
arguments, then the continuation.  A clause without the flag takes `arity`.

`HANDLE` carries the instruction `delayed` flag: with it clear the handler is
installed where the instruction stands, and with it set the instruction
allocates a cell that installs the handler, runs the body and applies `then`
when the cell is forced.  A handler in a position the interpreter delays is
therefore a thunk whose body performs nothing until somebody reads it, which is
the only way a `val` bound to a handler can stay unforced.  A snapshot copies
the cell the way it copies a deferred call: the captures are frozen and the
copy installs its own handler when it is forced.

### 4.8 `CODE`

```text
u32 blockCount
block {
  u32 nameString        ; 0 = empty
  u32 arity
  u32 freeVars
  u32 frameSlots
  u32 codeOffset        ; instruction index into the stream
  u32 codeLength        ; instruction count
  u32 flags
}
u32 instructionWordCount
u32 words[]
```

The block table is followed by one instruction stream.  `codeOffset` and
`codeLength` count **instructions**, not words.  A jump target is an absolute
instruction index in the unit's stream.  The loader decodes the stream once,
records the word offset of each instruction, and checks every operand count
against the opcode table.  A block is a contiguous instruction range, so its
spans are the parallel `SPAN` entries of the same range.

`freeVars` is the number of captured cells a closure of this block carries.  A
declared function has zero.  A lambda block has one parameter and `freeVars`
captures: its frame slots are the argument slots first, then the captured
cells, and `LOADCAP depth index` reads capture `index` of the current block
(`depth 0`) at slot `arity + index`.  `CLOSURE` pops its captures in creation
order, so the generator pushes them in the order the block reads them.  A
closure with zero captures is still a block value: it is the same object as the
block reference, and no capture table is allocated.

#### Instruction frame

```text
word0: bits 0..7   opcode
       bits 8..15  operand count n (0..15)
       bits 16..31 flags (opcode-specific)
operand: u32, little-endian, n of them
```

Flag bit 0 is `delayed`: the instruction is in a position the interpreter
does not evaluate until the value is forced.  It is meaningful on `CALL`,
`TAILCALL`, `NATIVE`, `PERFORM` and `HANDLE`.  The generator sets it for a call in a
delayed position whose eager form would be observable: an imported declaration
(whose body it cannot see), an operation, a call to an impure function of the
unit, or an application with an operand that may hold a deferred cell.  A pure
call with pure operands keeps the eager form.  A reader rejects any other flag
bit, and a flag on any other opcode, with `E0024`.  `CLOSURE` owns bit 1,
`value`: the closure names a declaration the interpreter bound once and pushes
that binding instead of a block of the unit, so every mention of the name is
the same address and `===` agrees with a fully interpreted run.  `FRESHVAR`
owns bit 1 too, `quiet`: the box it makes is an alias of a cell that already
exists, so no creation is counted.  `OPVALUE` owns bit 1 too, `lexical`: the
name is the binding an enclosing handler made in an environment of its own, so
the lookup starts there; without the bit it starts at the root environment and
falls through to the handler stack, which is where the interpreter resolves a
name no binding names.  The machine reads only the name, so an ambiguity the
stack reports is reported at the name's position, exactly as an interpreted run
reports it.  `CASEFIELD` takes no flags: the field entry it pushes is the field's cell, or
for a `var` field its box cell, and a pattern that reaches the field counts its
read through `LOADVAR` when it unwraps the box.  `FIELDGET` owns bit 1, `box`:
the field read pushes a linked box for a record `var` field binder instead of
the field's cell.  The linker
keeps such an import an import even when the declaration was compiled.  The
delayed form allocates
a `VDefer` cell instead of performing the call, so a `val` bound to such a call
keeps the interpreter's call-by-need order (AB8, §8 of the ABI).

A `ref32` operand is a `u32` whose bit 31 selects the namespace: 0 is a local
table index, 1 is an import index (resolved by the linker).  All other operands
are local indices unless the table says otherwise.  `CLOSURE` uses the same
rule: bit 31 clear names a block of this unit, bit 31 set names the unit's
`SYM ` import whose declaration the closure calls.  The linker patches an
import reference to a block index when the target was compiled, and leaves it
when the declaration stays interpreted.

#### The first closed opcode set

| # | Name | Operands | Meaning |
|---|---|---|---|
| `00` | `NOP` | — | no operation |
| `01` | `CONST` | const | push a constant |
| `02` | `LOADLOCAL` | slot | push a local slot |
| `03` | `STORELOCAL` | slot | pop into a local slot |
| `04` | `LOADCAP` | depth, index | push a captured cell |
| `05` | `LOADGLOBAL` | ref32 | push a global `var` cell |
| `06` | `STOREGLOBAL` | ref32 | pop into a global `var` cell |
| `07` | `POP` | — | force the top to weak head normal form and drop it |
| `08` | `DUP` | — | duplicate the top |
| `09` | `SWAP` | — | swap the top two |
| `0a` | `JUMP` | target | jump |
| `0b` | `JUMPIF` | target | pop a Boolean, jump if true |
| `0c` | `JUMPIFNOT` | target | pop a Boolean, jump if false |
| `0d` | `CLOSURE` | block ref32, n | pop n captures, push a closure |
| `0e` | `CALL` | n, cont | call with n arguments and a continuation |
| `0f` | `TAILCALL` | n | tail call with the caller's continuation |
| `10` | `RETURN` | — | apply the current continuation |
| `11` | `CONSTRUCT` | ctor const, n | pop n fields, push the value |
| `12` | `FIELDGET` | field, mutability | pop a record or enum, push the field, counting a `var` read; bit 1 `box` pushes a linked box for a record `var` field binder |
| `13` | `FIELDSET` | path length, base `var` flag | pop the right-hand side block, the path and base names, and a record, and write the field |
| `14` | `MATCH` | pattern | set the pattern id for diagnostics |
| `15` | `RAISE` | — | pop the message and perform `Error.error` |
| `16` | `PERFORM` | op ref32, n | perform an effect operation |
| `17` | `HANDLE` | handler, body, cont | install a handler and run the body, or build a delayed cell |
| `18` | `RESUME` | — | resume the current continuation |
| `19` | `NATIVE` | native ref32, n | call a native, or push a partial below its arity |
| `1a` | `FORCE` | — | force the top to WHNF |
| `1b` | `TYPEAPP` | tuple | apply a type-argument tuple (`with`) |
| `1c` | `ARRAY` | n | pop n cells, push an array of them |
| `1d` | `PAIR` | — | pop two cells, push the pair |
| `1e` | `CASE` | ctor const, n, fail | pop the subject, jump unless it is that case with n fields |
| `1f` | `TESTCONST` | const, fail | pop the subject, jump unless it is that literal |
| `20` | `CASEFIELD` | field | pop a case, push the cell of one field (a `var` field's box) |
| `21` | `PAIRGET` | component | pop a pair, push the cell of one component |
| `22` | `ARRAYTEST` | n, tail, fail | pop the subject, jump unless it is an array of n elements (or at least n with a tail) |
| `23` | `ARRAYFIELD` | index | pop an array, push the cell of one element |
| `24` | `ARRAYREST` | n | pop an array, push the array of the elements after the first n |
| `25` | `NATIVEVAL` | native ref32 | push the interpreter's binding of a native |
| `26` | `FRESH` | — | pop a value, push a fresh cell forwarding to it |
| `27` | `SELFCLOSURE` | block, n, self | pop n captures, push the cell of a closure (or of the block's delayed call) that captures that cell |
| `28` | `LOADVAR` | slot | push the cell a mutable local's box names, counting the read |
| `29` | `LOADCAPVAR` | depth, index | the same for a captured mutable binding |
| `2a` | `STOREVAR` | slot | pop a cell into the box of the mutable local, counting the assignment |
| `2b` | `FRESHVAR` | — | pop a cell, push a box naming it, counting the creation |
| `2c` | `STORECAPVAR` | depth, index | the same assignment for a captured mutable binding |
| `2d` | `FORKVAR` | slot | push a copy of a mutable local's box, naming the same cell, silently |
| `2e` | `FORKCAPVAR` | depth, index | the same for a captured mutable binding |
| `2f` | `OPVALUE` | op ref32 | push the interpreter's value for the effect operation; bit 1 `lexical` starts the lookup in the handler's environment |
| `30` | `FREEZE` | block ref32, n captures | pop n captured cells and push the frozen deferred call of the block, or with bit 1 `value`, pop a value and push its snapshot |
| `31` | `IADD` | — | pop two cells, force both as `Int` left to right, push their sum |
| `32` | `ISUB` | — | the difference |
| `33` | `IMUL` | — | the product |
| `34` | `IEQ` | — | the Boolean equality test |
| `35` | `INEQ` | — | the Boolean inequality test |
| `36` | `ILT` | — | the Boolean less-than test |
| `37` | `IGT` | — | the Boolean greater-than test |
| `38` | `ILE` | — | the Boolean less-than-or-equal test |
| `39` | `IGE` | — | the Boolean greater-than-or-equal test |

`FRESH` gives a `val` binding the cell the interpreter gives it: the
interpreter allocates a thunk per binding, and `===` compares cells, so
`val y = x` must not evaluate to true for `=== x y`.  The new cell forwards to
the
popped value and is reduced to it on the first force, so the value inside is
the interpreter's, while the cell identity is the binding's.

`SELFCLOSURE` ties the knot of a recursive `let`: it allocates the cell the
binding names, builds the closure with the popped captures and the new cell in
position `self`, stores the closure into the cell and pushes the cell.  A call
through the binding and a self-call in the closure therefore read the same
cell, which is what the interpreter's recursive `let` binds.

Flag bit 1, `deferred`, is the form for a right-hand side that is not a
lambda: the cell holds the delayed call of a zero-argument block instead of
the block's closure.  The captures are the same, so the block reads its own
name through the cell; the first force runs the block, and a self-read inside
it reaches a cell that is already being forced, which is the blackhole the
interpreter reports as `E0020`.

A `var` binding is a slot holding a *box*: a cell whose content is the
address of the cell that holds the binding's current value.  The box is what a
slot and a capture keep, and it stays where it is for the whole life of the
binding, so a closure or a delayed block that captured it reads the binding
again whenever it runs.  That is what the interpreter gives them: its thunks
and closures hold the shared environment, not a cell.

`FRESHVAR` makes the box of a binding, naming the cell its right-hand side
made, and logs `EvCreate` unless its `quiet` flag (bit 1) is set.  A `let`
record pattern binds a `var` name to the cell the record already holds, and the
interpreter logs no creation there, so that box carries the flag; the box still
stands in front of the cell, because assigning the name moves the pattern's
binding and not the field.  `LOADVAR` and `LOADCAPVAR` push the cell the box
names and log `EvRead`, so the counters of a compiled program are the
interpreter's; a box never reaches a program, because a read always yields the
cell it names.  `STOREVAR` and `STORECAPVAR` point the box at the cell the
right-hand side built and log `EvRebind`.  The cell the box named before is
untouched, so a reader that already holds it keeps the older value, exactly as
the interpreter's environment rebinding leaves an earlier read alone.  A box
may also carry a link to the record environment and field it came from: a
`match` record pattern that binds a `var` field receives a linked box from
`FIELDGET.box` (or builds one in the interpreter), so `STOREVAR` moves the box
and replaces the field's cell in that record environment; the same update
keeps a later `FIELDGET` of the field and an assignment through the pattern
name in step.  An enumeration `var` field has no link: its box lives in the
enumeration's field entry, and the pattern binder shares that box directly.

`FORKVAR` and `FORKCAPVAR` copy the box so that it names the same cell.  The
right-hand side of an assignment is a thunk over the environment *before* the
assignment -- the interpreter builds it with a binding that pins the name to
the old cell -- so the block that side becomes takes such a copy as its
parameter and reads the old cell even after `STOREVAR` has moved the binding.
The copy is made when the assignment runs, so it logs nothing; the read of the
assigning name that the right-hand side contains is an ordinary `LOADVAR` and
is counted where the interpreter counts it, when the thunk is forced.  An
assignment to that name from inside its own right-hand side cannot be
compiled: the copy would keep the write, while the interpreter's thunk reaches
the binding itself, so the declaration stays with the interpreter.

`CALL`'s `cont` is a `ref32` with an extra rule: bit 30 set means a local slot
holding a computed continuation; clear means a static instruction index.  The
callee is below the arguments on the stack.  `TAILCALL` uses the caller's
continuation, so a self-tail-call is a jump with no frame (Q7 c).  `HANDLE`
takes a handler descriptor, a body block and a continuation; the handler is
popped before `then`, as in AB5.  `RAISE` is the encoding of a call to
`Error.error`, not a second error channel: a user handler of `Error` sees it,
and only an uncaught one reaches the bottom handler and `E0020` (AB7).
`NATIVE` with `n` below the native's arity builds a `VPartial` (AB9), so a
partial native call and a saturated one share one instruction.  A native
mentioned as a value is `NATIVEVAL`: the machine pushes the root binding the
interpreter made for the name, which is the one cell `===` can compare, and an
application applies it like any other value.
`CALL` and `TAILCALL` apply a callee with fewer, exactly or more arguments than
its arity: fewer build a partial value, exactly enter the block, and more apply
the remaining arguments to the value the block returns.  `field` is a zero-based index: the canonical sorted field order for a record,
the case's field list for an enum.  `FIELDSET` expects `record, value` on the
stack and pops the value first.

The match tests jump to a label instead of pushing a Boolean, so the
operand stack is empty between a test and the branch it guards.  `CASE`
compares the case name and the arity the constant names, `TESTCONST` compares
an integer, float, string, Boolean or unit literal by the constant's own kind,
and `CASEFIELD`/`PAIRGET` hand on the cell the nested pattern tests, unforced,
as `FIELDGET` does; a `var` field's entry is its box cell, so a pattern binder
can store the box and assign through it.  A compiled match forces its subject with `FORCE` where the
match stands, which is where the interpreter normalises it.  `ARRAYTEST`
compares the subject's length -- exactly for a pattern without a tail, at least
the written prefix for one with a tail -- and `ARRAYFIELD`/`ARRAYREST` hand on
the element cells and the sliced remainder, so a destructuring step shares the
cells exactly as the interpreter's `V.drop` does.

The set covers constants, locals and globals, closures, calls, constructors,
field access, effects, handlers, natives, forcing, `with`, arrays, pairs,
records and the match tests.  `ARRAY` and `PAIR` store the cells the stack carried, exactly as the
interpreter's literal stores the thunks it allocated for each element and each
component: the two engines hold the same graph, so `alen` on a cell built by
either one reads the same value, and a deferred element stays deferred until
something forces the aggregate.

`CONSTRUCT` opens the environment of a record literal from the field cells the
stack carries.  The constant is a `CCtor` whose `typeIndex` names the record's
`TYPE` entry, so the names and mutabilities of the fields come from the table
and the fields are pushed in its canonical sorted order; the environment is the
one a value of that type has, not a second layout, and a record built by either
engine is read by the other.  `FIELDGET` forces the receiver to weak head
normal form, as a field read does, and pushes the field's cell without forcing
it.  The first operand is the field's index in the canonical sorted order,
which is also the interpreter's `Env` map order, so the read needs no name
operand; the second is the field's mutability, and a `var` field logs the
`EvRead` the interpreter logs.  An enumeration's `var` field is stored as a
box cell whose content names the field's current value cell: a pattern binder
that names the field stores that box (so `LOADVAR` counts a read and
`STOREVAR` changes the field), while a pattern that inspects or destructures
the field first unwraps the box with `LOADVAR` (counting one read) and then
tests the target cell.  `CASEFIELD` itself only pushes the field entry and logs
no read; the generator emits it without flags.  A
literal field is a thunk in the interpreter, so the generator plans it in a
delayed position: a pure call stays eager, an impure one takes the deferred
form and runs when the field is forced, and reading one field does not run
another.

A record update is the same instruction: the checker gives it the base's full
field list, and an inherited field is a read through the base, so the update is
a literal with those field expressions.

An enumeration case is the same instruction with a `CCtor` whose `nameString` is
the case and whose `typeIndex` names the enumeration's `TYPE` entry; the arity
and the mutabilities are the case's fields.  The value is the interpreter's
`VEnum`, the case name and one cell per field, so both engines hold the same
shape.  A nullary case is pushed with no fields, which is the value itself.  A
field's mutability allocates the cell the interpreter would and logs no event,
because the interpreter's constructor logs none either.  `FIELDGET` on an enum
is not emitted yet: a field is only reached through a pattern, so `match` is the
increment that needs it.

`FIELDSET` is the write `r@a@b := e`.  The stack carries the receiver, the base
name, the path names and the right-hand side as a block, and the operands say
how many path segments there are and whether the base binding is `var`.  The
receiver is the binding's *cell*: for a mutable binding the slot holds its box,
so the machine can inspect the cell, count the read of the base name once (the
interpreter's `rebindPath` does the same), and hand the right-hand side a copy
of the box.  The machine walks the names through the record environments,
forcing each record as the interpreter's walk does and counting an intermediate
`var` field as a read.  It then copies the spine innermost first, giving the
right-hand side a shallow copy whose assigned field is the cell about to be
replaced, runs that block only when something forces it -- a write is a
statement, and the interpreter's rebind is not forced either -- and replaces
the field's cell in the real record, logging `EvRebind`.  The instruction
leaves nothing on the stack.  The write needs no instruction-index operand
because the field order of a record built by either engine is the environment's
name map, and the copy has to preserve the names the right-hand side reads.  A
`FIELDSET` in a frozen frame does not walk or write: the right-hand side is
evaluated in the frozen frame and dropped, which is the interpreter's frozen
form of the statement, and the base read is not counted.

`FREEZE` makes the snapshot an `imm` binding is.  Without flag bit 1 the
operands name the block of the right-hand side and the number of captured
cells; the machine freezes those cells the way the interpreter's `snapshotEnv`
does -- a mutable binding's box counts one `EvSnapRead` and is replaced by a
frozen plain cell -- and pushes a deferred call of the block: the block runs
when the snapshot is forced, with a *frozen* frame.  With bit 1 (`value`) the
operands are zero, the top value is copied in place, and the pushed value is
the snapshot of an already-built value; this is the eager form, used when the
right-hand side applies a constructor whose case has a `var` field, because
that constructor cannot be frozen and must be applied before the copy instead.
All copies of one instruction share one memo, so the snapshot preserves sharing
and terminates on a cycle.

A frozen frame is the interpreter's frozen code: a `var` statement allocates a
plain cell instead of a box and logs no `EvCreate`, a store evaluates its
right-hand side and drops it without logging `EvRebind`, a record literal maps
its `var` fields to `val` and logs no `EvCreate`, and a closure, delayed call
or handler block created there carries the bit.  A read of a captured `var`
name still counts when the cell it reaches is a box: a `let` pattern is not
rewritten by `freeze`, so its name keeps its box even in frozen code, exactly
as in the interpreter.  A snapshot that reaches a `resume` continuation is
refused with the interpreter's message, at the instruction's position.

A record with an `imm` field is not constructed yet: the snapshot that field
introduces is a later stage.  A match over an enumeration reaches a field
through `CASEFIELD`; a record pattern reaches a field through `FIELDGET`,
using the `.box` form for a `var` field binder and the ordinary form for an
inspection or a nested pattern.  `val` and cast patterns are not compiled, so
such a declaration is not compiled and is listed by `build` (AO1).  The numbers are
append-only.  This is the same staging as the stage ladder in
`design/vm-bamse-round2.md` §8: effects, handlers and `resume` are the delta
increment.

`IADD`–`IGE` fuse a saturated, non-delayed call of the integer natives
`+`, `-`, `*`, `ieq`, `ineq`, `<`, `>`, `<=` and `>=`.  Each pops the two
operands, forces both with the native's own `Int` shape check and message,
left to right, and pushes a fresh cell holding the result — an `Int` for the
three arithmetic opcodes, a `Boolean` for the six tests.  They carry no
operands and no flags.  A partial or delayed application is not fused: it
keeps its cell and its deferral, and `NATIVE` performs it.  `/` and `%` and
the float operators are not fused and stay `NATIVE`.

The numbers are append-only: a later compiler may add an opcode, never renumber
one.  The stack effects and control rules are the interpreter's and the ABI's;
this table fixes the encoding, not a second semantics.  A reader rejects an
unknown opcode with `E0024`.

Every operation on a `var` cell logs the same `EvRead`, `EvRebind`, `EvCreate`
and `EvSnapRead` events as the interpreter (AB4), whichever opcode touches it;
in particular `CONSTRUCT` allocates the cells of `var` fields, logging one
`EvCreate` per literal that has any, and `FIELDSET` rebinds one.

### 4.9 `SYM ` and `GLOB`

```text
SYM:
u32 exportCount
export { u8 kind; u32 moduleString; u32 nameString; u32 target; u32 flags }
u32 importCount
import { u32 unitString; u8 kind; u32 moduleString; u32 nameString }

GLOB:
u32 count
entry { u32 nameString; u32 initBlock; u32 flags }
```

Export kinds: 1 code (target is a block index), 2 `var` (target is a `GLOB`
index), 3 type alias (target is a `TYPE` type entry), 4 effect (target is an
`EFF` index), 5 operation (target is the **flat operation index**: effects in
table order, operations in the order stored in the effect entry), 6 native
(target is a `NAT` index), 7 enum (target is a `TYPE` enum entry), 8 row (a
checking-only declaration: `target` is `0xffffffff` and the entry always
carries the not-compiled flag), 9 `val` (target is a `GLOB` index for an
immutable module constant).  A row has no runtime representation; the
entry exists so that `SYM ` mirrors the unit's `ilyn` declarations.  Flags bit
0 means the declaration is **not compiled**: the linker binds the qualified
name to the interpreter's declaration through the AB8 adapter and ignores
`target` (`0xffffffff`).  This is how an alpha unit and a partially compiled later unit
stay loadable while the fallback is visible to `build` (AO1).  `moduleString`
is the normalized module path of the module that publishes the declaration as
its own; a declaration re-exported from another module or a native module keeps
its origin and adds no symbol to the re-exporting unit.  Together with the kind
and the name it identifies an export, so two modules merged into one cycle unit
may publish the same name.  Imports name the unit key, the kind, the
module key of the declaration and the name that module publishes; the linker
resolves the four through the exporter's symbols, and a missing symbol is
`E0024`.  The published name differs from the declaration's own name when the
target's module renamed it in an export list; the run translates the published
name back to the declaration before it asks the interpreter for a fallback
(AB8).  An import may name the importing unit itself: a declaration mentioned
as a value is the binding the interpreter made, and the unit's private
declarations are not symbols of its export table, so the loader accepts the
self-import without a symbol and the run binds it by name in the module the
import names.

`GLOB` is the table of top-level cells.  In `0.3.0.3` every `module val`
constant is an immutable entry: `initBlock` is `0xffffffff` when there is no
initializer, otherwise a zero-argument code block that returns the initial
value, and flags bit 0 marks the cell immutable.  Reads use `LOADGLOBAL`; no
`STOREGLOBAL` is emitted for a constant.  A `val` export or import symbol
targets the `GLOB` index, and the linker patches an imported constant to the
target's merged index.  TROLL initializes every global before the entry block
and initializes a global on demand when another initializer reads it first;
a cycle is reported as `E0020`.  Initializers run in the interpreter's order:
units in dependency order, declarations then imports (Q43 i).

### 4.10 `EFF ` and `NAT `

```text
EFF:
u32 effectCount
effect { u32 nameString; u32 opCount; op[] { u32 nameString; u32 arity } }

NAT:
u32 count
entry { u32 moduleString; u32 nameString; u32 arity; u32 flags }
```

Names are qualified and are stored as written by the compiler.  The loader
merges the tables of all linked units, assigns dense ids (F4), resolves
`NATIVE` against `Builtins` (I4), and patches the operands.  An unknown effect,
operation or native is `E0024`, not a run-time name lookup.

### 4.11 `SPAN`

```text
u32 count
entry { u32 fileIndex; u32 startLine; u32 startColumn;
        u32 endLine; u32 endColumn }
```

One entry per instruction: `SPAN[i]` is the span of the source expression or
statement that produced instruction `i`; a call instruction carries the span of
the application whose call it is.  A `0xffffffff` file index means no span.
Lines and columns are 1-based and match `Span`; the end points after the last
character.  Before executing an instruction the machine moves the diagnostic
position to its span, so an uncaught run-time error names the call the
interpreter names.  Diagnostics are rendered by the shared renderer (Q40 iii).

### 4.12 `NAME`

```text
u32 frameCount
entry {
  u32 blockIndex
  u32 bindingCount
  binding[] { u32 nameString; u8 mutability; u32 depth; u32 index }
}
```

The table maps a block's frame to the source names, mutabilities and
`(depth, index)` slots; `frameCount` equals `blockCount`, and a block with no
source names has `bindingCount = 0`.  It is what lets the AB8 adapter rebuild
the same `EnvId` chain with the same `Address` cells when an interpreted
declaration is called from V.  A unit that omits an entry cannot be crossed;
the declaration escalates instead.

### 4.13 `SRC `

The concatenated normalized source bytes.  `FILE` gives each file's range.
The writer stores the bytes once; the reader can quote a line for a diagnostic
without the `.marr` file (Q37 i, S-c).

### 4.14 `DBG `

Optional.  Labels, comments and any data that the disassembler can show but the
VM does not need.  A reader skips it when `META.flags` bit 2 is clear.

## 5. Linking and initialization

The loader reads the index, then each unit in dependency order:

1. Check magic, `formatVersion`, `compilerVersion` and `builtinVersion`.
2. Validate the section table, the counts and every index before allocating.
3. Verify the index `compilerVersion` and `builtinVersion`; for each unit verify
   its `metaUnitKey`, `interfaceHash` and `payloadHash` against the index
   entry, its `compilerVersion` and `builtinVersion`, and each embedded `FILE`
   source hash against `SRC `.  The loader does not compare `interfaceHash`
   with the current `ilyn` files.
4. Merge `STR `, `TYPE`, `EFF ` and `NAT ` into the process tables; assign
   dense ids and patch `ref32` operands.  `TYPE` brings its enum declarations
   and `with` argument tuples along: the loader concatenates them with the
   units' own and rewrites every type index a field or a tuple holds.
5. Resolve imports against the exporting unit's symbols by
   `(unit, kind, module, name)`.  An export with the "not compiled" flag is
   bound to the interpreter through the AB8 adapter
   instead of a code block.  Concatenate the `GLOB` tables in dependency order
   and rebase local and imported constant references; run the initializers in
   dependency order before the entry block.
6. Start TROLL at the root unit's `entryBlock`; a runtime unit (Q47) is linked
   read-only and is not an entry point.

The executable view is one image assembled from the ordered units.  The merged
tables concatenate the units' tables in dependency order: strings, constants,
types, type tuples, enums, patterns, handlers, blocks, instructions, imports,
effects and natives, with effects flattened by operation.  Every operand that
names a table moves by that unit's offset:
`CONST`, `JUMP*`, `HANDLE`'s body and continuation, `NATIVE`, `PERFORM`,
`MATCH`, `CONSTRUCT`, `TYPEAPP` and a `CLOSURE` that names a local block.  A
`CALL` continuation keeps bits 30 and 31 (computed, none) and has only its
index rebased.

`CLOSURE`'s import reference is resolved through the target unit's `SYM `
table.  When the declaration was compiled, the operand becomes the callee's
block in the merged block table and the call is an ordinary block call.  When
it was not, the reference stays an import, moves to the merged import table,
and the evaluator handles the call by binding the interpreter's declaration
(AB8); the run keeps a fallback slot per merged import.  A declaration of
another module in the same unit is a plain block reference and needs no import
row.  The image's `entryBlock` is the root unit's entry moved by that unit's
block offset, and is `0xffffffff` when no unit compiled `main`.

The merged image keeps only the tables the evaluator reads.  `FILE` and `SPAN`
move into it, with every span's file index rebased by the unit's file offset,
because the machine reports run-time diagnostics from them.  `NAME`, `SRC ` and
`DBG ` stay in the per-unit archives, which is what `dump` and the checks use.

A missing or stale unit is not rebuilt silently: `run` asks for `build`
(Q25 b).  The index is a cache; a tool may rebuild it by scanning unit headers,
but a normal run does not.

## 6. The index

`marr.bamse` is an Av document in the strict `ilyn` profile:

```av
{
  format: "bamse"
  formatVersion: 1
  compilerVersion: "0.2.9.9"
  builtinVersion: 1
  units: [
    {
      unit: "src/Base.marr"
      file: "Base.bamse"
      sourceHash: "sha256:..."
      interfaceHash: "sha256:..."
      payloadHash: "sha256:..."
    }
  ]
}
```

- The canonical writer sorts units by `unit` and uses the rules of
  `docs/av-profile.md` §3.5.
- `file` is relative to `.marran/bamse/`; a cycle unit is `A+B-<hash>.bamse`,
  a single module `Base.bamse`.
- `sourceHash` is the hash of the sorted `(path, sourceHash)` pairs of the
  unit's files; the pairs are written as the canonical Av list of
  `{ path: <unit key>; sourceHash: <file hash> }` maps, so the hash has one
  spelling.  `interfaceHash` is the unit's `ilyn` public hash; `payloadHash`
  is SHA-256 over the whole `.bamse` file.
- `build` writes each unit atomically (temporary file, rename) and writes the
  index last under a lock file (Q49 i).  A crash leaves at most an unreferenced
  unit and, when the previous index survives, a stale index that asks for
  `build`.
- `dump bamse --check` validates the preamble, every section, the cross-table
  indices, the hashes and the index.  It reports the first failure as `E0024`.

## 7. Loader checks and `E0024`

`E0024` means "the BAMSE archive is invalid, stale or unsupported".  The
message names the unit path and the reason; there is no source span, so the
renderer uses the path and, when known, the byte offset.  The loader checks, in
this order:

1. magic, `formatVersion`, `sectionCount`;
2. section ranges: inside the file, 8-byte aligned, non-overlapping,
   non-duplicated;
3. required sections present; counts and lengths within their section;
   `SPAN` has exactly one entry per instruction; `PAT ` and `HAND` are present
   when a `MATCH` or `HANDLE` names one;
4. UTF-8 validity and string indices; type, constant, pattern, handler, block,
   span, name and symbol indices in range;
5. instruction decode: operand count, opcode, jump target, `ref32` namespace;
6. effect, operation and native names resolvable; imports resolvable;
7. hashes: source, interface, payload;
8. `compilerVersion` and `builtinVersion` equal to the running compiler's.

A failure is one diagnostic and a non-zero exit; no exception, no partial run.
A stale unit is the same code, with the `build` instruction in the message.
A newer `formatVersion` is "unsupported", not a crash.

## 8. Determinism

The canonical writer fixes every choice that could vary:

- section order as in §3; tables sorted as in §4; strings by UTF-8 bytes;
  constants by canonical bytes; types by canonical text; enums and tuples by
  their canonical bytes; exports by `(kind, module, name)`, imports by
  `(unit, kind, module, name)`;
- integers and float coefficients canonical as in §2 and §4.4;
- zero padding, no timestamps, no absolute paths, no platform-dependent
  newlines;
- a `ref32` namespace bit is part of the value, not of the formatting.

The same source, compiler version, builtin table and flags produce the same
bytes.  This is what makes the differential runner and the golden disassembly
meaningful.

## 9. Alpha

Alpha is tooling-only (Q2 a, Q38 i):

- `build` writes a **symbol-only** unit for every unit of the program:
  `META`, `FILE`, `STR `, the source blob and the `SYM ` exports, with the
  constant, type, pattern, handler, code and global tables empty.  Every
  export carries the "not compiled" flag and is listed by `build` (AO1); code
  generation starts in beta, when the loader can execute what it writes, and
  the closed opcode set then decides which declarations stop being
  interpreted.  No execution happens in alpha;
- `dump bamse` prints the preamble, tables, blocks and a disassembly;
- `dump bamse --check` runs the checks of §7;
- `run` still uses the interpreter;
- the shared `Diagnostic` record refactor (Q45 ii) lands here.

Acceptance: the same input produces identical bytes; a writer/reader round-trip
over synthetic modules that cover every table and every opcode preserves every
entry; a truncated, overlapping or unknown-opcode archive is `E0024` and never
a Haskell exception; the disassembler shows the source span of every
instruction that has one.

## 10. Provisional

The opcode set is the first closed set, not the final instruction selection.
Beta may add opcodes (append-only) or refine the stack effects; the
encoding frame, the section layout and the versioning rule do not change.  The
`PAT ` and `HAND` descriptor payloads may gain fields in beta for the same
reason; a reader rejects a payload it does not know, and `formatVersion` covers
a change that cannot be skipped.

The type table is the canonical `ilyn` text plus the enum and tuple tables of
§4.5; if `ilyn` gains a type tag, the BAMSE reader gains it in the same change,
and a `formatVersion` bump is recorded here.
