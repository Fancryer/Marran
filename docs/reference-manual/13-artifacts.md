# 13. Artifacts and formats

Status: normative for release `0.3.0`.

This chapter specifies the file formats a Mårran compiler writes and reads:
the Av data profiles, the `ilyn` interface schema, the BAMSE archive and its
index, and the `morko` package formats.  The language surface is specified in
chapters [2](02-lexical.md)–[9](09-evaluation.md); the formats here carry its
results.

## 13.1. The Av data profiles

The base grammar is Av `0.2`.  Av `0.3` is out of scope.  Mårran uses two
strict profiles of Av, sharing one lexer and one data parser:

- `marr.av` and `morko.av` are the **configuration profile**.  A person writes
  them, so `:` and `,` are optional.
- `ilyn`, `morko.lock`, registry entries and registry pages are the
  **interface profile**.  They are data-only, canonical and strict: `:` is
  required, and generated files carry no comments.

### 13.1.1. Common data core

```text
document  := entries? EOF                     ; configuration profile
           | '{' entries? '}' EOF             ; interface profile

entries   := entry (','? entry)* ','?
entry     := key ':'? value                   ; configuration profile
           | key ':' value                    ; interface profile, ':' required

key       := atom | string
value     := atom | string | int | list | map
atom      := [A-Za-z_][A-Za-z0-9_]*
string    := '"' character* '"'
int       := '-'? [0-9]+
list      := '[' (value (','? value)* ','?)? ']'
map       := '{' entries? '}'
```

Whitespace separates tokens.  A comment starts with `;` and runs to the end of
the line.  Strings are UTF-8 and use the Av escapes `\"`, `\\`, `\b`, `\f`,
`\n`, `\r`, `\t` and `\uXXXX`.

Both profiles reject: floats (`1.5`, `1e3`), hexadecimal integers (`#ff`),
`bytes` literals (`(#ff #00)`), declaration entries (`name := value`,
`name ::= value`), variable references (`'name`) and references (`exp.name`),
borrow operators (`~ + | & - ^ @` and their word spellings), and string
interpolation (`\(exp)`).  `;` always starts a comment, never a terminator.
A reader reports these as profile errors.

All Mårran names, including `Base::map`, `#Some` and `Box#[Int]`, are written
as strings.  If a tag collides with a reserved Av word (`true`, `false`, `nil`,
`null`, `overlay`, `unite`, `default`, `intersect`, `differ`, `either`,
`push`), write it as a string.

### 13.1.2. Configuration profile schema

`marr.av` has bare entries at the top level or one map.  Its schema, defaults,
search order and layers are specified in [chapter 12](12-cli.md) §12.4.
Relative paths in a configuration file resolve against that file's directory;
a path on the command line resolves against the working directory.  Unknown
keys, duplicate keys and wrong types are errors.

### 13.1.3. Canonical writer

The interface writer must produce the same bytes for the same data on every
platform:

- UTF-8, LF line endings, no BOM.
- Top-level keys are written in schema order.  Every `:` is explicit.
- A map is written one entry per line.  A list is written one item per line
  when it contains a map or is long; a short list of atoms, strings or integers
  may stay on one line with `,` between items.
- Multi-line entries and items are separated by a newline; there are no
  trailing commas and no comments.
- Strings escape `"`, `\`, and control characters; other Unicode is written
  as UTF-8.
- Lists whose order is not semantic are sorted: modules and index entries by
  key, dependencies by unit, published names by `(kind, name)`, declarations
  and values by name, constructors and operations by name.
- Integers are decimal, without `+`, leading zeros, floats or hex.

The same writer is used for files and for `publicHash`.

## 13.2. The `ilyn` interface format

An interface is the public boundary of one **compilation unit**, which is one
module or one strongly connected component of mutually importing modules.

### 13.2.1. Files and directories

```text
project/
  marr.av
  src/
    Main.marr
    Base.marr
    A.marr
    B.marr
  .marran/
    ilyn/
      Base.ilyn
      A+B-<hash>.ilyn
      marr.ilyn
```

- A unit file (`Base.ilyn`) contains exactly one unit.
- `marr.ilyn` is the project document: it always has an index, and it may
  also carry the full units as a bundle.
- The directory is `.marran/ilyn`; it is generated and not committed.
- A cycle file is named from the sorted module keys plus a short hash, for
  example `A+B-8f14e45f.ilyn`.  The index maps module keys and aliases to unit
  files.
- Native and built-in interfaces are embedded in the compiler, never in the
  project build directory.

A write failure is `E0023`.

### 13.2.2. The document envelope

```av
{
  format: "ilyn"
  formatVersion: 4
  compilerVersion: "0.3.0.8"
  index: [ ... ]?
  units: [ ... ]?
}
```

- A unit file has `units` with exactly one element and no `index`.
- A working `marr.ilyn` has `index` and no `units`.
- A distribution `marr.ilyn` has both: the index and the full units.
- `formatVersion` is the schema version.  Version `1` is the original schema;
  version `2` adds the `bytes` type tag; version `3` adds opaque types; version
  `4` adds declaration documentation fields (`doc`), and the current writer
  emits `4`.  A reader accepts versions 1–4 and rejects any other version
  (`E0023`).
- `compilerVersion` is the package version of the compiler that wrote the
  file.  A consumer of an interface treats a different `compilerVersion` as a
  stale file; `0.3.0` writes interfaces but does not read them back as a
  cache, so the field changes no build result.

A unit record:

```av
{
  key: "src/Base.marr"
  publicHash: "sha256:..."
  deps: [ { unit: "src/Lib.marr", publicHash: "sha256:..." } ]
  modules: [ ... ]
}
```

A module record:

```av
{
  key: "src/Base.marr"
  header: "Base"
  doc: "..."?
  names: ["Base"]
  source: "src/Base.marr"
  sourceHash: "sha256:..."
  publicHash: "sha256:..."
  published: [ ... ]
  values: [ ... ]
  types: [ ... ]
  effects: [ ... ]
  rows: [ ... ]
  support: { types: [ ... ], effects: [ ... ], rows: [ ... ] }
  spans: [ ... ]
}
```

- `key` is the normalized source path relative to the project root.  A source
  outside the root gets a logical key (for example `external/<sha256>`) and a
  `source` hint.
- `header` is the name written in `module ...`.
- `doc` is the documentation attached to the module header, omitted when
  absent (formatVersion 4 and later).
- `names` is the header name plus the file's base name, deduplicated; these
  are the spellings `import` and `M::x` may use.
- `source` is the source path, relative to the project root when possible.
- `sourceHash` is the hash of the normalized source text: UTF-8, LF, no BOM.
- `publicHash` is the hash of the module's canonical public surface.
- `published` is the name table the module offers to an importer, including
  re-exports.  A `published` entry is:

```av
{
  name: "map"
  kind: "funct"          ; funct | val | type | enum | effect | row
  origin: "src/Base.marr"
  target: "map"
  originPublicHash: "sha256:..."?   ; re-exports only
  enum: "Maybe"?         ; constructors only
  op: "read"?            ; effect operations only
}
```

A re-export keeps the origin of the declaration, not the module that
re-exported it.  Constructors and effect operations are derived from the
enumeration or effect definition, not duplicated in `values`.  `values` holds
top-level `funct` and `module val` declarations; a constant is published with
kind `val`.

`support` holds the private type, effect and row definitions reachable from
the public surface, transitively within the same module.  It is sorted,
deduplicated and participates in `publicHash`.

An index entry:

```av
{
  module: "src/Base.marr"
  names: ["Base"]
  unit: "Base.ilyn"
  publicHash: "sha256:..."
}
```

The index is the list of units a built tree contains.  `build` writes it and
`run`, `test` and `dump bamse` read it.  `0.3.0` does not scan unit files or
rebuild a missing or stale index: such an index is `E0024`, and the message
asks for `marran build`.

### 13.2.3. Payload types, rows, effects and schemes

References are either `{ module: "src/Base.marr", name: "Maybe" }` or
`{ native: "Int" }`.  Binders are grouped by sort:

```text
vars := {
  types:   [binder]
  effects: [binder]
  rows:    [binder]
}
```

Binder names are canonical (`a0`, `a1`, ... for types; `e0`, ... for effects;
`r0`, ... for rows), globally unique inside one declaration.  The order of
each binder list is semantic and preserved.  A `display` hint maps canonical
binders to source spellings:

```text
display := { names: { "a0": "T", "r0": "R" } }
```

It is written only when a source spelling differs, and is excluded from
`publicHash`.

Types:

```text
type :=
    { tag: "int" }
  | { tag: "float" }
  | { tag: "boolean" }
  | { tag: "string" }
  | { tag: "bytes" }                      ; formatVersion 2 and later
  | { tag: "unit" }
  | { tag: "nothing" }
  | { tag: "ref", ref: ref }
  | { tag: "array", elem: type, row: row }
  | { tag: "pair", first: type, second: type, row: row }
  | { tag: "funct", arg: type, ret: type, row: row }
  | { tag: "record", fields: [field], row: row }
  | { tag: "enum", ref: ref,
      types: [type-arg], effects: [effect], rows: [row] }
  | { tag: "var", name: binder }
  | { tag: "forall", vars: vars, lacks: lacks, body: type }

type-arg := the grammar of `type` without the `forall` case

field := { mut: "val" | "var" | "imm", name: "x", type: type, doc: "..."? }
```

`type-arg` is `forall`-free.  A `type` field, array element, pair component or
function argument may contain a `forall`; nominal argument groups may not.
`bytes` appears in version 2 and later; a version-1 document cannot contain
it.  Record and enumeration fields always carry their mutability.

Rows and effects:

```text
row :=
    { tag: "closed", effects: [effect] }
  | { tag: "open", effects: [effect], tail: binder }
  | { tag: "var", name: binder }

effect :=
    { tag: "effect", ref: ref,
      types: [type-arg], effects: [effect], rows: [row] }
  | { tag: "var", name: binder }
```

`lacks` stores effect identities:

```text
lacks := {
  effects: [ { var: binder, without: [effect] } ]
  rows:    [ { var: binder, without: [effect] } ]
}
```

`without` is a sorted, deduplicated set.  `welds` is the plain union of rows
and is not stored; `fuses` does not appear in the schema.

A value scheme is:

```text
scheme := {
  vars: vars
  lacks: lacks
  type: type
}
```

Declarations:

```text
type-def :=
    { kind: "alias", name: "Pair", vars: vars, body: type,
      doc: "..."?, display: display? }
  | { kind: "enum", name: "Maybe", vars: vars, cases: [case],
      doc: "..."?, display: display? }
  | { kind: "opaque", name: "Id", vars: vars,
      doc: "..."?, display: display? }
  | { kind: "foreign", name: "Db", library: "db", close: "close",
      doc: "..."? }

case := { name: "Some", fields: [field], doc: "..."? }

effect-def := {
  name: "State"
  vars: vars
  operations: [operation]
  doc: "..."?
  display: display?
}

operation := { name: "get", type: type, doc: "..."? }   ; a funct type

row-def := { name: "Console", vars: vars, body: row, doc: "..."?, display: display? }

value-def := { name: "id", scheme: scheme, doc: "..."?, display: display? }
```

An alias stores its body, not its expansion.  An enumeration is nominal and
stores its cases.  A row alias expands.  A `span` is:

```text
span := {
  kind: "funct" | "val" | "type" | "enum" | "effect" | "row"
  name: "map"
  start: [line, column]
  end:   [line, column]
}
```

`spans` are sorted by `(kind, name)`; a declaration without a span is omitted.
Constructors and operations do not get separate entries.

The encoding follows the first-order discipline of [chapter 5](05-types.md):
full application only, no `forall` in type arguments, non-recursive aliases,
rows as ACUI sets with a tail, an occurs check across sorts, and structural
sort checking.  The current exact-equality label matcher is sound but not
principal; that is an implementation limitation of `0.3.0`, not a
permission to change the schema.

### 13.2.4. Canonical form and hashing

- Binder names are assigned `a0, a1, ...`, `e0, ...`, `r0, ...` in traversal
  order; a nested `forall` gets fresh names.
- Effects in `RClosed` and `ROpen` are sorted by canonical encoding and
  deduplicated; an `ROpen` tail is written after the effects.
- Record fields are sorted by name; enumeration cases and effect operations
  are sorted by name.  Duplicate fields, cases or operations are rejected.
- `published` is sorted by `(kind, name)`; declarations and values by name;
  every `lacks` entry by binder; every `without` set by effect identity.
- Argument groups keep the order `types`, `effects`, `rows`; within a group
  the order is positional.  Every `vars` and every nominal application writes
  all three groups, even when empty.
- `display`, `doc` and `spans` are stored but never hashed.

`sourceHash` is `sha256:` plus the lowercase hex SHA-256 of the normalized
source text: UTF-8 without BOM, LF line endings.  Comments and whitespace are
preserved.

A module's `publicHash` is the hash of the canonical public form: `header`,
`names`, `published`, `values`, `types`, `effects`, `rows` and `support`.  It
excludes `key`, `source`, `sourceHash`, `spans`, `display` and `deps`.  A
unit's `publicHash` is the hash of its sorted module public hashes.  `deps`
stores `{ unit, publicHash }` sorted by unit and is excluded from the unit's
own `publicHash`.

`0.3.0` does not implement incremental rechecking.  Every command that
writes interfaces checks the sources it was given and rewrites them; no
`sourceHash` or `publicHash` is consulted to skip a unit.  The hashes and
`deps` are recorded so a later compiler can decide what to recheck, but they
are not a cache in this release.

### 13.2.5. Foreign declarations

The `ilyn` interface carries `foreign` and `opaque` declarations: an opaque
declaration's name and parameters without its representation, a foreign type's
logical library and `close` name, and a foreign effect's logical library,
operations, C symbols and signatures ([§13.2](#132-the-ilyn-interface-format)).
BAMSE code carries only the compiled subset; a function that uses FFI,
`using` or an opaque boundary stays interpreted and is reached through the
unit's import table, so the same unit can run on the interpreter and through
TROLL.  A BAMSE unit that calls FFI is platform specific because it names the
logical library and target of its `marr.av` manifest.

## 13.3. BAMSE archives

BAMSE (Bytecode Archive for Mårran Stack Evaluation) is the binary archive that
TROLL executes.  The interpreter remains the reference implementation; the
archive records the same graph and the same event counts.

### 13.3.1. Conventions

- A **word** is 32 bits, unsigned, little-endian.
- A **u64** is little-endian.
- A **string** is `u32 length` followed by that many bytes of UTF-8, no NUL.  A
  reader validates UTF-8; a length above `0x7fffffff` is invalid.
- An **int** is `u8 sign` (0 non-negative, 1 negative), `u32 length`, then
  `length` bytes of big-endian magnitude.  No leading zero; zero is
  `sign = 0, length = 0`.
- A **hash** is the 32 raw bytes of SHA-256; its text form is lowercase
  hexadecimal with a `sha256:` prefix.
- Every section starts at an 8-byte boundary and its length is padded with
  zero bytes to a multiple of 8.  Padding is not part of the logical payload.
- There is no compression, no timestamp, no absolute path and no
  locale-dependent text in a unit.

### 13.3.2. File layout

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
- `formatVersion` is `4`.  Version 2 added the instruction flags word
  (`CALL.delayed`) and the import form of `CLOSURE`; version 3 adds the module
  key to `SYM ` exports and imports so two modules of one merged cycle unit can
  publish the same name; version 4 adds the record pattern kind to `PAT ` and
  the `FIELDGET.box` flag for a linked record `var` field binder.  A reader
  rejects any other version with `E0024`.
- `sectionCount` is at most 64.
- `offset` is absolute from the start of the file; `length` is the logical
  payload length.  Sections do not overlap and do not include the preamble.
- `reserved` is zero and ignored by a reader.
- A tag is four ASCII bytes.  Unknown tags are skipped; duplicate tags are an
  error.

The canonical writer emits sections in this order:

`META`, `FILE`, `STR `, `CST `, `TYPE`, `PAT `, `HAND`, `CODE`, `SYM `,
`GLOB`, `EFF `, `NAT `, `SPAN`, `NAME`, `SRC `, `DBG `.

The constant table is `CST `, not `CONST`.  Required sections are `META`,
`FILE`, `STR `, `CST `, `TYPE`, `CODE`, `SYM `, `GLOB`, `EFF `, `NAT `,
`SPAN`, `NAME` and `SRC `.  `PAT `, `HAND` and `DBG ` are optional; an
absent table is empty.  The reader accepts any section order; offsets are the
only guide.

### 13.3.3. Sections

`META`:

```text
u32      flags            ; bit 0 runtime unit, bit 1 executable, bit 2 debug
u32      builtinVersion
u32      entryBlock       ; 0xffffffff when not executable
u32      fileCount
[32]byte interfaceHash
string   compilerVersion
string   unitKey
```

`unitKey` is the normalized project-relative unit key, the
`external/<sha256>` key, or `@runtime` for the runtime unit.  `interfaceHash`
is the unit's public hash from `ilyn`.  A runtime unit has bit 0 set, no
entry, no source, `fileCount = 0` and a zero `interfaceHash`.

`FILE`:

```text
u32 count
entry {
  u32      pathString      ; index into STR
  [32]byte sourceHash
  u64      sourceOffset    ; into SRC
  u64      sourceLength
  u32      flags           ; bit 0 external, others reserved
}
```

Source is normalized as in `ilyn`: UTF-8, LF, no BOM.  Paths use `/` on every
platform.  The source bytes are stored once in `SRC `.

`STR `:

```text
u32 count
entry: u32 length, then `length` bytes of UTF-8
```

Strings are deduplicated and sorted by UTF-8 bytes.

`CST `:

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

For a float, `kind` is 0 finite, 1 `+Infinity`, 2 `-Infinity`, 3 `NaN`.  A
finite value is `{ int coefficient; i64 exponent }`, the exact `Scientific`
pair; trailing zeros are removed from the coefficient and the exponent adjusted
so that zero is `coefficient = 0, exponent = 0`.  `mutability` is 0 `val`,
1 `var`, 2 `imm`.  Constants are deduplicated and sorted by canonical bytes.
`VBottom` is a runtime value, not a constant.

`TYPE` is the binary envelope of the `ilyn` type schema:

```text
u32 typeCount
type {
  u32 length
  u8[length] canonicalType        ; an `ilyn` `type`, UTF-8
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

A type entry is canonical `ilyn` text.  Enum entries carry the enumeration
declarations the compiled types name, including declarations reached through
type arguments, recursive fields and `with` arguments.  Types and tuples are
deduplicated and sorted by canonical bytes; enums are ordered by name.  A
record type is written with a closed empty row.

`PAT `:

```text
u32 count
entry { u8 kind; u32 length; u8[length] canonicalPattern }
```

The pattern table is for diagnostics and the pattern id of `MATCH`; the
decision tree is compiled into the code.  `canonicalPattern` is the pattern as
the shared pretty-printer writes it.  `kind` labels literal, bind, as, cast,
wildcard, array, tuple, constructor, `val`, starts, ends or record.

`HAND`:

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

`thenBlock` is a block of arity 1 applied to the body's WHNF result after the
handler is popped.  `flags` bit 0 marks a clause that mentions `resume`; such
a clause block takes `arity + 1` parameters (the operation's arguments, then
the continuation), while a clause without the flag takes `arity`.

`CODE`:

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

`codeOffset` and `codeLength` count instructions, not words.  A jump target is
an absolute instruction index in the unit's stream.  A block is a contiguous
instruction range; `SPAN` entries are parallel to instructions.  `freeVars` is
the number of captured cells a closure of the block carries; `LOADCAP depth
index` reads capture `index` of the current block at slot `arity + index`.

The instruction frame:

```text
word0: bits 0..7   opcode
       bits 8..15  operand count n (0..15)
       bits 16..31 flags (opcode-specific)
operand: u32, little-endian, n of them
```

Flag bit 0 is `delayed`: the instruction is in a position the interpreter does
not evaluate until the value is forced.  It is meaningful on `CALL`,
`TAILCALL`, `NATIVE`, `PERFORM` and `HANDLE`.  A reader rejects any other flag
bit, and a flag on any other opcode, with `E0024`.  `CLOSURE` owns bit 1,
`value`: the closure names a declaration the interpreter bound once and pushes
that binding instead of a block of the unit.  `FRESHVAR` owns bit 1, `quiet`:
the box it makes aliases an existing cell, so no creation is counted.
`OPVALUE` owns bit 1, `lexical`: the lookup starts in the enclosing handler's
environment.  `SELFCLOSURE` bit 1 is `deferred`: the cell holds the delayed
call of a zero-argument block rather than the block's closure.  `CASEFIELD`
takes no flags; a pattern binder of a `var` field keeps the field's box and
`LOADVAR` counts its read.  `FIELDGET` bit 1 is `box`: the read pushes a
linked box for a record `var` field binder instead of the field's cell.  `FREEZE` bit 1
is `value`: the top value is copied in place as an eager snapshot.  `HANDLE`
carries the `delayed` flag to build a cell that installs the handler when
forced.

A `ref32` operand is a `u32` whose bit 31 selects the namespace: 0 is a local
table index, 1 is an import index resolved by the linker.  `CALL`'s `cont` is
a `ref32` with an extra rule: bit 30 set means a local slot holding a computed
continuation; clear means a static instruction index.

The closed opcode set:

| # | Name | Operands | Meaning |
|---|---|---|---|
| `00` | `NOP` | — | no operation |
| `01` | `CONST` | const | push a constant |
| `02` | `LOADLOCAL` | slot | push a local slot |
| `03` | `STORELOCAL` | slot | pop into a local slot |
| `04` | `LOADCAP` | depth, index | push a captured cell |
| `05` | `LOADGLOBAL` | ref32 | push a global `var` cell |
| `06` | `STOREGLOBAL` | ref32 | pop into a global `var` cell |
| `07` | `POP` | — | force the top to WHNF and drop it |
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
| `12` | `FIELDGET` | field, mutability | pop a record or enum, push the field; bit 1 `box` pushes a linked box for a record `var` field binder |
| `13` | `FIELDSET` | path length, base `var` flag | pop value block, path and base names, and record, and write the field |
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
| `20` | `CASEFIELD` | field | pop a case and push its field entry; a `var` field entry is its box cell |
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
| `2f` | `OPVALUE` | op ref32 | push the interpreter's value for the effect operation |
| `30` | `FREEZE` | block ref32, n captures | pop n captured cells and push the frozen deferred call, or with bit 1 `value`, pop a value and push its snapshot |
| `31` | `IADD` | — | pop two cells, force both as `Int` left to right, push their sum |
| `32` | `ISUB` | — | the difference |
| `33` | `IMUL` | — | the product |
| `34` | `IEQ` | — | the Boolean equality test |
| `35` | `INEQ` | — | the Boolean inequality test |
| `36` | `ILT` | — | the Boolean less-than test |
| `37` | `IGT` | — | the Boolean greater-than test |
| `38` | `ILE` | — | the Boolean less-than-or-equal test |
| `39` | `IGE` | — | the Boolean greater-than-or-equal test |

`IADD`–`IGE` fuse a saturated, non-delayed call of the integer natives
`+`, `-`, `*`, `<`, `>`, `<=` and `>=`, and `IEQ`/`INEQ` fuse `Conv::==` and
`Conv::!=` when their instantiated type is `Int -> Int -> Boolean`.  Each pops
the two operands, forces both with the native's own `Int` shape check and
message, left to right, and pushes a fresh cell holding the result — an `Int`
for the three arithmetic opcodes, a `Boolean` for the six tests.  They carry no
operands and no flags.  A partial or delayed application is not fused: it
keeps its cell and its deferral, and `NATIVE` performs it.  `/`, `%`, the
float operators and `Conv::==`/`Conv::!=` at other types are not fused and
stay `NATIVE`.

Opcode numbers are append-only: a later compiler may add an opcode, never
renumber one.  A reader rejects an unknown opcode with `E0024`.  The stack
effects and control rules are those of the interpreter and the ABI; the table
fixes the encoding, not a second semantics.  Every operation on a `var` cell
logs the same `EvRead`, `EvRebind`, `EvCreate` and `EvSnapRead` events as the
interpreter.

A record pattern in `match` is a `PAT ` entry of kind `record`; its decision
tree reads each field with `FIELDGET`.  A plain or nested field pattern uses
the ordinary read (counting a `var` read when the pattern inspects the field),
while a `var` field binder uses `FIELDGET.box` to push a linked box.  The
linked box names the field's record environment and field, so `STOREVAR`
through the pattern name updates the record's field cell as well as the box;
the right-hand side of an assignment sees the old cell.  An enumeration `var`
field uses `CASEFIELD` and keeps its unlinked box in the field entry.

`SYM ` and `GLOB`:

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
`EFF` index), 5 operation (target is the flat operation index), 6 native
(target is a `NAT` index), 7 enum (target is a `TYPE` enum entry), 8 row
(checking-only; target is `0xffffffff` and the entry always carries the
not-compiled flag), 9 `val` (target is a `GLOB` index for an immutable module
constant).  `moduleString` is the normalized module path of the module that
publishes the declaration as its own; a declaration re-exported from another
module or a native module keeps its origin and adds no symbol to the
re-exporting unit.  `(unit, kind, module, name)` identifies a symbol, so two
modules merged into one cycle unit may publish the same name.  Flags bit 0
means the declaration is **not compiled**: the linker binds the qualified name
to the interpreter's declaration and ignores `target`.  Imports name the unit
key, the kind, the declaration's module key and the name the target publishes;
a missing symbol is `E0024`.  An import may name the importing unit itself.

`GLOB` is the table of top-level cells.  A `module val` constant is one
immutable entry: `initBlock` names the zero-argument block that returns its
initial value (`0xffffffff` when there is no initializer), and flags bit 0
marks the cell immutable.  The generator emits `LOADGLOBAL` to read a constant
and never emits `STOREGLOBAL`; TROLL initializes every global before the entry
block and runs a global's initializer on demand if another initializer reads it
first, reporting a cycle as `E0020`.  A `val` import/export symbol targets its
`GLOB` index, and the linker patches an imported constant to the target
global's merged index.

`EFF ` and `NAT `:

```text
EFF:
u32 effectCount
effect { u32 nameString; u32 opCount; op[] { u32 nameString; u32 arity } }

NAT:
u32 count
entry { u32 moduleString; u32 nameString; u32 arity; u32 flags }
```

Names are qualified and stored as written by the compiler.  The loader merges
the tables of linked units, assigns dense ids, resolves `NATIVE` against the
native table and patches the operands.  An unknown effect, operation or native
is `E0024`.

`SPAN`:

```text
u32 count
entry { u32 fileIndex; u32 startLine; u32 startColumn;
        u32 endLine; u32 endColumn }
```

One entry per instruction; `SPAN[i]` is the span of the source expression or
statement that produced instruction `i`.  A `0xffffffff` file index means no
span.  Lines and columns are 1-based and match source spans.  Before executing
an instruction the machine moves the diagnostic position to its span, so an
uncaught runtime error names the call the interpreter names.

`NAME`:

```text
u32 frameCount
entry {
  u32 blockIndex
  u32 bindingCount
  binding[] { u32 nameString; u8 mutability; u32 depth; u32 index }
}
```

`frameCount` equals `blockCount`; a block with no source names has
`bindingCount = 0`.  The table lets the interpreter fallback rebuild the same
environment chain with the same `Address` cells.  A unit that omits an entry
cannot be crossed; the declaration escalates.

`SRC ` is the concatenated normalized source bytes; `FILE` gives each file's
range.  `DBG ` is optional labels and comments; a reader skips it when
`META.flags` bit 2 is clear.

### 13.3.4. Linking and initialization

The loader reads the index, then each unit in dependency order:

1. Check magic, `formatVersion`, `compilerVersion` and `builtinVersion`.
2. Validate the section table, the counts and every index before allocating.
3. Verify the index `compilerVersion` and `builtinVersion`; for each unit verify
   its `metaUnitKey`, `interfaceHash` and `payloadHash` against the index
   entry, its `compilerVersion` and `builtinVersion`, and each embedded `FILE`
   source hash against `SRC `.  The loader does not compare `interfaceHash`
   with the current `ilyn` files.
4. Merge `STR `, `TYPE`, `EFF ` and `NAT ` into the process tables; assign
   dense ids and patch `ref32` operands.
5. Resolve imports against the exporting unit's symbols by
   `(unit, kind, module, name)`.  An export with the not-compiled flag is
   bound to the interpreter.  Concatenate the `GLOB`
   tables in dependency order and rebase every local or imported constant
   reference; a compiled `val` import becomes the target's merged `GLOB` index,
   while an uncompiled one stays an import resolved through the interpreter
   fallback.
6. Run every global initializer in dependency order, then start TROLL at the
   root unit's `entryBlock`; a runtime unit is linked read-only and is not an
   entry point.

A `CLOSURE` import reference becomes a block reference when the target was
compiled and stays an import when the declaration remains interpreted.  The
merged image keeps the tables the evaluator reads; `FILE` and `SPAN` move into
it with rebased file indices, while `NAME`, `SRC ` and `DBG ` stay in the
per-unit archives.  A missing or stale unit is not rebuilt silently: `run`
asks for `build`.

### 13.3.5. Determinism

The canonical writer fixes every choice that could vary:

- section order as above; tables sorted as specified; strings by UTF-8 bytes;
  constants by canonical bytes; types by canonical text; enums and tuples by
  canonical bytes; exports by `(kind, module, name)`; imports by
  `(unit, kind, module, name)`; globals in declaration order;
- integers and float coefficients canonical as specified;
- zero padding, no timestamps, no absolute paths, no platform-dependent
  newlines;
- a `ref32` namespace bit is part of the value, not of the formatting.

The same source, compiler version, builtin table and flags produce the same
bytes.

### 13.3.6. The `marr.bamse` index

`marr.bamse` is an Av document in the strict `ilyn` profile:

```av
{
  format: "bamse"
  formatVersion: 1
  compilerVersion: "0.3.0.8"
  builtinVersion: 3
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

- The canonical writer sorts units by `unit` and uses the rules of §13.1.3.
- `file` is relative to `.marran/bamse/`; a cycle unit is `A+B-<hash>.bamse`,
  a single module `Base.bamse`.
- `sourceHash` is the hash of the sorted `(path, sourceHash)` pairs of the
  unit's files, written as the canonical Av list of
  `{ path: <unit key>; sourceHash: <file hash> }` maps.
- `interfaceHash` is the unit's `ilyn` public hash; `payloadHash` is SHA-256
  over the whole `.bamse` file.
- `build` writes each unit atomically (temporary file, rename) and writes the
  index last under a lock file.  A crash leaves at most an unreferenced unit
  and, when the previous index survives, a stale index that asks for `build`.
- `dump bamse --check` validates the preamble, every section, the cross-table
  indices, the hashes and the index, and reports the first failure as `E0024`.

### 13.3.7. Loader checks and `E0024`

`E0024` means the BAMSE archive is invalid, stale or unsupported.  The message
names the unit path and the reason; there is no source span, so the renderer
uses the path and, when known, the byte offset.  The loader checks, in order:

1. magic, `formatVersion`, `sectionCount`;
2. section ranges: inside the file, 8-byte aligned, non-overlapping,
   non-duplicated;
3. required sections present; counts and lengths within their section; `SPAN`
   has exactly one entry per instruction; `PAT ` and `HAND` are present when a
   `MATCH` or `HANDLE` names one;
4. UTF-8 validity and string indices; type, constant, pattern, handler, block,
   span, name and symbol indices in range;
5. instruction decode: operand count, opcode, jump target, `ref32` namespace;
6. effect, operation and native names resolvable; imports resolvable;
7. hashes: source, interface, payload;
8. `compilerVersion` and `builtinVersion` equal to the running compiler's.

A failure is one diagnostic and a non-zero exit; no exception and no partial
run.  A newer `formatVersion` is unsupported, not a crash.

## 13.4. Package files

The package tool `morko` reads and writes the following files.  Its commands
and resolution rules are in `docs/morko.md`; the normative bytes are here.

| file | profile | written by | read by |
|---|---|---|---|
| `morko.av` | configuration | a person, or `morko add`/`remove` | the manifest reader |
| `morko.lock` | interface | `morko`, from a resolution | the lock reader, the loader |
| `entries/<name>/<version>.av` | interface | a person, or `morko publish`/`yank` | `morko index build`, `morko index check` |
| `index/<name>.av` | interface | `morko index build` | the resolver |
| `index.av` | interface | `morko index build` | the site; never a resolution |
| `docs/<name>/<version>.av` | interface | `marran docs` / `morko docs` | `morko index site` |

All six are closed schemas: an unknown key, a repeated key and a value of the
wrong type are errors, never defaults.  Every list the tool writes has one
fixed order that its reader checks.  A `git` or `path` list in a manifest is
the author's and is read in the order written.  A generated file is not edited
by hand; `morko index check` renders what `entries/` says and compares byte
for byte.  A bad package file is reported with the diagnostic renderer; `morko`
errors carry no code.

### 13.4.1. `morko.av`

The manifest is the configuration profile.  Its keys:

| key | type | required | meaning |
|---|---|---|---|
| `name` | string | yes | the package name (§13.4.2) |
| `version` | string | yes | semver 2.0, three numbers and an optional fourth; no build metadata |
| `marr` | string | yes | the compiler range the package is written for |
| `description` | string | no | one line, republished by the index |
| `license` | string | no | the licence of this package |
| `repository` | string | no | where the source lives |
| `deps` | map | no | at most the three tables below |

`description`, `license` and `repository` are optional locally; a published
version carries all three.  `marr` is read by the compiler, not the resolver: a
compiler outside the range refuses to build the package and names the package,
the range and itself.

`deps` has three optional tables; a dependency name occurs once across all of
them:

| table | shape |
|---|---|
| `registry` | a map from a package name to a range |
| `git` | a list of `{ name, url, rev }`, where `url` is `https://` and `rev` is a tag, branch or commit id |
| `path` | a list of `{ name, path }`, where `path` is relative to the manifest's directory |

A `git` or `path` dependency is a source for the same name, not a second
namespace.  A repeated name is an error naming both entries.  A `path`
dependency has no range; the version its own manifest declares is what the
lock records and what a drift breaks.

Version ranges use Cargo's grammar: `^`, `~`, `=`, `>=`, `>`, `<=`, `<` and
`*`, combined as a conjunction with spaces or commas.  A bare `1.2.3` means
`^1.2.3`; `1.2` means `>=1.2.0 <2.0.0`; `0.2.9` means `^0.2.9`, below
`0.3.0`; `*` accepts any stable version.  Four numbers are accepted wherever
three are: `>=0.2.9.5 <0.3` excludes `0.2.9` and admits `0.2.9.6`; a
three-number version sorts below the same three with a fourth.  A prerelease
is selected only when a requirement names one.

### 13.4.2. Package names

A name is 1–64 characters: a lowercase ASCII letter first, then lowercase
letters, digits, `-` or `_`, with `-` and `_` as single separators that never
start, end or repeat.  The only dotted form is `std.<name>`; `std.` belongs to
the official standard library, and only `https://github.com/Fancryer/Marran`
may publish such a name, which `morko publish` and `morko index check`
enforce.  Every Mårran keyword is reserved, as are `native`, `std`, `marran`,
`morko` and `marr`.  The same rule applies to a manifest, a lock and an entry.

### 13.4.3. `morko.lock`

The lock is the interface profile: one map, `:` required, keys in schema order,
every list sorted.  The same graph always writes the same bytes.

```av
{
  format: "morko-lock"
  formatVersion: 2
  packages: [
    {
      name: "local"
      version: "0.1.0"
      source: {
        kind: "path"
        path: "../local"
      }
      modules: "src"
      deps: ["map"]
    }
  ]
}
```

| key | type | meaning |
|---|---|---|
| `format` | string | exactly `"morko-lock"` |
| `formatVersion` | integer | `2`; version `1` is still read, another number is a read error |
| `packages` | list | one entry per resolved package, sorted by `name` |

A package has five fields: `name`, `version`, `source`, `modules` and `deps`.
`deps` is the list of package names it depends on, sorted, without ranges;
every name must also be a package of the same lock.  A name occurs once.
`modules` is the package's module directory, copied from its `marr.av`; an
absent key — every version-1 lock — means `.`.

`source` has a `kind`:

| `kind` | fields |
|---|---|
| `registry` | `url`, an `https://` tarball address; `sha256`, the digest of that tarball |
| `git` | `url`, the written `rev`, and `commit`, the 40-hex commit the revision resolved to |
| `path` | `path`, the directory relative to the manifest |
| `builtin` | nothing else: this compiler carries that package at that version |

A `builtin` entry is written when the standard-library packages of the lock are
exactly the compiler's snapshot; `morko fetch` creates no tree for it.  A lock
that names a standard-library package at another version turns the snapshot off
for the whole library, and such an entry is an ordinary `registry` entry.

The lock records the resolved graph and nothing else: no compiler version, no
manifest hash, no index snapshot.  It is committed for a program and for a
library, and excluded from a published tarball.

The lock is stale when, and only when:

1. a direct dependency of the manifest has no package in the lock;
2. a registry dependency's locked version does not satisfy its range;
3. a `git` or `path` dependency's source differs from the manifest (`url` and
   `rev`, or `path`), or the path package's own manifest declares another
   version;
4. a package in the lock is not reachable from the direct dependencies through
   `deps`.

The check reads the manifest, the lock and the manifests of path
dependencies — never the index.

### 13.4.4. Registry entries and pages

```text
entries/<name>/<version>.av   the source of truth, one file per version
index/<name>.av               generated: every entry of the package, oldest first
index.av                      generated: the catalog
```

`entries/` is the only part a person edits.  A directory is a package name and
a file is a version; a directory with no versions, a file not named
`<version>.av`, an entry whose `name` is not its directory, and an entry whose
`version` is not its file name are errors of `morko index build` and
`morko index check`.  Dotfiles are ignored.

An entry has exactly these keys; all are required except `modules`, which
defaults to `.`:

| key | type | constraint |
|---|---|---|
| `name` | string | a package name; must equal the directory |
| `version` | string | semver with an optional fourth number; must equal the file name |
| `marr` | string | a compiler range |
| `url` | string | `https://`; the release tarball of this version |
| `sha256` | string | `sha256:` and 64 lowercase hex digits; the digest of that tarball |
| `description` | string | one line |
| `license` | string | the licence of this package |
| `repository` | string | where the source lives |
| `modules` | string | the module directory, defaulting to `.` |
| `deps` | list | `{ name, range }` records, sorted by name, no repeats, registry sources only |
| `yanked` | atom | `true` or `false` |

`yanked` is always written and is `false` when a version is first published.  A
version is never deleted.  A published package may not depend on a `path` or
`git` source.

`index/<name>.av` carries the whole of every entry:

```av
{
  name: "<name>"
  versions: [ <entry>, <entry>, ... ]
}
```

`name` is a string; every entry names that same package.  `versions` is not
empty, ordered oldest first by semver (`0.9.0` before `0.10.0`, a prerelease
before the release it leads to) and holds one entry per version.  A page that
says something the generator would not have written is a failed read.

`index.av` is the catalog for the site:

```av
{
  packages: [
    {
      name: "tui"
      version: "0.2.0"
      marr: ">=0.2.9 <0.3.0"
      description: "Widgets and a terminal driver"
    }
  ]
}
```

It is sorted by name, and `version` is the newest version the package has by
semver; `marr` is that version's compiler range and is required.  A catalog or
entry without `marr` is rejected, and an index written before the field existed
must be rebuilt with `morko index build`.  A resolution never reads the catalog.

`morko index build` writes both and removes a page whose entries are gone;
`morko index check` compares them with a fresh rendering byte for byte,
downloads every tarball, verifies its digest and its `morko.av`, and with
`--build` compiles the package.

### 13.4.5. The package tarball

`morko publish` writes `<name>-<version>.tar.gz` itself, so the same tree has
the same bytes and the same `sha256` on every machine:

- the archive is ustar; a path that does not fit the 100-byte name and 155-byte
  prefix fields gets a PAX `path` record in front of its header;
- the gzip wrapper uses stored deflate blocks, so no compression library or
  compressor version can change the bytes;
- paths are relative, use `/`, are sorted by their UTF-8 bytes, and a directory
  entry ends with `/`;
- a file has mode `0644`, a directory `0755`; uid and gid are `0` and mtime is
  `0` for every entry;
- `.git/`, `.marran/` and every `morko.lock` are left out, and `morko.av` is at
  the root;
- a symlink, a path that would contain `..`, and anything that is neither a
  regular file nor a directory are errors.

The asset name is fixed by the same rule as the URL in an entry.  A reader
does not trust the archive because its digest matched: before extracting,
`morko` lists the members with `tar -tzf` and `tar -tvzf` and refuses an
absolute path, a `..` component, and any member that is not a regular file or a
directory.

### 13.4.6. Format versions

- `morko.lock` names its format and version; a reader refuses a version it does
  not know and reads versions 1 and 2.  Version 2 adds `modules` and
  `kind "builtin"`; version 1 is read with absent `modules` as `.`.
- `morko.av` has no format field; its keys are a closed schema.
- An index entry and a page have no format field.
- `morko list --format av` prints a document naming itself (`format
  "morko-list"`, `formatVersion 1`); it is printed, never written, and nothing
  reads it back.
- `morko-docs` documentation files name their format and version; only
  `formatVersion 1` is read and any other version is a read error.

### 13.4.7. Documentation files

A registry may keep declaration documentation beside its entries at
`docs/<name>/<version>.av`, one file per package version.  `marran docs` writes
the document for the checked project to standard output; `morko docs --out DIR`
captures it into `DIR/<name>/<version>.av` using the name and version of the
project manifest.  The file is optional: a missing file means that version has
no recorded API documentation, while a present but unreadable or invalid file
is a site error.

The document is in the interface profile:

```av
{
  format: "morko-docs"
  formatVersion: 1
  declarations: [
    {
      name: "Widgets::greeting"
      signature: "() -> String"
      definedIn: "Widgets (tui 0.1.0)"
      doc: "Says hello."
      examples: [
        {
          kind: "code"
          text: "greeting ()"
        }
        {
          kind: "text"
          text: "hello"
        }
      ]
      source: {
        module: "src/widgets.marr"
        line: 4
        column: 1
      }
    }
  ]
}
```

The top-level keys are exactly `format`, `formatVersion` and `declarations`.
`format` is `"morko-docs"`; `formatVersion` is the integer `1`; `declarations`
is a list of declaration records, each with:

| key | type | required | meaning |
|---|---|---|---|
| `name` | string | yes | the declaration's name, normally qualified as `Module::name` |
| `signature` | string | yes | the canonical signature or declaration text |
| `definedIn` | string | no | the `Defined in ...` provenance line without the label |
| `doc` | string | no | the attached documentation as plain text |
| `examples` | list | no | ordered blocks of `{ kind: "code" \| "text", text }` |
| `source` | map | no | `{ module, line, column }`, where `module` is the source path recorded for the declaration and `line` and `column` are one-based |

An absent optional key means the declaration has no such section; an empty
`examples` list is written as absent by the current writer.  `morko index site`
renders the declarations beside the signatures on the package page, sorts them
by name for display, escapes every string, and turns a `source` location into
a link to the package repository at `/blob/HEAD/<module>#L<line>`.

## 13.5. Package caches and containment

`morko` caches downloaded content under `$XDG_CACHE_HOME/marr/`:

| what | where |
|---|---|
| tarballs | `$XDG_CACHE_HOME/marr/packages/<sha256>/`, an extracted tree |
| git commits | `$XDG_CACHE_HOME/marr/git/<sha256(repository URL)>/<commit>/`, an extracted tree |
| pages | `$XDG_CACHE_HOME/marr/index/<sha256(registry URL)>/<name>.av` |

A cache directory is named by the hex part of a digest, without the `sha256:`
prefix.  Nothing is ever deleted from a cache.  A page is refreshed on every
online resolution with `If-None-Match` from the validator saved beside it; a
host that still has the same page answers `304` and the file is left alone.
There is no TTL.  The caches are a directory layout, not a format; nothing in a
project refers to one, and deleting a cache costs a download, never a build.

A tarball is refused if a member's path is absolute, has a `..` component, or
is not a regular file or a directory.  `fetch` copies a package into
`<project>/.marran/packages/<name>/` — a copy, not a symlink — and a `path`
dependency is read where it lives.  The bytes are moved by `curl`, `tar` and
`git` from `PATH`.

The loader looks for a bare module next to the importer, in the project's
configured module directories, in the bundled directories, and finally in the
standard library compiled into the executable.  A package root is reached only
through `@package`: `import @tui Widgets` is
`<root of tui>/<modules>/Widgets.marr`, and `import @tui` alone provides the
package qualifier for `tui::Widgets::draw` on demand.  A bare name is never a
package path, so a package's own imports stay relative to it.  `modules` comes
from the lock; absent means `.`.

Every file inside a package must stay inside that package after normalization.
An absolute path, a `..` that leaves the root, and a symlink that resolves
outside are errors — including a package's own imports, so a dependency cannot
read the consumer's files with `import '../../secret'`.  A module path two
roots provide is an error naming both, not a precedence rule.  The `@package` marker
is the surface: a package name never contains a slash, and `@tui/widgets` is
rejected with the directory spelling `import @tui 'widgets/' [Widgets]`.

## 13.6. Package errors

A bad package file is reported with the compiler's diagnostic renderer: a
message, the file, the line and the column, and the quoted line.  `morko`
errors carry no code, because they are the package tool's own; the position is
what makes them actionable.  For every file in §13.4, these are read errors,
not warnings and not defaults:

- Av that the profile does not accept — an unclosed map or list, a missing
  colon in the interface profile, or a profile feature such as a float or an
  interpolation;
- a key outside the schema, and a key written twice;
- a value of the wrong type, a name that is not a package name, a version or a
  range that does not parse, a digest that is not `sha256:` and 64 lowercase
  hex digits, a `url` that is not `https://`;
- a list whose order or uniqueness the format fixes;
- for a generated file, any byte that differs from the rendering.

## 13.7. Conformance

An implementation must read and write every format in this chapter as
specified, accept every supported version and reject every unsupported one
with `E0023`, `E0024` or a package read error as appropriate, and preserve the
canonical bytes for the same input.  The BAMSE instruction set is closed for
`0.3.0`: an unknown opcode or flag is `E0024`.
