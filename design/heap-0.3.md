# The heap: records first (`0.3.x`)

Status: **base draft**, 2026-12-16.  This records the shape of the heap we
discussed for `0.3.x` and nothing more: records are the case the measurements
reach, so they are written out; the allocator, the collector, the value tagging
and the other aggregates are left open on purpose.  Nothing here is decided
until it is listed under §9 as settled rather than as a question.

The work belongs to the roadmap line "`0.3.x` — formal semantics; the runtime
and GC; compact values" (`ROADMAP.md`), and the item it answers is the live
growth of `grep` (`design/vm-0.2.9.4-grep.md`).

## 1. What is expensive today

A record is a group of named cells.  Both engines build it the same way:

- the layout is interned at compile time — a literal's canonical type text is
  deduplicated in the constant table (`analyzeRecord`,
  `encodeTypeTextIn`, `constKey`) and decoded once into the runtime's type
  vector (`rtTypes`, `typeAt`);
- the *value* then rebuilds a name table from that layout: the VM's
  `OpConstruct` calls `Map.fromList [(name, (mutability, cell))]` and opens an
  `Env` per record, and the first read builds a `Vector` in `fieldCache` only
  to index the map by name; the interpreter does the same with `VRecord EnvId`
  and a `Map`.

So the layout is already interned and the per-record copy of it is not.  That
copy is the floor a version pays before any field value: in the `grep` probes a
loop that rebuilds a two-field record out of constants keeps 0.4 KB per
iteration (`recconst`), and a version whose fields read the previous version
adds 1.6 KB on top (`rec1`: 96 MiB at 50 000 iterations).  On the benchmark
corpus the accumulator alone is 154 MiB of live data at 10 000 lines.

## 2. A layout is one interned entry

A layout is an entry in a table, shared by every value of that record type:

```text
Layout { field_count, names[], mutabilities[], field_types[] }
```

`field_types` is there for the operations that have no static type at hand
(`show`, `describe`, `==`, `forceDeep`, a snapshot), not for field access.

What exists today and can be kept as the entry:

- the canonical type text in the `TYPE` table, decoded once into a runtime
  `TypeRep` (`ShapeRecord props`: name, mutability and type per field);
- the canonical sorted order is the index `FIELDGET` already uses, and the
  constant already carries the mutability byte of every field in that order.

What is open: the concrete encoding of the entry, whether the layout index is a
word of the value or a separate operand, and whether structural records of the
same field set are deduplicated across units (today the tables are per image,
and the loader resolves an imported layout by index).

## 3. A record value is its cells

```text
[layout; cell_1; ...; cell_n]
```

- **Slot 0 is the layout**, not the record's own address: the array's address
  already is the record's identity (`===`), while the layout is what a generic
  operation needs in order to know the field count and the mutabilities.
- **The slots are cells.**  A `var` field is a cell by definition, and a
  delayed field is a cell until it is forced, so the base version is a vector
  of addresses.  The first win is the environment and the map it holds, not
  the field value.
- **The order is the canonical sorted order**, the same order the constant
  carries and `FIELDGET` indexes.  Nothing in the value is keyed by name.

A field read becomes an index into the array, and the index is a compile-time
constant, so the read needs neither the layout nor a cache.  `fieldCache` and
the record `Env` disappear entirely; an environment is again only what a
lexical scope is for.

### 3.1 The offsets are static

Records are closed, so a field's position is known wherever the field is
named:

- `Parser.recordType` is a bare list of properties (`RecordTyp`), with no tail
  to write;
- `Typ`'s `TRecord [TRecordProp] EffRow` carries a *row*, but it is the effect
  row of the value (T-Prop charges it when a field is read), not a row of
  further fields;
- `PropAccess` accepts only a `TRecord`; anything else is "cannot read the
  field … only records have fields";
- the guide's row polymorphism is effect rows (ch. 13), and "structural types"
  means the same field set is the same type (ch. 10) — neither adds fields at
  run time.

This is what makes the design simple: a value needs no name → offset table at
all.  It also means two record types with the same fields are the same layout,
which is what the interning relies on.

## 4. What must not change

The heap is an implementation of the language, not a revision of it:

- a field stays lazy: the update builds a delayed computation per field, and it
  is not run until something forces it;
- a `var` field stays a cell with the same `Read` accounting, and an assignment
  keeps to the same rules (`Var; Cell; Read; Rebind`);
- `===` is identity of the array; `==` is the structural comparison and reads
  the layout for the field count;
- a snapshot freezes every `var` cell it copies, and the frozen value keeps the
  frozen type (`freezeMutability`);
- the interpreter stays the reference engine, and the differential runs stay
  byte for byte (`stdout`, `stderr`, exit code, `EVENTS:`).

## 5. Inline scalars are the next step, not this one

Once the value is a vector, a field that is a forced `Int`, `Float` or
`Boolean` can sit in its slot instead of pointing at a cell.  That is what
takes a version of `Stats` from two kilobytes to five words, and it needs two
things this draft does not fix:

- a marker per slot for "this word is the value" versus "this word is a cell",
  which is the same "is it forced" answer a thunk carries today — a tagging
  scheme, or a per-layout mutability-free bit vector;
- a decision about what `var` and delayed fields look like in the same array,
  since they cannot be inlined.

## 6. Updates

`#{s | val a = e}` becomes a copy of the cell vector with one slot replaced.
The new array shares the cells of the fields the update does not mention, so
the layout stays one entry and no name is ever compared.

The chain of versions does not disappear by itself: if `e` reads `s`, the new
array's slot for `a` holds a delayed computation over the old array, and the
old version stays alive until it is forced.  That is the laziness of the
update, not a property of the representation, and the two ways out are the
evaluation-order decisions of `design/vm-0.2.9.4-grep.md` §5.2:

- capture the *field cell* the expression reads instead of the array, which
  reads the base earlier than the language does today;
- or leave the chain alone and make a version cheap enough that it does not
  matter — which is §3 plus §5.

## 7. What this does to `grep`

The estimate, not a measurement: the four `Stats` fields are four `Int`s, so a
version is a layout word plus four slots — five words if the `Int`s are inline,
thirteen if they stay cells (a cell per field on top of the vector).  At four
updates per line and 10 000 lines that is 40 000 versions: about 1.6 MB with
inline scalars, about 4 MB with cells, against 154 MiB of live data today.  The
corpus and the line array do not change; the 28 MiB floor does not change.

The number to beat is in `design/vm-0.2.9.4-grep.md` §2, and the probe set is
in `/tmp/opencode/recprobe/`; when the runtime exists, `grep` and `weblog` are
re-measured before anything is claimed.

## 8. The shape of the rest (open)

Written down only so the record design does not close a door:

- enums, pairs and arrays have the same "layout + cells" problem, and an enum
  case already carries its field mutabilities in the constant; whether they
  share the layout mechanism is open;
- the collector: how it finds the cells (the layout's mutabilities and types
  are what a trace needs), whether it is precise, and what `imm`/snapshots do
  to it, are the hard questions of the roadmap line;
- whether TROLL adopts the runtime or stays on the GHC heap is open
  (`ROADMAP.md`), and the interpreter stays the reference either way.

## 9. Settled vs open

Settled by this discussion:

- a layout is interned once per record type and shared by its values;
- a value is a linear sequence led by the layout and followed by its cells;
- the field order is the canonical sorted order, and the offsets are static
  because records are closed;
- the value carries no name table, so the record environment and `fieldCache`
  are not part of it.

Open, and not decided here: the slot tagging and inlining, the layout entry's
encoding and index width, cross-unit layout deduplication, the other
aggregates, the collector, and whether TROLL adopts the runtime.
