# Item 5 of `0.2.9.4`: the `grep` peak RSS

Status: **closed without code**, 2026-12-16.  The peak is not the input or
the result set: the live growth is a chain of record versions, one delayed
computation per field over the version before it.  The VM already captures
only the free names of a delayed expression, so the free-variable fix had
nothing to do there; the interpreter version of it was measured and is
recorded in §3.2.

## 0. What was measured

`grep` reads the whole corpus, splits it into lines and runs two compiled
patterns on every line.  The probe separates the machine's floor from the
data by running four programs on three corpora:

| program | what it keeps |
|---|---|
| `sayn 'x'` | the floor: the runtime, the archive, the imports |
| `read` | `read_text` and the character count |
| `lines` | `read_text` and `lines`, the array of strings |
| `grep` | the whole scan |

Peak RSS is `ru_maxrss` from `wait4` for one child, not the parent's
aggregate; residency is `+RTS -s`, which must sit before the subcommand (after
`--` it reaches the program instead of the runtime).  Corpora: 8 KB / 86 KB /
891 k characters (100 / 1000 / 10000 lines).

| case | RSS MiB | resident MiB | alloc GiB | wall s |
|---|---:|---:|---:|---:|
| floor | 28.1 | 0.3 | 0.006 | 0.028 |
| `read` 8 KB | 39.8 | 3.2 | 0.45 | 0.18 |
| `read` 86 KB | 39.7 | 3.2 | 0.45 | 0.18 |
| `read` 891 k | 41.3 | 3.1 | 0.45 | 0.18 |
| `lines` 8 KB | 40.2 | 3.2 | 0.45 | 0.17 |
| `lines` 86 KB | 45.5 | 5.5 | 0.48 | 0.19 |
| `lines` 891 k | 49.3 | 7.5 | 0.75 | 0.26 |
| `grep` 8 KB | 59.6 | 12.9 | 14.9 | 3.7 |
| `grep` 86 KB | 104.7 | 24.3 | 142.9 | 33.8 |
| `grep` 891 k | 470.7 | 154.2 | 1447 | 333 |

The floor is 28 MiB of binary and RTS; reading 891 k characters adds 13 MiB
RSS, most of which is the split array, and its allocation is flat because
`native_read_file` and `native_split` are one native call each.  `grep` is
different in one respect only: its allocation grows with the corpus
(14.9 GiB → 142.9 GiB → 1447 GiB), and the heap grows with it.

The small corpus numbers reproduce the zeta report (`63–64 MiB` there, `59.6`
here for the same 100-line corpus; `108 MiB` there, `104.7` here for 1000).

## 1. Which stage holds the live data

Three copies of the program, all on 1000 lines, same binary:

| copy | RSS MiB | resident MiB | alloc GiB | wall s |
|---|---:|---:|---:|---:|
| full | 104.4 | 24.3 | 142.9 | 34.7 |
| `noregex` (`find_all` → 0, the `Stats` updates kept) | 81.6 | 23.1 | 1.34 | 0.82 |
| `count` (recursion over the lines, an `Int` counter, no record) | 46.0 | 5.6 | 0.49 | 0.51 |

The regex pass is almost all of the **allocation** and none of the
**residency**: removing it takes 142.9 GiB down to 1.34 GiB, but 24.3 MiB of
live data only to 23.1.  Removing the record takes the live data down to
5.6 MiB, and the 2.2 MiB that `count` still grows by is exactly the array of
lines.  So the input and the result set are not held; the live growth is the
`Stats` accumulator.  The regex allocation still drives RSS: with the same
live set, it raises the heap from 81.6 to 104.4 MiB.

## 2. The accumulator costs two kilobytes per version

`weblog`'s `Map` probe had already shown that a Mårran-level loop is the
expensive thing; here the same question is asked of record updates.  A
four-field record rebuilt four times per iteration, 50 000 iterations, same
binary:

| probe | RSS MiB | resident MiB | alloc GiB | wall s |
|---|---:|---:|---:|---:|
| `tail`: recursion, no accumulator | 32.5 | 0.4 | 0.51 | 0.10 |
| `block`: the same with one `val` in the block | 32.0 | 0.4 | 0.73 | 0.13 |
| `int`: `Int` accumulator (`k + 1`) | 108.8 | 34.6 | 0.81 | 0.30 |
| `rec1`: one update of a two-field record | 240.6 | 96.4 | 1.59 | 0.66 |
| `rec`: four updates of a four-field record | 1060.1 | 495.8 | 7.17 | 4.72 |
| `rec` + `whnf` on the updated fields | 1111.0 | 522.4 | 7.66 | 5.12 |
| `recstrict1`: both fields forced at construction | 275.3 | 117.6 | 1.81 | 1.05 |
| `recconst`: both fields are constants, built in the loop's block | 73.8 | 20.0 | 0.81 | 0.31 |
| `recmk`: the same constants built in a helper that has no `s` in scope | 32.4 | 0.5 | 0.62 | 0.13 |
| `recfield`: base fields read into block locals, then forced | 290.1 | 125.8 | 1.88 | 1.36 |

Three things fall out.  Tail calls are fine: `tail` and `block` do not grow,
so frames and block environments are dropped.  A lazy `Int` accumulator is a
chain of additions that is never forced until the end (0.7 KB per iteration).
A record update costs about 2 KB of live data per version: 96 MiB for one
two-field update per iteration, 496 MiB for four four-field updates.

Making the fields strict does not help, and every way of doing it costs more
than it saves: `whnf` on the updated fields is 522 MiB for `rec`, forcing both
fields at construction is 118 MiB for the one-update probe (`recstrict1`), and
reading both base fields into block locals before rebuilding the record is
126 MiB (`recfield`).  Each of those adds a cell and a deferred call per field,
and the version keeps the frame that built it.

The two rows that stay small say where the rest comes from.  `recconst`
rebuilds the record in the loop but its fields are constants, so no version
refers to the one before it, and it keeps 0.4 KB per iteration — a record, its
environment and its cells.  `recmk` builds the record in a helper and the loop
only carries it: the `s` of an iteration is a deferred `mk n` over that call's
`n`, never a reference to the previous record, and the row is flat.  So the
1.6 KB a version costs on top of `recconst` is the version's own fields
pointing at the version before it: a record update is a delayed computation
over its base, one per field, and nothing in the program asks for the result
before the loop ends.

## 3. What retains it

A retainer profile of `rec1` at 50 000 iterations (profiling build, `-hr`),
at the peak sample of 123.8 MiB:

| retainer | MiB |
|---|---:|
| `freshCell.\` | 32.7 |
| `newEnv.\` | 18.4 |
| `SYSTEM,runBlockWith` | 15.7 |
| `execAt.fast` | 9.5 |
| `deferBlockCall` (three sites) | 13.1 |
| `deferApply` (three sites) | 7.9 |
| `chaseValue` (two sites) | 4.5 |

By closure type the same peak is 39 MiB of thunks, 26 MiB of functions, 7 MiB
of `Address`, 6 MiB of `MUT_VAR_CLEAN`, 5.5 MiB of `STRef`, 4.6 MiB of
`Defer` and 4 MiB of `Map.Bin`.  The cells, environments and deferred block
calls are the retained objects; the field's value is not one of them.

The retainer profile explains why the attempts to force the fields fail, but
not the chain itself: the cells, the environments and the deferred calls are
the retained objects, and a field's value is not one of them.  A version keeps
the frame that built it (`freshCell`, `newEnv`, `deferBlockCall`), and the
frame holds the base; forcing a field adds another frame and another deferred
call of its own, which is why `recstrict1` and `recfield` grow *more*.

### 3.1 The VM already captures only free variables

There was nothing to trim on the compiled side.  A deferred expression becomes
a block whose captures are the free names of its body
(`analyzeDeferredExpr`: `caps = free ∩ locals`), the length of the capture
vector is part of the block's header, and `newFrame` refuses a call whose
capture count disagrees (`a closure does not match the block's captures`).  So
a field block that reads `s` captures `s` itself and nothing else; the waste is
the version, not the capture list.

### 3.2 The interpreter did waste captures

The interpreter's `VThunk` stores the whole current environment.  Giving a
record field's thunk an environment trimmed to its free variables (the names
found in the chain, with the root as the parent, and the full chain when a
name is a `var` binding or an effect operation) moves `rec1` under
`--interpreter` from 85.3 MiB to 62.1 MiB resident and 0.73 s to 0.57 s, and
`recconst` stays at 21.5 MiB — the interpreter's remaining chain is the
deferred block call, not the field thunks.  Under `run` the change is a no-op,
because `run` compiles to BAMSE and `grep`, `weblog` and every benchmark run
there.  The patch was measured and reverted; it is a candidate for an
interpreter item of its own, not for this one.

### 3.3 What would break the chain

Both moves are evaluation-order decisions, not local VM fixes:

- forcing the fields — that is, evaluating the delayed computation of a field
  where the update is written.  Measured: it does not win (`recstrict1`,
  `recfield`), and it would change when a field expression's effects run;
- capturing the base *field cell* instead of the base record, so a version
  holds one cell per field rather than a record, an environment and a frame.
  That also reads the base earlier: capturing `s@f` forces `s` to weak head
  normal form at the update, which it does not do today, and counts a `Read`
  for a `var` field at that point.  Same class of decision.

The third move is not about the chain at all: make a version cheap.  That is
the compact-heap work, and it is where the number actually falls.

## 4. Why not a tree, or a strict record

The representation question does not arise here: `grep`'s accumulator is a
record of four `Int`s, and the cost is per **version**, not per field or per
key.  A strict record would force the fields and change the order in which a
field expression's effects run; that is a language decision, and the
measurement says it would not buy anything anyway (117.6 against 96.4).

The same is true of the benchmark-level repair: a mutable record would avoid
the versions, but `var` fields can only be mutated through a local `var`
binding, and the language has no `while` in `0.2` (a loop is a handler; the
example is `app/marr/handle_while.marr`).  Rewriting the workload around a
mutable accumulator would measure a different program and hide the retention
rather than remove it.

## 5. Decision

Item 5 is **closed without code**: it does not win.  The peak RSS of `grep`
decomposes as:

- 28 MiB of runtime and archive;
- 13 MiB for a 891 k-character input and its line array;
- a heap that the regex garbage inflates (142.9 GiB allocated for 1000 lines);
- ~2 KB of live data per record version, held by the VM's cells,
  environments and deferred block calls.

The last part is the real answer to the item and the only one with a large
lever, and it is a laziness property of the update, not a representation of
the field table.

### 5.1 The free-variable option was tried

The pick was to trim a closure to the names its body mentions.  On the VM
there was nothing to trim — it already captures exactly those names (§3.1), and
forcing or re-reading the fields makes the residency worse (§2).  The
interpreter did store whole environments, and trimming it there is a real win
for the interpreter (§3.2), but `run` does not use the interpreter, so it does
nothing for `grep`, `weblog` or any benchmark.

### 5.2 What is left

Two moves need a decision, and one does not:

- **Force the fields** at the update: cheaper per version only if the field's
  effects may run earlier, which is a language decision, and measured as a loss
  even where it is allowed today (`recstrict1`, `recfield`);
- **Capture the base field's cell** instead of the base record: one cell per
  field instead of a record, an environment and a frame, but it reads the base
  when the update is built, which today it does not — same class of decision;
- **Make a version cheap** — the standalone heap and GC with compact values in
  `0.3.x` (`ROADMAP.md`, "the runtime and GC; compact values").  This one needs
  no decision about when effects run, and it is where the number falls: four
  `Int` fields are four words, not two kilobytes.

### Reopen criteria

- a VM change that drops a version once its last field is forced (the profile
  gives the sites: `freshCell`, `newEnv`, `deferBlockCall`);
- the compact record layout of §6, after which `grep` should be re-measured
  before anything else is asked of it;
- a `0.3.x` loop form that lets a workload keep one mutable accumulator
  without a handler, after which `grep` can be re-measured on its own merits.

## 6. A note for the flat record layout

The compact-heap question that came up with this item: can a record be a linear
sequence, since the type, the field count and the offsets are known?  The
answer is yes; the base draft is `design/heap-0.3.md`.  The short version: the
access side is already flat — `FIELDGET` takes a zero-based index into the
canonical sorted field order (`design/bamse-schema.md`), a literal's layout is
interned once (`analyzeRecord` → `encodeTypeTextIn`), and the constant table
dedupes by the layout's canonical text and mutability bytes (`constKey`), so
every literal of the same record type names one entry.  What is expensive today
is the *value*: both engines rebuild the layout's name table for every record —
the interpreter as an `Env` with a `Map` from name to cell, the VM as
`Map.fromList` in `OpConstruct` plus a per-record `Vector` cache in
`fieldCache`.  That is the 0.4 KB per version `recconst` keeps even when the
fields are constants.

So the interning is already there on the compile side and missing on the value
side.  A flat value would look like

```text
[layout; cell_1; ...; cell_n]
```

with three points still open, and none of them decided here:

- **slot 0** should be the *layout entry*, not the record's own address: the
  array's address already is the record's identity, while the layout is what
  `show`, `describe`, `forceDeep`, `==` and a snapshot need in order to know
  the field count and the mutabilities when the static type is not at hand;
- **fields stay cells**, at least for `var` fields and for anything still
  delayed, so the array is a vector of addresses and the first win is the
  environment and the `Map` it holds; storing an `Int` inline is the step that
  makes a version five words, and it needs the same "is it forced" answer a
  thunk carries today;
- **the offset of a field is a compile-time constant.**  Records are closed
  (§6.1): the parser's `recordType` is a bare list of fields, the row in
  `Typ`'s `TRecord` is the effect row, and a field read needs a `TRecord`, so
  there is no type at which `a`'s position is unknown.  A name → offset table
  is only needed for the *generic* operations above, and it belongs to the
  interned layout, not to the value.

### 6.1 Records are closed

Checked before promising static offsets:

- `Parser.recordType` is `sharpBraces $ RecordTyp <$> sepBy1Trailing recordTProp semisym`
  — a list of fields and nothing after it; `Ast.RecordTyp` holds only those
  properties, so a record type has no tail to write;
- `Typ`'s `TRecord [TRecordProp] EffRow` carries a row, but it is the *effect*
  row of the value (T-Prop charges it when a field is read, `inferRecord` mints
  it per literal), not a row of further fields;
- `PropAccess` only accepts a `TRecord`; anything else is
  "cannot read the field … only records have fields", so a type variable is
  never a record with unknown fields;
- the guide's row polymorphism (ch. 13) is effect rows, and "structural types"
  (ch. 10) means the same field set is the same type — neither adds fields at
  run time.

So a field's position is known wherever the field is named, and the flat value
needs no per-record name table at all.

The update case is the one that decides whether `grep` improves: `#{s | val a
= e}` is a copy of the cell vector with one slot replaced, but `e` may read `s`
and then the copy still holds the previous array.  The chain only breaks when a
field captures the *cell* it reads, which is the evaluation-order decision of
§5.2, or when the array is cheap enough that a chain of them does not matter.

## 7. Gate

No code changed, so the suite, `fmt --check app` and `Strict.uncompiled` are
untouched.  The probe lives in `/tmp/opencode/grep/`; the corpus and the
program are the benchmark's own.
