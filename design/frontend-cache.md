# A front-end cache (backlog)

Status: **proposal, backlog**, 2026-12-16.  This is the direction taken after
`0.2.9.4` item 6: cache the elaborated and typed program, not the AST.
Nothing here is decided; §7 lists the questions that have to be answered
before a line of it is written.  It follows the rule every item has had: a
hit must produce the same bytes as a miss, and the cache is measured before it
is built.

## 1. What is left after item 6

Item 6 (`design/bench-0.2.9.4.md` §3.4) removed the two costs that were paid
before the program ran: the front end ran twice for `run` and `check`, and
the lexer allocated an error object per failed alternative per token.  What
remains is the front end itself, and it is still paid in every process:

- loading the 12-unit probe was 115 ms and 474 MB, mostly the lexer, which
  item 6 cut by about 3x in time and 9x in allocation on the 20 000-token
  probe;
- elaboration was ~9 ms, and inference ~43 ms on the same probe;
- inference is superlinear in the number of declarations: 100, 300, 1 000,
  3 000 and 10 000 declarations take 15, 39, 115, 439 and 2 047 ms and
  allocate 52, 153, 543, 2 139 and 13 089 MB.  A 10 000-declaration program
  spends 3.7 s and allocates 13 GB before it runs.

The lexer fix moved parsing; it did not touch elaboration or type checking.
Those are what a cache can skip for a file that has not changed.

## 2. Why not the AST

An AST cache still pays elaboration and inference on every hit, and after item
6 the parse is no longer the dominant phase.  It is also the larger value to
serialise (an AST carries every literal and every span, and expands to more
bytes than the source), so a hit would read and decode more than it saved.
The elaborated program (`Types`) and the typed program (`TypedIR`) are what
the emitter and the machine actually consume; caching those skips the phases
that cost.

## 3. The unit and the key

The loader already groups a program into units, one per file.  The cache is
per unit: file-local scope, keyed by content, never by a whole-program
decision.

A key has to make a stale hit impossible:

```text
key = (cache_format, compiler_version,
       normalised unit path,
       source_hash (the unit's own text),
       sorted [interface_hash of every direct import])
```

- `compiler_version` is `Ilyn.defaultCompilerVersion`; `cache_format` is a
  literal that changes when the stored shape does, so an upgrade is a miss,
  never a wrong decode.
- `source_hash` is `Ilyn.sourceHash`, the same normalisation ILYN already
  hashes.
- `interface_hash` is the hash of the unit's canonical `ilyn` document — the
  bytes `Ilyn.renderBytes` writes are already deterministic.  It covers the
  exported names, their types, effects and rows, and the type/effect/row/enum
  declarations.  A change to a private body therefore does not invalidate the
  importers, and a change to an exported type does.  Direct imports are
  enough: a transitive change either changes an interface or does not reach
  the unit.
- `path` is the loader's normalised path, so the spans inside the stored
  program name the file the same way a miss would.

## 4. What a hit stores

Per unit: the elaborated unit of `Types`, the typed unit of `TypedIR`, and the
export table the loader settled.  Spans travel inside those values, as they do
today.  The source text is not stored: the loader reads and hashes every file
anyway, and diagnostics quote from the text it has in hand.

Failures are never cached.  A unit that fails to parse, elaborate or type
check is recomputed, so an error is always the current error, with the current
spans and notes.

## 5. What a hit must reproduce

A hit has to be indistinguishable from a miss:

- the same typed program, so the VM and the TROLL compiler read the same
  nodes;
- the same export table, so importers elaborate the same names;
- the same spans, so every diagnostic and every `ilyn` file is byte-identical;
- the same `ilyn` bytes: the emitter renders from the stored elaborated unit,
  and `bench/diff.py` plus the old/new differential compare them.

The gate is the one item 6 used: the suite green, the differential byte for
byte with the cache on and off, and the `tiny` workloads identical.

## 6. Cost model and decision rule

A hit costs a read and a decode of the typed unit; a miss costs today's front
end.  The typed unit is bigger than the source and a decode can approach the
inference it replaces, so this is measured before anything is built:

- `check` of the 12-unit probe is the reference: after item 6, 322 ms with a
  31 ms process floor.
- A hit must be at least 2x faster on the same probe, with lower allocation
  and instruction count, before it is kept; allocation and instructions are
  judged before wall time.
- If a hit is not clearly faster, the item closes without code — the same rule
  items 1, 3 and 5 followed.

## 7. Open questions

1. **Scope.**  Project tree only (`.marran/frontend/`), a shared per-user
   cache keyed by absolute path and hash, or a cache of the stdlib built at
   install time?  The stdlib is the same bytes in every project, so a shared
   or prebuilt entry would help every run; a project-tree-only cache would
   not help a `tiny` program that imports the stdlib.
2. **Serialisation.**  Sexp prints but has no reader; ILYN is a document
   format, not the typed program.  Options: a new `serialise`/CBOR instance
   set on `Types` and `TypedIR`, `binary` from `base`, or a reader beside
   `Sexp`.  This decides a dependency and the size of the stored units.
3. **What is stored.**  Typed only (the emitter and the machine both need the
   typed program; the elaborated one can be recovered from it if the types
   are stored), or both; interfaces only for imports and bodies for the entry?
4. **Which commands use it.**  `run`, `build`, `check`, the LSP, or only the
   first three?  The LSP already has an in-process whole-program analysis
   cache (`0.2.5.1`); this cache is cross-process and on disk.
5. **Invalidation of the stdlib and of flags.**  The language surface is
   frozen, but the compiler version and the cache format are not the only
   inputs if a flag or the configuration can change what the front end sees.
6. **Eviction.**  A size cap and a policy: one entry per unit key, pruned when
   the compiler version changes, or a manifest that owns the directory?
7. **The escape hatch.**  Does a `MARRAN_FRONTEND_CACHE=0` switch ship for one
   release, so a cache bug can be ruled out without a rebuild?
