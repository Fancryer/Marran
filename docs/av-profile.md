# The Av profiles of Mårran

Status: reference for `0.3.0`; the configuration and the interfaces are implemented.

The base grammar is Av `0.2` from `Fancryer/Av`.  Av `0.3` is out of scope.
Mårran does not use the whole of Av: it uses two strict profiles of it.  The
profiles share one lexer and one data parser, but they differ in what they
accept and in how they are written.

- `marr.av` is the configuration profile.  A person writes it, so it is
  forgiving about `:` and `,`.
- `ilyn` is the interface profile.  The compiler writes it and tools read it,
  so it is data-only, canonical and strict.

The old `.marr.iface` name is not used.  `ROADMAP.md` now records the same
split: `marr.av` is the configuration, `ilyn` is the interface format, and
`marr.ilyn` is the project index and bundle.

The package tooling is another user of the same two profiles: `morko.av` is
configuration, `morko.lock` and the registry's files are interface.  Their
schemas are in [Package file formats](morko-formats.md).

## 1. The common data core

Both profiles accept this subset of Av:

```
document  := entries? EOF                     ; marr.av
           | '{' entries? '}' EOF             ; ilyn

entries   := entry (','? entry)* ','?
entry     := key ':'? value                   ; marr.av, the colon is optional
           | key ':' value                    ; ilyn, the colon is required

key       := atom | string
value     := atom | string | int | list | map
atom      := [A-Za-z_][A-Za-z0-9_]*
string    := '"' character* '"'
int       := '-'? [0-9]+
list      := '[' (value (','? value)* ','?)? ']'
map       := '{' entries? '}'
```

Whitespace separates tokens.  A comment starts with `;` and runs to the end of
the line; a line that contains only `;` is a comment.  Strings are UTF-8 and
use the Av escapes `\"`, `\\`, `\b`, `\f`, `\n`, `\r`, `\t` and `\uXXXX`.

The profiles deliberately do **not** accept:

- floats (`1.5`, `1e3`) and hexadecimal integers (`#ff`);
- `bytes` (`(#ff #00)`);
- declaration entries (`name := value`, `name ::= value`);
- variable references (`'name`) and references (`exp.name`);
- borrow operators (`~ + | & - ^ @` and their word spellings);
- string interpolation (`\(exp)`);
- the `Semicolon` token: in these profiles `;` always starts a comment.

These are part of Av `0.2` but not part of either Mårran profile.  A reader
reports them as profile errors rather than silently accepting them.

The atom alphabet is narrower than Av's `Id`.  This is intentional: it makes
keys and tags predictable.  All Mårran names, including `Base::map`, `#Some`
and `Box#[Int]`, are written as strings.  If a tag collides with a reserved Av
word (`true`, `false`, `nil`, `null`, `overlay`, `unite`, `default`,
`intersect`, `differ`, `either`, `push`), write it as a string.

## 2. `marr.av`: the configuration profile

The user-facing reference for the configuration and the command line is
[`cli.md`](cli.md); this section records the design rules behind it.

### 2.1. Shape

A configuration file has bare entries at the top level, or one map.  The
canonical examples in the guide use bare entries:

```av
; Mårran project
inputFile "src/Main.marr"
args ["--verbose", "input.dat"]
```

The colon is optional, and a comma between entries is optional.  A value is
one atom, string, integer, list or map; there is no application.

### 2.2. Schema v1

Only fields that the compiler actually uses are in the schema.  The schema
includes:

| Key | Type | Meaning |
|---|---|---|
| `inputFile` | string | the source file the command starts from |
| `modules` | string | the directory whose `*.marr` files are this project's modules |
| `args` | list of strings | arguments passed to the Mårran program |
| `log` | map | the logging level as `log.level` |
| `warnings` | map | opt-in unused-binding warnings as `warnings.unused` |
| `foreign` | map | project allowlist (`allow`) and manifest (`libs`) for `foreign` declarations |

`foreign` has `allow` (a list of logical library names) and `libs` (a map
from a logical name to `{ file "path" abi N }`); `file` is relative to the
`marr.av` and `abi` is the compiler's FFI ABI version.  The user layer may not
set `foreign`, and `--allow-foreign=NAME` adds a name to the allowlist without
supplying a `libs` entry.

`inputFile` defaults to `main.marr` when neither the configuration nor the
command line names one.  `modules` defaults to `.` and is resolved relative to
the file that declares it; it is a project-only key, so the user configuration
may not set it.  `args` defaults to the empty list.  `log` is absent by
default; its one key, `level`, is `debug`, `info`, `warn` or `error` in any
case and is rejected otherwise.  When `log.level` is set, the command line
exports it as `MARR_LOG_LEVEL` before `run` and `test`, leaving the caller's
variable alone for every other command and when the key is absent.

`warnings` has one key, `unused`, a map from a warning group to `true` or
`false`.  The ten groups are `bindings`, `parameters`, `patterns`,
`declarations`, `effectOperations`, `effects`, `imports`, `typeVariables`,
`constructors` and `fields`.  Every leaf defaults to false, so absent leaves
are false unless another layer enables them; layers merge per warning leaf.
An unknown key or group and a non-boolean leaf are `E0022`.

Relative paths written in a configuration file are resolved against the
directory of that file, not against the current working directory.  A path
given on the command line is resolved against the working directory.

Unknown keys, duplicate keys and values of the wrong type are errors.  They
are rendered with the ordinary diagnostic renderer and do not abort with a
Haskell `error`.

### 2.3. Search and layers

The layers, from weakest to strongest:

1. built-in defaults;
2. the user configuration;
3. the project configuration;
4. the file named by `MARR_CONFIG`;
5. the command line.

The user configuration is always loaded as its own layer.  It lives at
`$XDG_CONFIG_HOME/marr/marr.av`, or `~/.config/marr/marr.av` when
`XDG_CONFIG_HOME` is unset.  On Windows, when `XDG_CONFIG_HOME` is unset, it is
`%APPDATA%\marr\marr.av`.

The project configuration is found in this order:

1. `--config FILE`, when given;
2. `./marr.av`;
3. `marr.av` in the directory of the input file, then in each parent
   directory.

If none of these exists, there is no project layer; the user layer still
applies.

`MARR_CONFIG` names one extra file and is the only environment variable that
affects the configuration.  It does not set individual fields.  When it is
set, its fields override the project configuration and are overridden by the
command line.  Warning leaves merge independently across the layers.

The command line accepts the global `--config FILE`, `--input-file FILE`
(`-i`), `--warn unused.<group>` and `--no-warn unused.<group>`, then one
command:

- `run [FILE] [-- ARGS...]`, with `--run` as the long spelling;
- `test [FILE] [-- ARGS...]`, which defaults to `tests.marr`;
- `check [FILE]`;
- `dump PHASE [--format pretty|sexp] [FILE]`, where the phase is `lex`,
  `parse`, `elaborate`, `infer` or `interpret`;
- `bench [CRITERION_ARGS...]`, with `--bench` and `--bench-edges` kept as
  aliases.

The target defaults to `inputFile`.  `--` stops option parsing; its remaining
arguments are the program's `System.args` and override the configured `args`.
Exit codes are 0 for success, 1 for a program error, 2 for a usage or
configuration error, and 3 for a front-end or type error.  `runUntilPhase` is
the shared phase runner behind `check` and `dump`; its output uses the existing
`Pretty` and `Sexp` writers.

`args` reaches the interpreter in the same slice that introduces it; it is not
a stored-but-unused field.

## 3. `ilyn`: the interface profile

### 3.1. What an interface is for

An interface is the public boundary of one **compilation unit**, not one file
and not the whole project.

`Loader.resolveGraph` already groups modules into strongly connected
components: a module that imports another and is imported back belongs to the
same `Unit`.  `Program` is a list of units in dependency order.
`Infer.inferProgram` checks a unit as one step; inside a unit the modules see
each other's declared interfaces, and between units it uses the settled ones.

Therefore:

- an acyclic module is a unit of one module, so it gets `Base.ilyn`;
- a cycle `A <-> B` is a unit of two modules, so it gets one file for the
  whole cycle;
- the whole project is too coarse, because one edit would rewrite everything;
- one file per module is too fine, because the members of a cycle cannot be
  written atomically one by one.

The payload of an interface file is a list of module records.  In the common
case the list has one element.

### 3.2. Files and directories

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

- a unit file (`Base.ilyn`) contains exactly one unit;
- `marr.ilyn` is the project document: it always has an index, and it may
  also carry the full units as a bundle;
- the directory is `.marran/ilyn`, and it is generated; it is not committed;
- native and built-in interfaces live in a read-only compiler directory or
  are embedded in the compiler, never in the project build directory.

A cycle file is named from the sorted module keys plus a short hash, for
example `A+B-8f14e45f.ilyn`.  The hash keeps the name stable and avoids
collisions when a cycle changes membership.  The index is the readable map
from module keys and aliases to unit files.

### 3.3. The document

```av
{
  format: "ilyn"
  formatVersion: 2
  compilerVersion: "0.3.0"
  index: [ ... ]?
  units: [ ... ]?
}
```

- A unit file has `units` with exactly one element and no `index`.
- A working `marr.ilyn` has `index` and no `units`.
- A distribution `marr.ilyn` has both: the index and the full units.  It is
  the bundle.
- `formatVersion` is the schema version.  `compilerVersion` is the version of
  the compiler that wrote the file.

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

The payload of `published`, `values`, `types`, `effects`, `rows` and
`support` is defined in `docs/ilyn-schema.md`.

- `key` is the normalized source path relative to the project root.  The
  loader's rule is that the path identifies a module; the header name is what
  a diagnostic quotes.  The key must not be derived from the header.  A source
  outside the project root gets a logical key (for example
  `external/<sha256>`) and a `source` hint; the hint is never used to write a
  file.
- `header` is the name written in `module ...`.
- `names` is the header name plus the file's base name, deduplicated.  These
  are the spellings `import` and `M::x` may use.
- `source` is the source path, relative to the project root when possible.
- `sourceHash` is the hash of the normalized source text: UTF-8, LF, no BOM.
- `publicHash` is the hash of the module's public surface.
- `published` is the table of names the module offers to an importer,
  including re-exports, with the declaring module and the declared name.
- `values` holds the schemes of the module's own public values.
- `types`, `effects` and `rows` hold the public definitions.
- `support` holds private definitions reachable from the public surface.
- `spans` is present, but excluded from `publicHash`.

A name in `published` mirrors `Module.Imported` and `QualifiedAlias`:

```av
{
  name: "map"
  kind: "funct"          ; funct | type | enum | effect | row
  origin: "src/Base.marr"
  target: "map"
  enum: "Maybe"?         ; constructors only
  op: "read"?            ; effect operations only
}
```

A re-export keeps the origin of the declaration, not the module that
re-exported it.  This is what makes a chain `C -> B -> A` resolve to `A`.

An index entry:

```av
{
  module: "src/Base.marr"
  names: ["Base"]
  unit: "Base.ilyn"
  publicHash: "sha256:..."
}
```

The index is the list of units a file set contains.  It is not rebuilt from
unit files by `0.3.0`; a missing or stale index is an error for a consumer
that requires it.

### 3.4. Hashing and invalidation

- `sourceHash` is the hash of the normalized source text: UTF-8, LF, no BOM.
  Comments and whitespace are preserved, so any edit still changes it.
- `publicHash` of a module is the hash of the canonical public surface:
  `header`, `names`, `published`, `values`, `types`, `effects`, `rows` and
  `support`.  It excludes `key`, `source`, `sourceHash`, `spans`, `display`
  and `deps`.  Private definitions are not hashed directly, but the ones in
  `support` are part of the public surface and are hashed.
- `publicHash` of a unit is the hash of its sorted module public hashes.
- `deps` records the unit key and the public hash that was used when the unit
  was checked, including units reached through a re-export.

The hash is SHA-256 from a vetted library; Mårran does not implement its own
cryptography.  Hashes are written as lowercase hexadecimal strings with a
`sha256:` prefix.

`0.3.0` does not implement incremental rechecking: every command that writes
interfaces checks the sources it was given and rewrites them, and no
`sourceHash` or `publicHash` is consulted to skip a unit.  The hashes and
`deps` are recorded so a later compiler can decide what to recheck.

Spans are stored but not hashed: moving a line does not change a
`publicHash`.

### 3.5. Canonical writer

The interface writer is part of the contract.  It must produce the same bytes
for the same data on every platform.

- UTF-8, LF line endings, no BOM.
- The top-level keys are written in schema order: `format`, `formatVersion`,
  `compilerVersion`, `index`, `units`.
- Every `:` is explicit.  A map is written one entry per line.  A list is
  written one item per line when it contains a map or is long; a short list of
  atoms, strings or integers may stay on one line with `,` between items.
- Multi-line entries and items are separated by a newline; there are no
  trailing commas and no comments.
- Strings escape `"`, `\`, and control characters; other Unicode is written
  as UTF-8.
- Lists whose order is not semantic are sorted: modules and index entries by
  key, dependencies by unit, published names by `(kind, name)`, declarations
  and values by name, constructors and operations by name.
- Integers are decimal, without `+`, leading zeros, floats or hex.

A separate normalized byte form is not needed if the writer is deterministic;
the same writer is used for files and for `publicHash`.

## 4. Diagnostics

Configuration and interface errors use the ordinary renderer, with a file and
a span.

- A configuration error is a user error.  The process exits with code `2`.
  Unknown keys, duplicate keys, wrong types and profile violations are
  reported, not ignored.  Configuration errors use `E0022`.
- A corrupt or stale interface file is not read by the `0.3.0` compiler,
  which only writes interface files.  A consumer that reads an envelope
  reports an interface reading error as `E0023`.

## 5. Versioning

- `formatVersion` is the interface schema version, independent of the language
  version.  Version `1` is the original schema; version `2` adds the `bytes`
  type tag, and the current writer emits `2`.
- `compilerVersion` is the package version of the compiler that wrote the
  file.  A consumer treats a different `compilerVersion` as stale; the
  `0.3.0` compiler writes interfaces and does not read them back.
- The envelope reader accepts `formatVersion` 1 and 2 and rejects any other
  value with `E0023`; the writer emits 2.
- The Av grammar version is `0.2`; a construct from `0.3` is not accepted.

## 6. Examples

### 6.1. Configuration

```av
; Mårran project
inputFile "src/Main.marr"
args ["--verbose", "input.dat"]
```

### 6.2. A one-module unit

```av
{
  format: "ilyn"
  formatVersion: 2
  compilerVersion: "0.3.0"
  units: [
    {
      key: "src/Base.marr"
      publicHash: "sha256:..."
      deps: []
      modules: [
        {
          key: "src/Base.marr"
          header: "Base"
          names: ["Base"]
          source: "src/Base.marr"
          sourceHash: "sha256:..."
          publicHash: "sha256:..."
          published: [
            { name: "map", kind: "funct", origin: "src/Base.marr", target: "map" }
          ]
          types: []
          effects: []
          rows: []
          spans: []
        }
      ]
    }
  ]
}
```

### 6.3. The project index

```av
{
  format: "ilyn"
  formatVersion: 2
  compilerVersion: "0.3.0"
  index: [
    {
      module: "src/Base.marr"
      names: ["Base"]
      unit: "Base.ilyn"
      publicHash: "sha256:..."
    }
  ]
}
```

A distribution bundle is the same document with `units` filled in.

## 7. Settled constraints and open decisions

These do not change the layout, but they constrain the code.

Settled:

- the external encoding of type, effect and row definitions is a structural,
  versioned schema, independent of the internal `Types` constructors;
- a public declaration carries a display hint next to its structural type, and
  the hint is excluded from `publicHash`.  For now the hint is a map of
  original binder names, and the declaration text is regenerated by the pretty
  printer;
- private supporting definitions reachable from a public signature live in a
  local, transitive support closure that participates in `publicHash`.  A
  re-export stores the origin's public hash and copies no scheme; another
  module's definitions are reached through `deps`, not through the closure;
- `lacks` is a set of effect identities (a head plus its canonical arguments),
  not a set of bare names, and its surface right-hand side is ground;
- `TypeArg` stays `forall`-free.  The reason is predicative higher-rank
  polymorphism, not rows.  `TForall` stays in `Typ`, but a metavariable is a
  monotype, so unification must never bind a metavariable to a `TForall` and
  `unifyTypes` must never see one;
- `TypeArg` gains the row fields that `Typ` already has, so it is `Typ` minus
  `forall`, not a new sort.  This is required at `0.5`: the erased interface of
  a pattern wraps `R` in `Maybe#[R]`, and `R` may carry a pending row.  It also
  lets an enumeration hold a row-carrying argument;
- there is no general `Arg` sort.  Every declaration, including a future
  pattern, has `vars: {types, effects, rows}`, and a nominal application
  supplies the same three groups.  Effect arguments are `EffCons`, row
  arguments `EffRow`; `TEnum` and `ECons` carry three groups.  The surface
  `{E|r}` on `type`/`enum`/`effect`/`row`/`pattern` declarations is `0.5`; in
  `0.2.5.0` those declarations have type parameters only, while a value scheme
  may already bind effects and rows.  Constructors are fully applied: no
  partial application;
- the first-order discipline keeps unification decidable: no partial
  application, `forall` outside type arguments and metas, non-recursive
  aliases, ACUI rows with `lacks`, an occurs check across sorts, and
  subsumption as a separate constraint.  The row solver is a `0.5`
  prerequisite; the current exact-`Eq` matcher is sound but not principal;
- the type of a first-class pattern is the nominal former
  `${I; E; R}@rho`, with `rho` as a pending row, not a type argument, in the
  same way that `TArray` carries its row.  There is no separate `View` type:
  the erased interface is the ordinary function type `I -> rho Maybe#[R]`,
  produced by a stdlib `view` function, with `rho` a row variable.  `E` is the
  explicit environment the pattern binds (a strict projection; arity above two
  nests pairs); it is private and hidden in the pattern's closure, so the
  erased type does not mention it.  `R = Nothing` when the pattern has no
  `then`.  Patterns may be polymorphic in types, effects and rows through the
  same `vars`.  The grammar of a pattern value and of its type belongs to the
  `0.5` design; `docs/patterns.md` records it, and the reserved `${` token is
  part of it.

The row algebra, later:

- `welds` is the plain union of effect rows: total and idempotent, exactly
  `unionEffRows`; it is the positive operation;
- `lacks` is the negative constraint and the primitive;
- `fuses` is reserved for a future, stronger notion (a disjoint or otherwise
  invertible fusion).  It is not a keyword yet: it is not lexed, there is no
  warning, and it remains an ordinary identifier.

Still open:

- the exact surface form of the effect and row argument groups in `0.5`
  (`T#[...]{E | rho}`, `T{E | rho}`, `T{| rho}`);
- the row solver and principal unification: ACUI rows with `lacks`; the
  current exact-`Eq` label matcher is sound but not principal;
- whether a display hint ever stores source text again instead of regenerating
  the declaration;
- the stability of the regenerated display text across pretty-printer changes.

## 8. Non-goals

- the full Av `0.2` borrow algebra, declarations, references and
  interpolation;
- Av `0.3`;
- a global package cache and Mörkö integration (later releases);
- a full dump of private declarations; only the support closure is stored.
