# The `ilyn` type schema

Status: reference for `0.3.0`.  The document envelope, the file layout, the
canonical writer live in `docs/av-profile.md` §3.
This document fixes the payload: how a module's public surface and the types,
effects and rows it mentions are encoded, canonicalised and hashed.

## 1. Principles

- The schema is structural and semantic.  It is not a dump of the internal
  `Types` constructors; a change to `Typ` must not change the file format.
- It is versioned by `formatVersion`; version `1` is the original schema,
  version `2` adds the `bytes` type tag, and version `3` adds opaque and
  foreign types and the opaque, foreign and foreign-effect declarations.  A
  reader accepts versions 1, 2 and 3 and rejects any other version.
- Names are references, not strings with a resolution rule of their own.
  A reference is either `{ module, name }` or `{ native, name }`.
- Binders are canonical (`a0`, `a1`, ... for types, `e0`, ... for effects,
  `r0`, ... for rows).  A declaration also carries a `display` hint, which is
  excluded from `publicHash`.
- There is no general `Arg` sort.  Binders and arguments are grouped by sort:
  `types`, `effects`, `rows`.  A type argument cannot be passed where an
  effect is expected.
- `publicHash` is computed over the canonical public form only.  It excludes
  `key`, `source`, `sourceHash`, `spans`, `display` and `deps`.
- The profile is the strict `ilyn` core from `docs/av-profile.md` §1: maps,
  lists, strings, integers and atoms; no comments in generated files.

## 2. References and binders

```text
ref  := { module: "src/Base.marr", name: "Maybe" }
      | { native: "Int" }
      | { foreign: { library: "sqlite", name: "db" } }

vars := {
  types:   [binder]
  effects: [binder]
  rows:    [binder]
}
```

- A declaration in the project uses the declaring module's key and its local
  name.
- A native or opaque built-in uses `native`.  `TFlat` is always a `ref`; it is
  never a bare string, because a bare string would hide which namespace the
  name belongs to.
- A foreign type uses `foreign` and names its logical library and declared
  type name.  That pair is its identity, not the module that wrote the
  declaration.
- A binder is not a ref.  Its sort is the list it appears in: `types`,
  `effects` or `rows`.

Binder names are canonical and globally unique inside one encoded declaration.
The counter is shared by the whole declaration, so an inner `forall` cannot
shadow an outer binder by accident.  The order of each binder list is semantic
and is preserved; only the spelling is canonical.

A `display` hint is a map from canonical binder to source spelling:

```text
display := { names: { "a0": "T", "r0": "R" } }
```

It is written only when a source spelling differs from the canonical one, and
it is excluded from `publicHash`.

## 3. Sorts and the first-order discipline

The schema has three sorts:

- `type`: a type, including rows on arrays, pairs, records and functions;
- `effect`: one effect identity or an effect variable;
- `row`: a finite set of effect identities with an optional tail variable.

A declaration's `vars` fixes the sort and arity of each parameter group.  A
use supplies the same groups in the same order.  The discipline that keeps
unification decidable is:

- **Full application only.**  A constructor is never partially applied and is
  not a function of its remaining parameters.  `T[Int]` with a missing effect
  group is an arity error, not a value.
- **`forall` never enters a type argument.**  A type argument is a monotype;
  a metavariable binds only a monotype, and `unifyTypes` never sees `TForall`.
  This keeps the polymorphism predicative.
- **Aliases are non-recursive.**  Type and row aliases expand; the cycle check
  makes expansion terminate.  Recursive enumerations are nominal and are not
  expanded.
- **Rows are ACUI sets with a tail.**  Union is associative, commutative and
  idempotent; the empty row is the unit.  `lacks` is the negative constraint.
  Unification must use a row solver, not a syntactic list matcher.
- **The occurs check spans all sorts.**  A type variable may not occur inside
  a row or an effect inside its own solution; a row variable may not occur
  inside a type argument of an effect in its own solution.
- **Sorts are checked structurally.**  An argument is a type, effect or row
  because of its group, never by inference or by a tag.
- **Subsumption is separate.**  Row inclusion (`subsumesEffRow`) is a
  constraint, not equality.  If effect or row arguments are compared by
  inclusion, that is a constraint solver, not the first-order unifier.

Under this discipline, unification is many-sorted first-order with one ACUI
theory at `Row`, and is decidable.  The hard part is the row solver: rows are
sets with a tail and `lacks`, so a naive first-order matcher is incomplete.
Rémy-style row unification is decidable and unitary with lacks; without lacks,
principal unifiers may fail.  Adding `effects` and `rows` groups to user
declarations adds argument positions of existing sorts; it does not introduce
higher-order unification.

## 4. Types

```text
type :=
    { tag: "int" }
  | { tag: "float" }
  | { tag: "boolean" }
  | { tag: "string" }
  | { tag: "bytes" }                      ; TBytes
  | { tag: "unit" }                       ; TNil
  | { tag: "nothing" }                    ; TNothing
  | { tag: "ref", ref: ref }              ; TFlat
  | { tag: "array", elem: type, row: row }
  | { tag: "pair", first: type, second: type, row: row }
  | { tag: "funct", arg: type, ret: type, row: row }
  | { tag: "record", fields: [field], row: row }
  | { tag: "enum", ref: ref,
      types: [type-arg], effects: [effect], rows: [row] }
  | { tag: "opaque", ref: ref, types: [type-arg] }
  | { tag: "foreign", ref: ref }
  | { tag: "var", name: binder }
  | { tag: "forall", vars: vars, lacks: lacks, body: type }

type-arg := the grammar of `type` without the `forall` case.

field := { mut: "val" | "var" | "imm", name: "x", type: type }
```

- `type-arg` is the type-sort argument: it may carry a pending row on an
  array, pair, record or function, because `Maybe#[R]` and the pattern view
  need one.  It is `forall`-free.
- A `type` field, an array element, a pair component and a function argument
  may be a `forall`; only the enum/effect argument groups are `type-arg`.
- `TEnum`, `TFlat`, `TOpaque` and `TForeign` are nominal.  Their `ref` is
  compared before anything else.
- `{ tag: "opaque" }` is a user-declared opaque type: its `ref` names the
  defining module and declaration, and `types` carries its type parameters.
  Its representation is never stored in the interface.
- `{ tag: "foreign" }` is a declared foreign handle type: its `ref` names the
  logical library and type name.  It has no Mårran representation and no type
  parameters.
- `{ tag: "bytes" }` is the opaque built-in `Bytes`; it is a base type, not a
  `ref` to a native or to a user-declared opaque type.  It appears in
  `formatVersion` 2 and later; a version-1 document cannot contain it.
  Opaque and foreign tags appear in `formatVersion` 3 and later.
- A record field and an enumeration field always carry their mutability, even
  when it is the default `val`; the reader must not have to guess.

An enum application shows the grouping directly:

```av
{
  tag: "enum"
  ref: { module: "src/Base.marr", name: "Box" }
  types: [ { tag: "int" } ]
  effects: [
    {
      tag: "effect"
      ref: { module: "src/Base.marr", name: "State" }
      types: [ { tag: "int" } ]
      effects: []
      rows: []
    }
  ]
  rows: [ { tag: "var", name: "r0" } ]
}
```

In `0.2.5.0` the `effects` and `rows` groups of `type`, `enum`, `effect` and
`row` declarations are empty; a value scheme may already bind them.  `0.5`
fills the declaration groups.

## 5. Rows and effects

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

An effect identity is the head plus its grouped arguments; the head is a `ref`
or an effect variable.  `lacks` stores identities, not bare names:

```text
lacks := {
  effects: [ { var: binder, without: [effect] } ]
  rows:    [ { var: binder, without: [effect] } ]
}
```

`without` is a set: sorted, deduplicated.  The surface right-hand side is
ground in the source, but the encoding still uses the same `effect` shape, so
a reader never has to parse a second syntax.  `welds` is the plain union of
rows and is not stored; it is an operation on them.  `fuses` does not appear
in the schema.

## 6. Schemes

A value's scheme is:

```text
scheme := {
  vars: vars
  lacks: lacks
  type: type
}
```

`vars` lists the binders in application order; the order of each group is
semantic and is preserved.  The three lists are canonical: `a0...`, `e0...`,
`r0...`.

`lacks` is the only primitive negative constraint.  It records which effect
identities a variable must not contain.  The internal `Set Text` spelling must
be replaced by effect identities before this is written, or the file would
store less information than the type checker uses.

## 7. Declarations

A type name is either an alias or an enumeration:

```text
type-def :=
    { kind: "alias", name: "Pair", vars: vars, body: type,
      display: display? }
  | { kind: "enum", name: "Maybe", vars: vars, cases: [case],
      display: display? }
  | { kind: "opaque", name: "Id", vars: vars, display: display? }
  | { kind: "foreign", name: "DB", library: "sqlite", close: "close" }

case := { name: "Some", fields: [field] }
```

An alias stores its body, not its expansion; an enumeration is nominal and
stores its cases.  Both carry their parameters in declaration order.

```text
effect-def :=
    { kind: "effect", name: "State", vars: vars, operations: [operation],
      display: display? }
  | { kind: "foreign-effect", name: "Sqlite", library: "sqlite",
      vars: vars, operations: [foreign-operation], display: display? }

operation := { name: "get", type: type }   ; a funct type
foreign-operation := { name: "open", symbol: "my_open", type: type }

row-def := { name: "Console", vars: vars, body: row, display: display? }

value-def := { name: "id", scheme: scheme, display: display? }
```

An effect is nominal: its name and parameters identify it, and its operations
are the only way to use it.  A row alias expands; it is not nominal.

An opaque declaration carries its name and parameters only; its representation
stays inside the defining module.  A foreign type declaration carries its
logical library and mandatory release operation name; it has no parameters and
no representation.  A foreign effect declaration carries its logical library
and, for every operation, the operation name, the C symbol and the operation
type; its `vars` groups are empty because foreign effects take no type
parameters.

A future pattern declaration uses the same `vars`; its type is the dedicated
`${I; E; R}@rho` former described in `docs/patterns.md`, not a general `Arg`.
It is not written in `0.2.5.0`.

`display` is a binder-name map, not source text.  The declaration text is
regenerated by the pretty printer; the map only restores the source spelling
of the binders.  This is the current choice; storing source text is open.

## 8. The module payload

A module record extends the envelope in `docs/av-profile.md` §3.3:

```text
published: [published]
values: [value-def]
types: [type-def]
effects: [effect-def]
rows: [row-def]
support: { types: [type-def], effects: [effect-def], rows: [row-def] }
spans: [span]
```

`published` is the name table.  An own declaration has `origin` equal to the
module's own key; a re-export names the declaring module:

```text
published := {
  name: "map"
  kind: "funct" | "val" | "type" | "enum" | "effect" | "row"
  origin: "src/Base.marr"
  target: "map"
  originPublicHash: "sha256:..."?   ; re-exports only
  enum: "Maybe"?                    ; constructors only
  op: "get"?                        ; effect operations only
}
```

A re-export does not copy the scheme.  The reader follows `origin` and
`target` to the declaring module; the chain `C -> B -> A` resolves to `A`,
and `originPublicHash` is the hash of `A` that was used.  Constructors and
effect operations are derived from the enumeration or effect definition, not
duplicated in `values`.

`values` holds top-level `funct` and `module val` declarations; a constant is
published with kind `val`.  Constructors and effect operations are derived from
their declaration.

`support` holds the private definitions reachable from the public surface.
The closure is local and transitive:

1. Start from `published`, `values`, `types`, `effects` and `rows`.
2. Walk every type, row and effect, and every `ref`.
3. A `ref` to `native`, or to another module, adds nothing: the declaration is
   public there (otherwise the program is invalid), and the reader reaches it
   through `deps` and the re-export chain.
4. A `ref` to the current module adds the definition to `support` when the name
   is not in the public `types`/`effects`/`rows`, then recurses into that
   definition.
5. A public definition is already in `types`/`effects`/`rows`; it is not copied
   into `support`.
6. Values are not part of the closure: only their schemes are public.
7. `TFlat` is opaque; it has no definition and adds nothing.

`support` is sorted and deduplicated and participates in `publicHash`.
Opaque and foreign declarations are nominal and have no body to expand, so
they add nothing beyond themselves to the closure.
`originPublicHash` is not a support input; it is part of the re-export's
`published` entry and enters `publicHash` through it.

A `span` is:

```text
span := {
  kind: "funct" | "val" | "type" | "enum" | "effect" | "row"
  name: "map"
  start: [line, column]
  end:   [line, column]
}
```

The file is the module's `source`; it is not repeated.  `spans` are sorted by
`(kind, name)`, and a `noSpan` is omitted.  Constructors and effect operations
do not get separate entries: their position is inside the enumeration or
effect.

## 9. Canonical form

The writer is deterministic and platform-independent, as in
`docs/av-profile.md` §3.5.  The schema adds these rules:

- Binder names are assigned `a0, a1, ...`, `e0, e1, ...`, `r0, r1, ...` in
  traversal order; a nested `forall` gets fresh names.
- Effects inside `RClosed` and `ROpen` are sorted by their canonical encoding
  and deduplicated.  An `ROpen` tail is written after the effects.
- Record fields are sorted by name; enumeration cases and effect operations
  are sorted by name.  Duplicate fields, cases or operations are rejected
  before writing.
- `published` is sorted by `(kind, name)`; declarations by name; `values` by
  name; every `lacks` entry by binder; every `without` set by effect identity.
- The three argument groups keep their order: `types`, then `effects`, then
  `rows`.  Within a group the order is positional.
- Every `vars` and every nominal application writes all three groups, even
  when a group is empty.
- `display` is never hashed.  Two files with the same structure and different
  display hints have the same `publicHash`.
- `spans` are stored but never hashed.  They keep diagnostics useful without
  invalidating importers when a line moves.

## 10. Hashes

- `sourceHash` is `sha256:` plus the lowercase hexadecimal SHA-256 of the
  normalized source text: UTF-8 without a BOM and with LF line endings.
  Comments and whitespace are preserved, so an edit still changes the hash.
- A module's `publicHash` is the hash of the canonical public form:
  `header`, `names`, `published`, `values`, `types`, `effects`, `rows` and
  `support`.  It excludes `key`, `source`, `sourceHash`, `spans`, `display`
  and `deps`.  `names` is hashed because it is the spelling table an importer
  resolves; a file rename changes the base name and therefore the hash.
- A unit's `publicHash` is the hash of its sorted module public hashes.  The
  module key is not part of it; the unit key is recorded in `deps` and the
  index.
- An index entry carries the module key, its names, its unit file and its
  `publicHash`.  `0.3.0` does not read interfaces back as a cache and does
  not rebuild a missing or stale index from the unit files.
- `deps` stores `{ unit, publicHash }` sorted by unit.  It records the unit
  hashes used to check this unit, including units reached through a re-export,
  and is excluded from the unit's own `publicHash`.

## 11. Example

A one-module unit for

```marr
module Base

enum Maybe[T]
  | None
  | Some (val x : T)

funct id[T] (x : T) : T = x
```

```av
{
  format: "ilyn"
  formatVersion: 3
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
            {
              name: "Maybe"
              kind: "enum"
              origin: "src/Base.marr"
              target: "Maybe"
            }
            {
              name: "None"
              kind: "funct"
              origin: "src/Base.marr"
              target: "None"
              enum: "Maybe"
            }
            {
              name: "Some"
              kind: "funct"
              origin: "src/Base.marr"
              target: "Some"
              enum: "Maybe"
            }
            {
              name: "id"
              kind: "funct"
              origin: "src/Base.marr"
              target: "id"
            }
          ]
          values: [
            {
              name: "id"
              scheme: {
                vars: { types: ["a0"], effects: [], rows: [] }
                lacks: { effects: [], rows: [] }
                type: {
                  tag: "funct"
                  arg: { tag: "var", name: "a0" }
                  ret: { tag: "var", name: "a0" }
                  row: { tag: "closed", effects: [] }
                }
              }
              display: { names: { a0: "T" } }
            }
          ]
          types: [
            {
              kind: "enum"
              name: "Maybe"
              vars: { types: ["a0"], effects: [], rows: [] }
              cases: [
                { name: "None", fields: [] }
                {
                  name: "Some"
                  fields: [
                    { mut: "val", name: "x", type: { tag: "var", name: "a0" } }
                  ]
                }
              ]
              display: { names: { a0: "T" } }
            }
          ]
          effects: []
          rows: []
          support: { types: [], effects: [], rows: [] }
          spans: []
        }
      ]
    }
  ]
}
```

The index document is the same envelope with `index` instead of `units`:

```av
{
  format: "ilyn"
  formatVersion: 3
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

## 12. Open questions

- the exact surface form of the effect and row argument groups in a use
  (`T#[...]{E | rho}`, `T{E | rho}`, `T{| rho}`) in `0.5`;
- the row solver: ACUI rows with `lacks`; the current exact-`Eq` label matcher
  is sound but not principal;
- whether a display hint ever stores source text again instead of regenerating
  the declaration;
- the stability of the pretty-printer output used for regenerated display: a
  printer change changes `display` but must not change `publicHash`.
