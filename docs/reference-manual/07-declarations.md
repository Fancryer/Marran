# 7. Declarations

Status: normative for release `0.3.0`.

This chapter defines top-level declarations: type aliases, enumerations,
effect declarations, foreign effects and handle types, row aliases, module
constants and functions.  The module header and export/import lists are in
[chapter 4](04-names.md); the declaration grammar is in
[chapter 3](03-grammar.md) §3.2.  A file consists of a module header, imports,
then declarations; declarations are top-level only.

## 7.1. Module header and declaration order

Every file starts with `module Name` (the `Main` spelling marks a program).  An
explicit export list, when present, limits the module's public table.  Without
an export list a source module offers its own declarations only; there are no
implicit re-exports.  Re-exporting an imported name, native or source, requires
an explicit export list that names it.

All top-level declarations of a module are collected before any body is
checked.  A function may therefore call a function declared later in the same
module, construct a later enumeration, or perform a later effect.  Mutual
recursion among `funct` declarations is allowed.  Type aliases, row aliases and
their parameters are non-recursive and their cycles are rejected during
elaboration (`Cyclic type alias`, `Cyclic row alias`).  Enumerations are nominal
and may be recursive; effect declarations are nominal.

Duplicate top-level functions, duplicate effects and a constructor whose
spelling collides with another value of the same module are `E0014` during
checking.  Duplicate type aliases, row aliases and other elaboration-level
duplicates are rejected during elaboration with an elaborator diagnostic
(message, no code).  A function and a type may share a spelling because they
occupy different namespaces ([chapter 4](04-names.md) §4.1).

## 7.2. Type aliases

```marr
type PairOf [T] = (T, T)
```

A type alias names a type expression and takes zero or more type parameters in
`[...]`, whitespace-separated.  It is transparent: using the alias and writing
its expansion are the same type.  An alias may take parameters and is applied
with `#[...]`; using it without its required arguments, or with the wrong
number, is rejected during elaboration.  An alias body may mention types,
records, arrays, pairs, functions, enumerations and earlier aliases.  Aliases
cannot be recursive, directly or through another alias.  An alias may be
exported/imported under `type` and may be renamed with `as`; the rename applies
to its uses in the receiving module.

## 7.3. Enumerations

```marr
enum Maybe [T] | None | Some (val x : T)
```

An enumeration declares a nominal type with one or more constructors (cases).
Each case has a name and zero or more parenthesised fields.  Every field has a
qualifier `val`, `var` or `imm`, a field name and a type; `val` is optional and
the default, while `var` and `imm` must be written.  The colon before the type
is optional.  At least one case is required.  The declaration may take type
parameters in `[...]`; a case's field types may mention them and
the enumeration itself (recursive enumerations are allowed).

Each constructor is a value in the value namespace.  Its type is a function
from the field types, in declaration order, to the enumeration applied to its
parameters; each field is polymorphic in the enumeration's type parameters.
Constructors are curried in the value language (a case with several fields
takes the fields one at a time under application).  A constructor whose
declaration has a `var` field allocates a cell when applied; applying it in a
context that creates storage contributes `Var` and `Cell` as described in
[chapter 8](08-effects.md).

In an expression a constructor is applied by its plain name, for example
`Some 5`; in a pattern it is written `#Some x`.  A constructor pattern must
supply exactly the constructor's field count.  A constructor may be exported,
imported and renamed like any value; naming an enumeration in an export/import
list also names its constructors, and `as` on the enumeration renames only the
type, not the constructors ([chapter 4](04-names.md) §4.1).

## 7.4. Effect declarations

```marr
effect Math
  add : Int -> Int -> Int;
  scale : Int -> Int -> Int
end
```

An effect declaration names an effect and its operations.  It ends with `end`;
operations are separated by `;` and a trailing `;` is allowed.  An operation is
`name : op-type`, where `op-type` is a curried function type ending in its
result type and an optional effect row.  The operation's declared row says what
performing the operation may itself do; the performed effect is the effect
being declared and is charged at the call site by the checker.

An effect may take type parameters in `[...]`; those parameters are rigid in
the operation signatures and are supplied at an operation use with `with ...`
or by the handler ([chapter 5](05-types.md) §5.7).  An effect declaration with
zero operations is syntactically accepted, but installing a handler for it is
rejected (`E0016`): an operation is what a handler intercepts.  An effect name
is a type-level declaration and its operations are values in the value
namespace.  The built-in effects are part of the language interface
([chapter 8](08-effects.md), [chapter 10](10-standard-library.md)).

## 7.5. Row aliases

```marr
row Console = {Output}
```

A row alias names an effect row and takes zero or more type parameters in
`[...]`.  The body is an effect row: a variable, an effect application, a
braced list or a spread.  A row alias is transparent and expands to its row; it
is not a new effect.  Row aliases are non-recursive, must be applied to the
declared number of type parameters, and may be exported/imported under `row`.
The built-in row aliases `Mutation`, `Io` and `Main` are described in
[chapter 8](08-effects.md) §8.1.
A bare declared effect name in row position is an elaboration error (`E` message
asking for `{Effect}`); a type alias used as a row is also an elaboration
error.

## 7.6. Functions

```marr
funct id [T] (x : T) : T = x
funct map [A B] {| R} (f A -> `R B) (l List#[A]) : `R List#[B] =
  match l to | #Nil => Nil | #Cons x xs => Cons (f x) $ map f xs
```

A function declaration has a name, optional type parameters `[...]`, optional
effect/row parameters `{E | R}`, one or more parenthesised argument groups and
a result.  Each argument group is either `()` (the unit parameter) or `(name
[:] type)`; groups are whitespace-separated, not comma-separated.  The return
part has an optional effect row and a result type, then `=` and a block.  The
empty row may be omitted.  The return grammar's ambiguity between a row alias
and a type name is resolved as described in chapter 3 §3.2: a braced row, a
backticked row variable, or a row alias followed by a type is a row; a bare name
followed by `=` is the result type.

Effect and row binders before `|` are effect variables; names after `|` are
row variables.  Unbound effect and row variables appearing in the signature are
generalized implicitly in declaration order; ordinary polymorphic calls
instantiate them implicitly.  A declared function's scheme has its type,
effect and row parameters in declaration order; an explicitly written parameter
at a use is supplied with `with`.  The body's result type must fit the
declared result type by subsumption (an aggregate pending row may be smaller),
and the body's evaluation row and mention row must be included in the declared
row.  A body that performs an undeclared effect is `E0005`.

A function is type-directed when its body builds a value from one of its own
type parameters (for example a call to `parse` with that parameter or a
constructor of a type applied to that parameter).  A type-directed function
consumes its type parameters before its ordinary value arguments; an alias or
`let` of a type-directed value inherits the property.

Function parameters and block bindings are checked in an order consistent with
[chapter 4](04-names.md) §4.4: a function body opens a scope for parameters and
then block bindings in order.  Duplicate parameters or a block binding that
shadows a parameter in the same scope are `E0009`.  A function may call itself
at its declared scheme regardless of textual order.

## 7.7. Opaque types

```marr
opaque type Id = Int
opaque type Box [T] = [T]
```

An opaque type declares a nominal type with zero or more type parameters in
`[...]` and a representation after `=`.  The representation may be any type
expression the language accepts, including functions, records, enumerations,
arrays and pairs; an opaque type need not wrap a distinct storage
representation.  Outside the module that declares it, values of the opaque
type are abstract: only the module's exported functions can build, inspect or
compare them (see [chapter 5](05-types.md) §5.2 for the exact rules on
unification, `==`, `parse with [T]` and placeholder rendering).  Inside the
defining module the representation is visible as the same type and is used
freely.  The representation is not exported in the module interface.

An opaque declaration is a type-level declaration and is exported and imported
under `type`; a rename applies to the type and preserves its defining module.
It is not an alias: two opaque types with the same representation are distinct,
and an opaque type is not interchangeable with its representation in another
module.  Opaque types cannot be recursive through the representation when
`parse with [T]` is asked to build them; recursive declarations are otherwise
accepted, and `parse with` rejects them explicitly.

## 7.8. Foreign effects and handle types

A foreign effect block names the logical library and maps Mårran operation
names to C symbols:

```marr
foreign 'sqlite' effect Sqlite
  'sqlite3_open' as open : String -> Db;
  'sqlite3_close' as close : Db -> CInt32
end

foreign 'sqlite' type Db close
```

The logical library name is a string and is a manifest key, never a file path.
One block declares one library, with no type parameters and at least one
operation; operation names and C symbols are unique within the block.  Each
operation has one tuple argument (flattened recursively into the C arguments)
and one boundary result, with no effect row of its own; wrappers charge their
own effects.  The boundary types are those of [chapter 5](05-types.md)
§5.2.1.  A foreign operation is called as an ordinary function and is
performed as the effect named by the block; a Mårran `under` handler for a
foreign effect is rejected (`E0016`), because the only handler is the
runtime's native one.

A `foreign 'lib' type Name close` declaration introduces an opaque foreign
handle type `Name`; it has no representation and no `end`.  The mandatory
`close` name must be an operation of a `foreign effect` of the same logical
library whose single parameter is exactly `Name` and whose result is any
boundary type.  If several foreign effects of that library in scope provide a
matching `close` operation, the declaration is rejected as an ambiguous
release operation; the checker never chooses one silently.  `using` uses that
operation to release the handle on every exit; a handle that escapes is
released at shutdown by the finalizer safety net.  A missing/denied library or
an ABI mismatch is a static error; the
logical library is allowed by `foreign.allow` in `marr.av` or repeatable
`--allow-foreign=NAME`, and mapped by `foreign.libs` to a library file relative
to `marr.av` and an `abi` equal to the compiler's FFI ABI version (1 in
`0.3.0`).

## 7.9. Module constants

```marr
module val answer : Int = + 40 2
module val empty : Bytes = Bytes::empty
```

A module constant is declared as `module val name : T = expr`.  It is
monomorphic and takes no type parameters.  Its initializer is a pure expression
with the empty effect row: `Output`, `Error`, `File`, `Cell` and other effects
are rejected; calls to pure functions and pure native operations are allowed.
The declared type must be first-order data: `Int`, `Float`, `String`, `Boolean`,
`()`, `Bytes`, tuples, arrays, records with `val` or `imm` fields, enumerations
of such data, and opaque types whose representation is such data.  A function
type, a type variable, a C scalar, a foreign handle or a record/enum with a
`var` field is rejected (`E0018`).

A constant is an immutable top-level cell.  All constants are initialized before
`main`, in module dependency order; reading a constant initializes it on demand
if another initializer reaches it first.  A direct or indirect initialization
cycle, including one through a pure function call, is reported as `E0020`
instead of looping.  In the archive a constant is an immutable `GLOB` entry
with an initializer block, and reads use `LOADGLOBAL` ([chapter 13](13-artifacts.md)
§13.3.3).  Constants are values in the value namespace and are imported and
exported under the kind `val` ([chapter 4](04-names.md) §4.1).

## 7.10. Documentation comments

The two comment forms of [chapter 2](02-lexical.md) §2.1 are also the
documentation forms.  A comment is documentation according to its position,
not its spelling:

- a run of adjacent `//|` line comments immediately above a declaration,
  enumeration case, effect operation, record field or `module` header is its
  documentation; each line loses `//|` and one following space;
- a single `/| … |\` block comment immediately above such a position is
  documentation; its delimiters are removed and its relative indentation and
  blank lines are kept;
- a blank line between the comment and the declaration breaks the attachment;
- a line run and a block comment are never combined: when both stand adjacent
  to the anchor, the nearest single group is the documentation and the other
  group is an ordinary comment;
- a comment anywhere else — inside a body, between statements or after an
  expression — is an ordinary comment and is not stored in the interface.

```marr
//| Geometry primitives.
module Geometry

//| A point in the plane.
type Point = #{
  //| Horizontal coordinate.
  var x : Int;
  //| Vertical coordinate.
  var y : Int;
}

//| The result of a lookup.
enum Lookup
//| The key was found.
| Found (value String)
//| The key is absent.
| Missing

//| A small key-value store.
effect Store
  //| Returns the stored value for a key.
  read : String -> Int
end
```

A declaration's documentation does not include the documentation of its cases
or operations.  A record type and each field carry independent docs; a
single-line record has no place for per-field comments, so its fields have no
docs.  A module header's doc is the group immediately above its `module` line.
Documentation is plain text, with no markup, and every consumer escapes it.
It is stored in the `ilyn` interface (`doc`, format version 4) and excluded
from `publicHash`; its storage and the registry documentation file are in
[chapter 13](13-artifacts.md) §13.2 and §13.4.7.

## 7.11. Declarations and effect-checking summary

| Declaration | Namespace | Parameters | Recursive? | Checked duplicate |
|---|---|---|---|---|
| `type N [...] = T` | type-level | type | no | elaborator duplicate/cycle |
| `opaque type N [...] = T` | type-level | type | representation otherwise free | elaborator duplicate |
| `foreign 'lib' type N close` | type-level | none | no representation | elaborator duplicate |
| `foreign 'lib' effect E ... end` | type-level, operations value | none | no | one block per library per module; `E0014` for duplicate operation/C symbol/shadowing |
| `enum N [...] | C ...` | type-level, constructors value | type | yes (nominal) | `E0014` for colliding constructors |
| `effect E [...] ... end` | type-level, operations value | type | nominal | `E0014` for duplicate effect |
| `row R [...] = row` | type-level | type | no | elaborator duplicate/cycle |
| `funct f [...] {...} ... = block` | value | type, effect, row | yes (mutual) | `E0014` for duplicate function |
| `module val c : T = expr` | value (`val`) | none (monomorphic) | no | `E0014` for duplicate value |

The elaborator phase resolves names and expands aliases before the type checker;
its errors carry a message and no diagnostic code, while the checker's errors
use the code space of [chapter 11](11-diagnostics.md).
