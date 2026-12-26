# 4. Names, bindings and modules

Status: normative for release `0.3.0`.

This chapter defines what a name denotes, how declarations and imports are
resolved, how scopes nest, and how the three binding qualifiers behave.  The
forms that introduce names are in [chapter 3](03-grammar.md); the type and
effect rules are in [chapter 5](05-types.md) and
[chapter 8](08-effects.md).

## 4.1. Namespaces and declaration kinds

Mårran has two syntactic namespaces:

- the **value namespace**: functions, module constants, constructors, effect
  operations and bindings (`val`, `var`, `imm`, parameters, pattern binders);
- the **type-level namespace**: type aliases, enumerations, effects and rows.

A value and a type may share a spelling.  An export or import item may carry
an explicit kind to choose one of them:

```marr
module M [funct f type f]
```

The kinds are `funct`, `val`, `type`, `effect`, `row` and `enum`.  `funct` and
`val` name the same value namespace, and `enum` and `type` name the same
type-level namespace; the choice of spelling records how the name is declared.
A top-level constant declared by `module val` is imported and exported under
the kind `val`.  Effects and rows are declarations of their own kind and are
imported and exported with `effect` and `row`.  An opaque type, a foreign type
and a `type` alias share the type-level namespace; a foreign effect and an
`effect` declaration share the effect namespace.  A foreign operation is a
value in the namespace of the effect that declares it, like an ordinary
effect operation.

Enumeration constructors are values.  A constructor is used as a value by its
plain name (`Some 5`); a constructor pattern writes `#Some x`.  Naming an
enumeration in an export or import list also names its constructors, because
the enumeration's values could not otherwise be written.  An alias on the
enumeration renames the type only: `enum Colour as Shade` makes `Shade` the
type spelling while `Red` keeps its declared constructor name.  Two
enumerations that both declare `Red` clash as values unless one constructor is
renamed explicitly, for example `[enum Shade funct Red as Crimson]`.

An effect declaration introduces the effect name in the type-level namespace
and each of its operations in the value namespace.

## 4.2. Names and qualification

A qualified reference has two or three segments:

```marr
M::map
tui::Widgets::draw
```

The module part is the imported module's header name or the base name of its
file, unless an import aliases it (`import Lib as L`).  If `lib.marr` has
header `module Library`, both `Library::name` and `lib::name` name its exported
declarations.  Keeping the header name and the file base name equal is a
convention, not a requirement.  A three-segment name requires a package import
(`import @tui` or `import @tui Widgets`); a longer chain is rejected.

Qualification is disambiguation, not a way around the module system: the name
must be exported by the module and imported.  An import is qualified-only by
default, so `import Lib` makes `Lib::identify` available and leaves the bare
`identify` out of scope.  A selective list adds unqualified names without
narrowing the qualified table, and `[_]` adds every export:

```marr
import Base              //| qualified only
import Base [map filter as keep]
import Base [_]
import Base as B [map]   //| B::map and map
```

A local declaration of the importing module takes only the unqualified
spelling:

```marr
module Use
import Lib [identify]

funct identify (x Int) : Int = x

funct use (x Int) : Int = Lib::identify (identify x)
```

Here `identify` is the local function and `Lib::identify` is the import.  The
same holds for type, effect, row and constructor names.  A local binding does
not affect a qualified name either.

An import can rename a name locally with `as` inside the brackets:

```marr
import Base [map as transform]
```

The renamed spelling is the one the importing module uses unqualified; the
qualified spelling `Base::map` still names the declaration.  A rename reaches
the body of the imported declaration: types, rows, effect signatures,
constructors and operations are rewritten into the importing module's local
vocabulary, so an importer that writes `Shade` does not receive a declaration
that still mentions `Colour`.

## 4.3. Modules, exports and imports

A file begins with a `module` header and may have an export list.  A module
without an export list offers its own declarations only; there are no implicit
re-exports.  Re-exporting an imported name requires an explicit export list:
either the import brought the name into the unqualified scope (a selective
list or `[_]`) and the list names it, or the list uses a qualified group
`M [entries]` (or `@P M [entries]`) for a module imported qualified.  The
group re-exports those declarations without adding them to the exporting
module's unqualified scope.  `import B [_]` sees only B's export table.

An export item names a declared or imported name, or a qualified group whose
entries take the same kind and `as` syntax as an import list.  If a kind is
written, the name must exist in that namespace; a wrong kind is reported at
the export item or import item.  A qualified group requires the qualifier to
be an imported qualified module (or package module), and a name that is not
offered by it is an error.  Two exports of one name in one namespace are an
explicit error unless one is renamed with `as`; the same declaration named
twice is harmless.  An imported name that is not exported by its source is
reported at the import line, with a note if it is declared privately.

Import forms:

| Form | Effect |
|---|---|
| `import Base` | makes `Base::name` available for every export; no unqualified names |
| `import Base [map filter as keep]` | adds the listed names to the unqualified scope, with optional renames; the qualified table is unchanged |
| `import Base [_]` | adds every export to the unqualified scope; the qualified table stays |
| `import Base as B [map]` | uses `B` as the module qualifier instead of `Base` (or the file name) |
| `import 'lib/' [Base Util]` | loads `lib/Base.marr` and `lib/Util.marr`; the trailing slash is optional |
| `import @native` | puts every native module in the qualified table |
| `import @native Numbers` | puts one native module in the qualified table |
| `import @native Numbers [f]` / `[_]` | adds the listed names or every export of the named native module unqualified |
| `import @p` | introduces the package qualifier for `p::m::d`, loading modules on demand |
| `import @p Module [f]` | loads a package module, giving `Module::name` and `p::Module::name`; the list adds unqualified names |
| `import @p as T Module as M` | aliases both segments: `M::name` and `T::M::name` |

A selective list is additive: after `import Base [map]`, `Base::filter` still
resolves.  `[_]` must be the only element of its list and cannot take a kind.
`import @native [_]` and `import @p [_]` are not forms; the wildcard applies to
a named module.  The old `#` selector is a syntax error with migration help.
Two imports that bring two values or two types of the same unqualified name
are an error, and `as` is the way to resolve the clash.  A function and a type
of the same name from different imports do not clash because they occupy
different namespaces.  Two imports that bring the same declaration twice are
harmless and deduplicated.

### Module search and packages

A bare `import Name` looks for `Name.marr` next to the importing file, in the
project's configured module directories, in the bundled example directories,
and finally in the standard library embedded in the executable.  A package
root is reached only through `@package`.  A module path provided by two roots
is an error naming both rather than a precedence rule.  A path import is
resolved against the importing file and must stay inside the project/package
root; a package's own imports are confined to that package's root.

The project's `marr.av` may set `modules` to a directory (relative to that
file) whose `*.marr` files join the bare search; the default is `.`.  For a
package, `morko` copies the package's module directory into `morko.lock`, and
the loader reads that key rather than the package's own configuration.  A
package is addressed with the `@package` marker:

```marr
import @tui Widgets [draw]
import @tui 'widgets/buttons/' [Buttons]
import @tui
```

This loads `Widgets.marr` (or the directory unit) under the `modules`
directory of package `tui`; the package's own imports stay relative to it, and
a candidate that leaves the package root is an error.  `import @tui` alone
provides `tui::Widgets::draw` on demand; two packages with a module of the same
name make the bare qualifier ambiguous.  The old 0.2 path prefix
(`import tui/Widgets`) is no longer accepted and is reported with the
`@package` spelling.  The exact package resolution and containment rules are
in [chapter 13](13-artifacts.md).

### Private names and re-exports

A module's published table contains only what it exports.  A private name is
not absent because of runtime hiding; it never enters an importer's resolved
table.  An import that names a private name receives a diagnostic saying the
name is declared but not exported.  A chain of re-exports (`C -> B -> A`)
resolves to the declaring module `A`; a name `B` does not export cannot leak
through `B`.

### Native names

`@native` is a scope marker for the built-in modules.  `import @native` puts
every native module in the qualified table, `import @native Module` one
module, and `[f]`/`[_]` add unqualified names by the same rules as source
modules.  A native name keeps the module that declares it: `Output::sayn`
resolves to the `sayn` of native module `Output`, while `Numbers::sayn` is
refused because `Numbers` does not declare it.  A plain `sayn` is available
only when the native module that declares it is imported unqualified.  Native
operation names have no module prefix (`Bytes::empty`, `File::exists`,
`Time::ms`, `Net::connect`, `Process::run`).  The native module names and their
contents are specified in [chapter 10](10-standard-library.md).

## 4.4. Scopes and shadowing

Scopes nest:

- a module scope holds its own declarations and resolved imports;
- a function body opens a scope containing its parameters and then its block
  bindings in order;
- a lambda, parenthesised block, `if` branch, `let` body, `match` clause and
  handler clause open their own nested scopes;
- a match clause binds its pattern variables (including `as` names) in a
  scope around its guard and body;
- a handler clause binds its operation arguments and `resume` in a scope
  around its body, and a `then` clause binds its name around its body;
- `using name = acquire in body` binds `name` as an immutable binding in the
  scope of `body` only; the handle is released when that scope exits by any
  path (normal return, `Error`, an aborting or resumed continuation).

A nested scope may shadow an outer binding of the same spelling.  A local
binding shadows a top-level function, native name or imported name in its
block; the shadowed name remains reachable by qualification.  A type parameter,
effect parameter or row parameter shadows a top-level type, effect, row or alias
of the same spelling inside its declaration.

Within one scope, two bindings of one name in the same syntactic namespace are
rejected with `E0009`.  This applies to two `val`/`var`/`imm` bindings, two
parameters of one function, two pattern binders in one pattern, and an exported
or imported declaration that collides in the same namespace (except the same
declaration brought twice).  A function and a type of the same name in one
scope are allowed.  Top-level duplicate functions, effects or colliding
constructors are `E0014`; duplicate type aliases or row aliases are rejected
during elaboration.

References are resolved lexically: an unqualified name resolves to the
innermost binding in scope; a qualified name resolves through the import table
to the declaration, independently of local bindings.  A local `let` does not
affect a qualified name.

## 4.5. Bindings: `val`, `var` and `imm`

A block binding is one of:

```marr
val x = e;
var x = e;
imm x = e;
```

with an optional type annotation (`val x : T = e` or `val x T = e`).

- **`val`** introduces an immutable binding.  Its right-hand side is a delayed
  computation (call-by-need; see [chapter 9](09-evaluation.md)); each use reads
  the shared cell, which is forced at most once.  A `val` cannot be assigned:
  assignment to a `val` is `E0008`.  A `val rec name = e` binding is recursive:
  the name is visible in `e` at a fresh metavariable, which is unified with the
  inferred type (or the annotation when present); the binding is then
  generalised like an ordinary `val`.  `rec` stands immediately before the
  bound name, and a type annotation is only a type, not a recursion marker.
  Without `rec`, a mention of the bound spelling in the right-hand side refers
  to an outer binding of that spelling, or is `E0007` when there is none; for
  one release an annotated binding that mentions its own name without `rec`
  reports a migration diagnostic (`E0018`) asking for `rec`.  `val rec x = e`
  where `e` does not mention `x` is an ordinary `val`.
- **`var`** introduces a mutable binding (a cell).  Reading it contributes
  `Read`, declaring it contributes `Var`, assigning to it contributes `Rebind`,
  and letting a state-bearing value escape contributes `Cell`; the exact
  effect rules are in [chapter 8](08-effects.md).  A `var` is not recursive and
  cannot be assigned to an `imm` either; `var rec` and `imm rec` are rejected
  (`E0018`).
- **`imm`** takes a snapshot of the value (or closure and its captured graph)
  at the declaration point.  The snapshot is immutable and cannot be assigned
  (`E0008`).  It freezes mutable state in the copied graph and preserves
  sharing within the copy; a later write through the original does not reach
  it.  An enumeration whose content contains mutable state cannot be
  snapshotted.  The dynamic rules are in [chapter 9](09-evaluation.md).

Bindings in a block are sequential: a binding's right-hand side is checked in
the scope that precedes the binding, and the binding becomes visible in the
rest of the block.  `rec` is the exception: the bound name is visible in its
own right-hand side.  A `let` expression opens its own scope for its body, and
its right-hand side is checked in the enclosing scope, so `let x = x in ...`
reads the outer `x`.

A `let` pattern that is a single name may carry `rec`: in
`let rec x = e in b` the name is visible in `e`; if `x` does not occur free in
`e`, the binding is the ordinary alias of `e`'s cell, exactly as
`let x = e in b`.  Without `rec`, the right-hand side is checked in the
enclosing scope, so a mention of the bound spelling reads an outer binding or
is `E0007`; for one release an annotated single-name `let` that mentions its
own name without `rec` reports the migration diagnostic (`E0018`).  A
destructuring `let` pattern is never recursive, and `rec` is accepted only on a
single-name pattern; a use of a name a destructuring pattern binds refers to an
outer binding of that spelling, and the pattern names are bound only after the
right-hand side is checked.

A parameter, pattern binder or `let` binder is an ordinary binding (`val` by
mutation discipline).  Assignment targets a plain name with an optional field
path; assignment to a field of a record requires the field and path rules of
[chapter 6](06-expressions.md).

## 4.6. Recursive and mutually recursive declarations

- Functions declared with `funct` may call themselves and any other function,
  enumeration constructor or effect declared in the same module, regardless of
  textual order.  A function's signature is its type; it provides the
  recursive occurrence's type.  The reference implementation registers all
  top-level effects, enumerations and function signatures before checking
  bodies, so mutual recursion among `funct` declarations is allowed.
- Type aliases and row aliases are non-recursive.  A cycle in alias expansion
  is rejected during elaboration (`Cyclic type alias` / `Cyclic row alias`),
  as is an alias applied to the wrong number of arguments.
- Enumerations are nominal and may be recursive: a field may mention the
  enumeration itself (for example `enum Nat | Z | S (val n Nat)`).  Recursion
  is not expanded during alias elaboration.
- Effect declarations are nominal.  Their operations may mention the effect
  name and each other's signatures as the signature language allows; the
  effect's parameters are rigid in its operations.
- Top-level type aliases, enumerations, effects, row aliases and functions are
  all collected before bodies are checked, so a declaration may refer to a
  later declaration of the same module.  There are no local `funct` or `enum`
  declarations.

## 4.7. Native versus source modules

A native module is part of the compiler/interpreter; a source module is a file
under the project, a package root, the bundled directories or the embedded
standard library.  A source file can override an embedded standard-library
module of the same name because disk search precedes the embedded table.  A
source module's import of a native module brings names from `@native`, not
from a file.  The distinction is visible to the loader and to the `ilyn`
interface: native references use a `native` key, while source declarations use
a module key and name.

## 4.8. Reserved and contextual spellings

The hard-reserved spellings of [chapter 2](02-lexical.md) cannot be names.
`old`, `decreases`, `invariant`, `variant` and `modifies` are not reserved.
If later releases add contract spellings, they are contextual or annotation
forms; in `0.3.0` they are ordinary names and have no special syntax.

## 4.9. Example

The following complete program exercises recursive functions, lexical scope,
shadowing and sequential bindings.  Its expected output is checked in CI from
`app/marr/reference/04-names.out`.

```marr
module Main
import @native Numbers [+ -]
import @native Conv [==]
import @native Output [sayn]

//| Recursive functions, lexical scope and sequential bindings.
funct count_down (n Int) : {Output} () =
  if == n 0 then sayn 'done' else (sayn n; count_down (- n 1))

funct main () : {Output} () =
  val x = 1;
  if true then (val x = 100; sayn x) else ();
  sayn x;
  sayn (let y = 20 in + y 1);
  count_down 2
```
