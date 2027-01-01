# Names in Mårran

Status: companion note for `0.3.0`; the normative rules are in chapters
[2](reference-manual/02-lexical.md) and [4](reference-manual/04-names.md) of
the reference manual.

This note is about names, not about the grammar of declarations.  The
normative grammar is in [chapter 3](reference-manual/03-grammar.md).

## 1. What the parser enforces

A name begins with a letter, a digit, `_`, or an operator character

```
+ / % | & ^ ~ < = > . * ! ? -
```

A name that begins with a letter, digit or `_` may contain those characters and
operator characters.  A name that begins with an operator character contains
operator characters only.  A lone `|` is the pipe token, not a name.

The following are not names:

- keywords (`funct`, `val`, `match`, `foreign`, `opaque`, `using`, `pattern`, ...);
- reserved tokens with no production (`<-`, `${`);
- the split-arrow pattern tokens (`|->`, `<-|`);
- `_`, which is the wildcard;
- a backticked type variable, which is a reference to a type, effect or row
  variable in scope.

A declaration, parameter, field and type parameter are plain names.  A use may
be qualified:

```marr
M::map
```

A qualified name has two segments (`M::map`) or three (`p::M::map`, where `p`
is an imported package); a longer chain is rejected.  The module part is the
module's header name or the base name of its file, or the alias an import gave
it.

## 2. Namespaces

Mårran keeps a value namespace and a type-level namespace.  A function and a
type may share a spelling; an export list disambiguates them with a kind:

```marr
module M [funct f type f]
```

`enum`, `type`, `opaque type` and `foreign type` share the type-level
namespace.  An `effect`, a `foreign effect` and a `row` are imported and
exported with `effect` and `row` respectively; the operations of either effect
are values.  `using name = acquire in body` binds `name` as an immutable
binding in the body's scope only.

Enum constructors are values: `Some 5` builds a value, while `#Some x` is the
pattern that matches it.  The constructor is imported with its enumeration.

## 3. Conventions used by the standard library

These are conventions, not parser rules:

| Kind | Convention | Example |
|---|---|---|
| module | PascalCase | `Collections` |
| type | PascalCase | `Maybe`, `List` |
| effect | PascalCase | `Output`, `Error` |
| row | PascalCase | `Console` |
| enum constructor | PascalCase | `Some`, `None` |
| function | lower case, `snake_case` for phrases | `map`, `sum_nats` |
| value | lower case | `x`, `result` |
| type parameter | short, usually uppercase | `[T]`, `[a]` |
| bound type variable at a use | plain, like its binder | `T` |
| unbound type variable at a use | backticked, usually uppercase | `` `T `` |
| operator | symbolic | `+`, `<=`, `|>` |

A type parameter is plain in its declaration and plain at a use that the
declaration covers.  A type variable with no binder is backticked at every
use:

```marr
funct id [T] (x T) : T = x

funct apply (f `A -> `R `B) (x `A) : `R `B = f x
```

The same distinction applies to effect and row variables.  They are plain in a
binder such as `{E | R}`, but a use in a row is backticked: a bare name there
is an effect constructor or a row alias.

## 4. Qualification and imports

A use is qualified with the module it came from:

```marr
Base::map
```

The module part is resolved against the header name of the imported file or
the base name of its file, unless the import gives an alias (`import Base as
B`), which replaces those spellings for that import.  Qualification is
disambiguation, not a way around the module system: the name must be exported
and imported.  `import Base` is qualified-only: `Base::map` works and a bare
`map` does not.  A selective list adds unqualified names without narrowing the
qualified table:

```marr
import Base [map filter as keep]
import Base [_]
import Base as B [map]
```

`import Base [map]` makes both `map` and `Base::map` available; `[_]` adds
every export unqualified; `as` after the module renames its qualifier, while
`as` inside the brackets renames an item.  An item rename keeps the original
spelling reachable qualified (`Base::filter`).  A module without an export list
exports only its own declarations, not the names it imported.

A declaration of the importing module takes only the unqualified spelling.  If
`Lib` exports `identify` and the file declares its own `identify`, then
`identify` is the local declaration and `Lib::identify` is still the import.
The same holds for type, effect, row and constructor names; a local `let` does
not affect a qualified name either.

## 5. Native names

`@native` is a scope marker, not a package named `native`:

```marr
import @native
import @native Numbers
import @native Numbers [sayn]
import @native Numbers [_]
```

`import @native` puts every native module in the qualified table, so
`Numbers::+`, `Output::sayn` and `Bytes::append` work without unqualified
names.  Naming a native module imports only that module; a bracketed list or
`[_]` adds unqualified names by the same rules as a source module.  A native
name keeps the module that declares it: `Numbers::sayn` is refused because
`Numbers` does not declare it.  `import @native [_]` has no shortcut.

## 6. Reserved spellings

The freeze reserves these hard:

```
pattern  demands  ensures  unwinds  <-  ${
```

They cannot be identifiers.  The first four are keywords; `<-` and `${` are
tokens with no production yet.  `|->` and `<-|` are tokens with pattern
productions.

`old`, `decreases`, `invariant`, `variant` and `modifies` are deliberately not
reserved.  If they are added later, they should be contextual or annotation
forms, so that they remain usable as ordinary names outside their positions.
