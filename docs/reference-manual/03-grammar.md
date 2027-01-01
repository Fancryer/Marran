# 3. Grammar

Status: normative for release `0.3.0`.

This chapter gives the complete concrete grammar of Mårran in `0.3.0` in one
place.  EBNF notation: `[x]` is optional, `{x}` is zero or more repetitions,
`x | y` is a choice, and quoted text is a literal token.  This chapter is the
single normative description of the concrete grammar; the lexical tokens are
in [chapter 2](02-lexical.md).

## 3.1. Program and module

```marr-ebnf
chunk ::= 'module' name [ export-list ] { import } { declaration }
```

Every file starts with a `module` header.  `module Main` marks a program;
`module Name` marks a library module.  The header has no `end`.  Imports
appear after the header and before the first declaration.  Declarations are
top-level only.

### Export list

```marr-ebnf
export-list  ::= '[' export-item { export-item } ']'
export-item  ::= export
               | [ '@' name ] name '[' export { export } ']'
export       ::= [ kind ] name [ 'as' name ]
kind         ::= 'funct' | 'val' | 'type' | 'effect' | 'row' | 'enum'
```

The list is whitespace-separated, not comma-separated.  At least one export is
required when brackets are present.  A missing kind imports or exports the
name in whichever namespace it has.  `enum` and `type` name the same
type-level namespace.

A qualified export group `M [entries]` or `@P M [entries]` re-exports the
named declarations of a module imported qualified under `M` (or as package
`P` module `M`); its entries use the same kind and alias grammar as an import
list.  The group does not add the names to the exporting module's unqualified
scope, and a qualified import is required.  Naming an enum re-exports its
constructors too.  Two exported names in one namespace clash unless one is
renamed with `as`.

### Imports

```marr-ebnf
import        ::= 'import' [ scope ] [ import-unit ]
scope         ::= '@native' | '@' name [ 'as' name ]
import-unit   ::= string '[' { import-unit } ']'
                | name [ 'as' name ] [ '[' import-names ']' ]
import-names  ::= export { export } | '_'
```

`@native` is a scope marker, not a keyword: `@native` alone puts every native
module in the qualified table, and `@native Module` names one native module.
A package marker `@p` names a package; `@p` alone introduces the package
qualifier for `p::m::d`, and `@p Module` imports a module of the package.  An
import is qualified-only unless a bracket list adds unqualified names; `[_]`
is the sole-element wildcard and cannot be mixed or kinded.  `as` after the
module aliases its qualifier; `as` inside the brackets renames an item.  A
path import `import 'lib/' [Base Util]` (the trailing slash is optional) loads
`lib/Base.marr` and `lib/Util.marr`.  A plain `import Base` loads the module
offered under the name `Base`.  The `#` selector is not part of the grammar.

## 3.2. Declarations

```marr-ebnf
declaration ::= type-def | opaque-def | enum-def | effect-def | row-def
              | foreign-effect-def | foreign-type-def | funct-def | module-val-def

type-def   ::= 'type' name [ type-params ] '=' type
opaque-def ::= 'opaque' 'type' name [ type-params ] '=' type

foreign-effect-def ::= 'foreign' string 'effect' name
                         { foreign-op [ ';' ] }
                       'end'
foreign-op ::= string 'as' name ':' op-type
foreign-type-def ::= 'foreign' string 'type' name name

enum-def  ::= 'enum' name [ type-params ] enum-case { enum-case }
enum-case ::= '|' name { '(' [ qualifier ] name [ ':' ] type ')' }
qualifier ::= 'val' | 'var' | 'imm'

effect-def ::= 'effect' name [ type-params ]
                 { effect-op [ ';' ] }
               'end'
effect-op  ::= name ':' op-type
op-type    ::= pair-type '->' [ effect-row ] type

row-def ::= 'row' name [ type-params ] '=' effect-row

funct-def ::= 'funct' name [ type-params ] [ effect-params ]
              funct-arg { funct-arg }
              ':' [ effect-row ] type '=' block
funct-arg ::= '(' ')'
            | '(' name [ ':' ] type ')'

module-val-def ::= 'module' 'val' name ':' type '=' expr
```

- An enumeration declares at least one case.  Every field is parenthesised;
  its qualifier is optional and means `val` when omitted, and the colon before
  its type is optional.
- An effect ends with `end`; operations are separated by `;` and a trailing `;`
  is allowed.  An effect with zero operations is syntactically accepted but a
  handler for it is rejected (`E0016`).
- A row alias has an `=` and an effect row.
- A function has one parenthesised group per argument; `()` is the unit
  argument.  There are no commas between argument groups.  The colon before an
  argument's type is optional.
- A module constant is `module val name : type = expr`.  The type annotation is
  mandatory, the declaration takes no type parameters, and the initializer is a
  pure expression whose type is first-order data ([chapter 7](07-declarations.md)
  §7.9).
- The return part's effect row and result type may both start with a name.
  A braced row, a backticked row variable or a row alias followed by a type is
  a row and a type; a bare name followed by `=` is the result type.  The empty
  row may be omitted.
- An opaque type declares a nominal type whose representation is visible only
  inside the defining module ([chapter 5](05-types.md) §5.2,
  [chapter 7](07-declarations.md) §7.7).
- A `foreign` effect block names one logical library and declares at least one
  operation; each operation has a mandatory C symbol string, a mandatory `as`,
  and a single tuple argument followed by one boundary result.  A `foreign`
  type declares an opaque handle type and the release operation used by
  `using`; it has no `end` and no representation ([chapter 7](07-declarations.md)
  §7.8).  Foreign declarations carry no type parameters and cannot be handled
  by an `under` handler ([chapter 8](08-effects.md) §8.2).  The built-in type
  names `CInt8`, `CInt16`, `CInt32`, `CInt64`, `CUInt8`, `CUInt16`, `CUInt32`,
  `CUInt64`, `CSize`, `CFloat` and `CDouble` are ordinary type-atom names for
  the C boundary scalars ([chapter 5](05-types.md) §5.1).

## 3.3. Types and effects

```marr-ebnf
type       ::= pair-type [ '->' [ effect-row ] type ]
pair-type  ::= type-atom [ ',' pair-type ]
type-atom  ::= type-atom-base [ '@' effect-row ]
type-atom-base ::= qualified-name [ type-apps ]
                 | '()'
                 | '[' type ']'
                 | '(' type ')'
                 | type-variable
                 | record-type
                 | forall-type
type-apps  ::= '#[' [ type-arg { ';' type-arg } [ ';' ] ] ']'

type-params   ::= '[' name { name } ']'
effect-params ::= '{' [ name { name } ] [ '|' name { name } ] '}'

effect-row ::= type-variable
             | qualified-name [ type-apps ]
             | '{' [ row-entry { ';' row-entry } [ ';' ] [ '|' type-variable ] ] '}'
row-entry  ::= effect-constructor
             | '...' effect-row
effect-constructor ::= type-variable | qualified-name [ type-apps ]

forall-type ::= ('forall' | '∀') (type-params [ effect-params ]
                                | effect-params)
                '==>' type

type-arg ::= type-arg-atom [ ',' type-arg ]
           | type-arg-atom '->' type-arg
type-arg-atom ::= qualified-name [ type-apps ]
                | '()'
                | '(' type-arg ')'
                | '[' type-arg ']'
                | type-variable
                | record-type-arg

record-type ::= '#{' record-field { ';' record-field } [ ';' ] '}'
record-field ::= [ qualifier ] name [ ':' ] type
```

- The arrow is right-associative; a comma builds a pair type.  A type
  application uses `#[...]` and separates its arguments with `;`.  A bare
  `Name[...]` is rejected; a comma inside one type argument builds a pair.
- `@` after an array, pair or record type atom attaches a pending effect row:
  ``[Int]@`R``.  Writing a pending row on another type atom is rejected.
- Type parameters are whitespace-separated.  In effect parameters, names before
  `|` are effect variables and names after `|` are row variables.
- A row is a variable, a row alias/effect application, or a braced list.  A
  braced list may end with `|` and a row variable; `...` spreads another row
  into the list.
- A `forall` requires at least one of its type or effect parameter groups.
  Bound type parameters stay bare in the body; effect and row variables are
  backticked at a use in a row.
- A `forall` is not accepted inside a type-argument atom.
- A record type needs at least one field; fields are `;`-separated with an
  optional trailing `;`; the colon before the type is optional.  An omitted
  field qualifier means `val`.

## 3.4. Expressions

### Precedence

From loosest to tightest:

| Level | Form |
|---|---|
| annotation | `e : T` |
| `resume` | `resume e` |
| `$` | `f $ e` (right-associative) |
| backtick infix | `` a `op` b `` (left-associative) |
| `with` | `e with [T] {E}` |
| application | `f x y` (left-associative) |
| access | `e@field` |
| prefix forms | `if`, `let`, `using`, `under`, `match`, literals, parentheses, names |

`$` is low-precedence application; its right operand takes an annotation first,
so `sayn $ [] : [Int]` means `sayn ([] : [Int])`.  An infix name inside
backticks may be qualified: `M::op` and `p::M::op` resolve like an ordinary
qualified name.  A record-field path is not an infix name.

```marr-ebnf
expr        ::= annot-expr
annot-expr  ::= resume-expr [ ':' annot-type ]
resume-expr ::= 'resume' resume-expr | dollar-expr
dollar-expr ::= backtick-expr [ '$' annot-expr ]
backtick-expr ::= with-expr { infix-name with-expr }
infix-name    ::= '`' qualified-name '`'
with-expr   ::= apply-expr { with-args }
apply-expr  ::= access-expr { access-expr }
access-expr ::= prefix-expr { '@' name } { with-args }
with-args   ::= 'with' ( '[' type-arg { ';' type-arg } ']' [ effect-apps ]
                       | effect-apps )
effect-apps ::= '{' [ eff-arg { ';' eff-arg } ] [ '|' effect-row { effect-row } ] '}'
eff-arg     ::= effect-constructor | '...' effect-row
```

Function application is juxtaposition and associates left.  `with` spells
type arguments with a plain `[...]`; an ordinary application's type arguments
use `#[...]` in type position.  In the table's shorthand `e with [T] {E}`, the
braced `E` is an **effect argument** (an effect constructor, or a `...row`
spread that must describe a closed row), not a row variable; row arguments
follow the optional `|` inside the same braces, and the braces may be omitted
when only type arguments are supplied.  A bare row variable or an open row is
rejected in an effect argument.

### Prefix forms and clauses

```marr-ebnf
if-expr    ::= 'if' expr 'then' expr 'else' expr
let-expr   ::= 'let' 'rec' lambda-param '=' expr 'in' expr
             | 'let' let-pattern '=' expr 'in' expr
using-expr ::= 'using' name '=' expr 'in' expr
match-expr ::= 'match' block 'to' match-clause { match-clause }
under-expr ::= 'under' effect-constructor 'to' block 'handle'
               ( handler-clause { handler-clause } [ '|' 'then' name '=>' block ]
               | '|' 'then' name '=>' block )

handler-clause ::= '|' qualified-name { name } '=>' block

match-clause ::= '|' pattern-no-as { pattern-no-as } [ 'as' name ] [ 'if' expr ] '=>' block
```

`using name = acquire in body` binds `name` to the foreign handle produced by
`acquire` for the evaluation of `body` and releases it on every exit through
the handle type's `close` operation ([chapter 6](06-expressions.md) §6.7).
`if` always has `else`.  `let` binds a `let` pattern.  `match` takes a block as
its subject and one or more clauses.  In a match clause, patterns before `as`
are alternatives of one clause: `| 1 2 3 as n => ...` matches any of the three
and binds the matched value to `n`; a guard follows the alias.  There is no
`else`; an unguarded wildcard clause is the explicit catch-all.

`under` handles one effect.  If a handler has operation clauses but no `then`,
the identity continuation is supplied.  `resume` is only meaningful inside a
handler clause.

### Literals and aggregates

```marr-ebnf
array  ::= '[' [ array-item { ',' array-item } [ ',' ] ] ']'
        | '[' expr ',' expr ';' expr ']'
        | '[' expr '|' comp-generator { '|' comp-generator } ']'
array-item ::= [ '...' ] expr
comp-generator ::= let-pattern 'in' expr [ 'if' expr ]
record ::= '#{' [ expr '|' ] record-field-def { ';' record-field-def } [ ';' ] '}'
record-field-def ::= [ qualifier ] lambda-param '=' expr
                   | [ qualifier ] name
lambda ::= '{' [ type-params ] [ effect-params ] [ lambda-head ] block '}'
lambda-head ::= lambda-params [ ':' type ] '='
lambda-params ::= { lambda-param }+
                | '(' typed-param { ';' typed-param } ')'
lambda-param ::= name | '()' | '(' typed-param ')'
typed-param ::= name [ [ ':' ] type ]

parenthesised ::= '(' exp ')'
                | '(' exp ',' exp { ',' exp } [ ',' ] ')'
                | '(' block ')'
```

Arrays are comma-separated and may be empty or have a trailing comma.  A block
expression used as an array element is written in parentheses:
`[(val x = 1; x + 1), 2]`.

An array entry may be a spread `... expr`; the expression is a full expression
up to the next comma or `]`, so `[... f x]` spreads `f x`.  Spread is shallow
and allowed only in array literals, not in patterns, records, comprehensions or
range literals.

A range literal `[start, step; bound]` has a semicolon before the inclusive
bound.  Its three operands must all be `Int` or all `Float`; it is sugar for
`Arrays::range start step bound` or `Arrays::range. start step bound` and
carries `Error`.

A comprehension `[ expr | pattern1 in source1 [if guard1] | ... ]` has one or
more generators separated by `|`; each generator has an optional `if guard`
attached to it.  The pattern is a `let` pattern and each `source` must be an
array; a guard sees its own pattern and all earlier patterns, and later
sources may refer to earlier patterns.  There is no reverse modifier.  A range
or comprehension cannot be an array pattern.

A record literal starts with `#{`.  The optional part before `|` is the base
record; every field is a `val`, `var` or `imm` binding, separated by `;` with
an optional trailing `;`.  An omitted field qualifier means `val`, including
in an update.  The second field form `#{name}` is shorthand for `name = name`;
it is allowed only in a literal (not in an update), takes no type annotation,
and names only a plain unqualified variable.

A lambda starts with `{`.  A head may be absent, in which case the braces hold
a block and the lambda takes no arguments.  A head is one or more parameters,
an optional result type, and `=`.  The parenthesised parameter form separates
typed parameters with `;`; the unparenthesised form is whitespace-separated.

Parentheses group an expression, build a tuple, or hold a block.  The tuple
form is recognised when a comma follows the first expression.

## 3.5. Patterns

```marr-ebnf
pattern       ::= pattern-no-as [ 'as' name ]
pattern-no-as ::= pattern-tuple
pattern-tuple ::= pattern-starts [ ',' pattern-no-as ]
pattern-starts ::= pattern-suffix
                    [ '|->' pattern-starts
                    | { '<-|' pattern-suffix } ]
pattern-suffix ::= pattern-atom [ ':' annot-type ]
pattern-atom  ::= integer | float | string | '()' | boolean
                | 'val' path
                | array-pattern
                | match-record-pattern
                | '#' qualified-name { pattern-no-as }
                | '_'
                | '(' pattern ')'
                | name
path          ::= qualified-name { '@' name }
array-pattern ::= '[' { pattern } [ ';' pattern ] ']'
match-record-pattern ::= '#{' match-record-field { ';' match-record-field } [ ';' [ '...' ] ] '}'
match-record-field   ::= name [ '=' pattern ]
```

`|->` is right-associative and `<-|` is left-associative.  A comma is looser
than either arrow, so `a, b <-| c` is a pair whose second component ends with
`c`.  A `<-|` chain cannot be followed by `|->` at the same level, while the
right operand of `|->` may itself be a `<-|` chain.

A tuple pattern is `a, b` or `(a, b)`.  `#` introduces a constructor pattern;
its arguments stop before `as`, because `as` belongs to the clause or to the
whole pattern.  `val` compares against an existing value.  `_` matches
anything and binds nothing.

Array patterns:

```marr
[]
[a b]       //| exactly two elements
[a; rest]   //| head and tail
[a b; rest] //| at least two elements, then the tail
```

The semicolon separates the fixed head from the tail pattern.

A record pattern in `match` writes fields without `val`, `var`, `imm` or a
type annotation.  A field is `name` or `name = pattern`; a pattern after `=`
may be any match pattern.  Without `...` the pattern is exact and requires
exactly the named fields; a trailing `...` after `;` makes it partial and
ignores unnamed fields.  `...` may appear only last, and `#{...}` with no named
field is a syntax error.  Record patterns in `let` keep the separate form in
§3.6.

`as` binds the whole matched value: `| #Some x as whole => whole`.  In a match
clause, an alias after all alternatives belongs to the clause:
`| 1 2 3 as n => n`.

## 3.6. Blocks and bindings

```marr-ebnf
block      ::= { block-stat ';' } expr
block-stat ::= bind-def | assignment | expr

bind-def ::= qualifier [ 'rec' ] lambda-param '=' expr
qualifier ::= 'val' | 'var' | 'imm'
lambda-param ::= name [ [ ':' ] type ]

assignment ::= name { '@' name } ':=' expr

let-pattern ::= let-atom { ',' let-atom }
let-atom    ::= let-atom-base | lambda-param
let-atom-base ::= '()'
                | '_'
                | '(' let-pattern ')'
                | record-let-pattern
record-let-pattern ::= '#{' let-record-field { ';' let-record-field } [ ';' ] '}'
let-record-field ::= [ qualifier ] lambda-param [ '=' let-atom ]
```

A block has zero or more statements, each followed by `;`, then one final
expression without a trailing `;`.  The final expression is the value of the
block.

`val`, `var` and `imm` are required qualifiers in a block binding.  A type
annotation is optional and its colon is optional.  In a record-pattern field
the qualifier is optional and means `val` when omitted.  `rec` stands
immediately before the bound name and is accepted only with `val`; `var rec`
and `imm rec`
are rejected, and a record field does not take `rec`.  Assignment targets a
plain name and an optional field path; the left side is not an arbitrary
expression and is not qualified.

A `let` pattern is a strict subset of a match pattern: names, `_`, `()`,
parentheses, comma pairs and record patterns.  It does not accept literals,
constructor patterns or `val` patterns in `0.3.0`.  `rec` is accepted only
before a single name (`let rec x = e in b`), not before a destructuring or
record pattern.  The `let` record pattern keeps its field qualifiers and
optional type annotations; the `match` record pattern is the field-pattern
form in §3.5.

## 3.7. Accepted surface rules

The following behaviours are part of the normative grammar, not implementation
accidents:

1. The colon before a parameter or field type is optional in function
   arguments, enum fields, bindings and record fields.
2. `as` serves export/import renaming, module and package aliases, and
   pattern aliasing.
3. `@` serves property access, assignment paths, pending rows and the
   `@native` and `@package` import markers.
4. `under` with operation clauses but no `then` inserts the identity handler.
5. `effect` allows zero operations syntactically, but handling such an effect is
   rejected by the checker with `E0016`.
6. `pattern`, `demands`, `ensures`, `unwinds`, `${` and `<-` are hard-reserved
   and produce no program in `0.3.0`; `foreign`, `opaque` and `using` are
   keywords with the productions above.
7. `//` is not a comment; only `//|` is.
8. Type parameters are whitespace-separated; type arguments are
   semicolon-separated.
9. A `forall` is not accepted inside a type-argument atom.

## 3.8. Example

The following complete program uses the module header, an export list, an
enumeration, a function and a `match`.  Its expected output is checked in CI
from `app/marr/reference/03-grammar.out`.

```marr
module Main [funct main]
import @native Output [sayn]

//| A module header, an enumeration, a function and a match.
enum Answer | Yes | No

funct choose (b Boolean) : Answer = if b then Yes else No

funct main () : {Output} () = match choose true to | #Yes => sayn 'yes' | #No => sayn 'no'
```
