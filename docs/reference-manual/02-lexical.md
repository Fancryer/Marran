# 2. Lexical structure

Status: normative for release `0.3.0`.

A source file is a sequence of Unicode characters encoded as UTF-8 and decoded
before lexing.  The lexer produces tokens and discards whitespace and comments.
Newlines are whitespace; line breaks are not statement separators.  The
canonical layout used by `marran fmt` uses LF line endings and no byte-order
mark.

## 2.1. Comments and whitespace

```marr-ebnf
line-comment  ::= '//|' { any character except newline }
block-comment ::= '/|' { any character } '|\'
```

Comments are whitespace and may appear between any two tokens.  A plain `//`
is not a comment; `//|` is the only line-comment spelling.  A block comment
starts with `/|` and ends with `|\`.

## 2.2. Names

A name is a non-empty token whose characters come from one of two classes:

- an **ordinary name** starts with a Unicode letter, a decimal digit or `_`,
  and continues with letters, digits, `_` and operator characters;
- an **operator name** starts with one of

```text
+ / % | & ^ ~ < = > . * ! ? -
```

  and consists only of those operator characters.

A lone `|` is the pipe token, not a name.  A keyword is not a name.  A
qualified reference has one or two qualifier segments:

```marr-ebnf
qualified-name ::= name { '::' name }
```

The parser reads any chain of `::` segments.  The resolver accepts two
segments (`M::map`) or three (`p::M::map`, where `p` is an imported package)
and rejects a longer chain.  Only uses are qualified: a declaration,
parameter, field and type parameter is a plain name.

A backtick has two purposes:

```marr-ebnf
type-variable ::= '`' name
infix-name    ::= '`' name '`'
```

A type variable names a type, effect or row variable in scope, depending on
its position in the signature.  A backticked name in an expression position is
an infix use of a two-argument function: `` a `plus` b `` means `plus a b`.

## 2.3. Keywords and reserved tokens

The following words are keywords and cannot be used as names:

```text
as        demands   effect    else      end       enum
ensures   false     forall    foreign   funct     handle
if        imm       import    in        let       match
module    opaque    pattern   rec       resume    row
then      to        true      type      under     unwinds
using     val       var       with
```

The Unicode spellings are aliases:

| Spelling | Keyword |
|---|---|
| `⊥` | `false` |
| `⊤` | `true` |
| `∀` | `forall` |
| `∈` | `in` |

The following tokens are reserved and have no grammar production in
`0.3.0`:

| Token | Status in `0.3.0` |
|---|---|
| `<-` | reserved token, no production |
| `${` | reserved token, no production |
| `pattern` | reserved keyword, no production |
| `demands` | reserved keyword, no production |
| `ensures` | reserved keyword, no production |
| `unwinds` | reserved keyword, no production |

The two split arrows are implemented pattern syntax, not reserved-only tokens:
`|->` starts a prefix pattern and `<-|` ends a suffix pattern (§6.5).

`${` is one token: `$` followed by a lambda literal without whitespace is
`${`, so write `$ { ... }` with a space when that is meant.  `old`, `decreases`,
`invariant`, `variant`, `modifies` and the split arrows are written as named
above; any name not listed as a keyword or reserved token is an ordinary name.

## 2.4. Literals

```marr-ebnf
integer     ::= [ sign ] ( decimal | hexadecimal )
decimal     ::= digit { digit | '_' }
hexadecimal ::= '0' ('x' | 'X') hex-digit { hex-digit | '_' }

float       ::= [ sign ] ( decimal '.' decimal [ exponent ]
                        | decimal exponent
                        | '0' ('x' | 'X') hex-float 'p' [ sign ] decimal
                        )
exponent    ::= ('e' | 'E') [ sign ] decimal
sign        ::= '-'

string      ::= "'" { string-char } "'"
string-char ::= '\n' | '\t' | '\r' | '\\' | "\'"
              | any character except "'"
```

- An integer literal has arbitrary precision.  Underscore separators do not
  change the value.  A leading `-` attached to the digits is part of the
  literal: `-1`, `-3.5` and `-0x10` are signed literals.  No space may follow
  the sign; `- 1` is the ordinary operator `-` applied to `1`.
- A float is an exact decimal value.  A decimal exponent needs no decimal
  point: `1e3`, `1.0e3` and `1E-3` are floats.  Hexadecimal float literals use
  `p` or `P` before a binary exponent.  `NaN`, `Infinity` and `-Infinity` are
  values produced by float operations, not literals.
- A string uses single quotes.  The escapes are `\n`, `\t`, `\r`, `\\` and
  `\'`.  A backslash before any other character stays two characters.
- There are no character literals; `'a'` is a one-character string.  Character
  literals are not planned.
- Booleans are `true` and `false`, with `⊤` and `⊥` as aliases.
- `()` is the unit value and the unit type.  `_` is the wildcard pattern, not a
  name or a value.

## 2.5. Punctuation and fixed tokens

The fixed tokens are:

```text
( ) [ ] { } #{ #[ # ${ @
: :: := = -> <- |-> <-| => ==> ...
, ; _
$ . + - * / % | & ^ ~ < > = ! ?
```

Many of these characters also occur in names; the lexer resolves the longest
fixed spelling first.  In particular:

- `==` and `===` are ordinary names (two-argument functions); they are not
  comparison operators split into `=` tokens.
- `==>` is the `forall` arrow, distinct from `=>` and `==`.
- `|->` and `<-|` are single tokens; `<-` is reserved and has no production.
- `#[` and `#{` are single tokens, distinct from `#` followed by a bracket or
  brace.  `#Name` is a constructor pattern.
- `...` is a single token used to spread an effect row.

## 2.6. Standard spelling conventions

The following are conventions of the standard library, not lexical rules:
modules, types, effects, rows and constructors use `PascalCase`; functions and
values use lower case (with `snake_case` for phrases); type parameters are
ordinary names, usually short; operators are symbolic.  A type parameter is
written plain in its binder and at a use covered by that binder; an unbound
type variable at a use is backticked.  Effect and row variables are plain in a
binder such as `{E | R}` and backticked in a row use, because a bare name in a
row is an effect constructor or a row alias.
