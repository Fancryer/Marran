# `marran fmt`: the canonical layout of `0.2.9.3`

Status: **design in progress**, 2026-12-14.  D1–D29 are the maintainer's
decisions, taken while the release was open; §9 records the four points that
were derived first and confirmed afterwards.  No syntax, no static semantics and
no evaluated value changes: `fmt` rewrites whitespace, and only whitespace.

## 1. Scope

`marran fmt` renders a Mårran source in the house layout.  It is a formatter,
not a refactoring tool:

- It never changes a token.  `0x20` stays `0x20`, `1_000` stays `1_000`,
  `'\t'` stays four characters of escape, a name keeps its spelling.  A
  literal is copied from the source by the span of the token, not printed from
  the value the parser stored.
- It never moves, merges or deletes a comment.
- It never adds or removes a blank line.
- It never reorders anything.  A file that parses is a file `fmt` can render;
  the only files it refuses are the files `check` refuses.

The canonical form is idempotent (`fmt . fmt = fmt`) and parses to the same
AST as its input (`dump parse` before and after are equal).  Those two
properties are the definition of "correct", and the test suite checks both on
every example program in the repository.

## 2. Why the formatter works on the source, not on the AST

Two facts force the design:

- **The AST has no comments.**  `Lexer.sc` skips `//|` and `/| … |\`, so a
  printer over `TopLevelStat` would silently delete every comment in the
  file.  `dump lex` on a file with a comment shows no comment token.
- **The AST has no spelling.**  `NLiteral` holds the parsed value: `0x20` is
  `32`, `'\t'` is a tab character, `1_000` is `1000`.  A printer over the AST
  would rewrite `encoding.marr`'s `0x80`, `0xC2` and `0xE0` into decimals and
  turn every escape into an invisible character.

So `fmt` reads the source twice: the parser supplies the structure (which
tokens form a group, where a construct begins and ends), and the lexer
supplies the text of every token and of every comment.  The renderer walks the
tree and emits each leaf as the exact slice of the original source.  A
comment, which the parser skipped, is re-attached at the gap between the
tokens that surround it.

The lexer gains one additive export — the comment spans with their text — and
`tokens`, the function the compiler uses, keeps dropping them.  Nothing about
`check`, `run`, `dump` or the LSP changes.

## 3. The layout model

### 3.1 Width

The canonical width is **90 columns** (D1).  It is measured in characters of
the rendered line, including a trailing `;`, `,` or `)` that belongs to that
line.  The 95th percentile of the current tree is 76 and 27 lines exceed 90,
so the number is close to how the code is written already.

### 3.2 Where a break comes from

A line break in the output comes from one of two places, and which one applies
depends on the construct.

- **Declarations and delimited groups are re-flowed.**  A `type`, an `enum`, a
  `row`, a record, a type application, a type parameter list, an effect row and
  a tuple are rendered in the form the renderer picks — one line when the
  one-line form fits, the broken form when it does not — no matter how the
  author wrote them (D3).  "Fits" means: the one-line form, together with the
  delimiter that ends the line (`;`, `,`, `)`, `]`, `}`), ends at column 90 or
  before.
- **Expressions keep the breaks their author wrote.**  A `match`, a block, a
  `$` chain, an application, an arm: a break in the source is a break in the
  output, and a line the author kept whole is broken only when it no longer
  fits (D26).  `fmt` re-indents those lines and breaks them further; it never
  joins a line the author split.  The constructs whose shape is fixed are the
  exception: `if`/`else` (D12), `match`/`handle` arms (D13) and `let … in`
  (D30) put their keywords where the rule says, so a break the author wrote
  before a keyword is not preserved.

`module` and `import` lists are the one exception on the declaration side: they
keep the author's grouping of names and only break further when a line no
longer fits (D15).

So `fmt` is canonical about indentation, spacing, delimiters, the width, the
two `funct` shapes and the declarations that collapse — and it is not canonical
about where the author chose to break an expression.  Two files with the same
abstract syntax may break their arms differently and both be canonical; they
may not differ in indentation, in the placement of `;`, `]`, `}` or `)`, in a
line longer than 90, or in the shape of a signature.

### 3.3 Base

**Base** is the column of the first token of the line on which the construct
begins (D4).  A leading `:` is not part of the construct: on a chopped
signature's type line the base is the column of the first token after `:`.

In the first declaration below the base is 0, the column of `type`; in the
second it is 4, the column of `Either`, because a leading `:` is not part of
the construct.

```marr
type Request = #{
  val method String;
  val path String
}
```

```marr
funct combine (a A) (b B)
  : Either#[
      String;
      (Report, [String])
    ]
```

Base is what every rule below is relative to; it is not the column of the
bracket, and it is not the column of the operator.

### 3.4 Two kinds of indentation

Only one family of constructs aligns to a column, and it is the parenthesised
one:

- **A block** `( … ; … )` puts its content one column past the `(`, aligns
  every further statement with the first, and closes with `)` on its own line
  at the column of `(` (D5).
- **A grouping** `( e )` of a single expression keeps `)` on the last line of
  `e`, and the continuation lines of `e` sit at the indent of the line that
  carries the `(` plus two — the shape every handler in the corpus already has.
- **Everything else** is expressed as "base + 2", "base + 4" or "the column of
  the keyword", never as an alignment to the end of the preceding token.

## 4. Decisions

| # | Decision |
|---|---|
| D1 | The canonical width is 90 columns, counted with the delimiter that ends the line. |
| D2 | An atomic unit — a name, a literal, `#Name`, `r@field`, a keyword — is never split. A line that cannot fit one exceeds the width. |
| D3 | A declaration and a delimited group are rendered on one line when the one-line form fits; otherwise the rule for the construct applies. Expressions are not re-flowed: they keep the breaks their author wrote. |
| D4 | Base is the column of the first token of the line where the construct begins; a leading `:` does not count. |
| D5 | A block `( … ; … )` puts its content at `open+1`, aligns the following statements with the first, and closes with `)` on its own line at the column of `(`. A grouping `( e )` of one expression keeps `)` attached to the last line of `e`, and the continuation of `e` sits at the indent of the line that carries the `(` plus two. |
| D6 | A bracketed group (`[…]`, `#{…}`, `#[…]`, `{…}`, `{|…}`) opens at the end of the line, puts one element per line at `base+2`, ends every element line but the last with `;` or `,`, and closes at `base`. |
| D7 | Operators (`$`, a backtick operator, `->`, `==>`) break **before** the operator; the operator's line is at `base+2`, and an operand that does not fit after it goes to `base+4`. |
| D8 | Application breaks before an argument; the argument's line is at `base+2`. |
| D9 | The body of a construct — a `funct` body, a `then` branch, an `else` branch, an arm's body — is at `base+2` relative to the line that introduces it. |
| D10 | `funct` has two shapes. If `funct … : T =` fits on one line, the body starts at `base+2`. If it does not, the signature chops: the groups `[T…]`, `{E… \| R…}` and `(a T)…` leave the name's line together, each `(a T)` on its own line at `base+2`, `:` takes its own line at `base+2`, `=` takes its own line at `base+2`, and the body follows `=` on that line when it fits or starts at `base+4`. |
| D11 | A return type that does not fit after `:` chops the signature first (D10); the type itself then chops by D6/D7 from the base after `:`. |
| D12 | `if`: `if c then` ends the line, the branch is at `base+2`, `else` is at `base`, `else if` stays on one line, the final `else` branch is at `base+2`. |
| D13 | `match` and `handle`: `to` and `handle` end their line; arms are at the base of the construct; a `match` inside an arm has its arms at the arm's column +2. |
| D14 | Records have one shape everywhere: `#{` at the end of the line, one field per line at `base+2`, `;` at the end of every line but the last, `}` at `base`. A record that fits is `#{val f = e; val g = e}`, with no space inside the braces. |
| D15 | `module` and `import` lists: one line when the declaration fits; otherwise one name per line at `base+2` and `]` on its own line at `base`. |
| D16 | `type` and `enum` declarations collapse to one line when they fit. |
| D17 | Comments are copied byte for byte, always stand on their own line, and take the indentation of the line that follows them. A comment that already trails code stays where it was appended. |
| D18 | Blank lines are preserved exactly; none is added or removed. |
| D19 | Literals are copied byte for byte: `0x20`, `1_000`, `'\t'`, `'\\'`. |
| D20 | `marran fmt FILE…` rewrites files in place and prints nothing on success. A directory is searched for `*.marr`, skipping dot-directories. `-` reads standard input and writes standard output. |
| D21 | `--check` prints the names of the files that are not canonical and nothing else; it exits 1 when it printed at least one name. |
| D22 | A file that does not parse is reported like `check` reports it, nothing is written, and the exit code is 3. The parse of every named file happens before the first write, so a failure never leaves a half-formatted tree. |
| D23 | Invariants: `fmt` is idempotent, and the output parses to the same AST as the input. Both are tested on every example program. |
| D24 | `fmt` never changes a program: the tokens and their order are those of the input, including the spelling of every literal. |
| D25 | CI runs `marran fmt --check` from the same commit that lands `fmt`; the tree is brought to the canonical form in that commit. |
| D26 | An expression keeps the author's breaks: a break in the source is a break in the output, and a break is added only where the line would exceed the width. The shapes of D12, D13 and D30 are fixed and override this. |
| D27 | A declaration's parameter list is separated from its name by one space: `funct find [A]`, `type Map [K V]`, `enum Maybe [T]`, `effect Loop [T]`, `row Console [T]`. |
| D28 | The output has no trailing whitespace and no final newline: a line ends where its last character ends, and the file ends with the last line's last character. Blank lines between lines are preserved exactly. |
| D29 | A clause head that does not fit wraps its patterns with the continuation aligned at the column of the first pattern; the guard and `=>` end the last head line, a guard that no longer fits starting a new line at that same column. A handler clause's head wraps the same way. |
| D30 | `let p = e in` ends the line and its body follows at the base of the `let`, not at `base+2`. |
| D31 | A record with a row tail opens as `#{tail \|`, puts its fields at `base+2` and closes at `base`. |

## 5. Rules, construct by construct

### 5.1 The module header

One line when it fits:

```marr
module Json [Json parse_json show_json]
```

Otherwise names at `base+2`, one per line, `]` at `base`:

```marr
module Json [
  Json
  parse_json show_json
  field index
  as_object as_array as_string as_float as_int as_boolean
]
```

The names keep the author's grouping: `fmt` breaks before a name that does not
fit, it does not reflow the list into equal lines.  A line inside the list may
therefore be shorter than the width.

### 5.2 Imports

One line when the declaration fits:

```marr
import @native Arrays [alen empty head tail]
```

Otherwise `[` ends the line, names at `base+2`, `]` at `base`:

```marr
import @native Arrays [
  alen empty head tail
  map filter any all
  foldl foldr concat zip
]
```

`import @native` with no list keeps its one form.

### 5.3 Type declarations

A record type that fits is one line:

```marr
type Spec = #{val flags [String]; val options [String]}
```

Otherwise D14 and D6:

```marr
type Request = #{
  val method String;
  val path String;
  val headers [(String, String)];
  val body Bytes
}
```

A type with parameters keeps `[K V]` beside the name while it fits; the
`= #{` follows on the same line.

```marr
type Map [K V] = #{val cmp K -> K -> Ordering; val m [K, V]}
```

### 5.4 Enum declarations

One line when every variant fits:

```marr
enum List [T] | Nil | Cons (val x T) (val l List#[T])
```

A parameter list is separated from the declaration's name by one space (D27):
`enum List [T]`, `effect Loop [T]`, `row Console [T]`, `funct find [A]`.

Otherwise one variant per line, `|` at `base`:

```marr
enum Json
| JNull
| JBool (val value Boolean)
| JNumber (val value Float)
| JString (val value String)
| JArray (val value [Json])
| JObject (val value [(String, Json)])
```

A variant whose payload does not fit is chopped by §9.2.

### 5.5 Effect and row declarations

```marr
effect Math
  add : Int -> Int -> Int;
  scale : Int -> Int -> Int
end
```

Operations are one per line at `base+2`, `end` at `base`.  An operation's type
follows §5.12; a type that does not fit chops from the base after `:`.

A row alias follows the bracket rule:

```marr
row Main = {... Mutation; ... Io | `R}
```

and, when it does not fit:

```marr
row Main = {
  ... Mutation;
  ... Io
  | `R
}
```

### 5.6 Functions

One line when the whole declaration fits:

```marr
funct cons [A] (x A) (l List#[A]) : List#[A] = Cons x l
```

When only the body does not fit, the signature stays on one line and the body
goes at `base+2`:

```marr
funct is_empty [A] (l List#[A]) : Boolean =
  match l to
  | #Nil => true
  | _ => false
```

When the signature itself does not fit, it is chopped as far as necessary:
the parameters stay beside the name while they fit, `:` and `=` follow on
their own lines, and the body sits two columns past the line that carries
`=`.

```marr
funct chunks_go [A] (size Int) (l List#[A]) (acc List#[List#[A]])
  : List#[List#[A]]
  =
    match l to
    | #Nil => reverse acc
    | _ =>
      val chunk = take size l;
      chunks_go size (drop size l) (Cons chunk acc)
```

The three groups of a signature — the type parameters, the effect parameters
and the parameters — leave the name's line together as soon as one of them has
to, so a signature never mixes the two shapes:

```marr
funct collect
  [A B C]
  {E | R}
  (p A -> `R B)
  (q B -> `R C)
  (l [A])
  : `R [C]
  = map {a = q (p a)} l
```

A short body follows `=` on its own line once the signature was chopped:

```marr
funct chunks_go [A] (l List#[A]) (acc List#[A])
  : List#[A]
  = reverse acc
```

A body that does not fit there starts two columns further.

### 5.7 Blocks

A block written on one line stays one line, with `;` between statements and
none after the last one (the parser rejects a trailing `;`):

```marr
funct next () : Main () = (x := + x 1; x)
```

A block written across lines keeps its breaks; its statements align one column
past the `(`, and the `)` closes on its own line at the column of the `(`.
When the first statement does not fit after `(`, it starts on the next line at
that same column:

```marr
funct decode_go (i Int) (bs Bytes) : Either#[String; String] =
  (val b = byte_at bs i;
   if b `<` 0x80 then decode_go (i `+` 1) bs
   else bad i
  )
```

A statement sequence in a body is the same rule without the parentheses: one
statement per line at `base+2`, `;` at the end of every line but the last.

```marr
funct main () : Main () =
  var x = 0;
  sayn $ loop {< x 10} 0
```

### 5.8 `if` / `then` / `else`

An `if` has exactly two shapes.  The whole `if` on one line when it fits:

```marr
funct take [A] (n Int) (l List#[A]) : List#[A] =
  if n `<` 1 then Nil else l
```

Otherwise the D12 shape, whichever way the author wrote it:

```marr
    if starts_with '--' token then
      parse_long spec token rest flags options positional
    else if starts_with '-' token then
      Left $ 'unknown option `' `++` token `++` '`'
    else
      go spec rest flags options (array_concat [positional, [token]])
```

`else if` is one line: the `else` and the `if` are never separated.

### 5.9 `match` and `handle`

A `match` written on one line stays one line when it fits:

```marr
funct head [A] (l List#[A]) : Maybe#[A] =
  match l to | #Nil => None | #Cons x _ => Some x
```

One written across lines has one arm per line at the base (D13):

```marr
  match l to
  | #Nil => Nil
  | #Cons x xs => Cons x $ map f xs
```

An arm whose body does not fit puts the body at the arm's column +2:

```marr
        | #Some q4 =>
          Right
            $ three_bytes
              ((q1 `*` 4) `+` (quot q2 16))
```

A head that does not fit wraps its patterns at the column of the first one
(D29); the guard and `=>` end the last head line:

```marr
    | #Some (left, right) (Cons x rest)
      if ieq left (slen rest) =>
      Left 'the sizes do not match'
```

A `match` or `handle` inside an arm opens its own arms at the arm's column +2:

```marr
    | #Some q2 => match b64_value url c3 to
      | #None => b64_invalid (i `+` 2)
      | #Some q3 => match b64_value url c4 to
        | #None => b64_invalid (i `+` 3)
```

`handle` stands on its own line, and its arms are at the column of `handle`;
the `| then` arm is an arm like the others:

```marr
  under Doubt to twice ()
  handle
  | ask x => resume x
  | then s => s
```

A subject that does not fit after `to` starts on the next line at `base+2`.

### 5.10 Records

D14, one shape for a type and a literal:

```marr
val request = #{
  val method = 'GET';
  val path = '/';
  val headers = []
}
```

```marr
type Request = #{
  val method String;
  val path String
}
```

One line when it fits, no space inside the braces:

```marr
val flags = #{val name = 'x'; val count = 1}
```

A record with a row tail keeps the tail on the opening line (D31):

```marr
val wider = #{p |
  val x = + p@x 1;
  val y = - p@y 1
}
```

A `val`, `var` or `imm` binding, and an assignment, follow the body rule: the
`=` or `:=` ends the line and the value starts at `base+2`.

```marr
  val portPart =
    if url@port `==` 80 then '' else ':' `++` show url@port;
  url@retries := 0
```

A lambda keeps its head on the `{` line, puts its body at `base+2` and closes
with `}` on the last line of the body, not on a line of its own:

```marr
  val go : Int -> [A] -> Maybe#[Int] = {(i Int) (xs [A]) =
    match xs to
    | [] => None
    | [x; rest] => if p x then Some i else go (i `+` 1) rest};
```

### 5.11 Application and operators

An application breaks before an argument it cannot keep on the line; the
argument's line is at `base+2` (D8).  A break the author wrote is kept, even
where the line would fit without it:

```marr
    decode_go (i `+` 2) bs n
      (Cons (char_of (((b `rem` 32) `*` 64) `+` (b2 `rem` 64))) acc)
```

An operator breaks before itself (D7), and an operand that does not fit after
it goes one step further:

```marr
          Right
            $ three_bytes
              ((q1 `*` 4) `+` (quot q2 16))
              (((q2 `rem` 16) `*` 16) `+` (quot q3 4))
```

A chain of backtick operators is the same:

```marr
    'x = ' `++` sub pos (sp@start `-` pos) s
    `++` repl
    `++` 'y'
```

### 5.12 Types

A type that fits is one line, including its row:

```marr
type Handler = Request -> {Error; Output} Response
```

A function type breaks **before** `->` (D7):

```marr
type Handler = Request
  -> {Error} Response
  -> {Error} (Report, [String])
```

A type inside a parameter chops only when it must, from the parameter's base:

```marr
funct apply [A B]
  (f A
    -> {Error} B)
  (x A)
  : {Error} B
```

A type application follows the bracket rule:

```marr
funct combine (a A) (b B) (c C)
  : Either#[
      String;
      (Report, [String], [String], [(Int, Int)])
    ]
  =
```

A tuple follows the parenthesis rule (D5) — content at `(`+1, `)` at the
column of `(`:

```marr
funct report (rows [Report])
  : (Report,
     [String],
     [String]
    ) =
```

An effect row follows the bracket rule, and its tail `| `R` goes on the
last name's line when it fits there, otherwise on its own line at `base+2`:

```marr
funct serve (lim Limits)
  : {Input; Output; Error | `R} ()
```

```marr
funct serve (lim Limits)
  : {
      Input;
      Output;
      Error;
      Net | `R
    } ()
```

```marr
funct serve (lim Limits)
  : {
      Input;
      Output;
      Error;
      Net
      | `R
    } ()
```

`T@R` is never split between the type and `@`: the type stays where it began
and the row after `@` follows the row rule from `base+2`.

### 5.13 Comments and blank lines

Comments are copied byte for byte, on their own line, indented like the line
that follows them (D17):

```marr
//| A tail-recursive count: a list of a hundred thousand lines must not cost
//| a stack.
funct length [A] (l List#[A]) : Int = length_go l 0
```

A block comment keeps its interior exactly as written and moves as a whole:

```marr
/| The parser does not read the configuration.
   It only reads the strings. |\
```

A comment that trails code stays where it is appended:

```marr
var x = 0; //| why
```

Blank lines are preserved exactly (D18).  Two blank lines before a comment
that starts a section stay two blank lines:

```marr
  sayn $ count 3


//| Public operations
```

### 5.14 Literals

Copied from the source by span (D19):

```marr
if code c `<` 0x20 then Left $ csv_err line col 'a control character'
```

`0x20` stays hexadecimal, `1_000` keeps its separator, `'\t'` keeps its
escape, and a string never loses a backslash.

## 6. The command

```text
marran fmt FILE…            rewrite in place
marran fmt -                read stdin, write stdout
marran fmt --check FILE…    print the files that are not canonical
```

- `FILE` may be a directory: it is searched for `*.marr`, dot-directories and
  `.marran/` are skipped, and the order is the sorted path order, so two runs
  are the same run.
- Every file is parsed before the first byte is written (D22).  A file that
  does not parse is reported in the `check` format and the exit code is 3;
  nothing is written at all.
- `--check` prints one path per line to standard output and exits 1 when it
  printed at least one (D21).  It writes nothing and touches no mtime.
- The guide's `.marr` examples under `app/marr/guide/` are sources like any
  other: `fmt` rewrites them so that the documentation shows the canonical
  layout, and leaves the `.out` files alone, because they hold what a program
  printed and not what it looked like.
- `--check` and a rewrite can be combined on one command line only for
  separate paths; naming the same file twice is an error.
- The written file has no trailing whitespace, no trailing blank line and no
  final newline (D28); blank lines between lines are preserved exactly.  On
  the current tree that is 67 files losing their final newline, one file losing
  a trailing blank line, and one line losing its trailing spaces.

The command has no configuration file.  There is one canonical form, and the
width is not a knob: a per-project style would make the CI gate meaningless.

## 7. Invariants and tests

- **Idempotence**: `fmt (fmt s) = fmt s` for every example program.
- **Parse equality**: `dump parse s = dump parse (fmt s)` for every example
  program and for every file under `app/`.
- **Token equality**: the sequence of tokens, with the source text of each, is
  unchanged.  This is what proves D24.
- **Fixed point on the tree**: after D25's commit, `fmt` over `app/` changes
  nothing; a change in that check means a rule and the code disagree.
- **Unit tests** for each rule of §5: the one-line form, the expanded form,
  the boundary (a line of exactly 90 columns stays one line), comments
  attached to declarations, blank lines kept, a trailing comment kept, a
  literal kept, a yanked `--check` exit code, a parse error writing nothing.
- **Property test**: for a generated expression, `fmt` is idempotent and
  preserves the token sequence.

## 8. What the current tree will look like

The numbers below are why this release is a large diff and why D25 lands the
gate together with the code.

| Change | Count |
|---|---|
| Lines longer than 90 columns that gain a break | 27 |
| Chopped signatures: `:` moves from 4 to 2 and `=` takes its own line | 60 |
| `type` declarations that collapse to one line | 14 of 18 multi-line |
| `enum` declarations that collapse to one line | 6 of 10 multi-line |
| Declarations whose `[T…]` gains the space (D27) | 30 — 22 `funct`, 7 `enum`, 1 `effect` |
| Blocks whose `)` moves to its own line (D5) | 61 |
| Files that lose their final newline (D28) | 67 of 82 |
| Files that lose a trailing blank line | 1 (`app/stdlib/io.marr`) |
| Lines that lose trailing spaces | 1 (`app/main.marr:15`) |

Everything else in `app/` is already canonical and does not change: `$` chains,
the 1036 `|` lines (45 of them inside a one-line `match`), 61 multi-line
groupings that keep `)` attached, record literals, `module` and `import` lists,
comments, blank lines and literals.

## 9. Points settled during the design

Four rules below were derived first and confirmed by the maintainer on
2026-12-14; they are decisions, not proposals.

### 9.1 A comment or a blank line inside a group

D3 collapses a declaration, and D17/D18 preserve comments and blank lines.  The
two meet when a comment or a blank line stands *inside* a group that would
otherwise be one line:

```marr
val x = f
  a
//| why
  b
```

**A comment and a blank line are layout barriers.**  A group that contains one
is never collapsed, because collapsing it would have to move the comment or
delete the blank line.  It expands by its own rule and the comment keeps its
place between `a` and `b`.

### 9.2 A variant whose payload does not fit

The variant name stays on the arm's line and its `(val f T)` groups follow one
per line at `base+2`:

```marr
| JObject
  (val value [(String, Json)])
  (val span Span)
```

### 9.3 The three parameter groups of a signature

The groups are `[T…]`, `{E… | R…}` and `(a T)…`.  They chop **together**: once
one of them has to leave the `funct name` line, all three take their own lines
at `base+2`.  §5.6 shows the shape.

### 9.4 An operation of an `effect`

An operation's type chops exactly like a `funct` return type after `:` (D11) —
the name stays on the line, `:` starts the type at `base+4`, and the type chops
from there by §5.12.
