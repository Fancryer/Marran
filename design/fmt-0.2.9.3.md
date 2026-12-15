# `marran fmt`: the canonical layout of `0.2.9.3`

Status: **accepted**, 2026-12-15.  D1–D35 are the maintainer's decisions,
taken while the release was open; §9 records the four points that were derived
first and confirmed afterwards, and §4.1 records the corner-case answers that
fixed the shapes in §5.  No syntax, no static semantics and no evaluated value
changes: `fmt` rewrites whitespace, and only whitespace.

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

`fmt` is fully canonical: the width and the rule for the construct decide every
break, and a break the author wrote survives only where it carries a comment or
a blank line (D3, D26, A1).

- **A construct that fits is one line.**  A declaration, a body, a block, an
  `if`, a `match`, a lambda, an application, a chain of operators, a binding —
  each is rendered on one line when its whole one-line form, together with the
  delimiter that ends the line (`;`, `,`, `)`, `]`, `}`), ends at column 90 or
  before, however the author wrote it (D1, D3).  A line the author split is
  joined; a line the author kept is broken when it does not fit.
- **Otherwise the construct's own rule decides.**  Where a construct puts its
  continuation, its keyword and its delimiters is fixed by §5; the author
  cannot choose a different shape.  The same expression written across three
  lines and on one line has the same canonical form.
- **A comment or a blank line is a barrier.**  It has no width to fit into and
  cannot be moved, so the group that contains it expands and the comment keeps
  its place (D17, D18, §9.1).

So two files with the same abstract syntax have the same canonical form.  The
only freedom left in the tree is the content of a program's comments and blank
lines.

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

### 3.4 Where a construct aligns

Two constructs align to a column of their own, and both are delimited:

- **A block** `( … ; … )` — a parenthesised statement sequence, or a
  parenthesised `under` or `let` whose expanded form starts its lines at its
  own base — puts its content one column past the `(`, aligns every further
  statement with the first, and closes with `)` on its own line at the column
  of `(` (D5).
- **A grouping** `( e )` of a single expression keeps `(` attached to the
  token before it, its continuation at the indent of the line that carries the
  `(` plus two, and `)` at the end of its last line.

A lambda is a brace group of the same shape: `{` ends the line, its body sits
two columns past the base of the line that carries `{`, and `}` stands on its
own line at that base (D35).  A block, a grouping and a lambda that fit are one
line (A1).

**Everything else** is expressed as "base + 2", "base + 4" or "the column of
the keyword", never as an alignment to the end of the preceding token.

## 4. Decisions

| # | Decision |
|---|---|
| D1 | The canonical width is 90 columns, counted with the delimiter that ends the line. |
| D2 | An atomic unit — a name, a literal, `#Name`, `r@field`, a keyword — is never split. A line that cannot fit one exceeds the width. |
| D3 | Every construct — a declaration, a body, a block, an `if`, a `match`, a lambda, an application, a chain of operators, a binding — is rendered on one line when its whole one-line form fits, however the author broke it (A1). Otherwise the rule for the construct applies. |
| D4 | Base is the column of the first token of the line where the construct begins; a leading `:` does not count. |
| D5 | A block `( … ; … )` puts its content at `open+1`, aligns the following statements with the first, and closes with `)` on its own line at the column of `(`. A grouping `( e )` of one expression keeps `(` attached to the token before it, its continuation at the indent of the line that carries the `(` plus two, and `)` at the end of its last line. A block or grouping that fits is one line (A1). |
| D6 | A bracketed group (`[…]`, `#{…}`, `#[…]`, `{…}`, `{|…}`) opens at the end of the line, puts one element per line at `base+2`, ends every element line but the last with `;` or `,`, and closes at `base`. |
| D7 | `$` keeps the operator on the line of its left operand while the right operand's leading fragment fits there; the operand lays out its own breaks. The operator starts a line at `base+2` when that makes the whole operand one line, and an operand that is itself a chain starts on the operator's line. A backtick chain that fits is one line; otherwise every operand starts a line at `base+2` and the operator ends the line before it, chopped only at the chain's own operator (a subexpression written with another operator is one operand). `->` and `==>` break **before** the operator; an operand that does not fit after it goes to `base+4`. (Revised for 0.2.9.4.) |
| D8 | Application breaks before an argument; the argument's line is at `base+2`. |
| D9 | The body of a construct — a `funct` body, a `then` branch, an `else` branch, an arm's body — is at `base+2` relative to the line that introduces it. |
| D10 | `funct` has two shapes. If `funct … : T =` fits on one line, the body starts at `base+2`. If it does not, the signature chops: the groups `[T…]`, `{E… \| R…}` and `(a T)…` leave the name's line together, each `(a T)` on its own line at `base+2`, `:` takes its own line at `base+2`, `=` takes its own line at `base+2`, and the body follows `=` on that line when it fits or starts at `base+4`. |
| D11 | A return type that does not fit after `:` chops the signature first (D10); the type itself then chops by D6/D7 from the base after `:`. |
| D12 | `if`: one line when it fits. Otherwise `if c then` ends the line, the then branch is at `base+2`, `else` is at `base` and the else branch at `base+2`. A condition that does not fit on the `if` line breaks before `then`, which then stands on its own line at `base` (A5). `else if` collapses on its own when it fits (A3). A comment or a blank line in a gap is a barrier (A4). |
| D13 | `match` and `handle`: the head fills over `match`, the subject and `to`; a subject that does not fit after `match` starts at `base+2` and `to` ends its last line (B5). Arms all share the `to`/`handle` line when all of them fit there and stand one per line at the base when they do not (B1). `handle` starts its own line in the expanded form. A comment or a blank line before an arm is a barrier and puts every arm on its own line (B6). |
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
| D26 | The author's line breaks decide nothing: a line the author split is joined when the construct fits, and a line the author kept is broken when it does not. Only a comment or a blank line keeps a break of its own (D17, D18). |
| D27 | A declaration's parameter list is separated from its name by one space: `funct find [A]`, `type Map [K V]`, `enum Maybe [T]`, `effect Loop [T]`, `row Console [T]`. |
| D28 | The output has no trailing whitespace and no final newline: a line ends where its last character ends, and the file ends with the last line's last character. Blank lines between lines are preserved exactly. |
| D29 | A clause head that does not fit wraps its patterns with the continuation aligned at the column of the first pattern; the guard and `=>` end the last head line, a guard that no longer fits starting a new line at that same column. A handler clause's head wraps the same way. |
| D30 | `let p = e in` ends the line and its body follows at the base of the `let`, not at `base+2`. |
| D31 | A record with a row tail opens as `#{tail \|`, puts its fields at `base+2` and closes at `base`. |
| D32 | A fit test measures a head as one line even where the head itself breaks (`Measured`); a `Hinge` stops a group's or a fill's own fit test, so a head and the construct below it decide independently.  One stands before a bracket-headed value after `=`, and one after a lambda head, so a body that breaks does not drag the head or the type annotation into a break. |
| D33 | `under`: the head has three shapes — the whole head on the `under` line; the effect on that line with `to` at its end and the block at `base+2`; or, when the effect does not fit after `under`, `under` alone, the effect at `base+2`, `to` at the base and the block at `base+2` (B8). |
| D34 | A statement sequence in a body collapses to one line when the whole of it fits, even when the author wrote its statements on separate lines; a comment or a blank line between two statements is a barrier (A1). |
| D35 | A lambda: `{` ends the line, the body at `base+2`, `}` on its own line at the base of the line that carries `{`; a lambda never moves to the next line after `=`; a lambda that fits is one line (A1). |

### 4.1 The corner cases

D1–D31 fixed the model; the shapes in §5 were then settled corner by corner.
These are the answers, and §5 refers to them by their letter:

- **A1** A construct whose whole one-line form fits is one line, however the
  author split it.  It holds for a declaration, a block, a body, a lambda, an
  application, an operator chain and a binding (D3, D26, D34).
- **A2** A block branch of `if` puts `(` on its own line at `base+2`, its
  content one column past `(`, and `)` at the `(` column (D5).
- **A3** `else if` collapses on its own when it fits; `else` and `if` are never
  separated.
- **A4** A comment or a blank line in the gap before `then` or `else` is a
  barrier: it keeps its place, the keyword stays at the base and the branch
  follows at `base+2`.
- **A5** A condition that does not fit on the `if` line breaks before `then`;
  `then` then stands on its own line at the base.
- **B1** The arms of `match` and `handle` share the `to`/`handle` line only
  when **all** of them fit there; otherwise every arm stands on its own line at
  the base.  There is no partial packing.
- **B5** A subject that does not fit after `match` starts at `base+2`, and `to`
  ends its last line.
- **B6** A comment or a blank line before an arm is a barrier: it keeps its
  place and every arm stands on its own line.
- **B7** `handle` starts its own line in the expanded form; the whole
  `under … handle …` is one line when it fits.
- **B8** The head of `under` has the three shapes of D33.
- **C1** The width counts the delimiter that ends the line — `;`, `,`, `)` or
  `}`.  It is measured in code points, not display columns, so a wide glyph
  counts as one.
- **C3** There is no space before a break, and two spaces become one.
- **C4** A single token longer than the width overflows; it is never split
  (D2).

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
  parse_json
  show_json
  field
  index
  as_object
  as_array
  as_string
  as_float
  as_int
  as_boolean
]
```

The list is canonical: one name per line when it does not fit, whatever
grouping the author used (D15, D26).  A comment or a blank line between two
names is a barrier and keeps its place.

### 5.2 Imports

One line when the declaration fits:

```marr
import @native Arrays [alen empty head tail]
```

Otherwise `[` ends the line, names at `base+2`, `]` at `base`:

```marr
import @native Arrays [
  alen
  empty
  head
  tail
  map
  filter
  any
  all
  foldl
  foldr
  concat
  zip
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

A block that fits is one line, with `;` between statements and none after the
last one (the parser rejects a trailing `;`), however the author wrote it
(A1):

```marr
funct next () : Main () = (x := + x 1; x)
```

A block that does not fit puts its statements one per line, one column past the
`(`, and closes with `)` on its own line at the column of the `(` (D5).  The
first statement stays on the `(` line when it fits there; otherwise it starts
on the next line at that same column:

```marr
funct decode_go (i Int) (bs Bytes) : Either#[String; String] =
  (val b = byte_at bs i;
   if b `<` 0x80 then decode_go (i `+` 1) bs
   else bad i
  )
```

A statement sequence in a body is the same rule without the parentheses: one
statement per line at `base+2`, `;` at the end of every line but the last, and
the whole sequence collapses to one line when it fits (D34):

```marr
funct main () : Main () =
  var x = 0;
  sayn $ loop {< x 10} 0
```

```marr
funct index_of (needle String) (hay String) : Maybe#[Int] =
  val i = native_index_of needle hay; if i `<` 0 then None else Some i
```

A comment or a blank line between two statements is a barrier: the sequence
stays expanded and the comment keeps its place (D17, D18).

### 5.8 `if` / `then` / `else`

The whole `if` on one line when it fits:

```marr
funct taken (n Int) : Int = if n `<` 1 then 0 else n
```

Otherwise the D12 shape, whichever way the author wrote it: `if c then` ends
the line, the branch is at `base+2`, `else` is at `base`, and the final else
branch is at `base+2`:

```marr
    if starts_with '--' token then
      parse_long spec token rest flags options positional
    else if starts_with '-' token then
      Left $ 'unknown option `' `++` token `++` '`'
    else
      go spec rest flags options (array_concat [positional, [token]])
```

`else if` collapses on its own when it fits (A3): the `else` and the `if` are
never separated, and the nested `if` fills one line when it can:

```marr
      if ieq guess secret then
        (guessed := true; say 'Correct! You took '; say attempts; sayn ' attempts.')
      else if < guess secret then sayn 'Too low!' else sayn 'Too high!'
```

A branch that is a block keeps its `(` at `base+2`, its statements one column
past the `(` and its `)` at the `(` column (A2, D5):

```marr
  if n `==` 0 then
    []
  else
    (val body =
       if seq '\n' (native_sub (n `-` 1) 1 s) then native_sub 0 (n `-` 1) s else s;
     array_map strip_cr (native_split '\n' body)
    )
```

A condition that does not fit on the `if` line breaks before `then`; `then`
then stands on its own line at the base and the branches follow at `base+2`
(A5):

```marr
  if someVeryLongConditionFunctionName withManyManyArguments 1 2 3 4 5 6 7 8 9 10 11 12 13
    14
  then
    1
  else
    2
```

A comment or a blank line before a keyword is a barrier (A4): it keeps its
place at the base, `else` still stands at the base, and the branch follows at
`base+2`.

### 5.9 `match` and `handle`

A `match` that fits is one line, arms and all, however the author broke it
(A1):

```marr
funct value (m Maybe#[Int]) : Int = match (m) to | #Some x => x | #None => 0
```

When it does not fit, the head fills over `match`, the subject and `to`, and
the arms share the `to` line only when **all** of them fit there (B1, D13).
Otherwise every arm stands on its own line at the base:

```marr
  match l to
  | #Nil => Cons x Nil
  | #Cons y ys => match cmp x y to | #GT => Cons y $ insert_by cmp x ys | _ => Cons x l
```

The nested `match` above fits on the arm's line and collapses there; when it
does not, it opens its own arms at the column of the arm's `|`:

```marr
    | #Some q2 => match b64_value url c3 to
      | #None => b64_invalid (i `+` 2)
      | #Some q3 => match b64_value url c4 to
        | #None => b64_invalid (i `+` 3)
```

An arm whose body does not fit puts the body at the arm's column +2 (D9):

```marr
  | [(key, value); xs] =>
    #{r |
      val m =
        match r@cmp k key to
        | #EQ => concat [[(k, v)], xs]
        | #LT => concat [[(k, v)], r@m]
        | #GT => concat [[(key, value)], (insert k v #{r | val m = xs})@m]
    }
```

A subject that does not fit after `match` starts at `base+2`, and `to` ends
its last line (B5):

```marr
  match
    someVeryLongFunctionNameHereWithManyArgumentsInIt someArgument 1 2 3 4 5 6 7 8 9 10 11
      12 to | 0 => 1 | _ => 2
```

A comment or a blank line before an arm is a barrier: it keeps its place and
every arm stands on its own line (B6):

```marr
  match x to
  //| why
  | 1 => 2
  | _ => 3
```

`handle` starts its own line in the expanded form, and its arms obey the same
rule (B1); the `| then` arm is an arm like the others:

```marr
  sayn
    (under Ask to sum_asked ()
     handle | ask label => resume (slen label) | abort n => n | then x => x
    );
```

When the whole `under` fits, `handle` and its arms share the line:

```marr
funct entry_at [K V] (a [K, V]) (i Int) : Maybe#[(K, V)] =
  under Error to (Some (at a i)) handle | error e => None | then entry => entry
```

The head of `under` has three shapes (B8, D33).  When the effect fits after
`under`, the head fills like a `match` head and a subject that does not fit
starts at `base+2`:

```marr
  under SomeVeryLongEffectNameHere#[SomeVeryLongTypeName; AnotherVeryLongTypeNameHere] to
    x
  handle | then n => n
```

When even the effect does not fit after `under`, `under` stands alone, the
effect starts at `base+2`, `to` stands at the base and the block follows at
`base+2`:

```marr
  under
    SomeReallyExtraordinarilyLongEffectNameHere#[
      SomeVeryLongTypeName;
      AnotherVeryLongTypeNameHere;
      ThirdLongName
    ]
  to
    x
  handle | then n => n
```

A clause head that does not fit wraps its patterns at the column of the first
one (D29); the guard and `=>` end the last head line:

```marr
    | #Some (left, right) (Cons x rest)
      if ieq left (slen rest) =>
      Left 'the sizes do not match'
```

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
whole statement is one line when it fits, and otherwise the `=` or `:=` ends
the line and the value starts at `base+2`.

```marr
  val portPart = if url@port `==` 80 then '' else ':' `++` show url@port;
  url@retries := 0
```

```marr
  val head =
    request@method `++`
      ' ' `++`
      request@path `++`
      ' HTTP/1.1\r\n' `++`
      render_headers request@headers `++`
      '\r\n';
```

A value that opens with its own delimiter — a record, an array, a lambda, a
parenthesised block — keeps that delimiter on the `=` line (D6), so `val k = #{`
and `val g = {` never move the opener to the next line.

A lambda keeps its head on the `{` line, puts its body at `base+2` and closes
with `}` on its own line at the base of the line that carries `{`.  The head is
its own group: a body that breaks does not drag the parameters off the `{`
line.

```marr
  val go : Int -> [A] -> Maybe#[Int] = {(i Int) (xs [A]) =
    match xs to | [] => None | [x; rest] => if p x then Some i else go (i `+` 1) rest
  };
  go 0 a
```

### 5.11 Application and operators

An application breaks before an argument it cannot keep on the line; the
argument's line is at `base+2` (D8).  An application that fits is one line,
however the author split it (§3.2, D26):

```marr
    decode_go (i `+` 2) bs n
      (Cons (char_of (((b `rem` 32) `*` 64) `+` (b2 `rem` 64))) acc)
```

`$` keeps the operator on the line of its left operand while the right
operand's leading fragment fits there, and the operand breaks by its own rules
(D7):

```marr
                    Left $ regex_err n after
                      'a range has its lower bound above its upper bound'
```

The operator takes a line of its own at `base+2` when that lets the operand be
one line:

```marr
  some_function_name_with_a_long_name first_argument second_argument
    $ another_function_name one two three
```

A backtick chain that fits is one line; when it does not, every operand starts
a line at `base+2` and the operator ends the line before it.  A chain is chopped
only at its own operator: a subexpression written with another operator is one
operand, which is why a comparison inside an `&&` chain stays whole:

```marr
  if length rest `==` 2 `&&`
    (byte_at rest 0 `==` 13) `&&`
    (byte_at rest 1 `==` 10)
  then
    i
```

A chain that is the operand of `$` starts on the operator's line:

```marr
        replace_go prog len s repl (drop (next `-` pos) cs) next
          $ acc `++`
            sub pos (sp@start `-` pos) s `++`
            repl `++`
            if sp@stop `==` sp@start then
              if sp@start `<` len then sub sp@start 1 s else ''
            else
              ''
```

A chain of the same shape without `$` starts from the construct's base:

```marr
  'x = ' `++`
    sub pos (sp@start `-` pos) s `++`
    repl `++`
    'y'
```

### 5.12 Types

A type that fits is one line, including its row:

```marr
type Handler = Request -> {Error; Output} Response
```

A function type breaks **before** `->` (D7), and the whole chain is one group:
when it does not fit, every `->` takes its own line at `base+2`, so the arrows
never fill the line one by one:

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
  final newline (D28); blank lines between lines are preserved exactly.  Across
  the release that is 67 files losing their final newline, one file losing a
  trailing blank line, and one line losing its trailing spaces.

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

## 8. What the tree looks like after the release

The diff is large because the canonical form re-shapes constructions all over
the tree, not because anything about the program moves: 81 of the 82 sources
under `app/` change across the release, +2645 and −2539 lines, and two Haskell
files join them (`app/Main.hs` registers the command, `app/Lsp/Server.hs`
answers the formatting request).  D25 lands the CI gate in the same release so
that the tree cannot drift back.

| Change | Count |
|---|---|
| Sources under `app/` | 82 |
| Sources rewritten | 81 |
| Lines added / removed | +2645 / −2539 |
| Lines that are not a comment and pass 90 | 23 before, 0 after |
| Comments that pass 90 (copied as they are) | 4 |
| Files that lose their final newline (D28) | 67 |
| Files that lose a trailing blank line | 1 |
| Lines that lose trailing spaces | 1 |
| `then` that ends its line (the expanded `if`) | 191 |
| `if … then … else` that stay on one line | 138 |
| `match`/`handle` that stay on the keyword's line with their arms | 124 |
| Arms that stand on their own line | 811 |

The last four rows count lines in the finished tree, so they say how the
corpus reads now; the first rows are the size of the rewrite.  Comments and
blank lines keep their place, every non-comment line is inside the width, and
the token stream and the abstract syntax are unchanged — `fmt --check app`,
`keepsTokens` and `keepsAst` assert exactly that.

`0.2.9.4` revises D7 (§5.11): `$` keeps the operator on the line that carries
its left operand, a chain that does not fit is chopped one operand per line
with the operator ending the line, and a chain is chopped only at its own
operator.  It re-shapes the `$` and chain sites of `encoding`, `http`, `json`,
`regex` and `time`, so the counts above describe the `0.2.9.3` text.  The
revision and the reformat land in one release, because the released `0.2.9.3`
would call the new text non-canonical.

## 9. Points settled during the design

The rules below were derived first and confirmed by the maintainer on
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
