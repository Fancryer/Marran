# Standard library 0.2.7 — API proposal

Status: accepted design for `0.2.7.0`–`0.2.7.2`, with the decisions in §23
settled on 2026-12-04.  The implementation shipped in `0.2.7.1`; this revision
records what the code does.  The signatures and the semantics below are the
shipped ones, and D17–D21 in §23 name the places where the final surface
departs from the proposal.

The release covers group 3a (`text`, `bytes`, `encoding`, `parse`, `format`),
group 3b (`json`, `csv`, `regex`) and group 4 (`math`, `sort`, `random`).
The system and network groups stay in `0.2.8`.

One compiler change is part of this design: functions that use a
type-directed native on their own type parameter become type-directed
themselves (D1, §5).  Without it the `parse` module cannot offer a generic
wrapper, because `parse with [T]` inside a polymorphic function has no
representation of `T` at run time.  The surface syntax does not change: the
existing `with` form carries the type arguments.

## 1. Constraints

1. **The surface is frozen until `0.3.0`.**  No new syntax.  `with [T]`
   already exists; §5 only gives it a meaning for user functions.
2. **No type classes.**  Codecs and decoders are explicit functions; a value
   that needs an ordering stores a comparator.
3. **`Error` is an effect; `Either` is a type.**  A decoder that reports a
   bad input in its result returns `Either[String; T]`; a parser that is used
   as a value and may abort performs `Error`.
4. **Imports are explicit.**  Every module has an export list, and a module
   imports only the names it uses.
5. **Evaluation is lazy.**  A decoder returns a value; its fields are forced
   when demanded.  A parser that returns `Either` builds the value inside
   `Right` lazily only when the representation is lazy; the encoding parsers
   in this release build their results strictly enough to detect a syntax
   error before returning.
6. **`show` and `==` are structural**, except where a function field makes
   them useless.  `Regex` is the only new value with a hidden internal
   representation; it is a transparent record in `0.2.7` and becomes opaque
   in `0.3.1`.

## 2. Natives added for this group

The core library is Mårran source.  Only primitives that cannot be written
without a native are added:

| Native | Type | Why |
|---|---|---|
| `Strings.chars` | `String -> [String]` | one code point per element; the basis of `text.chars`, the parsers and `regex` |
| `Strings.ord` | `String -> {Error} Int` | the code point of a one-character string |
| `Strings.chr` | `Int -> {Error} String` | the inverse of `ord`, with a range check |
| `Numbers.sqrt`, `cbrt`, `exp`, `log`, `log2`, `log10`, `pow` | `Float -> Float`, `Float -> Float -> Float` | floating-point arithmetic |
| `Numbers.sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `atan2` | `Float -> Float`, `Float -> Float -> Float` | trigonometry |
| `Numbers.floor`, `ceil`, `round`, `trunc` | `Float -> Int` | rounding |

`pi` and `e` are ordinary `funct` bindings in `math`, not natives.  The
release has no top-level `val`, so they are nullary functions; §14 records the
spelling.

No `Bytes` type is added.  A byte string is `[Int]` with every element in
0–255; `bytes` validates and documents that representation (D2).  A future
revision may replace it with an opaque type without changing the names if the
functions keep their types.

## 3. Layout

```
app/stdlib/
  text.marr       module Text
  bytes.marr      module Bytes
  encoding.marr   module Encoding
  parse.marr      module Parse
  format.marr     module Format
  json.marr       module Json
  csv.marr        module Csv
  regex.marr      module Regex
  math.marr       module Math
  sort.marr       module Sort
  random.marr     module Random
```

The file name is what `import` writes (`import json` reads `json.marr`); the
header name is the capitalised spelling used in diagnostics.  Every module
exports an explicit list.  `parse.marr` imports `@native Conv [parse]`; the
other modules import only what they use.

The shipped dependency graph has no cycles among the source modules:

```text
text      -> Strings, Numbers, Conv, Booleans, Arrays, array, maybe, ordering
bytes     -> Arrays, Numbers, Booleans, Strings, Conv, either, maybe, ordering
encoding  -> Numbers, Booleans, Arrays, Strings, Conv, bytes, either, maybe
parse     -> Conv
format    -> Output, Strings, Numbers, Conv, Error, array, text
json      -> Strings, Numbers, Booleans, Conv, Pairs, Arrays, Error, text,
             either, maybe, list
csv       -> Strings, Numbers, Conv, Booleans, Arrays, Error, either, list, text
regex     -> Strings, Numbers, Conv, Booleans, Arrays, Error, either, maybe,
             list, text
math      -> Numbers, Booleans, ordering
sort      -> Numbers, Conv, Error, ordering, list
random    -> Random, Numbers, Conv, Arrays, Error, list, maybe
```

The native modules stay leaves, as in `0.2.6`: no Mårran module changes the
native interface, and no source module is imported by a native.

## 4. Conventions

- A metavariable is an uppercase letter: `A`, `T`, `K`, `V`.  An applied type
  is written `Maybe#[A]`, `Either#[String; T]` in a program; the signatures
  below write `Maybe[A]` for readability, as `docs/stdlib.md` does.
- A callback row is written `{R}`; a function that may abort writes
  `{Error}`; a decoder that returns its failure as a value has no row.
- `Int` is arbitrary precision.  `Float` is the runtime's exact decimal
  value, with `NaN`, `Infinity` and `-Infinity` as distinct values.  The
  maths functions are computed through the host double and the result is
  stored back as a decimal (§19).
- An index is a code-point index, not a byte or UTF-16 offset.
- `show` and `==` are structural unless the text says otherwise.

## 5. Type-directed functions

### 5.1 The problem

`parse` is a type-directed native:

```marr
parse with [Int] "42"       //| Int
parse with [(Int, String)] "…"  //| a pair
```

The checker turns the type argument into a `TypeRep` and the interpreter
builds a value of that shape.  A generic wrapper is the obvious next step:

```marr
funct parse_text [T] (s String) : {Error} T = parse with [T] s
```

It compiles, but at run time the representation of `T` is `ShapeVar T`, and
the interpreter cannot build a value from a variable.  The current answer is
`E0020`:

```text
`parse`: the type variable `T` is not known at run time, so no value can be built
```

Concrete wrappers (`parse_int`, `parse_float`) do not solve the problem: the
library loses the generic `parse` that the type-directed form exists for.

### 5.2 The rule

A **type-directed function** is a function or lambda that

- declares at least one type parameter, and
- calls a type-directed native with one of those parameters (directly or
  through another type-directed function).

A type-directed function takes its type parameters at run time.  A call must
write all of them after `with`:

```marr
parse_text with [Int] "42"
parse_text with [User] text
```

The checker reports a use without `with`:

```text
`parse_text` is type-directed: write `parse_text with [T] ...`
```

All type parameters of the function are passed, not only the one that a
native happened to use.  This keeps the runtime shape uniform and makes the
call site explicit even when a parameter is phantom in one branch.

A type-directed function is still an ordinary value: it can be stored, passed
and returned.  Applying it requires `with`; the native `apply` cannot supply
type arguments and reports a runtime error if it is given a type-directed
value.

### 5.3 Runtime representation

`with` already carries `VType TypeRep`.  The change is:

- A type-directed function is a closure that first consumes one `VType` per
  type parameter and binds the parameter's name in its environment to that
  value.  After the type arguments it behaves like the ordinary curried
  function.
- `TEWith` with the `passed` flag set feeds the representations to the value
  before the ordinary arguments, exactly as it does for `parse`.
- A `TEWith` node inside a type-directed body may carry a `ShapeVar`.  When
  the interpreter evaluates it, it resolves the variable through the
  environment; an unbound variable is an internal error, because the checker
  has already rejected it.

The checker tracks the type parameters that are in scope while a `funct` or
lambda body is inferred.  A type-directed call on one of them records the
parameter and marks the enclosing declaration.  A type-directed call on a
type that is not one of those parameters is still `E0020`: the reader must
bind it with `funct f [T]` or with a lambda type parameter.

The checked interface of a module records which exported values are
type-directed, so an importer gets the same call rule.  The `ilyn` artifact
does not need a new field for `0.2.7`: type-directedness is recomputed when a
module is checked, and the artifact schema is unchanged.

### 5.4 What is not supported

- A type-directed function cannot be applied through `apply`, because the
  native has no type arguments to give.
- A call without `with` is an error even when the expected result type would
  determine the parameter.  Inference of runtime type arguments is a later
  change; explicit `with` is the rule for `0.2.7`.
- A function that only *returns* a type-directed function does not become
  type-directed itself; the returned value carries its own rule.

## 6. `text`

```marr
module Text [
  length is_empty
  append concat split join
  sub slice trim upper lower
  contains replace starts_with ends_with index_of
  chars of_chars lines words
  repeat pad_left pad_right
  compare
]

import @native Strings [
  ++ slen
  sub as native_sub
  split as native_split
  join as native_join
  trim as native_trim
  upper as native_upper
  lower as native_lower
  contains as native_contains
  replace as native_replace
  seq
  compare as native_compare
  chars as native_chars
]
import @native Numbers [- + < >]
import @native Conv [==]
import @native Booleans [not && ||]
import @native Arrays [concat as array_concat]
import array [filter as array_filter]
import maybe [Maybe Some None]
import ordering [Ordering LT EQ GT]
```

```text
length    : String -> Int
is_empty  : String -> Boolean

append    : String -> String -> String
concat    : [String] -> String
split     : String -> String -> [String]
join      : String -> [String] -> String

sub       : Int -> Int -> String -> String
slice     : Int -> Int -> String -> String
trim      : String -> String
upper     : String -> String
lower     : String -> String

contains    : String -> String -> Boolean
replace     : String -> String -> String -> String
starts_with : String -> String -> Boolean
ends_with   : String -> String -> Boolean
index_of    : String -> String -> Maybe[Int]

chars    : String -> [String]
of_chars : [String] -> String
lines    : String -> [String]
words    : String -> [String]

repeat    : Int -> String -> String
pad_left  : Int -> String -> String -> String
pad_right : Int -> String -> String -> String

compare : String -> String -> Ordering
```

Semantics:

- `length` is the number of Unicode code points.  `sub` takes a start and a
  length, drops what falls outside the string, and never fails; `slice` is
  the same function under the name a reader expects.
- `split sep s` splits on every occurrence of `sep`; `split "" s` is `[s]`,
  as the native says.  `join sep xs` is the inverse.  `concat` is `join ""`.
- `contains needle hay` tests an infix.  `starts_with prefix s` and
  `ends_with suffix s` are prefix/suffix tests.  `index_of needle hay` is the
  code-point index of the first match, or `None`.
- `chars` gives one one-character string per code point.  `of_chars` joins
  them; a string of several code points in one element is concatenated as it
  is.  `lines` splits on `\n`, removes a trailing `\r` from each line and
  drops the final empty line.  `words` splits on runs of space, tab, CR and
  LF and drops empty pieces.
- `trim`, `upper` and `lower` are the native Unicode operations and do not
  depend on the locale.
- `repeat n s` with `n <= 0` is `""`.  `pad_left width fill s` repeats `fill`
  and truncates it to the missing width; if `s` is already at least `width`
  code points it is returned unchanged.  `pad_right` is the mirror.
- `compare` is the native code-point comparison, the same one
  `ordering.compare_string` uses.

## 7. `bytes`

```marr
module Bytes [
  Bytes
  empty length at slice concat repeat
  is_byte check compare
]

import @native Arrays [alen at as native_at take drop concat as array_concat]
import @native Numbers [+ - < <= >]
import @native Booleans [not &&]
import @native Strings [++]
import @native Conv [show]
import either [Either Left Right]
import maybe [Maybe Some None]
import ordering [Ordering LT EQ GT]
```

```marr
type Bytes = [Int]
```

```text
empty   : () -> Bytes
length  : Bytes -> Int

at      : Bytes -> Int -> {Error} Int
slice   : Int -> Int -> Bytes -> Bytes
concat  : [Bytes] -> Bytes
repeat  : Int -> Bytes -> Bytes

is_byte : Int -> Boolean
check   : [Int] -> Either[String; Bytes]
compare : Bytes -> Bytes -> Ordering
```

A byte string is an array whose elements are in 0–255.  The type alias is
transparent: `show` prints the integers and `==` compares element by element.
`at` uses the native array index and therefore performs `Error` outside the
range.  `slice start len` is `take len (drop start bs)` and is total.
`concat` concatenates the arrays.  `repeat n bs` with `n <= 0` is
`empty ()`.  The nullary spelling keeps the constructor a function, as with
`format.empty`.

`check xs` walks the array and returns `Left "byte at index i is not in
0..255"` for the first element outside the range; it returns
`Right xs` otherwise.  `is_byte n` is the same test for one integer.
`compare` is lexicographic, shorter prefix first.

The module does not hide the representation: a caller can pass any `[Int]` to
`length` or `concat`.  `check` is the boundary that a program should use when
the integers come from outside.  `encoding` returns valid bytes by
construction.

## 8. `encoding`

```marr
module Encoding [
  encode_utf8 decode_utf8
  encode_hex decode_hex
  encode_base64 decode_base64
  encode_base64url decode_base64url
]

import @native Numbers [+ - * / % < <= > >= neg]
import @native Booleans [not && ||]
import @native Arrays [concat as array_concat]
import @native Strings [
  ++ slen chars
  ord as native_ord
  chr as native_chr
  sub as native_sub
  replace as native_replace
]
import @native Conv [show == !=]
import bytes [Bytes]
import either [Either Left Right]
import maybe [Maybe Some None]
```

```text
encode_utf8    : String -> Bytes
decode_utf8    : Bytes -> Either[String; String]

encode_hex     : Bytes -> String
decode_hex     : String -> Either[String; Bytes]

encode_base64    : Bytes -> String
decode_base64    : String -> Either[String; Bytes]
encode_base64url : Bytes -> String
decode_base64url : String -> Either[String; Bytes]
```

Semantics:

- `encode_utf8` uses the shortest form for every code point.  `decode_utf8`
  rejects a truncated sequence, an overlong form, a surrogate (`U+D800` to
  `U+DFFF`) and a code point above `U+10FFFF`; the message names the byte
  offset.
- `encode_hex` writes lowercase ASCII.  `decode_hex` accepts either case and
  rejects an odd length or a character outside `0-9a-fA-F` with the offset.
- Base64 uses the standard alphabet `A-Z a-z 0-9 + /` with `=` padding.
  The URL-safe form uses `-` and `_` and omits padding.  A decoder accepts
  missing padding only when the remaining length makes the block unambiguous;
  it rejects an invalid character, a bad length and non-zero unused bits.
- Every decoder is total: a bad input is `Left message`, never `Error`.  The
  encoders cannot fail and return the value directly (D3).

The implementation walks `chars` code points with `ord`; it uses division and
modulo by constants, not bit operations, because the language has no bitwise
operators.

## 9. `parse`

```marr
module Parse [
  parse_text parse_int parse_float parse_boolean parse_unit
  parse_or
]

import @native Conv [parse]
```

```marr
funct parse_text [T] (s String) : {Error} T = parse with [T] s
```

```text
parse_text    : [T] String -> {Error} T
parse_int     : String -> {Error} Int
parse_float   : String -> {Error} Float
parse_boolean : String -> {Error} Boolean
parse_unit    : String -> {Error} ()

parse_or      : [T] T -> String -> T
```

`parse_text` is the wrapper that the type-directed change makes possible.  A
call writes the type argument: `parse_text with [User] text`.  It accepts
every shape the native `parse` accepts: `Int`, `Float`, `Boolean`, `String`,
`()`, arrays, pairs, records and enums.

`parse_int`, `parse_float`, `parse_boolean` and `parse_unit` are the concrete
spellings for callers that do not want the `with` form.

`parse_or default s` returns the parsed value or `default` when `parse`
performs `Error`.  It is implemented with `under Error to ... handle | error
_ => default`, so the default itself is not forced when the parse succeeds.
The call must still write the type argument: `parse_or with [Int] 0 s`.

There is no `parse_either`.  Turning an effect into an `Either` in the
presence of laziness is the `attempt` problem from `design/stdlib-0.2.6.md`
§16.3: a handler around a lazy result catches only the effects performed
while the result is forced.  A caller that wants a value writes `parse_or`;
a caller that wants to catch the diagnostic uses `under Error`.

## 10. `format`

```marr
module Format [
  Builder
  empty text int float boolean
  pad_left pad_right
  append concat build
  format printf printfln
]

import @native Output [say sayn]
import @native Strings [++ join chars]
import @native Numbers [+ -]
import @native Conv [show ==]
import @native Error [error]
import array [concat as array_concat]
import text [pad_left as text_pad_left pad_right as text_pad_right]
```

```marr
type Builder = [String]
```

```text
empty   : () -> Builder
text    : String -> Builder
int     : Int -> Builder
float   : Float -> Builder
boolean : Boolean -> Builder

pad_left  : Int -> String -> Builder -> Builder
pad_right : Int -> String -> Builder -> Builder

append : Builder -> Builder -> Builder
concat : [Builder] -> Builder
build  : Builder -> String

format   : String -> [String] -> {Error} String
printf   : String -> [String] -> {Output; Error} ()
printfln : String -> [String] -> {Output; Error} ()
```

Semantics:

- A builder is a list of pieces; `build` joins them with the empty string.
  The constructors use `show` for `int`, `float` and `boolean`, so a builder
  and `show` agree.
- `pad_left width fill b` pads the built text on the left to `width` code
  points; `fill` is repeated and truncated as in `text.pad_left`.  If the
  text is already long enough it is unchanged.  `pad_right` is the mirror.
- `format template args` replaces `{}` with the arguments in order, `{{`
  with a literal `{` and `}}` with a literal `}`.  Too few arguments, too
  many arguments and a lone `{` or `}` are `Error` with a message that names
  the position.  The function is total apart from that error.
- `printf` is `format` followed by `say`; `printfln` uses `sayn`.  Both
  perform `Output` and `Error`.  `say` prints a `String` as itself, so no
  extra quoting is added.

There is no date or number-precision formatting in this release.  Dates and
calendars belong with `Time` in `0.2.8` (D11).

## 11. `json`

```marr
module Json [
  Json
  parse_json show_json
  field index
  as_object as_array as_string as_float as_int as_boolean
]

import @native Strings [++ slen sub chars join ord chr]
import @native Numbers [+ - * / % -. <. < <= > >= neg abs to_int to_float feq fabs]
import @native Booleans [not && ||]
import @native Conv [show parse ==]
import @native Pairs [fst snd]
import @native Arrays [map alen drop]
import @native Error [error]
import text [of_chars]
import either [Either Left Right]
import maybe [Maybe Some None]
import list [List Nil Cons reverse of_array to_array]
```

```marr
enum Json
| JNull
| JBool (val value Boolean)
| JNumber (val value Float)
| JString (val value String)
| JArray (val value [Json])
| JObject (val value [(String, Json)])
```

```text
parse_json : String -> Either[String; Json]
show_json  : Json -> String

field : String -> Json -> Either[String; Json]
index : Int -> Json -> Either[String; Json]

as_object  : Json -> Either[String; [(String, Json)]]
as_array   : Json -> Either[String; [Json]]
as_string  : Json -> Either[String; String]
as_float   : Json -> Either[String; Float]
as_int     : Json -> Either[String; Int]
as_boolean : Json -> Either[String; Boolean]
```

Semantics:

- The parser accepts RFC 8259 JSON: `null`, `true`, `false`, numbers,
  strings with the standard escapes (`\" \\ \/ \b \f \n \r \t \uXXXX`),
  arrays and objects.  It rejects trailing commas, comments, a leading `+`,
  a leading zero in a number, an unescaped control character and trailing
  input after the value, with the offset in the message.
- `JNumber` stores a `Float` (D6).  The runtime `Float` is an exact decimal,
  not a binary double, so parsing does not round a long integer:
  `123456789012345678901234567890` stays exact and `1e400` is a very large
  finite value.  A finite number that is integral and small enough for the
  `Int` conversion prints without a fractional part; other finite numbers
  print with `show`; `NaN` and the infinities print as `null`.
- An object preserves the order of its members and keeps duplicate keys.
  `field key` returns the first member with that key; a missing key or a
  non-object is `Left`.  `index i` is the array accessor with the same rule.
- `as_int` accepts only an integral finite `JNumber` that converts to `Int`;
  a fractional or non-finite number is `Left`.
- `show_json` writes a compact value: no spaces, `\u` escaping only where
  JSON requires it (control characters, quote and backslash).  It is the
  inverse of `parse_json` for the values the parser produces; the only values
  it prints as `null` are the non-finite `Float`s, which `parse_json` never
  produces.
- The accessors are the typed layer: a program decodes a record by
  `field "name"` and `as_string`, and writes one codec per type in its own
  module.  The stdlib does not add generic codecs, because the language has
  no type classes.

## 12. `csv`

```marr
module Csv [
  parse_csv show_csv
]

import @native Strings [++ slen sub join contains replace ord chars]
import @native Numbers [+ - <]
import @native Conv [== show]
import @native Booleans [not && ||]
import @native Arrays [map]
import @native Error [error]
import either [Either Left Right]
import list [List Nil Cons reverse of_array to_array]
import text [starts_with ends_with]
```

```text
parse_csv : String -> Either[String; [[String]]]
show_csv  : [[String]] -> String
```

Semantics:

- The input is RFC 4180 CSV.  A field is quoted when it starts with `"`; a
  quoted field ends at the next `"` that is not doubled, and `""` inside it
  is one `"`.  A record ends at CRLF, LF or CR.  A quoted field may contain
  commas, CR and LF.
- A row may have a different number of fields from its neighbours; that is
  not an error.  A trailing newline does not add an empty final row.
- An unclosed quoted field, a `"` inside an unquoted field and a control
  character other than CR/LF are `Left` with the line and column (D7).
  Decoding returns `Either`, like the other total decoders.
- `show_csv` quotes a field when it contains a comma, a quote, CR or LF, or
  when it starts or ends with a space; a quote inside a quoted field is
  doubled.  It writes CRLF between records and no trailing newline.

## 13. `regex`

```marr
module Regex [
  Regex
  compile
  matches full_match find find_all replace
]

import @native Strings [++ slen sub chars ord]
import @native Numbers [+ - * < <= > >=]
import @native Conv [== show]
import @native Booleans [not && ||]
import @native Arrays [concat alen]
import @native Error [error]
import either [Either Left Right]
import maybe [Maybe Some None]
import list [List Nil Cons reverse of_array to_array]
import text [of_chars]
```

```marr
type Regex = #{
  val source String;
  val program [Int]
}
```

The record is transparent in `0.2.7`; `source` is the pattern the reader
wrote and `program` is the compiled Thompson NFA.  Neither field is part of
the interface: `0.3.1` makes the record opaque, and a program should only
use the functions below.

```text
compile : String -> Either[String; Regex]

matches    : Regex -> String -> Boolean
full_match : Regex -> String -> Boolean
find       : Regex -> String -> Maybe[String]
find_all   : Regex -> String -> [String]
replace    : Regex -> String -> String -> String
```

The design called the predicate `match`; `match` is a reserved keyword, so the
shipped module exports it as `matches`.  The other names are unchanged, and
the reference and the changelog record the deviation (D17).

Syntax and semantics:

- Literals, `.` (any code point except `\n`), character classes `[abc]`,
  ranges `[a-z]`, negation `[^...]`, the escapes
  `\n \t \r \\ \- \. \* \+ \? \( \) \[ \] \{ \} \| \^ \$`, grouping `(...)`,
  alternation `|`, repetition `*`, `+`, `?`, and the anchors `^` and `$`.
- Groups are non-capturing: the language has no match objects in this
  release.  Backreferences and lookaround are rejected; an unescaped `{` is
  rejected as unsupported counted repetition, so a literal brace is written
  `\{` (D14).
- Matching is leftmost-longest: at the earliest position where a match
  starts, the longest match wins.  This is the natural result of the NFA
  simulation and it is what `find` and `find_all` report.
- `matches` searches anywhere in the string; `full_match` requires the whole
  string.  `find` returns the first match or `None`.  `find_all` returns all
  non-overlapping matches; an empty match advances by one code point so the
  walk terminates.  `replace regex replacement s` replaces every
  non-overlapping match and does not interpret `$` or `\` in the
  replacement.
- `compile` is total: an invalid pattern is `Left` with the offset, never
  `Error`.
- The implementation is a Thompson NFA over code points.  It does not
  backtrack, so a pattern with nested repetitions cannot take exponential
  time; the cost is O(pattern length × input length) per search (D5).

## 14. `math`

```marr
module Math [
  pi e
  sqrt cbrt pow exp log log2 log10
  sin cos tan asin acos atan atan2
  floor ceil round trunc
  clamp sign
]

import @native Numbers [
  sqrt cbrt exp log log2 log10 pow
  sin cos tan asin acos atan atan2
  floor ceil round trunc
  <. <=. >. >=. feq
]
import @native Booleans [not]
import ordering [Ordering LT EQ GT]
```

```marr
funct pi () : Float
funct e  () : Float
```

```text
sqrt  : Float -> Float
cbrt  : Float -> Float
pow   : Float -> Float -> Float
exp   : Float -> Float
log   : Float -> Float
log2  : Float -> Float
log10 : Float -> Float

sin cos tan       : Float -> Float
asin acos atan    : Float -> Float
atan2             : Float -> Float -> Float

floor ceil round trunc : Float -> Int

clamp : Float -> Float -> Float -> Float
sign  : Float -> Ordering
```

- The trigonometric functions use radians.  `atan2 y x` is the native
  two-argument arctangent.  The constants are nullary functions in this
  release, so the spelling is `pi ()` and `e ()` (D19).
- `round` is nearest with ties away from zero; `floor`, `ceil` and `trunc`
  are the usual directions.  `Int` is arbitrary precision; a non-finite
  value, or a finite value the host double cannot hold, is a runtime error
  rather than a silent wrap (D21).
- `clamp lo hi x` returns `lo` for `x < lo`, `hi` for `x > hi`, and `x`
  otherwise; if `lo > hi` the result is `lo` (documented, not an error).
- `sign x` is `LT` for negative, `EQ` for zero and `GT` for positive.  A
  `NaN` takes the `GT` branch, the same place it has in the total order
  (§19).
- `sqrt` of a negative number and `log` of a non-positive number produce
  `NaN` or `-Inf` as the host does; the reference states the IEEE result
  rather than pretending the function is partial.
- `NaN` follows the total order of §19: `compare_float NaN NaN` is `EQ` and
  `NaN` sorts after every number, while the native `==` keeps the IEEE
  answer `false`.

## 15. `sort`

```marr
module Sort [
  sort sort_by
  insertion_sort_by merge_sort_by timsort_by radix_sort
]

import @native Numbers [% * / + - < <= > >= neg max]
import @native Conv [==]
import @native Error [error]
import ordering [Ordering LT EQ GT]
import list [
  List Nil Cons
  length map filter foldl concat take drop append reverse
  to_array of_array
]
```

```text
sort              : [Int] -> [Int]
sort_by           : (A -> A -> Ordering) -> [A] -> [A]

insertion_sort_by : (A -> A -> Ordering) -> [A] -> [A]
merge_sort_by     : (A -> A -> Ordering) -> [A] -> [A]
timsort_by        : (A -> A -> Ordering) -> [A] -> [A]
radix_sort        : [Int] -> [Int]
```

All six functions are stable: elements that compare `EQ` keep their input
order.  `sort` is `radix_sort` for `Int`; `sort_by` is `timsort_by` (D9).

- `insertion_sort_by` is O(n²) comparisons and O(1) extra space beyond the
  result.  It is the base case of the hybrid.
- `merge_sort_by` is a top-down merge sort: O(n log n) comparisons, O(n)
  extra space on lists.
- `timsort_by` is the hybrid used by `sort_by`: it insertion-sorts chunks of
  32, then merges the runs bottom-up.  It is O(n log n) in the worst case and
  keeps the low constant of the short runs; it does not detect existing runs,
  so sorted input is not a special case.
- `radix_sort` is a stable least-significant-digit radix sort over decimal
  digits.  It partitions negative values, sorts their magnitudes in
  descending order and the non-negative values in ascending order, so the
  result is ascending and equal values keep their input order.  It is
  O(n × digits) comparisons-free work; the digit count grows with the
  largest magnitude, so it is not a general replacement for `sort_by`.
- The implementation converts the array to a `List` for the comparison
  sorts, because a merge built from `take`/`drop`/`concat` would copy the
  array at every step and become O(n²) in copying.  The conversion is O(n)
  and the list sort is O(n log n).  If the deferred benchmarks show that the
  conversion is the bottleneck, a native `Arrays.sort_by` can replace the
  implementation without changing these signatures (D13).

## 16. `random`

```marr
module Random [
  random_float random_boolean random_string
  checked_random_int as random_int
  choose shuffle
]

import @native Random [random_int random_float random_boolean random_string]
import @native Numbers [+ - >]
import @native Conv [==]
import @native Arrays [alen at]
import @native Error [error]
import list [List Nil Cons length reverse of_array to_array]
import maybe [Maybe Some None]
```

```text
random_int     : Int -> Int -> {Random; Error} Int
random_float   : () -> {Random} Float
random_boolean : () -> {Random} Boolean
random_string  : Int -> {Random} String

choose  : [A] -> {Random; Error} A
shuffle : [A] -> {Random} [A]
```

- `random_int lo hi` is inclusive and performs `Error` when `lo > hi`; the
  native would otherwise be given an empty range.  The module defines the
  checked wrapper as `checked_random_int` and exports it as `random_int`; the
  native unchecked `random_int` is not exported (D18).
- `random_float` is in `[0, 1]`.  `random_boolean` is fair.
- `random_string n` is `n` ASCII characters from the printable range, as the
  native produces; `n <= 0` is `""`.
- `choose xs` picks a uniformly random element; an empty array is `Error`.
- `shuffle xs` is a Fisher–Yates shuffle.  The array is immutable, so the
  implementation removes the chosen element from a list at each step; it is
  O(n²) in the worst case and the reference says so.  Every permutation is
  equally likely.

## 17. Effects and modules at a glance

| Module | Values or operations | Effect |
|---|---|---|
| `text` | code-point operations, splitting, padding, comparison | `sub`, `slice` and `index_of` are total; no `Error` |
| `bytes` | `[Int]` validation and array operations | `at` may perform `Error` |
| `encoding` | UTF-8, hex and base64 | none; decoders return `Either` |
| `parse` | `parse_text`, the concrete parsers, `parse_or` | `parse_text` and the concrete parsers perform `Error`; `parse_or` does not |
| `format` | builders and `{}` templates | `format` may perform `Error`; `printf`/`printfln` also `Output` |
| `json` | the `Json` tree, its parser, accessors and printer | none; errors are `Either` |
| `csv` | RFC 4180 rows | none; errors are `Either` |
| `regex` | Thompson NFA matching | none; `compile` returns `Either` |
| `math` | floating-point functions, constants, `clamp`, `sign` | none |
| `sort` | six stable sorts | the comparator's row |
| `random` | bounds, choice and shuffle | `Random`, and `Error` for a bad range or an empty choice |

## 18. Strictness, complexity and performance

- `text.chars` is O(n) and allocates one string per code point.  The parsers
  that need random access convert once and then walk the array; they do not
  call `sub` in a loop.
- `encoding` is O(n) in the number of bytes or code points.  Base64 and hex
  use a lookup string and `sub` per character; that is O(n) only because
  each lookup is on a one-character string, not on the whole input.
- `json`, `csv` and `regex` are O(n) or O(n × pattern) in the input.  The
  implementations avoid repeated `sub` on the original string by converting
  to `[String]` or `[Int]` once.
- The comparison sorts convert to `List`; the conversion and the sort are
  O(n) and O(n log n).  `radix_sort` works on arrays and rebuilds them per
  digit; the constant depends on the number of decimal digits.
- `shuffle` is O(n²).  A future native array swap can make it O(n) without a
  signature change.

## 19. `NaN`

`compare_float` is total in `0.2.7` (D10):

- `compare_float NaN NaN` is `EQ`.
- `compare_float NaN x` is `GT` for every number `x`.
- `compare_float x NaN` is `LT`.

This is the Java `Double.compare` order.  It makes `Map[Float]`, `Set[Float]`
and every sort total: `NaN` is a valid key and sorts after `+Inf`.  The
native `==.` and `==` keep the IEEE answers (`NaN == NaN` is `false`), so the
reference has to say that equality and ordering disagree on `NaN`.  The old
D2 note in `design/stdlib-0.2.6.md` is superseded.

## 20. Documentation

The reference and the guide shipped with `0.2.7.1`; `0.2.7.2` records the API
and corrects the places where the proposal and the code disagreed:

- `docs/stdlib.md` has one section per module, in the same style as the
  `0.2.6` section: signatures, effect rows, semantics, cost and the names
  that collide on import.
- `docs/guide/16-stdlib.md` has the module map, one sentence for each new
  module and a `text`/`json`/`format` example; the full signatures stay in
  `docs/stdlib.md`.
- The reference states the `NaN` rule, the exact-decimal `Float` behind
  `JNumber`, the RFC 4180 choices and the regex subset, because those are the
  places a reader is most likely to assume another language's behaviour.
- The signatures in the reference were audited against `app/stdlib` for this
  release; they are not generated.

This document is the record of what shipped.  The 0.2.7.2 increment changes
documentation only: the eleven modules keep the code and the signatures of
`0.2.7.1`.

## 21. Tests

`test/StdlibSpec.hs` has one program per module, plus property-style round
trips where the property is cheap.  The shipped suite runs 751 examples with
0 failures (2026-12-04); these are the cases that cover this group:

- **D1:** a `parse_text` wrapper in one module used from another; a local
  lambda with a type parameter; a call without `with` is rejected; a
  type-directed call on a non-parameter type still reports `E0020`.
- **text:** `chars`/`of_chars` round trip, multi-byte code points, `lines`
  with CRLF and without a final newline, `words` with mixed whitespace,
  padding and `index_of`.
- **bytes/encoding:** UTF-8 round trip for ASCII, two-, three- and four-byte
  code points; invalid sequences (truncated, overlong, surrogate, too
  large); hex and base64 known vectors; base64url without padding.
- **parse:** the concrete parsers, `parse_text` for a record, an enum, an
  array and a pair, and `parse_or` on both branches.
- **format:** builders, `{}` and escaped braces, too few/too many arguments.
- **json:** parse/show round trip for nested values and escapes, duplicate
  keys, `field`/`index` errors, integral and fractional numbers, malformed
  input.
- **csv:** quoted commas, doubled quotes, embedded newlines, CRLF, ragged
  rows, unclosed quotes.
- **regex:** literals, classes, alternation, anchors, `*`/`+`/`?`,
  leftmost-longest, empty matches, invalid patterns, a pattern that would
  backtrack exponentially in a naive engine.
- **math:** known values, rounding directions, `clamp`, `sign`, `NaN` in
  comparisons and sorting.
- **sort:** stability with pairs that share a key, negatives, empty and
  singleton arrays, and agreement of all six functions on values without
  duplicate keys.
- **random:** bounds, `choose` on empty and non-empty arrays, `shuffle`
  length and a permutation check that does not depend on a seed.

The guide examples live in `app/marr/guide/16-stdlib/` and are run by
`GuideSpec`, as the `0.2.6` examples are.

## 22. Implementation order

1. Type-directed functions (D1) and their tests.  This is a compiler change
   and must land before `parse`.
2. `Strings.chars`, `ord`, `chr`; `Numbers` math natives; tests.
3. `text`, `bytes`, `encoding`, `parse`, `format`; tests.
4. `json`, `csv`; tests.
5. `regex`; tests.
6. `math`, `sort`, `random`; tests.
7. Reference and guide chapters (shipped in `0.2.7.1`); benchmarks and
   budgets remain open.
8. Release `0.2.7.0` (group 3a) and `0.2.7.1` (group 3b and 4) together,
   then `0.2.7.2` (the documentation record).

Steps 1–2 were the risky part: they changed the checker and the interpreter,
while the rest is ordinary Mårran source.  Steps 1–6 and the reference shipped
in `0.2.7.1`; step 8's documentation increment is `0.2.7.2`, and the
benchmarks are still open.

## 23. Decisions (accepted 2026-12-04)

| # | Decision | Choice |
|---|---|---|
| D1 | Generic `parse` wrapper | Functions and lambdas that use a type-directed native on their own type parameter become type-directed; calls pass all type parameters with `with`.  No surface change. |
| D2 | `bytes` representation | `[Int]` with values 0–255; a dedicated `Bytes` type is deferred until after the stdlib revision. |
| D3 | Encoding error policy | Total decoders returning `Either[String; T]`; encoders return the value directly. |
| D4 | `parse` API | `parse_text` (generic), `parse_int`, `parse_float`, `parse_boolean`, `parse_unit`, `parse_or`; no `parse_either`. |
| D5 | Regex engine | Mårran Thompson NFA; leftmost-longest; no backtracking. |
| D6 | JSON layer | A `Json` enum plus accessors; numbers are `Float`; typed codecs are written by the user from the accessors. |
| D7 | CSV errors | RFC 4180; malformed input is `Left` with line and column. |
| D8 | String formatting | A `[String]` builder and a `{}`-template `format`, `printf`, `printfln`. |
| D9 | Sort variants | Insertion, merge, timsort and radix; all stable; `sort`/`sort_by` are the radix/timsort defaults. |
| D10 | `NaN` ordering | Total order in the Java style: `NaN` equals itself and sorts after every number; native `==` stays IEEE. |
| D11 | Date formatting | Not in `0.2.7`; it belongs with `Time` in `0.2.8`. |
| D12 | New natives | `Strings.chars`/`ord`/`chr`; `Numbers` math functions; no `Bytes` type. |
| D13 | Array sort performance | Pure Mårran for `0.2.7`; add a native `Arrays.sort_by` only if the deferred benchmarks miss the budgets. |
| D14 | Regex captures | No capture groups, backreferences or lookaround; `(...)` groups only. |
| D15 | JSON duplicate keys | Preserve order and duplicates; `field` returns the first match. |
| D16 | Rounding | `round` is nearest with ties away from zero. |
| D17 | Regex predicate name | The design spelling `match` is a keyword; the module exports `matches`. |
| D18 | Random export names | `checked_random_int` is the internal name and is exported as `random_int`; the native unchecked `random_int` is not exported. |
| D19 | Nullary constructors | `math.pi`, `math.e`, `bytes.empty` and `format.empty` are functions, because `0.2.7` has no top-level `val`. |
| D20 | `JNumber` precision | `Float` is an exact decimal, so a long integer survives `parse_json`/`show_json` and `1e400` is finite; the earlier note about losing precision is withdrawn. |
| D21 | Rounding limits | `floor`/`ceil`/`round`/`trunc` fail on a non-finite value or one the host double cannot hold; `Int` itself is arbitrary precision. |

## 24. Probe evidence

The `0.2.6` interpreter was used to confirm the failure that D1 fixes:

```marr
funct parse_text [T] (s String) : {Error} T = parse with [T] s
```

`parse_text with [Int] "42"` is accepted by the checker and fails at run time
with `E0020` because `T` is a `ShapeVar`.  A concrete `parse with [Int]`
inside a monomorphic function works, which is why the concrete parsers of D4
are possible even before D1; the generic wrapper is not.
