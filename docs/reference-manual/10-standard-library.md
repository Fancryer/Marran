# 10. The standard library

Status: normative for release `0.3.0`.

The standard library has two layers.  **Native modules** are compiled into the
interpreter.  A module is imported by name and gives a program the names listed
below; an unimported name is not in scope, including the arithmetic and the
output operations.

```marr
module Main
import @native Numbers [+] //| add names to the unqualified scope
import @native Output [sayn] //| the module stays qualified too
import @native Bytes //| qualified only: Bytes::length, Bytes::at
import maybe [Maybe Some] //| a Mårran module, by file name
```

The native module and name table is part of the implementation; every name
listed below is available exactly when the module that declares it is
imported.  **Mårran modules** are ordinary source files under
`packages/std.*/src`; their sources are embedded in the executable and
imported by file name, so a downloaded binary carries the library with it.
The modules are grouped into eight packages — `std.core`, `std.containers`,
`std.text`, `std.regex`, `std.math`, `std.system`, `std.test` and `std.net` —
and the import spelling is flat (`import list`, not a package path).  This
chapter specifies the complete interface of release `0.3.0`.

**Stability classification:** a name marked *provisional* is normative for
`0.3.0`, but a breaking change to it is planned or considered likely in
later `0.3` releases.  Every other name in this chapter is *stable*: no breaking change is
planned for `0.3`.  The classification is a plan, not a guarantee: if the plan
changes, a stable name may still change in `0.3` with a migration note, as
[chapter 14](14-compatibility.md) §14.4 requires.  No name is deprecated in
`0.3.0`; the deprecation policy of chapter 14 §14.3 applies.

| Module or name | Why it is provisional |
|---|---|
| `map`, `set` (whole modules) | `0.3.2` makes `Map` and `Set` opaque: the fields `cmp`, `m` and `ts` are hidden, and structural `show`/`==` on container values are replaced by `map::show`/`map::equal` and `set::show`/`set::equal`. |
| `regex` (whole module) | Bounded syntax without complements, flags or captures; `Regex` is a transparent record whose fields are not part of the interface; a rework is planned. |
| `process` (whole module) | No streaming, interactive child or process handle; deferred to the `0.3.x` concurrency work. |
| `time` (whole module) | No IANA time-zone database or historical offsets. |
| `File`, `Process`, `Time` (native modules) | The `file_`, `process_` and `time_` operation prefixes were removed in `0.3.0.2`; the unprefixed operation names are provisional for the rest of `0.3`. |
| `Random` (native module) | `random_int` does not check that `low <= high`; the source `random` module's `random_int` checks the bounds before calling it. |

Compatibility and deprecation rules are in
[chapter 14](14-compatibility.md).

## 10.1. Reading a signature

A signature is written as a curried type.  The last arrow's result may carry
an effect row.

```marr
+       : Int -> Int -> Int
at      : [A] -> Int -> {Error} A
map     : (A -> `R B) -> [A] -> `R [B]
```

`Int`, `Float`, `String`, `Boolean`, `Bytes` and `()` are the base types.
`[A]` is an array of `A`, `(A, B)` is a pair, and a function type is written
``A -> B`` or, when it carries an effect row, `A -> {Error} B` for a closed
row or ``A -> `R B`` for a row variable.  The row before the result type is
the function's latent row.  In the signatures of this chapter a capital letter
without a backtick is a type metavariable, and the same letter in two positions
is the same type.  The signatures omit pending rows and binder lists for
brevity.  In source a declaration lists its type, effect and row binders
before its parameters, as in `funct map [A B] {| R} ...`; a binder is a plain
name (`R`, not `` `R ``), an unbound type variable at a use is backticked
(`` `A ``), and an effect or row variable used in a row is backticked
(`` `R ``).  A backticked capital such as `` `R `` or `` `E `` in a signature
below is an effect or row variable.  A row in braces is the set of effects the
call may perform.  Where a call takes an explicit type argument, as with
`parse_text with [T] ...`, the prose says so.

An applied type in source is written `Maybe#[A]`, `Map#[K; V]` or
`List#[A]`: the brackets take the declaration's type arguments in order, and
a semicolon separates them.  A comma inside the brackets is part of a pair
type: `Iter#[A, B]` is `Iter` applied to the single pair argument `(A, B)`,
and the shorthand `[K, V]` is the array type `[(K, V)]`.  For readability the
signatures below write `Maybe[A]` and `Map[K; V]` without the `#`; a program
adds the `#`.

An operation of an effect is a function whose result row names the effect:
`sayn : A -> {Output} ()`.  A caller names `Output` in its own row, or handles
it with `under Output to ... handle ...`.  The exception is the bottom handler
of `Error`, which turns an uncaught failure into a diagnostic.

## 10.2.1. Numbers

Integer arithmetic:

```marr
pred  : Int -> Int
+     : Int -> Int -> Int
-     : Int -> Int -> Int
*     : Int -> Int -> Int
/     : Int -> Int -> {Error} Int
%     : Int -> Int -> {Error} Int
quot  : Int -> Int -> Int
rem   : Int -> Int -> Int
neg   : Int -> Int
abs   : Int -> Int
max   : Int -> Int -> Int
min   : Int -> Int -> Int
>     : Int -> Int -> Boolean
<     : Int -> Int -> Boolean
<=    : Int -> Int -> Boolean
>=    : Int -> Int -> Boolean
```

`Int` is arbitrary precision; it does not wrap.  `pred n` subtracts one.  `/`
truncates toward zero and `%` is the matching remainder, so `/ (neg 7) 2` is
`-3` and `% (neg 7) 2` is `-1`.  Both perform `Error` on a zero divisor, which a
caller can catch.  `quot` and `rem` are the pure spellings of the same two
operations: they are for a divisor the program has already proved non-zero,
and a zero divisor there is the diagnostic `E0020`, not a catchable effect.

Float arithmetic:

```marr
+.    : Float -> Float -> Float
-.    : Float -> Float -> Float
*.    : Float -> Float -> Float
/.    : Float -> Float -> Float
%.    : Float -> Float -> Float
neg.  : Float -> Float
abs.  : Float -> Float
max.  : Float -> Float -> Float
min.  : Float -> Float -> Float
<.    : Float -> Float -> Boolean
>.    : Float -> Float -> Boolean
<=.   : Float -> Float -> Boolean
>=.   : Float -> Float -> Boolean
to_int   : Float -> Int
to_float : Int -> Float
```

A `Float` is a decimal value, not binary IEEE 754: `+. 0.1 0.2` prints `0.3`.
The finite values are exact decimals; `NaN`, `Infinity` and `-Infinity` are
values too, and arithmetic propagates them.  `/.` is IEEE division, so
`/. 1.0 0.0` is `Infinity` and `/. 0.0 0.0` is `NaN`, while `show` prints the
three names above.  `%.` is the truncated remainder, the value left after
subtracting `y` times `trunc (x /. y)` from `x`; a zero divisor is `NaN`,
because float arithmetic is pure and never performs `Error`.  `==` and `!=`
from `Conv` compare `NaN` as unequal to everything, including itself;
`ordering.compare_float` is the total order, described below.
`to_int` truncates toward zero, so `to_int 3.9` is `3` and `to_int (neg. 3.9)`
is `-3`.  There is no implicit conversion: use `to_int` or `to_float`.

The module also provides the native floating-point functions and
`compare_float_total`; the `math` module re-exports the functions.

```marr
sqrt                : Float -> Float
cbrt                : Float -> Float
pow                 : Float -> Float -> Float
exp                 : Float -> Float
log                 : Float -> Float
log2                : Float -> Float
log10               : Float -> Float
sin                 : Float -> Float
cos                 : Float -> Float
tan                 : Float -> Float
asin                : Float -> Float
acos                : Float -> Float
atan                : Float -> Float
atan2               : Float -> Float -> Float
floor               : Float -> Int
ceil                : Float -> Int
round               : Float -> Int
trunc               : Float -> Int
compare_float_total : Float -> Float -> Int
```

## 10.2.2. Strings

```marr
++       : String -> String -> String
length   : String -> Int
is_empty : String -> Boolean
sub      : Int -> Int -> String -> String
split    : String -> String -> [String]
join     : String -> [String] -> String
trim     : String -> String
upper    : String -> String
lower    : String -> String
contains : String -> String -> Boolean
replace  : String -> String -> String -> String
starts_with : String -> String -> Boolean
ends_with   : String -> String -> Boolean
index_of    : String -> String -> Int
compare  : String -> String -> Int
chars    : String -> [String]
ord      : String -> {Error} Int
chr      : Int -> {Error} String
```

`++` concatenates.  `length` counts characters.  `sub start length s` drops
`start` characters and takes at most `length`; both numbers are clamped at
zero and a slice past either end is shorter rather than a failure.

`split separator s` splits on a literal separator; an empty separator returns
`[s]` rather than splitting into characters.  `join separator parts` is the
inverse.  `trim` removes leading and trailing whitespace.  `upper` and `lower`
are Unicode case mappings.

`contains needle haystack` tests for a substring.  `replace from to s`
replaces every occurrence; an empty `from` returns `s` unchanged.  `==` and
`!=` from `Conv` compare text.
`is_empty s` is `length s` equal to zero.  `starts_with prefix s` and
`ends_with suffix s` test the ends of a string.  `index_of needle haystack` is
the code-point offset of the first occurrence, or `-1` when there is none; an
empty needle is at `0`.  `chars s` returns one string per code point, each a
single character.  `ord s` returns the code point of a one-character string,
and `chr n` builds
that string; each performs `Error` when its argument is not a character or a
Unicode code point.

`Strings::length` shares the unqualified spelling `length` with
`Arrays::length` and `Bytes::length`; when a module imports two of them
unqualified, alias one with `as`.

`compare a b` is the three-way order: `-1` when `a` sorts before `b`, `0` when
they are equal, `1` when `a` sorts after `b`.  The order is by Unicode code
point and case-sensitive; no normalisation is applied, so a composed accent and
a combining accent are different strings.  `Ordering.compare_string` wraps this
primitive.

## 10.2.3. Booleans

```marr
not  : Boolean -> Boolean
||   : Boolean -> Boolean -> Boolean
&&   : Boolean -> Boolean -> Boolean
and  : Boolean -> Boolean -> Boolean
or   : Boolean -> Boolean -> Boolean
^    : Boolean -> Boolean -> Boolean
nor  : Boolean -> Boolean -> Boolean
nand : Boolean -> Boolean -> Boolean
```

`||` and `&&` short-circuit: the second argument is not forced when the first
decides the result.  `and` and `or` are eager functions: both arguments are
forced left to right, even when the first one decides the result.  `^` is
exclusive or, and `nor`/`nand` are the negated connectives; `and`, `or`,
`nor` and `nand` are not short-circuiting.

## 10.2.4. Functions

```marr
id      : A -> A
const   : A -> B -> A
flip    : (A -> B -> `R C) -> B -> A -> `R C
compose : (B -> `R C) -> (A -> `R B) -> A -> `R C
apply   : (A -> `R B) -> A -> `R B
curry   : ((A, B) -> `R C) -> A -> B -> `R C
uncurry : (A -> B -> `R C) -> (A, B) -> `R C
```

`id x` is `x`; `const a b` is `a` and does not force `b`.  `flip f b a` is
`f a b`.  `compose g f x` is `g (f x)`.  `apply f x` is `f x`, which is useful
when a function is a value in a pipeline.  `curry` turns a pair-taking
function into two arguments and `uncurry` does the reverse.

All of these preserve the effect row of the function they are given: a
function that prints stays effectful when passed to `flip` or `apply`, and a
pure function stays pure.

## 10.2.5. Arrays

```marr
head   : [A] -> {Error} A
tail   : [A] -> {Error} [A]
empty  : [A] -> Boolean
length : [A] -> Int
map    : (A -> `R B) -> [A] -> `R [B]
filter : (A -> `R Boolean) -> [A] -> `R [A]
any    : (A -> `R Boolean) -> [A] -> `R Boolean
all    : (A -> `R Boolean) -> [A] -> `R Boolean
foldl  : (B -> A -> `R B) -> B -> [A] -> `R B
foldr  : (A -> B -> `R B) -> B -> [A] -> `R B
concat : [[A]] -> [A]
zip    : [A] -> [B] -> [(A, B)]
at     : [A] -> Int -> {Error} A
take    : Int -> [A] -> [A]
drop    : Int -> [A] -> [A]
prepend : A -> [A] -> [A]
append  : A -> [A] -> [A]
range   : Int -> Int -> Int -> {Error} [Int]
range.  : Float -> Float -> Float -> {Error} [Float]
```

`range start step bound` and `range. start step bound` return a finite array
whose bound is inclusive.  When the result is forced, `start`, `step` and
`bound` are evaluated once from left to right and checked before the array is
built: a zero step performs `Error`; for `Float`, `NaN` or either infinity in
any operand also performs `Error`.  A positive step walks upwards and a
negative step downwards while the value is within the bound; a direction
mismatch is empty and `start == bound` gives one element.  The checks are
catchable with `try` or `under Error`; there is no separate static rejection
of constant invalid ranges.  The `[start, step; bound]` literal is sugar for
the matching call and carries `Error`.

`last`, `reverse`, `find`, `find_index` and `index_of` are not native; they
are defined by the Mårran `array` module described below.

`head`, `tail` and `at` perform `Error` on an empty array or an
out-of-range index, so a caller can catch the failure instead of relying on a
diagnostic.  Test with `empty` or match on `[]` when the array may be empty.

`map` preserves order and applies the function eagerly.  `filter` keeps the
elements for which the predicate is `true`.  `any` is `false` and `all` is
`true` on an empty array, and both short-circuit: `any` stops at the first
`true` and `all` at the first `false`, so a predicate's effects are paid only
for the elements the walk reaches.  `foldl f z xs` is
`f (... (f z x1) x2) ...`; `foldr` associates from the right.  `concat`
flattens one level.  `zip` stops at the shorter array.

`at xs i` is zero-based.  `take n` and `drop n` clamp a negative count to zero
and a count past the end to the array's length.

An array is a value: these functions return new arrays and never change the
argument.  `prepend x xs` and `append x xs` return a new array with one element
in front of or after the elements of `xs`; both copy the array, so their cost is
the length of `xs`.  A loop that grows a result one element at a time should
build a `List` and convert it once with `List.to_array` instead, which does not
copy the whole result per element.

The representation is a contiguous vector, so `length` and `at` are O(1)
and `take`/`drop`/`head`/`tail` are slices; `map`, `filter`, `concat`, `zip`,
`prepend` and `append` copy the elements and are O(n).

## 10.2.6. Pairs

```marr
fst : (A, B) -> A
snd : (A, B) -> B
```

A pair is written `(a, b)` and its type `(A, B)`.  A tuple pattern in `match`
or `let` destructures it; `fst` and `snd` are the function forms.

## 10.2.7. Conversions and comparisons

```marr
show  : A -> String
parse : String -> {Error} A          //| requires `with [A]`
==    : A -> A -> Boolean
!=    : A -> A -> Boolean
===   : A -> A -> Boolean
!==   : A -> A -> Boolean
```

`show` returns the text `say`/`sayn` would print for the value.  A string is
shown without quotes, so `show 'abc'` is `abc`; an array is `[1, 2]`, a pair
is `(1, one)`, a record is `#{val x = 1; val y = 2}`, an enumeration is
`Some 5`, and a byte string is `[0x00, 0x0a, 0xff]`.

`parse with [T] text` builds a `T` from text.  The type argument is mandatory;
without it the checker does not know what to build.  The supported types are
`Int`, `Float`, `Boolean`, `String`, `Bytes`, `()`, arrays, pairs, records and
enumerations.  Text at the top level is read as a value literal:

```marr
parse with [Int] '42' //| 42
parse with [Float] '2.5' //| 2.5
parse with [Boolean] 'true' //| true
parse with [[Int]] '[1, 2]' //| [1, 2]
parse with [(Int, String)] '(1, "one")' //| (1, one)
parse with [P] '#{x = 1; y = "one"}' //| a record
parse with [Maybe#[Int]] 'Some 5' //| Some 5
parse with [Bytes] '[0x00, 0x0a]' //| [0x00, 0x0a]
```

A `Bytes` value is read only in the canonical `show` form: comma-separated,
lowercase, two-digit `0x` literals with optional whitespace.  Decimal,
one-digit and uppercase literals are errors, while `parse with [Int]` keeps
accepting decimal integers.

A top-level `String` is special: unquoted text is trimmed and returned as the
string, so `parse with [String] '  hello  '` is `hello`.  Inside an aggregate a
string is quoted.  A record accepts both `x = 1` and `val x = 1`; its field
set must match the type exactly, and a missing or extra field is `Error`.  An
enumeration writes its constructor without `#`: `Some 5`, `None`.  Malformed
text, an unknown constructor, the wrong number of fields and a type variable
whose representation is unavailable all perform `Error` (`E0020` when
uncaught).

`==` compares structure: two separately built `Some 5` values are equal, and
two records with equal fields are equal.  `===` compares the values themselves,
so `=== 1 1` is `false`: the two `1` literals are two different values even though
they are equal.  `!=` and `!==` are the corresponding negations.  Use `==` unless
identity is really what the program means.

## 10.2.8. Memory

```marr
force : A -> A
whnf  : A -> A
```

Mårran evaluates arguments lazily.  `force` follows a value to its complete
value, including the components of arrays, pairs, records and enumerations.
`whnf` follows only the outermost thunk, leaving the components lazy.  Both
return the same value they were given; a program needs them only when it must
control when a computation happens.

## 10.2.9. Output

These are operations of the effect `Output`:

```marr
say      : A -> {Output} ()
sayn     : A -> {Output} ()
trace    : String -> A -> {Output} A
esay     : A -> {Output} ()
esayn    : A -> {Output} ()
```

`say` writes the value and `sayn` writes it followed by a newline.  Both use
the same renderer as `show`: a string is written without quotes, an array as
`[1, 2]`, a pair as `(1, one)`, and an enumeration as `Some 5`.  `esay` and
`esayn` render the same way to standard error; they are still the `Output`
effect, not a separate row.

`trace label value` writes `label: value` and returns `value` unchanged.  It
is a debugging aid; the label is ordinary text and the printed value is the
forced value, not a thunk.

A program that prints names `Output` in its row.  `main` is no exception.

## 10.2.10. Input

These are operations of the effect `Input`:

```marr
read_string    : () -> {Input} String
read_int       : () -> {Input} Int
read_float     : () -> {Input} Float
read_boolean   : () -> {Input} Boolean
input_eof      : () -> {Input} Boolean
read_all       : () -> {Input} String
read_all_lines : () -> {Input} [String]
```

`read_string`, `read_int`, `read_float` and `read_boolean` each consume one
line.  `read_string` returns the line as text, without interpreting quotes;
`read_int`, `read_float` and `read_boolean` parse the line as the
corresponding literal and report a malformed line as a run-time diagnostic.
Reading past the end of the input is also a diagnostic (`E0020` at the program
level), not an empty value.

`input_eof` blocks until input has a byte or reaches end of file, so a line
loop can stop without turning EOF into `Error`.  `read_all` returns the rest of
the input unchanged and strictly, without normalising line endings; at EOF it
is `""`.  It consumes the remaining input, so it is not mixed with `read_int`
in the same program.

`read_all_lines` reads the rest of the input and returns its lines in order,
without the newline at the end of each.  It is one native operation, so it does
not keep an interpreter frame per line: a file of hundreds of thousands of
lines is read in linear time and in space proportional to its text, while a
loop over `read_line_opt` keeps a frame per line.  The standard library exposes
it as `Io.read_lines`; there is no native operation called `read_lines`,
because that name belongs to the library and a program that imports both the
native scope and `io` would see it twice.

## 10.2.11. Random

These are operations of the effect `Random`:

```marr
random_int     : Int -> Int -> {Random} Int
random_float   : () -> {Random} Float
random_boolean : () -> {Random} Boolean
random_string  : Int -> {Random} String
random_seed    : Int -> {Random} ()
```

`random_int low high` is inclusive of both bounds; a reversed range (`low >
high`) is a program error with code `E0020`, not a catchable `Error`.  The
`random` source module checks the bounds before calling the native operation,
so its `random_int` reports a reversed range as `Error`.  `random_float` is in
`[0, 1]`.  `random_string n` returns `n` printable ASCII characters (codes 32
to 126); a non-positive length returns `""`.  `random_seed n` resets the
process generator, so two runs that seed with the same number produce the same
sequence.  Without a seed the values are not reproducible across runs.

## 10.2.12. Time

These are operations of the effect `Time`:

```marr
ms                  : () -> {Time} Int
monotonic_ms        : () -> {Time} Int
unix_ms             : () -> {Time} Int
local_offset_minutes : () -> {Time} Int
sleep                    : Int -> {Time} ()
```

`ms` returns CPU time in milliseconds, not wall-clock time.
`monotonic_ms` is a non-decreasing clock with an arbitrary zero, for
measuring durations.  `unix_ms` is wall-clock milliseconds since
1970-01-01T00:00:00Z.  `local_offset_minutes` is the host's current UTC
offset, including daylight saving, in minutes east of UTC.  `sleep n` pauses
for `n` microseconds.

## 10.2.13. Environment

These are operations of the effect `Env`:

```marr
get_env   : String -> {Env} String
set_env   : String -> String -> {Env} ()
env_has   : String -> {Env} Boolean
unset_env : String -> {Env} ()
env_names : () -> {Env} [String]
```

`get_env name` returns the process environment variable, or the empty string
when it is not set.  `set_env name value` changes the process environment for
the rest of the run.  `env_has name` distinguishes "unset" from "set to the
empty string", which `get_env` cannot.  `unset_env name` removes a variable,
and `env_names ()` returns the names the host reports in no specified order.

## 10.2.14. Files

These are operations of the effect `File`:

```marr
read_file        : String -> {File; Error} String
write_file       : String -> String -> {File; Error} ()
append_file      : String -> String -> {File; Error} ()
exists      : String -> {File} Boolean
is_file     : String -> {File} Boolean
is_dir      : String -> {File} Boolean
walk        : String -> {File; Error} [String]
delete_file      : String -> {File; Error} ()
list_directory   : String -> {File; Error} [String]

read_bytes       : String -> {File; Error} Bytes
write_bytes      : String -> Bytes -> {File; Error} ()
append_bytes     : String -> Bytes -> {File; Error} ()
rename_file      : String -> String -> {File; Error} ()
make_directory   : String -> {File; Error} ()
make_directory_all : String -> {File; Error} ()
remove_directory : String -> {File; Error} ()
size        : String -> {File; Error} Int
modified_ms : String -> {File; Error} Int
```

Paths are ordinary `String`s and are resolved by the host against the current
working directory.  `read_file` returns the whole file as text; `write_file`
replaces it; `append_file` adds to the end.  `exists` is total and returns
`false` for a path the system cannot inspect; `is_file` and `is_dir`
are the total tests of the path's kind.  `walk root` returns every regular
file below `root` recursively, in a stable sorted order, with `root` as the
path prefix; a symbolic link to a file is reported as a file, a symbolic link
to a directory is skipped, and the walk never descends into a link, so a link
cycle cannot hang it.  `delete_file` removes a file, and `list_directory`
returns its entries in the order the host reports.

The byte operations read and write `Bytes`.  `Bytes.of_array` converts an
integer array whose elements are all in 0–255, performing `Error` otherwise;
`Bytes.check` reports an out-of-range element as `Left` instead.  `rename_file` moves a file within the
host.  `make_directory` fails if the directory already exists;
`make_directory_all` creates the parents and succeeds if it is already there.
`remove_directory` removes only an empty directory.  `size` is in bytes,
and `modified_ms` is milliseconds since the Unix epoch.

Every operation that can fail performs `Error` as well as `File`, so a program
can catch a missing file with `try` or `under Error`.  `exists` and `File`
itself stay in the row even when the operation succeeds.

## 10.2.15. Process

These are operations of the effect `Process`:

```marr
run    : String -> [String] -> {Process; Error} (Int, (String, String))
run_in : String -> [String] -> String -> {Process; Error} (Int, (String, String))
run_with_stdin : String -> [String] -> String -> {Process; Error} (Int, (String, String))
run_bytes    : String -> [String] -> {Process; Error} (Int, (Bytes, Bytes))
run_bytes_in : String -> [String] -> String -> {Process; Error} (Int, (Bytes, Bytes))
```

`run command args` runs the command directly, not through a shell, waits
for it and captures both streams.  The result is `(code, (stdout, stderr))`;
code `0` is success.  `run_in command args cwd` also sets the working
directory; an empty `cwd` inherits the current one.
`run_with_stdin command args input` writes the UTF-8 encoding of
`input` to the child's standard input and closes it.  `run_bytes` and
`run_bytes_in` are the binary versions: they capture `Bytes` and do
not assume either stream is UTF-8.  Every child inherits the environment.

A missing executable, a bad working directory or a wait failure performs
`Error`; a non-zero exit is an ordinary result.  The call waits for the child
and captures its whole output, so it is not a streaming or interactive API.

## 10.2.16. Net

These are operations of the effect `Net`:

```marr
connect   : String -> Int -> {Net; Error} Int
listen    : String -> Int -> {Net; Error} Int
accept    : Int -> {Net; Error} (Int, (String, Int))
local_port : Int -> {Net; Error} Int
resolve   : String -> {Net; Error} [String]
send_bytes : Int -> Bytes -> {Net; Error} Int
recv_bytes : Int -> Int -> {Net; Error} Bytes
recv_all  : Int -> Int -> {Net; Error} Bytes
recv_line : Int -> Int -> {Net; Error} Bytes
peer_address : Int -> {Net; Error} (String, Int)
close     : Int -> {Net} ()
close_listener : Int -> {Net} ()
```

A handle is a raw `Int`; the Mårran `net` module wraps it in a transparent
record, and a program should use that module rather than the numbers.
`connect host port` resolves the host and opens a TCP connection;
`listen host port` binds and listens, where port `0` asks the host for an
ephemeral port that `local_port` reports.  `accept` blocks until a
client arrives and returns its handle and `(host, port)`.  `resolve`
returns numeric addresses.

`send_bytes` writes as much as the host accepts and returns the count;
`recv_bytes handle n` returns at most `n` bytes as `Bytes`, and an empty
value means the peer closed the connection.  `recv_all limit`
reads until the peer closes and performs `Error` when the stream is longer
than `limit`; `recv_line limit` returns one line without its terminating
LF (a CR before the LF is dropped) and performs `Error` when the line is
longer than `limit`.  `close` and `close_listener` are idempotent.
Every call except the two closes can perform `Error`; `net` turns that into
`Left`.  The operations block; there are no timeouts, no UDP and no TLS.

## 10.2.17. System

These are operations of the effect `System`:

```marr
args     : () -> {System} [String]
hostname : () -> {System} String
system   : String -> {System} Int
exit     : Int -> {System} A
```

`args ()` returns the program arguments after `--`, as an array; it is an
operation, not a constant, because reading the command line is something the
program does.  `hostname ()` returns the host name reported by the platform.

`system command` runs the command through the host shell and returns its exit
code (`0` for success).  Its standard output and standard error are captured
and discarded; only the code comes back, so use it for a command whose effect
is on the filesystem rather than for one whose text the program needs.

`exit n` ends the process immediately with code `n`.  It never returns; the
result type is the bottom type and stands for any expected result.  Code `0`
is success, and any other code is a failure as far as a shell is concerned.

## 10.2.18. Error

```marr
error  : String -> {Error} A
assert : Boolean -> String -> {Error} ()
try    : (() -> {Error | `R} A) -> (String -> `R A) -> `R A
```

`error message` abandons the computation and performs `Error`.  Its result can
stand for any type, because it never returns.  `assert condition message`
returns `()` when the condition is true and performs `error message` when it is
false; the type charges `Error` even on the success path, because the checker
does not know the condition's value.

`try body on_error` installs a handler for `Error` around `body`.  `body` is a
function of unit returning `A`; `on_error` is a function from the message to
`A`.  A normal result comes back unchanged, and an `error` goes to `on_error`.
The `Error` label is removed from the result's row; the rest of `body`'s row
is charged to `on_error` and to the caller.  A named function of one unit
argument is the convenient body:

```marr
funct risky () : {Error} Int = / 1 0

funct answer () : Int = try risky {msg = length msg}
```

A program that writes a handler with `under Error to ... handle | error msg =>
...` gets the same effect, with the operation syntax of chapter 15.

`Error` is the only built-in effect with a bottom handler: an uncaught `error`
becomes diagnostic `E0020` and stops the program.  A program may declare its
own `effect Error`, which shadows the built-in declaration for its scope.

## 10.2.19. FFI

The native module `FFI` holds the explicit conversions between Mårran's
arbitrary-precision `Int`/exact-decimal `Float` and the C scalar types of a
foreign boundary.  The C scalar types themselves (`CInt8`, `CInt16`, `CInt32`,
`CInt64`, `CUInt8`, `CUInt16`, `CUInt32`, `CUInt64`, `CSize`, `CFloat`,
`CDouble`) are built-in type names.

```marr
cint8_of_int   : Int -> {Error} CInt8      int_of_cint8   : CInt8 -> Int
cint16_of_int  : Int -> {Error} CInt16     int_of_cint16  : CInt16 -> Int
cint32_of_int  : Int -> {Error} CInt32     int_of_cint32  : CInt32 -> Int
cint64_of_int  : Int -> {Error} CInt64     int_of_cint64  : CInt64 -> Int
cuint8_of_int  : Int -> {Error} CUInt8     int_of_cuint8  : CUInt8 -> Int
cuint16_of_int : Int -> {Error} CUInt16    int_of_cuint16 : CUInt16 -> Int
cuint32_of_int : Int -> {Error} CUInt32    int_of_cuint32 : CUInt32 -> Int
cuint64_of_int : Int -> {Error} CUInt64    int_of_cuint64 : CUInt64 -> Int
csize_of_int   : Int -> {Error} CSize      int_of_csize   : CSize -> Int
cfloat_of_float  : Float -> {Error} CFloat float_of_cfloat  : CFloat -> Float
cdouble_of_float : Float -> {Error} CDouble float_of_cdouble : CDouble -> Float
```

The integer converters check the range of the target C type and perform
`Error` for an out-of-range value.  The float converters accept every
`Float` value, including `NaN` and the infinities, and round to the chosen
IEEE type (`CFloat` to single precision); their `Error` row is part of the
conversion interface and no float value fails it.  A C scalar value is
distinct from `Int` and `Float`; no implicit conversion happens at a foreign
call.  A `foreign` declaration maps
its library to `marr.av`'s `foreign.libs` entry of ABI version `1` and needs
the logical library name in `foreign.allow` or `--allow-foreign=NAME`.

## 10.3. Mårran modules

The modules below are source files, not part of the interpreter.  They are
imported by file name, without `@native`, and the header spells the module
with a capital:

```marr
import list [List] //| list.marr declares `module List`
import iter [of_array as iter_of_array]
import prelude [_] //| the types and small eliminators
```

A file next to the importer wins over the bundled copy, so a project can
replace a module without renaming it.  A selective import with `as` is the way
to keep two names that collide; the loader reports the collision rather than
choosing one.

### Ordering

```marr
import ordering [Ordering compare_int compare_float compare_string]
```

```marr
compare_int    : Int -> Int -> Ordering
compare_float  : Float -> Float -> Ordering
compare_string : String -> String -> Ordering

is_lt : Ordering -> Boolean
is_eq : Ordering -> Boolean
is_gt : Ordering -> Boolean

chain   : Ordering -> Ordering -> Ordering
reverse : Ordering -> Ordering
```

`Ordering` is the enum `LT`, `EQ`, `GT`, and the constructors come with the
type.  `compare_int` and `compare_float` use the native comparisons;
`compare_string` uses `Strings.compare`, which orders by Unicode code point,
case-sensitively and without normalisation, so the result does not depend on
the locale.  `compare_float` is total: `NaN` compares `EQ` with itself and
`GT` with every number, in the Java `Double.compare` style, so `NaN` is a
valid key in `Map#[Float]` and `Set#[Float]` and sorts after `+Inf`.  The native
`==` and `!=` from `Conv` keep the IEEE answers, so equality and ordering deliberately
disagree on `NaN`.  `chain a b` is `a` unless `a` is `EQ`, in which case it is `b`; it
orders by several fields in turn.  `reverse` swaps `LT` and `GT` and leaves
`EQ`.

`show` and `==` are structural: they print and compare `LT`, `EQ` and `GT`.

### Maybe

```marr
import maybe [Maybe Some None is_some map as map_maybe unwrap]
```

```marr
enum Maybe [T] | None | Some (val value T)
```

```marr
is_none : Maybe[A] -> Boolean
is_some : Maybe[A] -> Boolean

map         : (A -> `R B) -> Maybe[A] -> `R Maybe[B]
map_or      : B -> (A -> `R B) -> Maybe[A] -> `R B
map_or_else : (() -> `R B) -> (A -> `R B) -> Maybe[A] -> `R B

and_then : (A -> `R Maybe[B]) -> Maybe[A] -> `R Maybe[B]
or_else  : (() -> `R Maybe[A]) -> Maybe[A] -> `R Maybe[A]
flatten  : Maybe[Maybe[A]] -> Maybe[A]
filter   : (A -> `R Boolean) -> Maybe[A] -> `R Maybe[A]

unwrap         : Maybe[A] -> {Error} A
expect         : String -> Maybe[A] -> {Error} A
unwrap_or      : A -> Maybe[A] -> A
unwrap_or_else : (() -> `R A) -> Maybe[A] -> `R A

to_array : Maybe[A] -> [A]
```

`map` applies `f` to `Some x` and does not call it on `None`; the field is
lazy, so `f x` is forced only when the result is demanded.  `map_or default f`
returns the default on `None` without calling `f`; `map_or_else` takes the
default as a thunk and is the form to use when the default itself performs
effects.  `and_then` sequences a fallible step, `or_else` supplies a
replacement for `None`, `flatten` removes one layer of `Maybe`, and `filter`
turns `Some x` into `None` when the predicate is false.

`unwrap` and `expect` perform `Error`; `expect msg` uses `msg` as the message
and `unwrap` uses `cannot unwrap None`.  `unwrap_or` and `unwrap_or_else` do
not perform `Error`, because they have a default.  `to_array` is `[x]` or
`[]`.

The constructor field is named `value`; ordinary code matches with `#Some x`
and `#None`.  `show` and `==` are structural: they print and compare `Some 5`
and `None`.

### Either

```marr
import either [Either Left Right is_left is_right either map as map_either]
```

```marr
enum Either [L R] | Left (val value L) | Right (val value R)
```

```marr
is_left  : Either[L; R] -> Boolean
is_right : Either[L; R] -> Boolean

map          : (R -> `E C) -> Either[L; R] -> `E Either[L; C]
map_left     : (L -> `E C) -> Either[L; R] -> `E Either[C; R]
map_right    : (R -> `E C) -> Either[L; R] -> `E Either[L; C]
map_left_or  : C -> (L -> `E C) -> Either[L; R] -> `E C
map_right_or : C -> (R -> `E C) -> Either[L; R] -> `E C

and_then : (R -> `E Either[L; C]) -> Either[L; R] -> `E Either[L; C]
or_else  : (L -> `E Either[C; R]) -> Either[L; R] -> `E Either[C; R]
flatten  : Either[L; Either[L; R]] -> Either[L; R]

either : (L -> `E C) -> (R -> `E C) -> Either[L; R] -> `E C
bimap  : (L -> `E C) -> (R -> `E D) -> Either[L; R] -> `E Either[C; D]
swap   : Either[L; R] -> Either[R; L]

unwrap_left     : Either[L; R] -> {Error} L
unwrap_right    : Either[L; R] -> {Error} R
expect_left     : String -> Either[L; R] -> {Error} L
expect_right    : String -> Either[L; R] -> {Error} R
unwrap_left_or  : L -> Either[L; R] -> L
unwrap_right_or : R -> Either[L; R] -> R

to_maybe      : Either[L; R] -> Maybe[R]
to_maybe_left : Either[L; R] -> Maybe[L]
of_maybe      : L -> Maybe[R] -> Either[L; R]
```

`Either` is right-biased: `map` is `map_right`, and `and_then` continues only
on `Right`.  `map_left` and `map_right` stay available when the bias should
not be hidden.  `either on_left on_right` is the eliminator, `bimap` maps both
sides and `swap` exchanges them.  `or_else` continues on `Left`, and
`flatten` collapses `Either[L; Either[L; R]]`, which requires both error
types to be the same.

`to_maybe` keeps the right value and `to_maybe_left` the left one;
`of_maybe err` turns `None` into `Left err`.  `unwrap_*` and `expect_*`
perform `Error`; the `_or` variants return a default without effects.  The
fixed texts are `cannot unwrap Right as Left` and `cannot unwrap Left as
Right`.

The field is named `value`; `show` and `==` are structural and print `Left x`
or `Right y`.

### Prelude

```marr
import prelude [_]
```

`prelude` re-exports the types, their constructors and the small unambiguous
eliminators in one import:

- `Maybe`, `Some`, `None`, `is_none`, `is_some`;
- `Either`, `Left`, `Right`, `is_left`, `is_right`, `either`;
- `Ordering`, `LT`, `EQ`, `GT`, `compare_int`, `compare_float`,
  `compare_string`, `is_lt`, `is_eq`, `is_gt`.

It deliberately omits `map`, `filter`, `unwrap`, `expect`, `and_then`,
`or_else` and `flatten`, because those names mean different things in `Maybe`,
`Either`, `List`, `Iter` and `Arrays`.  Import the module that owns the
meaning, with `as` when two of them meet.

### Array

```marr
import array [last reverse find find_index index_of init make is_empty range range.]
```

`array` is a facade over the native `Arrays` module.  It re-exports `length`,
`empty`, `head`, `tail`, `map`, `filter`, `any`, `all`, `foldl`, `foldr`,
`concat`, `zip`, `at`, `take`, `drop`, `prepend`, `append`, `range` and
`range.` with their native signatures and behaviour, and adds:

```marr
last       : [A] -> {Error} A
reverse    : [A] -> [A]
is_empty   : [A] -> Boolean
find       : (A -> `R Boolean) -> [A] -> `R Maybe[A]
find_index : (A -> `R Boolean) -> [A] -> `R Maybe[Int]
index_of   : A -> [A] -> Maybe[Int]
init       : Int -> A -> [A]
make       : Int -> (Int -> `R A) -> `R [A]
```

`last xs` is ``at xs (len xs `-` 1)``, so an empty array performs `Error`.
`reverse` reverses in linear time through the list representation.
`is_empty` is the `empty` predicate under the list-compatible name.
`find` returns the first element that satisfies the predicate and stops
there; `find_index` returns its index; `index_of x xs` uses structural `==`.
The predicate's row is the row of the call, and a match stops the walk, so a
predicate that performs an effect pays only for the elements it visited.
`init n x` is eager and total: `n <= 0` is `[]` without evaluating `x`, and
otherwise it evaluates `x` once to WHNF and stores that same value/cell in
every element.  `make n f` is eager and total: it calls `f` with `0 .. n-1` in
order, forcing each result to WHNF before the next call, and carries the
callback's row `` `R ``.  Neither constructor introduces `Error`.

Importing the unqualified names of both `@native Arrays [_]` and `array [_]`
brings `map`, `filter`, `foldl` and the rest twice; keep one spelling, or alias
the module whose names you do not mean.  The same applies to `list` and `iter`,
which also define `map` and `filter`.

### List

```marr
import list [List Nil Cons of_array to_array map as list_map]
```

```marr
enum List [T] | Nil | Cons (val x T) (val l List#[T])
```

```marr
is_empty  : List[A] -> Boolean
cons      : A -> List[A] -> List[A]
singleton : A -> List[A]
init      : Int -> A -> List[A]
make      : Int -> (Int -> `R A) -> `R List[A]

head   : List[A] -> Maybe[A]
tail   : List[A] -> Maybe[List[A]]
length : List[A] -> Int

map    : (A -> `R B) -> List[A] -> `R List[B]
filter : (A -> `R Boolean) -> List[A] -> `R List[A]
foldl  : (B -> A -> `R B) -> B -> List[A] -> `R B
foldr  : (A -> B -> `R B) -> B -> List[A] -> `R B

append  : List[A] -> List[A] -> List[A]
concat  : List[List[A]] -> List[A]
reverse : List[A] -> List[A]

take : Int -> List[A] -> List[A]
drop : Int -> List[A] -> List[A]
zip  : List[A] -> List[B] -> List[(A, B)]

any  : (A -> `R Boolean) -> List[A] -> `R Boolean
all  : (A -> `R Boolean) -> List[A] -> `R Boolean
find       : (A -> `R Boolean) -> List[A] -> `R Maybe[A]
find_index : (A -> `R Boolean) -> List[A] -> `R Maybe[Int]
index_of   : A -> List[A] -> Maybe[Int]
elem       : A -> List[A] -> Boolean

to_array : List[A] -> [A]
of_array : [A] -> List[A]
```

`head` and `tail` are total and return `Maybe`, so an empty list is not an
error.  `map`, `filter`, `take`, `drop` and `zip` are productive: they do not
need the whole spine.  `length`, `append`, `concat`, `reverse`, `to_array`
and `foldl` are strict in the whole spine.

`init n x` and `make n f` are the eager list constructors: `n <= 0` is `Nil`
without evaluating `x` or `f`; otherwise `init` evaluates `x` once to WHNF and
shares that value/cell in every element, while `make` calls `f` with
`0 .. n-1` from left to right, forcing each result and carrying its row `` `R ``.
Neither constructor introduces `Error`.

`take n` with `n <= 0` is `Nil`, and `drop n` with `n <= 0` is the original
list; `iter` follows the same convention.  `zip` stops at the shorter list.
`find_index` returns the position of the first matching element, and
`index_of x l` uses structural `==`; `elem` compares with structural `==`; use
`set` when membership should follow a comparator.

`filter` visits the elements from left to right, so the effects of the
predicate happen in that order.  `foldl` associates to the left and `foldr` to
the right; both carry the row of the function, and `foldr` can stop early when
the function short-circuits.  `of_array` walks the array and builds the list.
`to_array` walks the list once, gathers the elements into chunks of 64 and
concatenates the chunks, so its cost is linear (the append copies at most 63
elements per element, not the whole result).

`show` and `==` are structural, so `of_array [1, 2]` prints as
`Cons 1 Cons 2 Nil` and compares element by element.

### Iter

```marr
import iter [Iter of_array repeat take to_array]
```

```marr
enum Iter [T] | Done | Yield (val item T) (val rest Iter#[T])
```

```marr
of_array    : [A] -> Iter[A]
repeat      : A -> Iter[A]
init        : Int -> A -> Iter[A]
make        : Int -> (Int -> `R A) -> `R Iter[A]
iterate     : (A -> A) -> A -> Iter[A]
cycle       : Iter[A] -> Iter[A]

map          : (A -> `R B) -> Iter[A] -> `R Iter[B]
filter       : (A -> `R Boolean) -> Iter[A] -> `R Iter[A]
take         : Int -> Iter[A] -> Iter[A]
drop         : Int -> Iter[A] -> Iter[A]
take_while   : (A -> `R Boolean) -> Iter[A] -> `R Iter[A]
drop_while   : (A -> `R Boolean) -> Iter[A] -> `R Iter[A]
zip          : Iter[A] -> Iter[B] -> Iter[(A, B)]
chain        : Iter[A] -> Iter[A] -> Iter[A]
enumerate    : Iter[A] -> Iter[(Int, A)]
enumerate_from : Int -> Iter[A] -> Iter[(Int, A)]

to_array : Iter[A] -> [A]
foldl    : (B -> A -> `R B) -> B -> Iter[A] -> `R B
any      : (A -> `R Boolean) -> Iter[A] -> `R Boolean
all      : (A -> `R Boolean) -> Iter[A] -> `R Boolean
find     : (A -> `R Boolean) -> Iter[A] -> `R Maybe[A]
```

`Iter` is a lazy stream: `Yield x rest` carries one element and the rest of
the stream, and `Done` ends it.  `repeat x` is infinite, so it is useful only
through the productive operations; `take 3 (repeat 7)` terminates.  `iterate f
a` is `a`, `f a`, `f (f a)`, ... forever.  `cycle it` repeats a finite
iterator forever; `cycle` of `Done` is `Done`, not a busy loop.

`init n x` and `make n f` are lazy: forcing the iterator to WHNF forces only
`n` and yields `Done` for `n <= 0` or a `Yield` otherwise.  `init` forces `x`
when the first item is demanded and reuses that one evaluated value/cell for
every later item; `make` calls `f i` only when item `i` is demanded, in order,
and carries the callback's row `` `R ``.  Stopping before an item is demanded
never calls `f` for it.  Neither constructor introduces `Error`.

`map`, `filter`, `take`, `drop`, `take_while`, `drop_while`, `zip`, `chain`
and `enumerate` are productive.  `take n` with `n <= 0` is `Done`, and `drop
n` with `n <= 0` is the original stream; `drop` is strict in `n` and lazy in
the stream.  `take_while` stops before the first element that fails the
predicate; `drop_while` skips that prefix and keeps the first failure.
`zip` stops at the shorter stream, and `chain a b` yields all of `a` and then
all of `b` without an intermediate array.  `enumerate` pairs each item with
its zero-based position, and `enumerate_from n` starts at `n`.

`to_array` and `foldl` need the whole stream and diverge on an infinite one.
`any` stops at the first `true`, `all` at the first `false`, and `find` at the
first match, because `||` and `&&` short-circuit; on an infinite stream those
three terminate only when they find their answer.  A predicate's effects are
paid only for the elements the walk reaches.

`show` and `==` are structural, so a finite stream prints as
`Yield 1 Yield 2 Done`; do not use them on an infinite one.

### Map

```marr
import ordering [compare_int]
import map [Map empty singleton of_array to_array lookup insert]
```

```marr
type Map [K V] = #{val cmp K -> K -> Ordering; val m [K, V]}
```

The value is a sorted array of pairs with no duplicate keys, plus the key
comparator.  The record is transparent in this release: its fields are
visible, and a later release makes it opaque.  A function field has no
structural `show` or `==`,
so the module exports `show` and `equal`; `show` prints the sorted array of
pairs, and `equal` compares the arrays and ignores the comparator functions.

```marr
empty     : (K -> K -> Ordering) -> Map[K; V]
singleton : (K -> K -> Ordering) -> K -> V -> Map[K; V]

insert : K -> V -> Map[K; V] -> Map[K; V]
lookup : K -> Map[K; V] -> Maybe[V]
member : K -> Map[K; V] -> Boolean
delete : K -> Map[K; V] -> Map[K; V]

size     : Map[K; V] -> Int
is_empty : Map[K; V] -> Boolean
keys     : Map[K; V] -> [K]
values : Map[K; V] -> [V]

to_array : Map[K; V] -> [(K, V)]
of_array : (K -> K -> Ordering) -> [(K, V)] -> Map[K; V]

map    : (K -> V -> `R W) -> Map[K; V] -> `R Map[K; W]
filter : (K -> V -> `R Boolean) -> Map[K; V] -> `R Map[K; V]
fold   : (B -> K -> V -> `R B) -> B -> Map[K; V] -> `R B

union : Map[K; V] -> Map[K; V] -> Map[K; V]

show  : Map[K; V] -> String
equal : Map[K; V] -> Map[K; V] -> Boolean
```

`empty`, `singleton` and `of_array` take the comparator; the other operations
read it from the value.  `insert` replaces the value of an existing key and
keeps the array sorted; `lookup` returns `Some v` or `None`, and `member` is
`is_some (lookup k m)`.  `delete` is a no-op for a missing key.  `is_empty` is `size` equal to zero.
`keys`,
`values`, `to_array` and `fold` visit entries in ascending key order.

`of_array cmp pairs` sorts the pairs once and keeps the last value written for
a duplicate key, matching `insert`.  `map f m` applies `f` to every value and
keeps the key order; `filter p` keeps the pairs whose predicate is true.  Both
produce a sorted result, and the row of `f` or `p` is paid at the call.
`fold` folds in ascending key order.

`union a b` starts from `b` and inserts the pairs of `a` that are not already
present, so `b` wins on a duplicate key and the result keeps `b`'s comparator.
When the two maps use different comparators, the result is ordered by `b`'s.

`show m` is the native `show` of the array, for example `[(1, a), (2, b)]`.
`equal a b` compares those arrays element by element, so two maps built with
different comparators are equal when their arrays happen to match.  Do not use
the native `show` or `==` on a `Map`: `show` includes the comparator field
(`#{val cmp = compare_int; val m = [(1, a)]}`) and `==` compares the function
values, so two maps with the same entries are not equal.  Use `map::show` and
`map::equal` instead; a file that imports `@native Conv` must alias them
(`import map [show as map_show, equal as map_equal]`).

The array is sorted and the native array is a contiguous vector, so
`lookup` and `member` are O(log n) comparisons and `size` and `to_array` are
O(1).  `insert` takes O(log n) comparisons plus O(n) for the array
concatenation.  `delete` walks the array and rebuilds the surviving suffix with
a concatenation at each step on the way back, so it is O(n) for a key near the
front and O(n²) in the worst case (near the end or when the key is absent).
`of_array` sorts once
and removes adjacent duplicates, so it is O(n log n).  `union`, `filter` and
`map` are O(n²) in the worst case: `union` and `filter` insert entries one by
one, while `map` prepends each mapped pair with an array concatenation before
reversing the result.  `keys`, `values`, `fold`, `show` and `equal` are O(n).  The comparator is a function value, so it is never
compared or serialised.  Equality of two maps is array equality and ignores
the comparator field.

### Set

```marr
import ordering [compare_int]
import set [Set empty singleton of_array to_array member insert]
```

```marr
type Set [T] = #{val cmp T -> T -> Ordering; val ts [T]}
```

`Set` is the key-only counterpart of `Map`: a sorted array of distinct values
plus the comparator.  The same transparency and the same `show`/`equal`
functions apply.

```marr
empty     : (T -> T -> Ordering) -> Set[T]
singleton : (T -> T -> Ordering) -> T -> Set[T]

insert : T -> Set[T] -> Set[T]
member : T -> Set[T] -> Boolean
delete : T -> Set[T] -> Set[T]

size     : Set[T] -> Int
is_empty : Set[T] -> Boolean
to_array : Set[T] -> [T]
of_array : (T -> T -> Ordering) -> [T] -> Set[T]

union        : Set[T] -> Set[T] -> Set[T]
intersection : Set[T] -> Set[T] -> Set[T]
difference   : Set[T] -> Set[T] -> Set[T]
subset       : Set[T] -> Set[T] -> Boolean

map    : (U -> U -> Ordering) -> (T -> `R U) -> Set[T] -> `R Set[U]
filter : (T -> `R Boolean) -> Set[T] -> `R Set[T]
fold   : (B -> T -> `R B) -> B -> Set[T] -> `R B

show  : Set[T] -> String
equal : Set[T] -> Set[T] -> Boolean
```

`insert` ignores a value that is already present.  `is_empty` is `size` equal
to zero.  `of_array` sorts once and
collapses adjacent duplicates; the first occurrence wins, matching `insert`.
`union a b` starts from `a` and inserts every element of `b`, so the result
keeps `a`'s comparator.  `intersection a b` and `difference a b`
walk `a` and test membership in `b` with `b`'s comparator, while the result
keeps `a`'s comparator; `subset a b` checks every element of `a` against `b`
in the same way.  That is what makes the operations meaningful when the two
sets were built with different comparators.

`map cmpU f s` needs the comparator for the result type, because two distinct
inputs may map to the same value and the result must stay sorted; the first
mapped occurrence wins and later duplicates collapse.  `filter p` keeps the
elements whose predicate is true, and `fold` visits in ascending order.  Both
carry the row of the function and pay it at the call.

`show s` prints the sorted array, for example `[1, 2, 3]`.  `equal a b`
compares the arrays and ignores the comparators.  As with `Map`, the native
`show` includes the comparator field and the native `==` compares the function
values, so use `set::show` and `set::equal` when the native names are in
scope.

The costs are: O(1) for the constructors, `size` and `to_array`; O(log n)
comparisons for `member`; O(n) for `fold`, `show` and `equal`; O(n log n)
comparisons for `of_array`, `intersection`, `difference` and `subset`; O(n³)
in the worst case for `union`, `map` and `filter`, because each calls `insert`
once per element and a single `insert` can take O(n²).  `insert` and `delete`
walk the sorted array and rebuild the rest with a concatenation at each step
on the way back, so they are O(n) near the front and O(n²) in the worst case
(near the end or when the value is absent).

### Text

```marr
import text [
  length
  is_empty
  append
  concat
  split
  join
  sub
  trim
  upper
  lower
  contains
  replace
  starts_with
  ends_with
  index_of
  chars
  lines
  words
  repeat
  pad_left
  pad_right
  compare
]
```

```marr
length : String -> Int
is_empty : String -> Boolean

append : String -> String -> String
concat : [String] -> String
split : String -> String -> [String]
join : String -> [String] -> String

sub : Int -> Int -> String -> String
trim : String -> String
upper : String -> String
lower : String -> String

contains : String -> String -> Boolean
replace : String -> String -> String -> String
starts_with : String -> String -> Boolean
ends_with : String -> String -> Boolean
index_of : String -> String -> Maybe[Int]

chars : String -> [String]
lines : String -> [String]
words : String -> [String]

repeat : Int -> String -> String
pad_left : Int -> String -> String -> String
pad_right : Int -> String -> String -> String

compare : String -> String -> Ordering
```

`text` is a total layer over `Strings` for the operations that a program
usually wants.  `length` counts Unicode code points.  `sub start len` drops
what falls outside the string instead of failing.

`split sep s` splits on every occurrence of `sep`; `split "" s` is `[s]`,
and `join` is its inverse.  `index_of needle hay` is the code-point index of
the first match, or `None`; an empty needle matches at `0`.  `chars` gives one
string per code point.

`lines` splits on `\n`, removes a trailing `\r` from each line, and drops one
trailing newline rather than adding an empty last line; `lines ""` is `[]`.
`words` splits on runs of space, tab, CR and LF and drops the empty pieces.
`trim`, `upper` and `lower` are locale-independent.

`repeat n s` is `""` for a non-positive `n`.  `pad_left width fill s` repeats
and truncates `fill` to the missing width; a fill of `""` cannot widen the
string.  `pad_right` is the mirror.  `compare` is the native code-point order
that `ordering.compare_string` also uses.

`replace` collides with the native `Strings.replace`, so a file that imports
both spells the import with `as`.

A `String` is a sequence of code points, so `length` walks it and is O(n);
`is_empty` is O(1).  `append` and `join` copy their input, and `split`,
`chars` and `lines` allocate one array element per piece.  `index_of` scans
the haystack for the needle (O(n) in the haystack, O(n·m) in the worst case)
and `repeat n s` builds `n` pieces and joins them once, O(n · length s).
`pad_left` and `pad_right` build one padded string, and `sub` copies the
result.

### Bytes

```marr
import bytes [
  Bytes
  empty
  length
  at
  slice
  concat
  repeat
  append
  find
  split
  starts_with
  of_array
  to_array
  is_byte
  check
  compare
  ends_with
]
```

```marr
empty : Bytes
length : Bytes -> Int

at : Bytes -> Int -> {Error} Int
slice : Int -> Int -> Bytes -> Bytes
concat : [Bytes] -> Bytes
repeat : Int -> Bytes -> Bytes

append : Bytes -> Bytes -> Bytes
find : Bytes -> Bytes -> Int
split : Bytes -> Bytes -> [Bytes]
starts_with : Bytes -> Bytes -> Boolean

of_array : [Int] -> {Error} Bytes
to_array : Bytes -> [Int]

is_byte : Int -> Boolean
check : [Int] -> Either[String; Bytes]
compare : Bytes -> Bytes -> Ordering
ends_with : Bytes -> Bytes -> Boolean
```

`Bytes` is opaque and immutable, backed by one contiguous buffer.  `of_array`
packs a checked `[Int]`; an element outside 0–255 performs `Error`.
`to_array` is the explicit way back to `[Int]` and copies, so mutating either
side cannot affect the other.  `show` prints the canonical form with lowercase,
two-digit hex literals:

```marr
show (of_array [0, 10, 255]) //| [0x00, 0x0a, 0xff]
show (of_array []) //| []
```

The native `Bytes` module offers the same operations: `empty`, `length`,
`at`, `slice`, `concat`, `repeat`, `of_array`, `to_array`, `compare`,
`append`, `find`, `split` and `starts_with`; this module is the
convenient surface over them.  `empty` is a module constant (`Bytes::empty` in
the native module) of type `Bytes`, so it is written without `()`.

`parse with [Bytes]` accepts exactly that form: a bracketed, comma-separated
list of `0x00`–`0xff`; whitespace is allowed, while decimal, one-digit and
uppercase literals are errors.  `show` followed by `parse` therefore
round-trips.  `==` compares the contents and `===` is identity, like `String`
and `Int`.

`empty` is the zero-length constant.  `length` is O(1).  `at` performs `Error` outside the range.
`slice start len` is total and clamps both ends; a slice shares its buffer, so
a small long-lived slice can retain a larger one.  `concat` joins the parts
into one new buffer, and `repeat n bs` is `empty` for a non-positive `n`.
`append a b` is `concat [a, b]` in one call.  `find needle hay` is the byte
offset of the first match, or `-1`; an empty needle matches at `0`.
`split sep hay` splits on every occurrence and `split empty hay` is
`[hay]`; `starts_with prefix hay` tests a prefix.  These search the bytes
directly, so a protocol whose frame marker is not text does not have to decode
UTF-8 first.

`is_byte n` tests one integer.  `check xs` returns the first element outside
0–255 as `Left "byte at index i is not in 0..255"`, and otherwise calls
`of_array`.  `compare` is lexicographic over unsigned bytes with the shorter
prefix first.  `ends_with suffix hay` tests whether `hay` ends with `suffix`.  `check` is the boundary to use for integers that come from
outside; `encoding` returns valid bytes by construction.

### Encoding

```marr
import encoding [
  encode_utf8
  decode_utf8
  encode_hex
  decode_hex
  encode_base64
  decode_base64
  encode_base64url
  decode_base64url
]
```

```marr
encode_utf8 : String -> Bytes
decode_utf8 : Bytes -> Either[String; String]

encode_hex : Bytes -> String
decode_hex : String -> Either[String; Bytes]

encode_base64 : Bytes -> String
decode_base64 : String -> Either[String; Bytes]
encode_base64url : Bytes -> String
decode_base64url : String -> Either[String; Bytes]
```

`encode_utf8` emits the shortest form for every code point.  `decode_utf8`
rejects a truncated sequence, an overlong form, a surrogate and a code point
above `U+10FFFF`, naming the byte offset.

`encode_hex` writes lowercase ASCII; `decode_hex` accepts either case and
rejects an odd length or a character outside `0-9a-fA-F` with the offset.
Base64 uses the standard alphabet and `=` padding.  The URL-safe form uses
`-` and `_` and omits padding.  Both decoders accept missing padding when the
remaining length is unambiguous, and reject an invalid character, a bad length
and non-zero unused bits.

Every decoder is total and returns `Left message`; the encoders cannot fail.
The implementation uses division and modulo by constants, because the
language has no bitwise operators.  `encode_utf8` and `decode_utf8` pass
through an `[Int]` of code points, so they allocate proportional to the input
and pay a handler per arithmetic or indexing step; `encode_hex`, `decode_hex`,
`encode_base64` and `decode_base64` are O(n) in the byte count.  Encoding a
large string piece by piece is therefore more expensive than one call, and
`decode_utf8` on a buffer that may be invalid should be kept at the edge, not
in an inner loop.

### Parse

```marr
import parse [parse_text parse_int parse_float parse_boolean parse_unit parse_or]
```

```marr
parse_text : String -> {Error} T
parse_int : String -> {Error} Int
parse_float : String -> {Error} Float
parse_boolean : String -> {Error} Boolean
parse_unit : String -> {Error} ()
parse_or : T -> String -> T
```

`parse_text` wraps the type-directed native `parse`.  The call writes its
type argument: `parse_text with [User] text`.  It accepts every shape that
`parse` accepts: the base types including `Bytes`, arrays, pairs, records and
enums.

`parse_int`, `parse_float`, `parse_boolean` and `parse_unit` are the concrete
spellings for callers that do not want the `with` form.  `parse_or default s`
returns the parsed value, or `default` when parsing performs `Error`; the
default is not forced when parsing succeeds and also needs a type argument:
`parse_or with [Int] 0 s`.

There is no `parse_either`: a handler around a lazy result catches only the
effects performed while the result is forced.  A caller that wants to catch
the diagnostic writes `under Error` itself.

### Format

```marr
import format [
  Builder
  empty
  text
  int
  float
  fixed
  boolean
  pad_left
  pad_right
  append
  concat
  build
  format
  sayf
  sayfn
]
```

```marr
opaque type Builder = [String]
```

```marr
empty : Builder
text : String -> Builder
int : Int -> Builder
float : Float -> Builder
fixed : Int -> Float -> Builder
boolean : Boolean -> Builder

pad_left : Int -> String -> Builder -> Builder
pad_right : Int -> String -> Builder -> Builder

append : Builder -> Builder -> Builder
concat : [Builder] -> Builder
build : Builder -> String

format : String -> [String] -> {Error} String
sayf : String -> [String] -> {Output; Error} ()
sayfn : String -> [String] -> {Output; Error} ()
```

`Builder` is opaque; inside the module it is a list of pieces, and `build`
joins them once in linear time.  `empty` is a module constant of type
`Builder`.
`int`, `float` and `boolean` use `show`, so a builder and `show` agree.
`fixed digits x` writes a finite `Float` with exactly `digits` decimal places,
rounding halves away from zero; a non-positive count means no fractional
digits, and `NaN`, `Infinity` and `-Infinity` keep their `show` spelling.
`pad_left width fill b` builds `b` first, then pads the text on the left to
`width` code points, repeating and truncating `fill` like `text.pad_left`;
`pad_right` is the mirror.

`append` concatenates the two piece arrays, so it copies both sides; building
a large builder by repeated `append` is quadratic.  Prefer one `concat` of the
pieces or a single `format` call.  `format` walks the template once,
accumulates the pieces on a list and joins them once, so it is linear in the
template and the output; the argument of `{}` is inserted as one piece and is
not copied per character.

`format template args` replaces `{}` with the arguments in order, `{{` with a
literal `{` and `}}` with a literal `}`.  Too few or too many arguments, and a
lone brace, are `Error` with the position.  `sayf` is `format` followed by
`say`, and `sayfn` uses `sayn`.

There is no date formatting in this release.

### Json

```marr
import json [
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

```marr
enum Json
| JNull
| JBool (val value Boolean)
| JNumber (val value Float)
| JString (val value String)
| JArray (val value [Json])
| JObject (val value [(String, Json)])
```

```marr
parse_json : String -> Either[String; Json]
show_json : Json -> String

field : String -> Json -> Either[String; Json]
index : Int -> Json -> Either[String; Json]

as_object : Json -> Either[String; [(String, Json)]]
as_array : Json -> Either[String; [Json]]
as_string : Json -> Either[String; String]
as_float : Json -> Either[String; Float]
as_int : Json -> Either[String; Int]
as_boolean : Json -> Either[String; Boolean]
```

`parse_json` accepts RFC 8259: `null`, `true`, `false`, numbers, strings with
the standard escapes and `\uXXXX` surrogate pairs, arrays and objects.  It
rejects trailing commas, comments, a leading `+`, a leading zero, an
unescaped control character and trailing input, with the offset in the
message.

`JNumber` stores a `Float`.  A finite number that is integral and small
enough for the `Int` conversion prints without a fractional part; other finite
numbers print with `show`; `NaN` and the infinities print as `null`.  Finite
values are kept as exact decimals, so an integer literal beyond the exact
range of a binary double is still exact, and `1e400` is a very large finite
value rather than an infinity.

An object preserves member order and duplicate keys; `field` returns the
first match.  A missing key, a non-object, a negative index and an index out
of range are `Left`.  `as_int` accepts only a finite integral number that
converts to `Int`.

`show_json` writes a compact value, escaping only what JSON requires.  It is
the inverse of `parse_json` for the values the parser produces.

### Csv

```marr
import csv [parse_csv show_csv]
```

```marr
parse_csv : String -> Either[String; [[String]]]
show_csv : [[String]] -> String
```

`parse_csv` reads RFC 4180.  A field is quoted when it starts with `"`; a
quoted field ends at the next undoubled `"`, and `""` inside it is one `"`.
A record ends at CRLF, LF or CR.  A quoted field may contain commas, CR and
LF.  Rows may differ in length, and a trailing newline adds no empty final
row.

An unclosed quoted field, a `"` inside an unquoted field and a control
character other than CR or LF are `Left` with the line and column.

`show_csv` quotes a field when it contains a comma, a quote, CR or LF, or
when it starts or ends with a space; a quote inside it is doubled.  It writes
CRLF between records and no trailing newline.

### Regex

```marr
import regex [Regex compile matches full_match find find_all replace]
```

```marr
type Regex = #{val source String; val program [Int]}
```

```marr
compile : String -> Either[String; Regex]

matches : Regex -> String -> Boolean
full_match : Regex -> String -> Boolean
find : Regex -> String -> Maybe[String]
find_all : Regex -> String -> [String]
replace : Regex -> String -> String -> String
```

The record is transparent in this release.  `source` is the pattern the
reader wrote and `program` is the compiled Thompson NFA; neither field is part
of the interface.  `compile` reports a syntax error with its offset.

The syntax is literals, `.` (any code point except `\n`), character classes
`[abc]`, ranges `[a-z]`, negation `[^...]`, the classes `\d`, `\w` and `\s`,
the escapes `\n \t \r \\ \- \. \* \+ \? \( \) \[ \] \{ \} \| \^ \$`,
grouping `(...)`, alternation `|`, `*`, `+`, `?`, counted repetition
`{n}`, `{n,}` and `{n,m}`, and the anchors `^` and `$`.

`\d` is an ASCII digit (`0-9`), `\w` is an ASCII word character
(`0-9A-Za-z_`) and `\s` is ASCII whitespace (`\t` through `\r` and space).
They are exactly the corresponding ranges, so they work inside and outside a
character class.  There are no uppercase complements (`\D`, `\W`, `\S`), no
flags and no capture groups, backreferences or lookaround.  An unescaped `{`
starts a counted repetition after an atom; in atom position it is a syntax
error, and a literal brace is written `\{`.  The counts are
decimal and capped at 1000, and an upper count below the lower count is a
syntax error.  Matching is leftmost-longest and uses a Thompson NFA, so it has
no catastrophic backtracking.  `matches` answers whether any substring
matches; `full_match` requires the whole string.  `find`, `find_all` and
`replace` work on code-point positions and use the leftmost-longest span.

The design spells the predicate `match`; `match` is a language keyword, so
the module exports it as `matches`.

### Math

```marr
import math [
  pi
  e
  sqrt
  cbrt
  pow
  exp
  log
  log2
  log10
  sin
  cos
  tan
  asin
  acos
  atan
  atan2
  floor
  ceil
  round
  trunc
  clamp
  sign
]
```

```marr
pi    : Float
e     : Float

sqrt  : Float -> Float
cbrt  : Float -> Float
pow   : Float -> Float -> Float
exp   : Float -> Float
log   : Float -> Float
log2  : Float -> Float
log10 : Float -> Float

sin   : Float -> Float
cos   : Float -> Float
tan   : Float -> Float
asin  : Float -> Float
acos  : Float -> Float
atan  : Float -> Float
atan2 : Float -> Float -> Float

floor : Float -> Int
ceil  : Float -> Int
round : Float -> Int
trunc : Float -> Int

clamp : Float -> Float -> Float -> Float
sign  : Float -> Ordering
```

The trigonometric functions use radians; `atan2 y x` is the two-argument
arctangent.  `pi` and `e` are module constants of type `Float`, written without
`()`.

`round` is nearest with ties away from zero; `floor`, `ceil` and `trunc` go
in the usual directions.  `Int` is arbitrary precision; a non-finite value,
or a finite value the host double cannot hold, is a runtime error rather than
a silent wrap.  `clamp lo hi x` returns `lo` when `x < lo`, `hi` when `x >
hi`, and `x` otherwise; if `lo > hi` it returns `lo`.  `sign x` is `LT` for a
negative number, `EQ` for zero and `GT` for a positive one; a `NaN` takes the
`GT` branch, as it does in the total order.

`sqrt` of a negative number and `log` of a non-positive number produce the
IEEE result, `NaN` or an infinity.  `NaN` has no total order in the native
comparisons, but `ordering.compare_float` is total: `NaN` equals itself and
sorts after every number.

### Sort

```marr
import sort [sort sort_by insertion_sort_by merge_sort_by timsort_by radix_sort]
```

```marr
sort : [Int] -> [Int]
sort_by : (A -> A -> `R Ordering) -> [A] -> `R [A]

insertion_sort_by : (A -> A -> `R Ordering) -> [A] -> `R [A]
merge_sort_by : (A -> A -> `R Ordering) -> [A] -> `R [A]
timsort_by : (A -> A -> `R Ordering) -> [A] -> `R [A]
radix_sort : [Int] -> [Int]
```

All variants are stable: elements that compare `EQ` keep their input order.
`sort` is `radix_sort` and `sort_by` is `timsort_by`.

`insertion_sort_by` is O(n²) comparisons and O(1) extra space beyond the
result.  `merge_sort_by` is a bottom-up merge sort: it starts from singleton
runs and merges adjacent runs in passes, for O(n log n) comparisons and O(n)
extra space on lists.  `timsort_by` is the hybrid used by `sort_by`: it sorts
chunks of 32 with insertion sort, then merges the runs bottom-up; it is
O(n log n) comparisons in the worst case and keeps the low constant of the
short runs.  It does not detect existing runs, so sorted input is not a
special case.

`radix_sort` is a stable least-significant-digit radix sort over decimal
digits.  It partitions negative values, sorts their magnitudes in descending
order and the non-negative values in ascending order, so the result is
ascending and equal values keep their order.  It performs no comparisons: for
each decimal digit position it filters the list into ten buckets with ten
stable passes and concatenates them, so one position costs O(10 · n) and the
whole sort costs O(10 · digits · n), where the digit count grows with the
largest magnitude.

The comparison sorts convert the array to a `List` once, because a merge over
arrays built from `take` and `drop` would copy at every step.  The conversion
is O(n) and the list sort is O(n log n).

### Random

```marr
import random [random_int random_float random_boolean random_string seed choose shuffle]
```

```marr
random_int : Int -> Int -> {Random; Error} Int
random_float : () -> {Random} Float
random_boolean : () -> {Random} Boolean
random_string : Int -> {Random} String
seed : Int -> {Random} ()

choose : [A] -> {Random; Error} A
shuffle : [A] -> {Random} [A]
```

`random_int lo hi` is inclusive and performs `Error` when `lo > hi`.
`random_float ()` is in `[0, 1]`, and `random_boolean ()` is fair.
`random_string n` is `n` printable ASCII characters; `n <= 0` is `""`.
`seed n` resets the generator, so a test can reproduce a sequence exactly;
without it the sequence differs between runs.  Because the generator is an
effect, force or print a drawn value before reseeding if the test needs the
old sequence to be consumed.

`choose xs` picks a uniformly random element; an empty array is `Error`.
`shuffle xs` assigns each element an independent random key in `[0, 1]` and
sorts by that key, so it is O(n log n) comparisons rather than the earlier
O(n²) list removal; equal keys keep their input order.

The source module's `random_int` checks the bounds and calls the native
`Random::random_int`; the native module's unchecked operation is reachable
through the native `Random` module, and a selective import can rename either
side with `as`.

### Io

```marr
import io [read_line read_line_opt read_lines read_all]
import io [read_int read_float read_boolean]
import io [esay esayn]
```

```marr
read_line     : () -> {Input} String
read_line_opt : () -> {Input} Maybe[String]
read_lines    : () -> {Input} [String]
read_all      : () -> {Input} String

read_int     : () -> {Input} Int
read_float   : () -> {Input} Float
read_boolean : () -> {Input} Boolean

esay     : String -> {Output} ()
esayn    : String -> {Output} ()
```

`read_line` is `read_string`; at EOF it performs `Error`.  `read_line_opt`
returns `None` at EOF and never performs `Error` for EOF.  `read_lines` is
`Input.read_all_lines`: it reads until EOF, keeps the input order, and keeps no
interpreter frame per line.  `read_all` is the strict native read; it does
not normalise line endings.  `esay`/`esayn` write to standard error.
The module is a thin layer so a program has one import for the standard
streams, not to hide `Input`/`Output`.

### File

```marr
import file [read_text write_text append_text]
import file [read_bytes write_bytes append_bytes]
import file [read_lines write_lines]
import file [exists is_file is_dir delete rename copy list walk]
import file [make_directory make_directory_all remove_directory]
import file [size modified_ms]
```

```marr
read_text    : String -> {File} Either[String; String]
write_text   : String -> String -> {File} Either[String; ()]
append_text  : String -> String -> {File} Either[String; ()]

read_bytes   : String -> {File} Either[String; Bytes]
write_bytes  : String -> Bytes -> {File} Either[String; ()]
append_bytes : String -> Bytes -> {File} Either[String; ()]

read_lines   : String -> {File} Either[String; [String]]
write_lines  : String -> [String] -> {File} Either[String; ()]

exists       : String -> {File} Boolean
is_file      : String -> {File} Boolean
is_dir       : String -> {File} Boolean
delete       : String -> {File} Either[String; ()]
rename       : String -> String -> {File} Either[String; ()]
copy         : String -> String -> {File} Either[String; ()]
list         : String -> {File} Either[String; [String]]
walk         : String -> {File} Either[String; [String]]

make_directory     : String -> {File} Either[String; ()]
make_directory_all : String -> {File} Either[String; ()]
remove_directory   : String -> {File} Either[String; ()]

size        : String -> {File} Either[String; Int]
modified_ms : String -> {File} Either[String; Int]
```

This is the total layer over the native `File` operations: a host failure is a
`Left` with the native message, not a crash.  `exists`, `is_file` and `is_dir`
are total `Boolean`s; a path the host cannot inspect is simply not that kind
of thing, so they cannot distinguish "absent" from "not inspectable".
`read_lines` is `text.lines`; `write_lines` joins with `\n` and writes a
trailing newline for a non-empty list, and writes nothing for `[]`.  `size` is
in bytes and `modified_ms` is milliseconds since the Unix epoch.

`walk root` returns every regular file below `root` recursively, in a stable
sorted order, with `root` as the path prefix.  A symbolic link to a file is
reported as a file, a symbolic link to a directory is skipped, and the walk
never descends into a link, so a link cycle cannot hang it.

`copy source target` copies the bytes of `source` to `target`, replacing an
existing target; it does not copy metadata.

Text is UTF-8: `read_text` and `write_text` decode and encode it strictly, not
through the host locale.  Use `read_bytes`/`write_bytes` for data that is not
text.  The raw native `File` operations (`read_file`, `write_file`,
`delete_file`, `list_directory` and the rest) are available under `File::`;
this module renames and wraps them as total `Either` values.

### Path

```marr
import path [
  separator
  join
  join_all
  split
  normalize
  basename
  dirname
  extension
  stem
  is_absolute
  is_relative
]
```

```marr
separator   : String
join        : String -> String -> String
join_all    : [String] -> String
split       : String -> [String]
normalize   : String -> String
basename    : String -> String
dirname     : String -> String
extension   : String -> String
stem        : String -> String
is_absolute : String -> Boolean
is_relative : String -> Boolean
```

These are pure lexical operations.  `separator` is the constant `'/'`.  The
portable subset uses `/` as the separator; a leading `/` makes a path absolute, and a Windows drive letter is
ordinary text.  `join a b` is `b` when `b` is absolute, `b` when `a` is empty,
`a` when `b` is empty, and otherwise the two joined with one `/`.
`split "/a/b"` is `["a", "b"]` and drops empty components.  `normalize`
resolves `.` and `..` lexically, collapses repeated separators, keeps a leading
`/`, and removes a trailing separator except at the root; `normalize ""` is
`"."`.  `basename "/"` and `dirname "/"` are `"/"`, `basename "/a/b/"` is
`"b"`, and `dirname "a"` is `"."`.  `extension "a.tar.gz"` is `".gz"`,
`extension ".bashrc"` is `""`, and `stem "a.tar.gz"` is `"a.tar"`.
`is_absolute s` is a non-empty `s` whose first code point is `/`.

Nothing here touches the filesystem or resolves a symlink; host-exact rules
wait for a native `Path`.

### Args

```marr
import args [Spec Parsed parse has_flag option positional]
```

```marr
type Spec = #{val flags [String]; val options [String]}

type Parsed = #{
  val flags [String];
  val options [(String, String)];
  val positional [String]
}
```

```marr
parse      : Spec -> [String] -> Either[String; Parsed]
has_flag   : String -> Parsed -> Boolean
option     : String -> Parsed -> Maybe[String]
positional : Parsed -> [String]
```

The parser works over the strings `System.args ()` already returns; it does not
read the configuration or the environment.  `--name` is a flag when `name` is
in `Spec.flags`; `--name value` and `--name=value` are options when `name` is in
`Spec.options`.  `--` stops parsing and the rest is positional.  A name in both
lists, an unknown `--name`, an option without a value and a token that starts
with a single `-` are `Left`.  A later occurrence of an option wins, and
`has_flag` answers whether the flag occurred at least once.

### Env

```marr
import env [get get_or set unset has names]
```

```marr
get    : String -> {Env} Maybe[String]
get_or : String -> String -> {Env} String
set    : String -> String -> {Env} ()
unset  : String -> {Env} ()
has    : String -> {Env} Boolean
names  : () -> {Env} [String]
```

`get name` is `Some value` for a set variable, including the empty string, and
`None` for an unset one.  Some hosts report an empty variable as unset, and
`has` describes what the host reports, which is the same answer `get` sees.
`get_or name default` is `get` with a fallback.  `set` and `unset` change the
process environment for the rest of the run.  `names ()` returns the host's
names; the order is not specified.

### Process

```marr
import process [Result ResultBytes run run_in run_bytes run_bytes_in run_with_stdin check]
```

```marr
type Result = #{val code Int; val stdout String; val stderr String}

type ResultBytes = #{val code Int; val stdout Bytes; val stderr Bytes}
```

```marr
run            : String -> [String] -> {Process} Either[String; Result]
run_in         : String -> String -> [String] -> {Process} Either[String; Result]
run_with_stdin : String -> [String] -> String -> {Process} Either[String; Result]
run_bytes      : String -> [String] -> {Process} Either[String; ResultBytes]
run_bytes_in   : String -> String -> [String] -> {Process} Either[String; ResultBytes]
check          : Result -> Either[String; Result]
```

`run command args` runs the command directly, waits and captures both streams
as UTF-8 text.  `run_in cwd command args` sets the working directory; an empty
`cwd` inherits.  `run_with_stdin command args input` writes the UTF-8 encoding
of `input` to the child's standard input and closes it, which covers the
common "read a line and exit" child.  `run_bytes` and `run_bytes_in` are the
binary versions: they capture `Bytes` and do not assume the output is UTF-8.
`check` turns a non-zero code into `Left "command failed with code n"` and
leaves a zero code as `Right`.

The child inherits the environment.  A missing executable, a bad working
directory or a wait failure is a `Left`; a non-zero exit is ordinary data.
Every text stream is pinned to UTF-8, not the locale.  Streaming or
interactive children and a process handle wait for the concurrency work.

### Time

```marr
import time [
  Date
  Clock
  DateTime
  cpu_ms
  monotonic_ms
  unix_ms
  sleep_ms
  local_offset_minutes
  now
  of_unix_ms
  to_unix_ms
  to_iso8601
  to_rfc3339
  validate
  validate_date
  validate_clock
  is_leap
  days_in_month
  parse_iso8601
  parse_rfc3339
]
```

```marr
type Date = #{val year Int; val month Int; val day Int}

type Clock = #{val hour Int; val minute Int; val second Int; val millisecond Int}

type DateTime = #{val date Date; val clock Clock; val offset_minutes Int}
```

```marr
cpu_ms    : () -> {Time} Int
monotonic_ms : () -> {Time} Int
unix_ms   : () -> {Time} Int

sleep_ms  : Int -> {Time} ()

local_offset_minutes : () -> {Time} Int
now       : () -> {Time} DateTime

of_unix_ms : Int -> DateTime
to_unix_ms   : DateTime -> Either[String; Int]

to_iso8601   : DateTime -> String
to_rfc3339   : DateTime -> String

validate      : DateTime -> Maybe[String]
validate_date : Date -> Maybe[String]
validate_clock : Clock -> Maybe[String]
is_leap       : Int -> Boolean
days_in_month : Int -> Int -> Maybe[Int]

parse_iso8601 : String -> Either[String; DateTime]
parse_rfc3339 : String -> Either[String; DateTime]
```

`cpu_ms` is the native `ms`; `monotonic_ms` and `unix_ms` are the new
native clocks.  `sleep_ms n` sleeps for `n` milliseconds and does nothing for
`n <= 0`.

`of_unix_ms` converts to UTC (`offset_minutes` 0) and handles negative times
with floor division, so dates before 1970 are correct.  `to_unix_ms` validates
the fields (month 1–12, a real day in that month, hour 0–23, minute and second
0–59, millisecond 0–999, offset −23:59 to +23:59) and returns `Left` for an
invalid date.
`to_iso8601` writes `YYYY-MM-DDTHH:MM:SS.mmm` without a zone; `to_rfc3339`
appends `Z` for offset 0 and `±HH:MM` otherwise.  `now` uses `unix_ms` and
`local_offset_minutes`.

`validate` checks the date, clock and offset fields and returns `None` when
they are valid or `Some message` naming the first field outside its range.
`offset_minutes` is in minutes east of UTC and must lie in −1439..1439, the
RFC 3339 range ±23:59.  `validate_date` and `validate_clock` check the two
other parts separately.  `is_leap` applies the Gregorian rule, and
`days_in_month` returns `Some days` for a month in 1–12 and `None` otherwise.

`parse_iso8601` is the strict inverse of `to_iso8601`: it accepts exactly
`YYYY-MM-DDTHH:MM:SS.mmm` with an optional leading `-` on the year and no zone
suffix.  `parse_rfc3339` is the strict inverse of `to_rfc3339`: it accepts the
same form followed by `Z` or the formatter's signed `±HH:MM` offset within
±23:59.  Both validate the parsed fields, return the validation message on
invalid fields, and use their exact-format message on malformed syntax; zero
offset is only spelled `Z`, and wider fields must have the formatter's
canonical spelling.

There is no IANA time-zone database: a program gets the host's current offset,
not the offset of a historical or future date.

### Test

```marr
import test [
  Case
  Report
  test
  assert_eq
  assert_ne
  assert_true
  assert_false
  assert_error
  run
  run_main
]
```

```marr
type Case = #{val name String; val body () -> {Error; Output | `R} ()}

type Report = #{val passed Int; val failed Int}
```

```marr
test : String -> (() -> {Error; Output | `R} ()) -> Case

assert_eq    : A -> A -> {Error} ()
assert_ne    : A -> A -> {Error} ()
assert_true  : Boolean -> String -> {Error} ()
assert_false : Boolean -> String -> {Error} ()
assert_error : (() -> {Error; Output} A) -> {Error; Output} ()

run      : [Case] -> {Output | `R} Report
run_main : [Case] -> {Output; System | `R} ()
```

`test name body` builds a case; `body` is unit-returning and may perform
`Error`, `Output` and any row the caller names in `R`.  A case is therefore no
longer limited to pure tests: `File`, `Net`, `Env` and `Process` tests carry
their effect in `R`, and `run`/`run_main` carry the same row.  `run` executes
every case under `try`, prints one line per case to standard output and keeps
going after a failure:

```text
ok name
FAIL name: message
```

A case that returns is `ok`; one that performs `Error` is `FAIL` with the
message.  The returned `Report` carries the two counts; there is no summary
line from `run`.  `run_main` prints the summary

```text
N passed, M failed
```

and calls `System.exit` with 0 when no case failed and 1 otherwise.  The count
is always written in the plural.

`assert_eq expected actual` reports `expected <x>, got <y>`; `assert_ne`
reports `expected values to differ, both are <y>`.  `assert_true condition
message` and `assert_false condition message` use the caller's message
verbatim.  `assert_error body` forces the body and succeeds only when it
performs `Error`; when the body returns, it reports `expected an error, got
<value>`.  Forcing matters: a lazy result would otherwise return without
performing the error it hides.

`marran test [FILE]` runs `FILE`, which defaults to `tests.marr`; the file's
`main` calls `run_main`.  There is no test discovery and no separate effect.
The configured `inputFile` names the program, not the tests, so `marran test`
does not use it; a positional `FILE` or `--input-file` overrides the default.

### Log

```marr
import log [Level Logger level_of_string default enabled debug info warn error]
```

```marr
enum Level | Debug | Info | Warn | Error

type Logger = #{val level Level}
```

```marr
level_of_string : String -> Maybe[Level]
default : () -> {Env} Logger
enabled : Logger -> Level -> Boolean

debug : Logger -> String -> {Output} ()
info  : Logger -> String -> {Output} ()
warn  : Logger -> String -> {Output} ()
error : Logger -> String -> {Output} ()
```

`level_of_string` accepts `debug`, `info`, `warn` and `error` after trimming
and folding case; anything else is `None`.  `default` reads `MARR_LOG_LEVEL`
through `Env` and falls back to `Info` when the variable is unset, empty or
unknown.  `enabled logger level` is true when `level` is at least the logger's
level, with the order `Debug < Info < Warn < Error`.

`debug`, `info`, `warn` and `error` write `TAG message` to standard error when
the level is enabled and do nothing otherwise.  The tags are `DEBUG`, `INFO`,
`WARN` and `ERROR`; there is no timestamp and no module name.

The command line reads `marr.av`'s `log.level` and sets `MARR_LOG_LEVEL`
before it runs a program; the field is described in
[chapter 12](12-cli.md) §12.4.1.  When the field is absent the
command leaves the caller's `MARR_LOG_LEVEL` alone, so a program can be
started with a different level from the shell.

### Net

```marr
import net [
  Socket
  Listener
  Address
  connect
  listen
  accept
  local_port
  resolve
  send_bytes
  send_text
  send_all
  recv_bytes
  recv_all
  recv_line
  recv_text
  peer_address
  close
  close_listener
]
```

```marr
opaque type Socket = #{val raw Int}
opaque type Listener = #{val raw Int}
type Address = #{val host String; val port Int}
```

```marr
connect      : String -> Int -> {Net} Either[String; Socket]
listen       : String -> Int -> {Net} Either[String; Listener]
accept       : Listener -> {Net} Either[String; (Socket, Address)]
local_port   : Listener -> {Net} Either[String; Int]
resolve      : String -> {Net} Either[String; [String]]

send_bytes   : Socket -> Bytes -> {Net} Either[String; Int]
send_text    : Socket -> String -> {Net} Either[String; ()]
send_all     : Socket -> Bytes -> {Net} Either[String; ()]
recv_bytes   : Socket -> Int -> {Net} Either[String; Bytes]
recv_all     : Socket -> Int -> {Net} Either[String; Bytes]
recv_line    : Socket -> Int -> {Net} Either[String; Bytes]
recv_text    : Socket -> Int -> {Net} Either[String; String]
peer_address : Socket -> {Net} Either[String; Address]

close          : Socket -> {Net} ()
close_listener : Listener -> {Net} ()
```

`Socket` and `Listener` are opaque handles; `Address` is an ordinary record.
`connect` resolves the host and opens a TCP connection; `listen` binds and
listens.  Port `0` asks for an ephemeral port, which `local_port` reports, so a
test can bind a free port and tell a client where it is.  `accept` blocks and
returns the client and its peer address.  `resolve` returns numeric addresses.

`send_bytes` may write fewer bytes than it was given and reports how many it
wrote; `send_all` loops until the whole `Bytes` value is written and reports
`Left` if a write makes no progress.  Empty `Bytes` is already written, so
`send_all` accepts it without a call.  `send_text` is the whole-text spelling: it encodes
the text and sends every byte, and its result is `Either[String; ()]` rather
than a partial count.  Use `send_bytes` when a partial write is meaningful.

`recv_bytes n` returns at most `n` bytes; empty `Bytes` means the peer closed,
and `n <= 0` returns empty `Bytes` without blocking.  `recv_all limit` reads
until the peer closes and is `Left` if the stream is longer than `limit`, not
a silent truncation.  `recv_line limit` returns the bytes of one line without
its terminating LF (a CR before the LF is dropped) and is `Left` when the line
is longer than `limit`; an empty result means the peer closed on a line
boundary.
`recv_text` decodes UTF-8 strictly.  A TCP stream may split a code point
between reads, so a line protocol should frame bytes with `recv_line` and
decode the frame, reserving `recv_text` for a complete, small message.
`peer_address` reports the other end of a connection.

`close` and `close_listener` are idempotent.  IPv4 and IPv6 literals are
accepted as host strings; UDP, timeouts and TLS are not part of this release.
Every function except the two closes reports a failure as `Left`, including a
handle that is already closed; the two closes never fail and may be called
twice.

### Http

```marr
import http [
  Url
  Request
  Response
  Limits
  default_limits
  parse_url
  show_url
  request
  request_text
  get
  post
  body_text
  make_request
  make_response
  header
  parse_request
  parse_request_text
  parse_request_with
  parse_response
  parse_response_text
  parse_response_with
  show_request
  show_response
  serve_once
  serve_once_with
  serve_n
  serve
  close
]
```

```marr
type Url = #{
  val scheme String;
  val host String;
  val port Int;
  val path String;
  val query String;
  val fragment String
}

type Request = #{
  val method String;
  val path String;
  val headers [(String, String)];
  val body Bytes
}

type Response = #{
  val status Int;
  val reason String;
  val headers [(String, String)];
  val body Bytes
}

type Limits = #{val max_headers Int; val max_body Int}
```

```marr
default_limits : Limits

parse_url : String -> Either[String; Url]
show_url  : Url -> String

request      : String -> Url -> Bytes -> [(String, String)] -> {Net} Either[String; Response]
request_text : String -> Url -> String -> [(String, String)] -> {Net} Either[String; Response]
get          : String -> {Net} Either[String; Response]
post         : String -> String -> [(String, String)] -> {Net} Either[String; Response]

body_text : Bytes -> Either[String; String]

make_request  : String -> String -> [(String, String)] -> Bytes -> Request
make_response : Int -> String -> [(String, String)] -> Bytes -> Response
header        : String -> Response -> Maybe[String]

parse_request        : Bytes -> Either[String; Request]
parse_request_text   : String -> Either[String; Request]
parse_request_with   : Limits -> Bytes -> Either[String; Request]
parse_response       : Bytes -> Either[String; Response]
parse_response_text  : String -> Either[String; Response]
parse_response_with  : Limits -> Bytes -> Either[String; Response]

show_request  : Request -> Bytes
show_response : Response -> Bytes

serve_once      : Listener -> (Request -> `R Response) -> {Net | `R} Either[String; ()]
serve_once_with : Limits -> Listener -> (Request -> `R Response) -> {Net | `R} Either[String; ()]
serve_n         : Limits -> Int -> Int -> (Request -> `R Response) -> {Net; Error | `R} ()
serve           : Int -> (Request -> `R Response) -> {Net; Error | `R} ()
close           : Listener -> {Net} ()
```

A body is `Bytes`, so a binary body is not a failure.  `body_text` decodes one
as UTF-8 when the caller knows it is text; `request_text` and `post` encode a
text body on the way out.  `parse_request`/`parse_response` take the whole
message as bytes, and the `_text` wrappers encode a `String` first.

`parse_url` accepts `http://host[:port][/path][?query][#fragment]`; the default
port is `80` and the default path is `/`.  A bracketed IPv6 host
(`http://[::1]:8080/`) is supported.  Credentials in the authority
(`http://user:pass@host/`) are `Left "credentials in the URL are not
supported"`, because a request line and a `Host` header would otherwise leak
them silently.  `https` is `Left "https is not supported in this release"`.
`show_url` prints the same shape with `http://` (the only scheme `parse_url`
accepts), brackets an IPv6 host and omits the default port.

`request method url body headers` adds `Host`, `Content-Length` and
`Connection: close` unless the caller already supplied them, sends the
request, reads the response until the server closes and parses it.  `get` and
`post` are the two usual spellings; `post` takes the text body and extra
headers.  `header name response` compares names without case and returns the
first value.

`parse_response` understands `Content-Length`, `Transfer-Encoding: chunked`
and read-until-close; any other transfer encoding is `Left`.  It rejects a
body shorter than `Content-Length` and ignores bytes after it, because the
client has already read to the close.  `parse_request` reads the body
according to `Content-Length`; a request with `Transfer-Encoding` is `Left`,
and a non-empty request body without `Content-Length`, or a body with bytes
after the declared length, is `Left` rather than silently dropped.  An empty
body without `Content-Length` is accepted.

`default_limits` is a `Limits` constant that caps the header block at 64 KiB
and the decoded body at 8 MiB.  `parse_request_with` and `parse_response_with` take a `Limits` value
instead, and a chunked body that exceeds `max_body` is `Left`.

`show_request` writes a request line, the headers and the body.  `show_response`
writes exactly one framing header: a caller that set `Transfer-Encoding:
chunked` gets one chunk and no `Content-Length`, and every other response gets
exactly one `Content-Length`.  `Connection: close` is added unless the
caller's headers already contain a `Connection` header.

`serve_once listener handler` accepts one connection, reads one request, calls
the handler, writes the response and closes.  The handler is
``Request -> `R Response``, so it may perform any effect the caller names;
`serve_once` carries `Net` and `R`, and `serve_once_with` adds a `Limits`.
`serve_n limits count port handler` binds `0.0.0.0`, handles `count`
connections (a non-positive count means "until accepting fails") and always
closes the listener; a bind or accept failure is `Error`.  `serve port
handler` is `serve_n default_limits 0 port handler`.  `close listener`
closes a listener and a second close is a no-op.

There is no keep-alive, redirect, cookie jar, compression, HTTPS or HTTP/2.
The server handles one connection at a time, so a slow client blocks the next
accept.

## 10.4. Effects and modules at a glance

Native modules:

| Module | Values or operations | Effect |
|---|---|---|
| `Numbers` | arithmetic, comparisons, conversions | `/` and `%` may perform `Error`; `quot` and `rem` are pure |
| `Strings` | text operations | none |
| `Booleans` | connectives | none |
| `Functions` | combinators | row-polymorphic |
| `Arrays` | collection functions | `head`, `tail` and `at` may perform `Error` |
| `Bytes` | the thirteen operations and the `empty` constant on the opaque buffer | `at` and `of_array` perform `Error` |
| `Pairs` | `fst`, `snd` | none |
| `Conv` | `show`, `parse`, comparisons | `parse` may perform `Error` |
| `Memory` | `force`, `whnf` | none |
| `Output` | `say`, `sayn`, `trace`, `esay`, `esayn` | `Output` |
| `Input` | `read_*`, `input_eof`, `read_all`, `read_all_lines` | `Input` |
| `Random` | `random_*` | `Random` |
| `Time` (provisional) | the clocks, the local offset and `sleep` | `Time` |
| `Env` | `get_env`, `set_env`, `env_has`, `unset_env`, `env_names` | `Env` |
| `File` (provisional) | text, bytes, directories, rename, size, mtime | `File`, failures also `Error` |
| `Process` (provisional) | `run`, `run_in`, `run_with_stdin`, `run_bytes`, `run_bytes_in` | `Process`, failures also `Error` |
| `Net` | the twelve operations | `Net`, failures also `Error` |
| `System` | `args`, `hostname`, `system`, `exit` | `System` |
| `Error` | `error`, `assert`, `try` | `Error` |
| `FFI` | C scalar conversions `c*_of_int`/`int_of_c*`, `c*_of_float`/`float_of_c*` | conversions may perform `Error` |

Mårran modules:

| Module | Values or operations | Effect |
|---|---|---|
| `ordering` | `Ordering`, the three comparators, the predicates, `chain`, `reverse` | none |
| `maybe` | `Maybe`, maps, chaining, the unwraps, `to_array` | `unwrap`/`expect` perform `Error` |
| `either` | `Either`, both-side maps, chaining, `either`, `bimap`, `swap`, the unwraps, the `Maybe` conversions | `unwrap_*`/`expect_*` perform `Error` |
| `prelude` | the three types, their constructors and the unambiguous eliminators | none of its own |
| `array` | the native `Arrays` names (including `length`, `range` and `range.`) plus `last`, `reverse`, `find`, `find_index`, `index_of`, `init`, `make` and `is_empty` | `last`, `at`, `range` and `range.` may perform `Error`; `find*` carry the predicate's row |
| `list` | `List`, its constructors, `init`/`make`, folds, `find_index`/`index_of`, conversions and the usual operations | callbacks carry their row |
| `iter` | `Iter`, `of_array`, `repeat`, `init`/`make`, `iterate`, `cycle`, `enumerate`, `take_while`, `drop_while`, `chain` and the productive stream operations | callbacks carry their row |
| `map` | `Map` with the key comparator stored in the value, plus `is_empty` | `map`/`filter`/`fold` carry the callback's row |
| `set` | `Set` with the comparator stored in the value, plus `is_empty` | `map`/`filter`/`fold` carry the callback's row |
| `text` | code-point operations, splitting, padding and comparison | none |
| `bytes` | the opaque `Bytes` type, construction, slicing, comparison and `ends_with` | `at` and `of_array` may perform `Error` |
| `encoding` | UTF-8, hex and base64 | none; the decoders return `Either` |
| `parse` | the type-directed `parse_text`, the concrete parsers and `parse_or` | the parsers perform `Error`; `parse_or` does not |
| `format` | builders, `fixed`-precision floats and `{}` templates | `format` may perform `Error`; `sayf`/`sayfn` also `Output` |
| `json` | the `Json` tree, its parser, accessors and printer | none; errors are `Either` |
| `csv` | RFC 4180 rows | none; errors are `Either` |
| `regex` | a Thompson NFA | none; `compile` returns `Either` |
| `math` | floating-point functions, the `pi` and `e` constants, `clamp` and `sign` | none |
| `sort` | stable radix and comparison sorts | the comparator's row |
| `random` | bounds, choice and shuffle | `Random`, and `Error` for a bad range or an empty choice |
| `io` | the standard streams, typed reads and EOF-aware line loops | `Input` and `Output` |
| `file` | total `Either` wrappers over the native file and directory operations, plus `copy` | `File`; failures are `Left` |
| `path` | lexical POSIX paths: join, split, normalize, basename, extension | none |
| `args` | flags, options and positionals over the strings `System.args` returns | none |
| `env` | total `Maybe` access, removal and enumeration of the environment | `Env` |
| `process` | run a child directly, capture both streams and check its code | `Process`; a spawn failure is `Left` |
| `time` | the clocks, the local offset, civil dates, validation and ISO 8601/RFC 3339 formatting/parsing | `Time` |
| `test` | cases, assertions, a runner and the `marran test` entry point | `Output`; `run_main` also `System` |
| `log` | four levels, a threshold and the `MARR_LOG_LEVEL` default | `Env` and `Output` |
| `net` | `Either` wrappers over blocking TCP | `Net`; failures are `Left` |
| `http` | HTTP/1.1 client and single-connection server over `net` | `Net`; `serve` and `serve_n` also `Error` |

Importing a module of operations brings its effect name and its operations
together.  Importing a value module brings only names.  An import is
qualified-only by default: `import @native Numbers` makes `Numbers::+`
available and leaves `+` unbound; a bracketed list adds names to the
unqualified scope (`import @native Numbers [+]`), and `[_]` adds every export
(`import @native Numbers [_]`).  `import @native` puts every native module in
the qualified table under its module name; `import @native [_]` is not a
form.  A Mårran module is a file: `import map` reads `map.marr` and is
qualified-only; `import map [insert lookup]` adds the listed names, and `as`
renames the module qualifier (`import map as M`).  A package module is named
with `@package` (`import @tui Widgets [draw]`); `import @tui` makes `tui` the
package qualifier for `tui::Widgets::draw`.

## 10.5. Conformance

An implementation must provide every native module and name listed in this
chapter with the stated type, effect row and failure behaviour when the module
is imported.  A name from a native module that was not imported is not in
scope.  The embedded Mårran modules must have the stated exports; a source
file found on the search path before the embedded copy may override the
embedded module of the same name ([chapter 4](04-names.md) §4.3).

## 10.6. Example

The following complete program imports Mårran modules by file name and matches
on the `Either` returned by `parse_json`.  Its expected output is checked in CI
from `app/marr/reference/10-stdlib.out`.

```marr
module Main
import @native Strings [++]
import @native Output [sayn]
import text [length words pad_left]
import json [Json parse_json show_json]
import either [Either Left Right]

//| A source module imported by name, with an exhaustive match on `Either`.
funct rendered (e Either#[String; Json]) : String =
  match e to | #Left msg => 'error: ' `++` msg | #Right j => show_json j

funct main () : {Output} () =
  sayn (length 'héllo');
  sayn (words ' one  two ');
  sayn (pad_left 6 '.' 'ab');
  sayn (rendered (parse_json '{"a": [1, true]}'))
```
