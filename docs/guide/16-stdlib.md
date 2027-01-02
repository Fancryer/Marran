# The standard library

The standard library has two layers.  **Native modules** are compiled into the
compiler; an import brings their names into scope, and without an import even
`+` and `sayn` are unknown.  **Mårran modules** are ordinary source files that
ship with the compiler and are imported by file name; they add the containers
and the small types built on top of the natives.  The
[standard library chapter](../reference-manual/10-standard-library.md) has the full signatures of both
layers; this chapter is the map and one worked example.

## 1. Importing

An import is qualified-only by default.  `import @native` puts every native
module in the qualified table, and naming a module adds only that module:
`Output::sayn` and `Numbers::+` resolve, while a bare `sayn` does not.  A
bracketed list adds names to the unqualified scope, and `[_]` adds every
export of that module:

```marr
module Main
import @native Numbers [+]
import @native Output [sayn]

funct main () : {Output} () = sayn (+ 1 2)
```

A native name resolves like a declared one: `Output::sayn` is the qualified
spelling, and a local binding may shadow it.  `import @native Numbers [_]`
brings every `Numbers` name unqualified; `import @native [_]` is not a form,
because the scope marker has no module of its own.

`@native` marks the namespace so it cannot be confused with a user module.
`import Numbers` looks for `Numbers.marr`; `import @native Numbers` looks for
the native module.  Native operation names have no module prefix any more:
`Bytes::empty`, `File::exists`, `Time::ms`, `Net::connect` and `Process::run`
are the qualified spellings, and a bracket list adds the bare name.

## 2. The modules

| Module | What it provides | Effects |
|---|---|---|
| `Numbers` | integer and float arithmetic, comparisons, conversions | `/` and `%` may perform `Error` |
| `Strings` | concatenation, length, slicing, case, search | none |
| `Booleans` | negation, conjunction, disjunction, xor | none |
| `Functions` | `id`, `const`, `flip`, `compose`, `apply`, `curry`, `uncurry` | row-polymorphic |
| `Arrays` | head/tail, map/filter, folds, zip, indexing, `range`/`range.` | `head`, `tail`, `at`, `range` and `range.` may perform `Error` |
| `Pairs` | `fst`, `snd` | none |
| `Conv` | `show`, `parse`, structural and identity comparison | `parse` may perform `Error` |
| `Memory` | `force`, `whnf` | none |
| `Output` | `say`, `sayn`, `trace`, `esay`, `esayn` | `Output` |
| `Input` | `read_*`, `input_eof`, `read_all`, `read_all_lines` | `Input` |
| `Random` | `random_int`, `random_float`, `random_boolean`, `random_string`, `random_seed` | `Random` |
| `Time` | `ms`, the monotonic and wall clocks, the local offset, `sleep` | `Time` |
| `Env` | `get_env`, `set_env`, `env_has`, `unset_env`, `env_names` | `Env` |
| `File` | text, bytes, directories, rename, size and mtime | `File`; failures also `Error` |
| `Process` | `run`, `run_in`, `run_with_stdin`, `run_bytes`, `run_bytes_in` | `Process`; failures also `Error` |
| `Net` | TCP connect, listen, accept, resolve and the byte operations | `Net`; failures also `Error` |
| `System` | `args`, `hostname`, `system`, `exit` | `System` |
| `Error` | `error`, `assert`, `try` | `Error` |
| `FFI` | C scalar conversions between `Int`/`Float` and `CInt*`, `CUInt*`, `CSize`, `CFloat`, `CDouble` | conversions may perform `Error` |

A module of operations is named after its effect: importing `Output` brings
the effect name `Output` (for a row) and the operations `say`, `sayn`, `esay`,
`esayn` and `trace`.  The value modules have no effect of their own.

### 2.1 The Mårran modules

The source modules add types and functions that the natives do not provide:

| Module | What it provides |
|---|---|
| `ordering` | `Ordering`, the integer, float and string comparators, `is_lt`/`is_eq`/`is_gt`, `chain`, `reverse` |
| `maybe` | `Maybe`, `map`, `and_then`, `or_else`, the unwraps and `to_array` |
| `either` | `Either`, both-side maps, `and_then`/`or_else`, `swap`, the conversions to `Maybe` |
| `prelude` | the types, their constructors and the unambiguous predicates in one import |
| `array` | the native array functions plus `last`, `reverse`, `find`, `find_index`, `index_of`, `init`, `make` and `is_empty` |
| `list` | a linked `List`, its `init`/`make` constructors, `find_index`/`index_of`, folds and the usual list operations |
| `iter` | a lazy `Iter` stream: `init`/`make`, `take`, `drop`, `take_while`, `drop_while`, `map`, `filter`, `zip`, `chain`, `enumerate`, `iterate`, `cycle` and folds |
| `map` | a key-value container that stores its key comparator |
| `set` | the key-only counterpart of `map` |
| `text` | code-point length, splitting, padding and comparison |
| `bytes` | an opaque, contiguous byte string with `ends_with` |
| `encoding` | UTF-8, hex and base64, with total decoders |
| `parse` | `parse_text` and the concrete parsers built on it |
| `format` | builders, fixed-precision floats and `{}` templates |
| `json` | the `Json` tree, its parser and typed accessors |
| `csv` | RFC 4180 rows, with line and column errors |
| `regex` | a Thompson NFA with `matches`, `find` and `replace` |
| `math` | floating-point functions, constants and `clamp` |
| `sort` | stable comparison and radix sorts |
| `random` | checked bounds, choice and shuffle |
| `io` | the standard streams, typed reads and EOF-aware line loops |
| `file` | total `Either` wrappers over the native file and directory operations, plus `is_file`, `is_dir`, `walk` and `copy` |
| `path` | lexical POSIX paths: join, split, normalize, basename, extension |
| `args` | flags, options and positionals over `System.args` |
| `env` | total `Maybe` access, removal and enumeration of the environment |
| `process` | run a child directly, capture text or bytes, feed stdin and check its code |
| `time` | the clocks, the local offset, civil dates, validation and ISO 8601/RFC 3339 formatting and parsing |
| `test` | row-polymorphic cases, assertions, a runner and the `marran test` entry point |
| `log` | four levels with a threshold and the `MARR_LOG_LEVEL` default |
| `net` | `Either` wrappers over blocking TCP, including `recv_all` and `recv_line` |
| `http` | HTTP/1.1 client and single-connection server over `net`, with binary bodies and limits |

```marr
module Main
import @native Output [sayn]
import prelude [Maybe Some is_some]

funct main () : {Output} () = sayn (is_some (Some 1))
```

`Map` and `Set` are records that store the comparator in the value.  The
constructors (`empty`, `singleton`, `of_array`) take it; `insert`, `lookup`,
`member`, `delete`, `filter` and `fold` read it.  Structural `==` compares the
comparator field, which is a function, so these two modules export `show` and
`equal` instead; import them with `as` when the native `show` is also in use.

### 2.2 Text, data and numbers

The newer modules are aimed at programs that read and write data.  The next
example uses `text` for code-point operations, `json` for a document and
`format` for a message:

```marr
--8<-- "app/marr/guide/16-stdlib/data.marr"
```

```text
--8<-- "app/marr/guide/16-stdlib/data.out"
```

- `text` is the total layer over `Strings`: code-point length, splitting,
  padding, `index_of` and a case-sensitive `compare`.
- `bytes` is an opaque, immutable byte string on one contiguous buffer;
  `of_array` and `check` construct it, `to_array` crosses back to `[Int]`, and
  `show` prints lowercase two-digit hex literals.
- `encoding` covers UTF-8, hex and base64 (standard and URL-safe); the
  encoders cannot fail and every decoder returns `Either` with an offset.
- `parse` wraps the type-directed `parse` as `parse_text`, adds the concrete
  parsers and `parse_or`, and writes its type argument with `with`.
- `format` builds strings from pieces and fills `{}` templates; `sayf` and
  `sayfn` add `Output`.  `Builder` is opaque and `empty` is a constant.
- `json` is the `Json` tree, its RFC 8259 parser, the `field`/`index`
  accessors and the typed `as_*` accessors; errors are `Either`.
- `csv` reads and writes RFC 4180 rows; a malformed row is `Left` with the
  line and the column.
- `regex` compiles to a Thompson NFA and offers `matches`, `full_match`,
  `find`, `find_all` and `replace`; `compile` returns `Either`.
- `math` adds the floating-point functions, the `pi` and `e` constants,
  `clamp` and `sign`.
- `sort` provides stable radix and comparison sorts; `sort` is the radix sort
  for `Int` and `sort_by` is the timsort.
- `random` adds checked bounds, `choose` and `shuffle` on top of the native
  generator.

The full signatures and the error messages are in the
[chapter](../reference-manual/10-standard-library.md#103-marran-modules).

### 2.3 The system modules

The `0.2.8` group wraps the host in ordinary values: `io` for the standard
streams, `file` for text, bytes and directories, `path` for lexical paths,
`args` for command-line options, `env` for the environment, `process` for a
child process and `time` for clocks and civil dates.

```marr
--8<-- "app/marr/guide/16-stdlib/system.marr"
```

```text
--8<-- "app/marr/guide/16-stdlib/system.out"
```

- `io` is a thin layer over `Input` and `Output`: `read_line`, `read_line_opt`,
  `read_lines` and `read_all`, the typed reads, and `esay`/`esayn` for
  standard error.  The standard output is the native `say`/`sayn`.
- `file` turns every host failure into a `Left` and keeps `exists` total.
  `read_lines` and `write_lines` use `text.lines` and a trailing newline;
  `copy` copies bytes to a target and replaces it.
- `path` is pure and lexical: `/` is the separator, `join` keeps an absolute
  second argument, and `normalize` resolves `.` and `..` without touching the
  filesystem.
- `args` parses flags and options from the strings `System.args ()` returns;
  it does not read `marr.av` itself.
- `env` distinguishes an unset variable from an empty one on hosts that can,
  and `process` runs a command without a shell and captures both streams.
- `time` converts milliseconds to civil dates in Mårran, validates dates,
  clocks and offsets, and formats or parses ISO 8601 and RFC 3339.  There is
  no IANA time-zone database; `now` uses the host's current offset.

### 2.4 Testing and logging

The last two modules are for the program around the program.  `test` collects
cases and prints a line for each one; `log` writes a tagged message to standard
error when its level is enabled.

```marr
--8<-- "app/marr/guide/16-stdlib/testing.marr"
```

```text
--8<-- "app/marr/guide/16-stdlib/testing.out"
```

`test name body` builds a `Case`; `run` executes every case and prints
`ok name` or `FAIL name: message`, then returns the counts.  A case is
row-polymorphic: the `Case` record's `body` carries the row `` `R``, so a test
body may perform `File`, `Net`, `Env` or `Process` as well as `Error` and
`Output`.  The example uses the counts
instead of `run_main`, which adds the `N passed, M failed` summary and exits
with 1 when a case failed.  A `tests.marr` file whose `main` calls `run_main`
is what `marran test` runs; the command has no discovery and uses `tests.marr`
unless a target or `--input-file` names another file.

The assertions are `assert_eq`, `assert_ne`, `assert_true`, `assert_false` and
`assert_error`.  The equality assertions show both values in the message; the
boolean ones use the caller's message verbatim; `assert_error` succeeds only
when the body performs `Error`.

A `Logger` carries one `Level`: `Debug`, `Info`, `Warn` or `Error`.
`enabled logger level` compares them, and `debug`, `info`, `warn` and `error`
write `TAG message` to standard error when the message's level is at least the
logger's.  `default ()` reads `MARR_LOG_LEVEL` and falls back to `Info` when
the variable is unset, empty or unknown; the command line sets that variable
from `marr.av`'s `log.level` before it runs a program, and leaves it alone when
the field is absent.

### 2.5 The network modules

`net` is blocking TCP and `http` is HTTP/1.1 built on top of it, both in
Mårran.  `Socket` and `Listener` are opaque handles; the interpreter keeps
the host socket and closes anything the program forgets when the program ends.
A failure is ordinary data: `connect`, `send_all` and `recv_bytes` return
`Either`, while `close` is total and idempotent.

`http` has a client and a one-connection-at-a-time server.  The client
understands `Content-Length`, `chunked` and read-until-close; the server reads
one request, calls a handler and writes the response.  Bodies are `Bytes`, so
a binary body is not a failure; `body_text` decodes a text one and
`request_text`/`post` encode one on the way out.  `Limits` caps the header
block and the body, and `serve_n`/`close` are the bounded and explicit ways to
stop a server.  There is no HTTPS, keep-alive, redirect, cookie jar,
compression or HTTP/2 in this release.

```marr
--8<-- "app/marr/guide/16-stdlib/network.marr"
```

```text
--8<-- "app/marr/guide/16-stdlib/network.out"
```

The example parses a URL and a response without touching the network.  A real
client calls `get url` or `request method url body headers` where `body` is
`Bytes`; a real server calls `serve port handler` (or `serve_once listener
handler` for one connection).  The handler is ``Request -> `R Response``, so it
may perform any effect the server's row names.  Both need the `Net` effect, so
a program that uses them names `Net` in its row.

A TCP stream is a sequence of bytes, not messages.  `recv_bytes n` may return
fewer than `n` bytes, and a UTF-8 code point may be split across reads;
`recv_all` reads to the close under a cap and `recv_line` strips the LF (and a
preceding CR), so a line protocol does not have to frame the bytes by hand.

### 2.6 The FFI values

The `FFI` native module exposes the C scalar boundary types and the explicit
conversions between them and Mårran's `Int`/`Float`:
`cint32_of_int : Int -> {Error} CInt32`, `int_of_cint32 : CInt32 -> Int`,
`cdouble_of_float : Float -> {Error} CDouble`, `float_of_cdouble : CDouble ->
Float`, and the same pair for every other C scalar (`CInt8`..`CInt64`,
`CUInt8`..`CUInt64`, `CSize`, `CFloat`).  An integer conversion outside the
target range performs `Error`; a float conversion accepts every `Float` value
and rounds to the chosen IEEE type.  A C scalar is not interchangeable with
`Int` or `Float`.
Calls through a `foreign` effect perform the library's declared effect rather
than `Error` themselves; wrappers charge `Error` when they check a C status or
perform a conversion.  Lifetimes use `using name = acquire in body`, and
handles print as `<handle lib::type #n>`.

## 3. A tour through the values

The example uses the pure modules:

```marr
--8<-- "app/marr/guide/16-stdlib/stdlib.marr"
```

```text
--8<-- "app/marr/guide/16-stdlib/stdlib.out"
```

The groups are:

- **Numbers.**  `+`, `-`, `*` are integer operations; `/.` and the other
  dotted names are float operations.  `/` truncates toward zero and `%` is the
  matching integer remainder; both may perform `Error` on a zero divisor.  The
  pure `quot` and `rem` instead report a zero divisor as the `E0020`
  diagnostic.  `to_int` truncates a `Float` toward zero, and `to_float` widens
  an `Int`.
- **Strings.**  `++` concatenates, `length` counts characters, `sub` takes a
  start and a length, `split` and `join` convert between text and arrays, and
  `trim`, `upper`, `lower`, `contains` and `replace` are the usual text
  operations, and `compare` gives the three-way code-point order.  Slicing
  outside the string is clamped rather than failing.
- **Booleans.**  `||` and `&&` short-circuit; `and` and `or` are eager
  functions that force both arguments left to right.  `^` is exclusive or.
- **Functions.**  `id`, `const`, `flip`, `compose`, `apply`, `curry` and
  `uncurry` are the small combinators.  They are row-polymorphic, so a
  function passed to `apply` keeps its effects.
- **Arrays.**  The example shows `any`, `foldl`, `zip`, `fst`, `show` and
  `parse`; chapter 12 covers the rest.  `at` is zero-based and raises `Error`
  outside the array.  The collection constructors and literals are:

  ```marr
  import array [init make range]
  import list [List of_array to_array as list_to_array]
  import iter [Iter to_array as iter_to_array]

  val threes = init 3 7; //| [7, 7, 7]
  val squares = make 4 {i = * i i}; //| [0, 1, 4, 9]
  val evens = [x | x in [1, 2, 3, 4] if == 0 (% x 2)]; //| [2, 4]
  val pairs = [(x, y) | x in [1, 2] | y in [3, 4]]; //| [(1, 3), (1, 4), (2, 3), (2, 4)]
  val both = [... [1, 2], ... [3]]; //| [1, 2, 3]
  val up = range 0 1 3; //| [0, 1, 2, 3]
  val halves = [0.0, 0.5; 1.0]; //| [0.0, 0.5, 1.0]
  ```

  `init` shares one evaluated cell in every element; `make` calls its
  callback for `0 .. n - 1` in order and builds distinct elements.  `list`
  and `iter` expose the same two constructors, eager for `List` and lazy for
  `Iter`.  A range literal `[start, step; bound]` is inclusive and carries
  `Error` like the `range` functions; a zero step or a non-finite `Float`
  operand is caught by `try` or `under Error`.  A comprehension is eager and
  accepts only arrays; its generators run as left-to-right nested loops, each
  with its own optional guard that sees earlier binders.  Spread is shallow
  and accepts arrays only.
- **Conv.**  `show` is the text form used by `sayn`; `parse with [T]` builds a
  value of a type from text.  `==` compares structure, while `===` compares the
  values themselves and is therefore `false` for two separately written `1`s.
  `!=` and `!==` are the negations.

## 4. The effect modules

The effect modules are ordinary operations with a row:

```marr
funct ask_name () : {Input; Output} () = say 'name? '; sayn (read_string ())
```

`read_string` consumes one line, without interpreting quotes; `read_int`,
`read_float` and `read_boolean` parse the line and report a malformed line as a
runtime diagnostic.  Reaching the end of the input is a diagnostic, not an
empty string.

`Random` produces values on demand.  `random_int low high` is inclusive,
`random_float` is in `[0, 1]`, and `random_string n` uses printable ASCII.
A fresh run is not reproducible; `random_seed n` (or the source module's
`seed`) resets the process generator, so two runs that seed with the same
number draw the same sequence.

`Time` gives the CPU time in milliseconds, a monotonic clock, wall-clock
milliseconds since the epoch, the host's current offset and a microsecond
`sleep`.  The source module `time` adds `sleep_ms`, civil dates, validators and
exact ISO 8601 and RFC 3339 formatting and parsing.

`Env`, `File`, `Process` and `System` are the host interface: `get_env` returns
the empty string for a missing variable, `env_has` tells "unset" from "set to
the empty string", and `set_env` changes the process environment.  The native
file operations report failures through `Error`; the source `file` module turns
the same failures into `Left`.  `run` starts a child without a shell
and returns its code and both streams.  `system command` runs a shell command
and returns only its exit code; `exit n` ends the process with that code
without running the rest of the program.

`Error` is the one effect with a bottom handler, so an uncaught `error` becomes
diagnostic `E0020`.  `try body on_error` is the in-language handler; `assert`
reports a failed condition through the same effect.

## 5. Reading a signature

The reference writes a type as `A -> B`, with an effect row before the result.
In a signature, a capital letter without a backtick is a type metavariable and
a backticked variable such as `` `R `` is an effect or row variable; a program
writes an unbound type variable with a backtick and an effect or row variable
with a backtick in a row.  Binder lists are omitted from signatures; in source
they go before the parameters, as in `funct map [A B] {| R} ...`, and binders
stay plain.

```marr
map    : (A -> `R B) -> [A] -> `R [B]
at     : [A] -> Int -> {Error} A
try    : (() -> {Error | `R} A) -> (String -> `R A) -> `R A
```

The row before the result type (on the last arrow of the signature) is what
calling the function costs.  `map` charges the row `R` of the function it
applies; `at` always charges `Error`, even when the
index happens to be valid, because the type cannot depend on the value of the
index.  `try` removes `Error` from the body's row and charges the rest to the
handler.

The reference marks in prose the operations that need a type argument at the
call.  `parse_text` and `parse_or` take one, as in `parse_text with [Int] ...`;
the native `parse` spells it out in a comment instead.

## 6. Next

Chapter 17, *Diagnostics*, reads the error format and the codes the checker
uses.
