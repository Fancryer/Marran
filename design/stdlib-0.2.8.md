# Standard library 0.2.8 — system, test and network (draft)

Status: **accepted**, 2026-12-04.  Every decision in §19 is settled; the
recommendations marked below are the chosen behaviour.  Group 5 (`0.2.8.0`),
group 6 (`0.2.8.1`) and group 7a (`0.2.8.2`) are implemented and released.

The release line is the one in `ROADMAP.md`:

| Release | Group | Modules |
|---|---|---|
| `0.2.8.0` | 5 | `io`, `file`, `path`, `args`, `env`, `process`, `time` |
| `0.2.8.1` | 6 | `test`, `log`; the `marran test` command |
| `0.2.8.2` | 7a | `net`, `http`; a draft reference manual |
| `0.2.8.3` | 7b | native `Bytes` in a `Bytes` module beside the source `bytes` |
| `0.2.8.4` | 7c | full standard-library revision |

The open `0.2.6.2` performance budgets are still a separate task; this
document does not assign them to a release.

## 1. What is already there

The 0.2.7 natives already cover the simple host interface:

- `Input`: `read_string`, `read_int`, `read_float`, `read_boolean`.
- `Output`: `say`, `sayn`, `trace`.
- `Env`: `get_env`, `set_env`.
- `File`: `read_file`, `write_file`, `append_file`, `file_exists`,
  `delete_file`, `list_directory`.
- `Time`: `time_ms` (CPU time), `sleep` (microseconds).
- `System`: `args`, `hostname`, `system`, `exit`.
- `Random`: the four generators.

`System.args` already returns the effective arguments (configuration plus the
command line).  `process`, `directory` and `filepath` are already Haskell
dependencies; `network` and `time` are not.

## 2. Native or not?

| Module | Native today | New native work | Why |
|---|---|---|---|
| `io` | `Input`, `Output` | small: `input_eof`, `read_all`, `esay`, `esayn` | stdin/stderr need host access; the rest is aliases |
| `file` | `File` | additions: bytes, directories, rename, size, mtime | whole-file text is not enough for binary and directory work |
| `path` | none | none (or a native `Path`, see D6) | lexical string operations |
| `args` | `System.args` | none | parse the strings the native already returns |
| `env` | `Env` | small: `env_has`, `unset_env`, `env_names` | `get_env` cannot distinguish unset from empty |
| `process` | `System.system` only | **new `Process` module/effect** | `system` discards output and always uses a shell |
| `time` | `Time` | additions: monotonic, wall clock, local offset | `time_ms` is CPU time only |
| `test` | none | none | assertions and a runner are plain Mårran |
| `log` | none | none | `Env` + `Output` are enough |
| `net` | none | **new `Net` module/effect** | sockets are host resources |
| `http` | none | none | HTTP/1.1 over `net`, in Mårran |

So: **no** new native for `http`, `path`, `args`, `test` or `log`; **small
additions** to `Input`, `Output`, `Env`, `File` and `Time`; **new native
modules** for `Net` and `Process`.

## 3. Conventions

### 3.1 Effects

A module of operations is named after its effect.  The new effects are
`Net` and `Process`.  `io` performs the existing `Input` and `Output`, `file`
performs `File`, `env` performs `Env`, `time` performs `Time`, `log` performs
`Env` and `Output`.  `path` and `args` are pure.

### 3.2 Errors

The native operations follow the existing `File` convention: a host failure
performs `Error`.  The **stdlib modules are total where the failure is an
ordinary result** and return `Either[String; T]`; they wrap the native with
`try` (D4, settled).  This is the same split as `Conv.parse` (performs
`Error`) and `parse.parse_or` (returns a value).

- A missing file, a refused connection or a non-zero process exit is a value,
  not a crash.
- A bad argument to a native (an out-of-range byte, an invalid handle) is a
  diagnostic via `Error`.
- `file.exists` is the one total `Boolean`; it cannot report *why* a path is
  not there.

A wrapper must force the native result before it builds `Right`.  `try`
catches only the effects performed while its body is forced, so
`try {() = Right (read_file path)} ...` would hide the `Error` inside the
unforced `String`.  The implementation writes a strict binding (or
`Memory.force`) around the native call, and the tests include the failure
path.  The same rule applies to every `Either` wrapper below.

### 3.3 Handles

Native handles are `Int`s.  The stdlib wraps them in transparent records:

```marr
type Socket   = #{ val raw Int }
type Listener = #{ val raw Int }
```

This follows the `Map`/`Set` precedent: the representation is visible in
0.2.8 and becomes opaque at `0.3.1`.  A program should never construct a
handle by hand; that is the same rule as "do not construct a `Map` record".
The interpreter keeps a per-run table from `Int` to the host socket or
process, so a stale handle is a diagnostic rather than a crash.

The alternative is a new opaque type constructor now (D2).  It is more work
and pre-empts `0.3.1`; D2 is settled in favour of the transparent handle.

### 3.4 No new syntax

Nothing here adds a keyword, a declaration form or a type-system feature.
The work is native operations, source modules and tests.  If a piece cannot
be written without a language change, it is listed in §20 instead.

### 3.5 Module names

The source files are lower case and the headers are the capitalised spelling,
as with the existing modules: `io.marr` is `module Io`, `file.marr` is
`module File`, `net.marr` is `module Net`, and so on.  A source module may
share a header with a native module; `random.marr` is already `module Random`
next to `@native Random`, and `import file` versus `import @native File`
keeps them apart.  The source module imports the native names it wraps with
`as` (`read_file as native_read_file`) so the wrapper and the native name do
not collide.

## 4. Native additions

Names are flat in the interpreter, so every new name is unique across the
native modules.  A source module imports what it needs and may rename with
`as`.

### 4.1 `Input`

```text
input_eof : () -> {Input} Boolean
read_all  : () -> {Input} String
```

`input_eof` blocks until stdin has a byte or reaches end of file; it is the
only way a line loop can stop without turning EOF into `Error`.  `read_all`
reads the rest of stdin strictly and returns it unchanged; at EOF it is
`""`.  It consumes the remaining input, so it is not mixed with
`read_string` in the same program.

The existing `read_string` keeps its behaviour: EOF is a diagnostic.

### 4.2 `Output`

```text
esay  : A -> {Output} ()
esayn : A -> {Output} ()
```

Same rendering as `say`/`sayn`, written to standard error.  The effect is
still `Output`; there is no `ErrorOutput`.

### 4.3 `Env`

```text
env_has    : String -> {Env} Boolean
unset_env  : String -> {Env} ()
env_names  : () -> {Env} [String]
```

`env_has` distinguishes "unset" from "set to the empty string", which
`get_env` cannot.  `unset_env` removes a variable.  `env_names` returns the
names the host reports; the order is not specified.

### 4.4 `File`

```text
read_bytes      : String -> {File; Error} [Int]
write_bytes     : String -> [Int] -> {File; Error} ()
append_bytes    : String -> [Int] -> {File; Error} ()
rename_file     : String -> String -> {File; Error} ()
make_directory  : String -> {File; Error} ()
make_directory_all : String -> {File; Error} ()
remove_directory : String -> {File; Error} ()
file_size       : String -> {File; Error} Int
file_modified_ms : String -> {File; Error} Int
```

The byte operations reject an element outside 0–255 with `Error`; the stdlib
`file` wrapper returns the message as `Left`.  `make_directory` fails if the
directory exists; `make_directory_all` creates parents and succeeds if it
already exists.  `remove_directory` removes only an empty directory; a
recursive remove is not part of 0.2.8.  Sizes are bytes; modification times
are milliseconds since the Unix epoch.

### 4.5 `Time`

```text
time_monotonic_ms        : () -> {Time} Int
time_unix_ms             : () -> {Time} Int
time_local_offset_minutes : () -> {Time} Int
```

`time_monotonic_ms` is a non-decreasing clock with an arbitrary zero.
`time_unix_ms` is wall-clock milliseconds since 1970-01-01T00:00:00Z.
`time_local_offset_minutes` is the host's current UTC offset including
daylight saving, in minutes east of UTC.  The existing `time_ms` stays CPU
time; the stdlib names it `cpu_ms` and adds the new clocks under their own
names.

### 4.6 `Process` (new, D3 settled)

```text
process_run    : String -> [String] -> {Process; Error} (Int, (String, String))
process_run_in : String -> [String] -> String -> {Process; Error} (Int, (String, String))
```

The command is run directly, **not through a shell**.  The result is
`(code, (stdout, stderr))`; code 0 is success.  `process_run_in` takes a
working directory; an empty string means "inherit the current directory".
The child inherits the parent's environment and has no stdin (the parent
does not write to it).  The call waits for the child and captures its whole
output; it is not a streaming or interactive API.

A missing executable, a bad working directory or a wait failure performs
`Error`.  A non-zero exit is a normal result.

### 4.7 `Net` (new)

```text
net_connect   : String -> Int -> {Net; Error} Int
net_listen    : String -> Int -> {Net; Error} Int
net_accept    : Int -> {Net; Error} (Int, (String, Int))
net_local_port : Int -> {Net; Error} Int
net_resolve   : String -> {Net; Error} [String]
net_send_bytes : Int -> [Int] -> {Net; Error} Int
net_recv_bytes : Int -> Int -> {Net; Error} [Int]
net_peer_address : Int -> {Net; Error} (String, Int)
net_close     : Int -> {Net} ()
net_close_listener : Int -> {Net} ()
```

`net_connect host port` resolves the host and opens a TCP connection.
`net_listen host port` binds and listens; port 0 asks the host for an
ephemeral port, which `net_local_port` returns.  `net_accept` blocks and
returns the socket and the peer as `(host, port)`.  `net_resolve` returns
numeric addresses.  A handle is a raw `Int`; the source `net` module wraps it
in a `Socket` or `Listener` record (D2).

`net_send_bytes` writes as much as the host accepts and returns the count;
`net_recv_bytes n` returns at most `n` bytes, and `[]` means the peer closed.
`net_close` and `net_close_listener` are idempotent.  All operations are
blocking; there are no timeouts, no UDP and no TLS.

### 4.8 Host implementation notes

The host side stays inside `src/IntInterpreter.hs` and the existing
dependencies, except for `network` and `time`:

| Native | Host library |
|---|---|
| `Net` | `Network.Socket`: `getAddrInfo`, `socket`, `bind`, `listen`, `accept`, `connect`, `send`, `recv`, `close` |
| `Process` | `System.Process.readCreateProcessWithExitCode` with `proc` (not `shell`) and `cwd` |
| `Time` | `GHC.Clock.getMonotonicTimeNSec`, `Data.Time.Clock.POSIX.getPOSIXTime`, `Data.Time.LocalTime.getCurrentTimeZone` |
| `File` bytes | `Data.ByteString` plus `System.Directory` for rename, create, remove, size and mtime |
| `Input` | `System.IO.hIsEOF` and a strict `Data.Text.IO.hGetContents` |
| `Output` stderr | `System.IO.hPutStr`/`hPutStrLn` on `stderr` |
| `Env` | `System.Environment.lookupEnv`, `unsetEnv`, `getEnvironment` |

The interpreter state gains a handle table: `nextHandle` and a map from
`Int` to the host socket or listener.  `close` removes the entry; the end of
a run closes anything left.  This keeps handles local to one interpreter
run, which matters for the test suite.

## 5. `io`

```text
read_line     : () -> {Input} String
read_line_opt : () -> {Input} Maybe[String]
read_lines    : () -> {Input} [String]
read_all      : () -> {Input} String

read_int     : () -> {Input} Int
read_float   : () -> {Input} Float
read_boolean : () -> {Input} Boolean

esay      : String -> {Output} ()
esayn     : String -> {Output} ()
```

`read_line` is `read_string`; at EOF it performs `Error`.  `read_line_opt`
returns `None` at EOF and never performs `Error` for EOF.  `read_lines` reads
until EOF.  `read_all` is the strict native read; it does not normalise line
endings.  `esay`/`esayn` write to standard error.

`io` is deliberately a thin layer.  It exists so that a program has one
import for the standard streams, not to hide `Input`/`Output`.

## 6. `file`

```text
read_text    : String -> {File} Either[String; String]
write_text   : String -> String -> {File} Either[String; ()]
append_text  : String -> String -> {File} Either[String; ()]

read_bytes   : String -> {File} Either[String; Bytes]
write_bytes  : String -> Bytes -> {File} Either[String; ()]
append_bytes : String -> Bytes -> {File} Either[String; ()]

read_lines   : String -> {File} Either[String; [String]]
write_lines  : String -> [String] -> {File} Either[String; ()]

exists       : String -> {File} Boolean
delete       : String -> {File} Either[String; ()]
rename       : String -> String -> {File} Either[String; ()]
list         : String -> {File} Either[String; [String]]

make_directory     : String -> {File} Either[String; ()]
make_directory_all : String -> {File} Either[String; ()]
remove_directory   : String -> {File} Either[String; ()]

size        : String -> {File} Either[String; Int]
modified_ms : String -> {File} Either[String; Int]
```

`read_lines` is `text.lines`; `write_lines` joins with `\n` and writes a
trailing newline for a non-empty list, and writes nothing for `[]`.
`exists` is total and does not distinguish "absent" from "not inspectable".
Every other function reports the native message as `Left`.

`read_text`/`write_text` are the native text operations under the names the
module map uses.  A program that wants the old names imports `@native File`
instead.

## 7. `path`

Pure lexical operations (D6, settled).  The first release defines the portable
subset: `/` is the separator, a leading `/` is absolute, and a Windows drive
letter is ordinary text.  Host-specific path rules are a later native `Path`.

```text
separator  : () -> String
join       : String -> String -> String
join_all   : [String] -> String
split      : String -> [String]
normalize  : String -> String
basename   : String -> String
dirname    : String -> String
extension  : String -> String
stem       : String -> String
is_absolute : String -> Boolean
is_relative : String -> Boolean
```

- `join a b`: if `b` is absolute, `b`; if `a` is empty, `b`; if `b` is empty,
  `a`; otherwise join with one `/`, stripping a trailing separator from `a`
  and a leading one from `b`.
- `split "/a/b"` is `["a", "b"]`; empty components are dropped.
- `normalize` resolves `.` and `..` lexically, collapses repeated separators,
  keeps a leading `/`, and removes a trailing separator except at the root.
  `normalize ""` is `"."`.
- `basename "/"` is `"/"`; `dirname "/"` is `"/"`; `basename "/a/b/"` is
  `"b"`; `dirname "a"` is `"."`.
- `extension "a.tar.gz"` is `".gz"`; `extension ".bashrc"` is `""`;
  `stem "a.tar.gz"` is `"a.tar"`.
- `is_absolute s` is a non-empty `s` whose first code point is `/`.

`normalize` never touches the filesystem and does not resolve symlinks.

## 8. `args`

The module parses the strings `System.args ()` already returns; it does not
read the configuration itself.

```marr
type Spec = #{
  val flags [String];
  val options [String]
}

type Parsed = #{
  val flags [String];
  val options [(String, String)];
  val positional [String]
}

parse : Spec -> [String] -> Either[String; Parsed]

has_flag  : String -> Parsed -> Boolean
option    : String -> Parsed -> Maybe[String]
positional : Parsed -> [String]
```

`--name` is a flag when `name` is in `Spec.flags`; `--name value` and
`--name=value` are options when `name` is in `Spec.options`.  `--` stops
parsing, and the rest is positional.  A name in both lists, an unknown
`--name`, an option without a value and a token that starts with a single `-`
are `Left`.  A later occurrence of an option wins; `has_flag` answers whether
the flag occurred at least once.

The schema-driven parser (options declared in `marr.av`) is D7; it is not
part of this draft.

## 9. `env`

```text
get    : String -> {Env} Maybe[String]
get_or : String -> String -> {Env} String
set    : String -> String -> {Env} ()
unset  : String -> {Env} ()
has    : String -> {Env} Boolean
names  : () -> {Env} [String]
```

`get` returns `Some value` for a set variable, including the empty string,
and `None` for an unset one.  `get_or name default` is `get` with a fallback.
`names` returns the host's names; the order is not specified.

## 10. `process`

```marr
type Result = #{
  val code Int;
  val stdout String;
  val stderr String
}

run    : String -> [String] -> {Process} Either[String; Result]
run_in : String -> String -> [String] -> {Process} Either[String; Result]
check  : Result -> Either[String; Result]
```

`run command args` runs the command directly, waits, and captures both
streams.  `run_in cwd command args` sets the working directory; an empty
`cwd` inherits.  `check` turns a non-zero code into `Left "command failed with
code n"` and leaves a zero code as `Right`.

The child inherits the environment and does not receive stdin.  Streaming,
interactive processes and a process handle are deferred to the concurrency
work (`0.2.9.3`), because they need a thread to drain the pipes.

## 11. `time`

```marr
type Date = #{
  val year Int;
  val month Int;
  val day Int
}

type Clock = #{
  val hour Int;
  val minute Int;
  val second Int;
  val millisecond Int
}

type DateTime = #{
  val date Date;
  val clock Clock;
  val offset_minutes Int
}
```

```text
cpu_ms    : () -> {Time} Int
monotonic_ms : () -> {Time} Int
unix_ms   : () -> {Time} Int

sleep_ms  : Int -> {Time} ()

local_offset_minutes : () -> {Time} Int
now       : () -> {Time} DateTime

from_unix_ms : Int -> DateTime
to_unix_ms   : DateTime -> Either[String; Int]

to_iso8601   : DateTime -> String
to_rfc3339   : DateTime -> String
```

- `cpu_ms` is the old `time_ms`; `monotonic_ms` and `unix_ms` are the new
  native clocks.
- `sleep_ms n` sleeps for `n` milliseconds; `n <= 0` is a no-op.  It
  multiplies by 1000 and calls the native microsecond `sleep`.
- `from_unix_ms` converts to UTC (`offset_minutes` 0).  It handles negative
  times with floor division, so dates before 1970 are correct.
- `to_unix_ms` validates the fields (month 1–12, a real day in that month,
  hour 0–23, minute and second 0–59, millisecond 0–999) and returns `Left` for
  an invalid date.
- `to_iso8601` writes `YYYY-MM-DDTHH:MM:SS.mmm` without a zone;
  `to_rfc3339` appends `Z` for offset 0 and `±HH:MM` otherwise.
- `now` uses `unix_ms` and `local_offset_minutes`.
- There is no IANA time-zone database; a program gets the current offset, not
  historical or future offsets.

## 12. `test`

```marr
type Case = #{
  val name String;
  val body () -> {Error; Output} ()
}

type Report = #{
  val passed Int;
  val failed Int
}

test : String -> (() -> {Error; Output} ()) -> Case

assert_eq    : [A] A -> A -> {Error} ()
assert_ne    : [A] A -> A -> {Error} ()
assert_true  : Boolean -> String -> {Error} ()
assert_false : Boolean -> String -> {Error} ()
assert_error : (() -> {Error; Output} A) -> {Error; Output} ()

run      : [Case] -> {Output} Report
run_main : [Case] -> {Output; System} ()
```

`assert_eq` reports `expected <x>, got <y>`; `assert_ne` is the negation and
reports `expected values to differ, both are <y>`.  `assert_error body` forces
the body, because `try` only catches an error performed while the body is
forced; when the body returns, it reports `expected an error, got <value>`.
The failed assertion itself performs `Error`, which is why the result row is
`{Error; Output}`: a case body can only be marked `FAIL` by performing the
effect.  `assert_true` and `assert_false` fail with the caller's message
verbatim.

`run` executes every case under `try`: a case that returns is `ok`, a case
that performs `Error` is `FAIL` with the message.  It prints one line per
case and returns the counts.  The lines are exactly

```text
ok name
FAIL name: message
```

A failure is data, not an exception, so all cases run.  `run_main` prints the
summary `N passed, M failed` (always plural) and calls `System.exit` with 0
when `failed == 0` and 1 otherwise; both streams are flushed first so the
summary survives the exit.

`marran test [FILE]` is `run` with `FILE` defaulting to `tests.marr`; the
file's `main` calls `run_main`.  The positional target wins over
`--input-file`, which wins over `tests.marr`; the configured `inputFile` is
ignored, because it names the program rather than the tests.  There is no test
discovery and no new effect (D9).  Per-case lines and the summary go to
standard output.

**Implemented in `0.2.8.1`** as specified; the module is
`app/stdlib/test.marr`.

## 13. `log`

```marr
enum Level
| Debug
| Info
| Warn
| Error

type Logger = #{ val level Level }

level_from_string : String -> Maybe[Level]
default : () -> {Env} Logger

enabled : Logger -> Level -> Boolean

debug : Logger -> String -> {Output} ()
info  : Logger -> String -> {Output} ()
warn  : Logger -> String -> {Output} ()
error : Logger -> String -> {Output} ()
```

`default` reads `MARR_LOG_LEVEL` and falls back to `Info` when the variable is
unset, empty or unknown.  `level_from_string` trims and folds case, and accepts
only `debug`, `info`, `warn` and `error`.  The CLI reads `marr.av`'s
`log.level` and sets `MARR_LOG_LEVEL` before the interpreter starts; this keeps
the language surface small and gives the configuration a working consumer.  The
CLI sets it for `run` and `test` only, and an absent `log.level` leaves the
caller's environment alone, so a shell-set level still works.  `debug`, `info`,
`warn` and `error` write `TAG message` to standard error when the level is
enabled; the tags are `DEBUG`, `INFO`, `WARN` and `ERROR`, there is no
timestamp and no module name, and `debug` is filtered by default.

The alternative is a native `Config` module or a `Log` effect (D10).  The
draft recommends the `Logger` record plus the environment bridge: it is
testable, a program can build its own logger, and no new effect is needed.

`marr.av` gains:

```av
log {
  level "info"
}
```

Only `level` is in the 0.2.8 schema; `format` and a file destination are
later.  The field accepts `debug`, `info`, `warn` and `error` in any case and
is rejected with `E0022` otherwise.

**Implemented in `0.2.8.1`** as specified; the module is
`app/stdlib/log.marr`.

## 14. `net`

```marr
type Socket   = #{ val raw Int }
type Listener = #{ val raw Int }
type Address  = #{ val host String; val port Int }
```

```text
connect   : String -> Int -> {Net} Either[String; Socket]
listen    : String -> Int -> {Net} Either[String; Listener]
accept    : Listener -> {Net} Either[String; (Socket, Address)]
local_port : Listener -> {Net} Either[String; Int]
resolve   : String -> {Net} Either[String; [String]]

send_bytes : Socket -> Bytes -> {Net} Either[String; Int]
send_text  : Socket -> String -> {Net} Either[String; Int]
send_all   : Socket -> Bytes -> {Net} Either[String; ()]
recv_bytes : Socket -> Int -> {Net} Either[String; Bytes]
recv_text  : Socket -> Int -> {Net} Either[String; String]
peer_address : Socket -> {Net} Either[String; Address]

close          : Socket -> {Net} ()
close_listener : Listener -> {Net} ()
```

- `connect` resolves the host and opens a TCP connection; `listen` binds and
  listens.  Port 0 asks for an ephemeral port; `local_port` reports it.
- `accept` blocks and returns the peer.  `resolve` returns numeric addresses.
- `send_bytes` may send fewer bytes than requested; `send_all` loops until
  the whole array is written and reports `Left` if a send makes no progress.
  An empty array is already written, so `send_all` accepts it without a host
  call.
- `recv_bytes n` returns at most `n` bytes; `Right []` means EOF, and
  `n <= 0` returns `Right []` without blocking.
- `recv_text` decodes UTF-8 strictly.  A TCP stream may split a code point
  between reads, so a line protocol should use `recv_bytes` and frame the
  bytes itself; `recv_text` is for a complete, small message.
- `peer_address` returns the peer host and port.
- `close` and `close_listener` are idempotent.
- IPv4 and IPv6 literals are accepted as host strings.  UDP, timeouts and TLS
  are not part of this release.

The `net` module is the `Either`-returning surface above.  It wraps a native
`Net` module whose operations perform `Error` and return the raw values:
`net_connect`, `net_listen`, `net_accept`, `net_local_port`, `net_resolve`,
`net_send_bytes`, `net_recv_bytes`, `net_peer_address`, `net_close` and
`net_close_listener`.  `send_all`, `send_text`, `recv_text` and the record
types are written in Mårran.  Handles are the `Int` of D2.  Every native
failure, including a stale handle, becomes `Left` in the source surface; the
two closes are idempotent and do not fail.

## 15. `http`

HTTP/1.1 over `net`, in Mårran (D8, settled).  There is no native HTTP module.

```marr
type Url = #{
  val scheme String;
  val host String;
  val port Int;
  val path String;
  val query String
}

type Request = #{
  val method String;
  val path String;
  val headers [(String, String)];
  val body String
}

type Response = #{
  val status Int;
  val reason String;
  val headers [(String, String)];
  val body String
}
```

```text
parse_url  : String -> Either[String; Url]
show_url   : Url -> String

request : String -> Url -> String -> [(String, String)] -> {Net} Either[String; Response]
get     : String -> {Net} Either[String; Response]
post    : String -> String -> [(String, String)] -> {Net} Either[String; Response]

header : String -> Response -> Maybe[String]

parse_request  : String -> Either[String; Request]
parse_response : String -> Either[String; Response]
show_request   : Request -> String
show_response  : Response -> String

serve_once : Listener -> (Request -> Response) -> {Net} Either[String; ()]
serve      : Int -> (Request -> Response) -> {Net; Error} ()
```

- `parse_url` accepts `http://host[:port][/path][?query]`; the default port
  is 80 and the default path is `/`.  `https` is `Left "https is not
  supported in this release"`.
- `request method url body headers` adds `Host`, `Content-Length` and
  `Connection: close` unless the caller supplied them.  `get` and `post` are
  the two usual spellings.
- `header name response` is case-insensitive and returns the first value.
- `parse_response` supports `Content-Length`, `chunked` and
  read-until-close; any other `Transfer-Encoding` is `Left`.
- `parse_request` requires a valid request line and headers; a request body
  is read according to `Content-Length`.
- `serve_once` accepts one connection, reads one request, writes one response
  and closes.  `serve port handler` binds `0.0.0.0` and loops over
  `serve_once`, one connection at a time.  A slow client blocks the server;
  concurrency is `0.2.9.3`.
- Responses always carry `Content-Length` and `Connection: close`.  There is
  no keep-alive, no redirect, no cookie jar, no compression, no HTTPS and no
  HTTP/2.
- Header bytes are capped at 64 KiB and a body at 8 MiB; a larger message is
  `Left`.  The limits are constants, not configuration in this release.

## 16. Effects and modules at a glance

| Module | Effect | Native names |
|---|---|---|
| `io` | `Input`, `Output` | `input_eof`, `read_all`, `esay`, `esayn` + the existing streams |
| `file` | `File` | the existing `File` names plus the new byte/directory names |
| `path` | none | none |
| `args` | none | `System.args` |
| `env` | `Env` | `env_has`, `unset_env`, `env_names` + the existing pair |
| `process` | `Process` | `process_run`, `process_run_in` |
| `time` | `Time` | `time_monotonic_ms`, `time_unix_ms`, `time_local_offset_minutes` + `time_ms`, `sleep` |
| `test` | `Output` (`run_main` also `System`) | none |
| `log` | `Env`, `Output` | none |
| `net` | `Net` | the ten `net_*` names |
| `http` | `Net` (`serve` also `Error`) | none |

## 17. Tests and exit criteria

- `test/BuiltinSpec.hs` is the table check: every new name must have a
  checker scheme and an interpreter value.  It already fails when the two
  sides drift.
- `test/StdlibSpec.hs` gains one program per module:
  - `io`: scripted stdin, stdout and stderr.
  - `file`: a temporary directory; text and byte round trips, append, rename,
    directories, size and mtime.
  - `path`: a table of lexical cases, including `.`, `..`, empty components
    and a leading `/`.
  - `args`: flags, options, `=`, the `--` terminator and every error.
  - `env`: a unique variable; set, get, has, unset, names.
  - `process`: run a known command (the test uses `sh -c` on POSIX and a
    platform equivalent on Windows), check code and captured streams.
  - `time`: conversion tables for 1970, leap years, 2000-02-29, 2100-03-01
    and negative times; monotonic non-decreasing; Unix clock near the host
    clock; offset in range.
  - `test`: a passing and a failing case; the runner reports the failure and
    the counts.
  - `log`: level filtering and the exact stderr line.
  - `net`: a loopback echo server in a Haskell thread, `connect`/`accept`,
    `send_all`, `recv_bytes` until `[]`, `local_port`, `resolve`.
  - `http`: pure `parse_url`/`parse_*`/`show_*` cases; a loopback client
    against a Haskell HTTP server; `serve_once` against a Haskell client.
- The network tests use loopback only and never touch an external host.
- The guide gains a chapter for the system modules and a chapter for the
  network modules; `docs/stdlib.md` gains a section per module; every
  signature is audited against `app/stdlib`.
- The release is done when the suite is green, the native table check is
  green, and no new native name is undocumented.

## 18. Implementation order

1. Native table and interpreter plumbing: the handle table, `network` and
   `time` dependencies, and the `BuiltinSpec` entries.
2. `Input`/`Output`/`Env`/`File`/`Time` additions; tests.
3. `io`, `file`, `path`, `args`, `env`, `time`; tests.
4. `Process`; `process`; tests.
5. `test` and `marran test`; `log` and the `marr.av` `log.level` field.
6. `Net`; `net`; tests.
7. `http`; tests.
8. Reference, guide, design record, release.

Steps 6–7 are the risky ones: they add a new dependency, a handle table and
blocking host calls.  Steps 1–5 are ordinary native and source work.

## 19. Decisions for the maintainer

Each decision has a recommendation, but the choice is the maintainer's.

| # | Decision | Options and consequences | Status |
|---|---|---|---|
| D1 | Release split | Keep `0.2.8.0` = group 5, `0.2.8.1` = group 6, `0.2.8.2` = group 7a.  Or merge group 5 and 6. | **Settled (roadmap):** keep the split. |
| D2 | Handle representation | (a) `Int` handles, transparent stdlib records.  (b) A new opaque native type now. | **Settled 2026-12-04: (a).** |
| D3 | Process effect | (a) New `Process` module/effect.  (b) Extend `System` with `process_run`. | **Settled 2026-12-04: (a).** |
| D4 | Error convention | (a) Natives perform `Error`; stdlib returns `Either` for ordinary failures.  (b) New natives return `Either` directly. | **Settled 2026-12-04: (a).** |
| D5 | `io` additions | (a) Add `input_eof`, `read_all`, `esay`, `esayn`.  (b) Keep `io` as pure aliases and leave EOF/stderr to the natives. | **Settled 2026-12-04: (a).** |
| D6 | `path` | (a) Pure POSIX subset.  (b) Native `Path` over Haskell `filepath` for host-exact rules (more work, platform-specific). | **Settled 2026-12-04: (a).** |
| D7 | `args` | (a) A small `Spec` parser over `System.args`.  (b) An option schema in `marr.av`. | **Settled 2026-12-04: (a).** |
| D8 | `http` | (a) Mårran over `net`, client and single-connection server.  (b) A native HTTP library.  (c) Client only, server after concurrency. | **Settled 2026-12-04: (a).** |
| D9 | `test` | (a) `Case`/`run`/`run_main` and `marran test` as a default-file run.  (b) A new `Test` effect and CLI discovery. | **Settled 2026-12-04: (a).** |
| D10 | `log` | (a) `Logger` record plus `MARR_LOG_LEVEL` set by the CLI from `marr.av`.  (b) A native `Config` module.  (c) Program-configured only. | **Settled 2026-12-04: (a).** |
| D11 | `time` | (a) Pure civil-date conversion plus three clock natives.  (b) Native `localtime` and formatting. | **Settled 2026-12-04: (a).** |
| D12 | Names | `Level.Error` next to the `Error` effect; `cpu_ms` versus keeping `time_ms`; `process.run` versus `process.run_process`. | **Settled 2026-12-04:** `Level.Error`, `cpu_ms` alias, `process.run`. |
| D13 | Dependencies | Add `network` and `time`.  `process`, `directory`, `filepath` are already present. | **Settled 2026-12-04:** add both. |

## 20. Not in 0.2.8

- TLS, HTTPS and certificate handling.
- UDP, Unix-domain sockets, socket timeouts and non-blocking sockets.
- Concurrency, keep-alive servers, streaming or interactive processes.
  These wait for `0.2.9.3`.
- HTTP/2, compression, redirects, cookies and a general header/body policy.
- IANA time zones and historical offsets.
- Windows drive-letter and UNC path semantics; `path` is the portable POSIX
  subset until a native `Path` is accepted.
- Binary standard input; `io` is text, `file` and `net` carry bytes.
- A `Config` native, a `Log` effect, and schema-driven argument parsing.
