# Standard library 0.2.8.4 — audit (draft)

Status: **draft**, 2026-12-04.  This is the audit required by `0.2.8.4`
(group 7c): a full pass over the standard library for bugs, avoidable work,
missing native operations, APIs that cannot express the intended use, and gaps
in documentation and tests.  No source file has been changed for this release
yet.

The scope is every bundled module and every native operation it uses:

- 33 source modules under `app/stdlib/`, 554 exported functions;
- 179 native builtins (`src/Builtins.hs`), with their implementations in
  `src/Interpreter.hs`;
- the reference (`docs/stdlib.md`), the guide chapter
  (`docs/guide/16-stdlib.md`), the tests (`test/StdlibSpec.hs`) and the guide
  examples.

The audit is deliberately conservative about language design: a finding that
would change semantics, a name, a signature or an observable evaluation order
is listed as a **decision**, not fixed.  Findings marked *reproduced* were
checked by running a small program against the current tree; the rest come
from reading the implementation and the docs.

Severity used below:

| Mark | Meaning |
|---|---|
| **P0** | Wrong result, crash, data loss, or a security-relevant parser bug. |
| **P1** | A documented behaviour the implementation does not have, or an API that cannot express its intended use. |
| **P2** | Avoidable work with a large constant or asymptotic cost. |
| **P3** | Documentation or test gap. |

## 0. Decisions recorded

On 2026-12-05 the following were chosen:

| ID | Decision |
|---|---|
| D1 | Replace `VArray [Address]` with a contiguous vector now. |
| D3 | Add pure division/remainder operations. |
| D4 | Pin UTF-8 for text files and standard streams. |
| D7 | Full HTTP API redesign: effectful handler, binary bodies, chunked writer, limits and a way to stop. |
| D5 | Keep the membership semantics for mixed comparators; apply only the unconditional wins. |
| D11–D13 | The minimal native package plus the Regex and Iter additions. |
| D2 | `Array.any`/`all` short-circuit. |
| D3 | Add pure `quot`/`rem`; `%` performs `Error` on a zero divisor. Float arithmetic stays pure: `/.` keeps IEEE `Infinity`/`NaN`, and `%.` returns `NaN` on a zero divisor. |
| D6 | Keep `Builder = [String]` and make `format` linear. |
| D8 | `Test.Case` is effect-polymorphic (`Case R`). |
| D9 | `Net.send_text` sends the whole text and returns `Either[String; ()]`. |
| D10 | Add `Process.run_bytes`; keep the text `run`. |
| D14 | `Array.head`/`tail` become `{Error}` operations. |
| D15 | Remove `app/stdlib/main.marr` from the standard library. |

The concrete surface of D7 (the HTTP redesign), D12 (Regex features) and D13
(Iter additions) is recorded in §11.  All fifteen decisions were implemented
in this release except the measurement work of §8.

---

## 1. Summary

| Area | Count | Worst item |
|---|---|---|
| Verified defects (P0/P1) | 15 | HTTP chunked parsing accepts malformed bodies |
| Avoidable work (P2) | 17 | quadratic text building in five modules |
| Missing native operations | 14 | no O(1) array length/index, no native UTF-8 |
| API decisions required | 14 | HTTP handler effects and binary bodies |
| Documentation gaps | 12 | `Map.size`/`Set.size` are documented O(1) but are O(n) |
| Test gaps | 10 | no malformed-chunked/TE tests, no encoding properties |

The three structural facts behind most of the performance findings:

1. **A native array is a Haskell linked list** (`VArray [Address]`), so
   `alen` is O(n) and `at` is O(n).  `Array.last` is O(n), and every loop
   written with `at` is O(n²).  `Map.size` and `Set.size` are documented O(1)
   but call `alen`.
2. **Text appends are strict.**  `++` copies both sides, so any loop written
   as `piece ++ recurse` is quadratic.  This is the shape of `Text.repeat`,
   `Format.format`, `Json.str_go`, `Csv` field building and three `Encoding`
   encoders/decoders.
3. **`slen` is `Data.Text.length`**, which counts code points and is O(n).
   Any loop that calls it per element is quadratic, and `Text.is_empty` is
   O(n) instead of O(1).

The three API gaps that matter most:

- `Http.serve` takes a pure `Request -> Response` handler, so a server cannot
  log, read a file or perform any other effect while handling a request; the
  body type is `String`, so binary bodies are `Left`.
- `Test.Case` fixes its body at `{Error; Output}`, so tests cannot use
  `File`, `Net`, `Env`, `Process`, `Input` or `Random` at all.
- `Process` captures both streams as `String`; binary output and output that
  is not valid UTF-8 cannot be captured.

---

## 2. Verified defects and clear bugs

These are bugs in the sense that the current behaviour contradicts the
documentation or silently loses data.  Most need no API change; the ones that
change parsing strictness or text encoding are marked with the decision they
touch.

### B-01. `Error.error` prints a thunk when its message is computed — **P0**

`src/Interpreter.hs:881` reads the message with `readCell`, not
`forceValue`.  A string literal is already a value, so literals work; any
computed message is still a `VThunk` and is printed by `pretty`:

```text
error[E0020]: !vthunk: (++ 'a' 'b')!
```

*Reproduced* with `error ('a' ++ 'b')`.  A handler that later forces the
message (`sayn msg`, `slen msg`) accidentally works; the uncaught diagnostic
and any handler that re-raises the message do not.

**Fix:** `error` must force its argument (`forceValue addrArg`) before
`stringify`.  No API change.  Add a regression test with a computed message.

### B-02. `random_string` does not force its length — **P0**

`src/Interpreter.hs:943` uses `readCell addr`, so any length that is not a
literal fails:

```text
error: `random_string` needs an Int as its length
  sayn (random_string (1 `+` 1))
```

*Reproduced.*  **Fix:** use `forceValue`.  No API change.

### B-03. `Random.random_int` silently accepts a reversed or out-of-range range — **P0**

`src/Interpreter.hs:934` converts both bounds with `fromIntegral` to the
host `Int` and calls `randomRIO`.  Two consequences, both reproduced:

- `random_int 5 1` returns values in `1..5` (it does not fail, and it does not
  respect the written bounds);
- `random_int 0 10^30` returns a value near the wrapped 64-bit range, not a
  value near `10^30`.

The source `random` module exports `checked_random_int` as `random_int`, so
the documented surface is safe; the native name is still importable with
`import @native Random [random_int]`, and the docs explicitly say an unchecked
native exists.  **Fix:** validate `lo <= hi` and the host range in the native
operation and report a diagnostic (`programError`, like `%` with a zero
divisor) or generate on `Integer`.  The first keeps the type; the second keeps
the full `Int` range.  This is a small semantic choice (see D3b).

### B-04. `Http.dechunk` accepts malformed chunked bodies — **P0 (security-adjacent)**

`app/stdlib/http.marr:318-351`.  Four independent leniencies, all reproduced
with `parse_response`:

| Input | Current result | Correct result |
|---|---|---|
| empty chunk-size line (`\r\n3\r\nabc...`) | `200 []` | `Left` |
| data not followed by CRLF (`4\r\nWikiXX...`) | `200 [Wikipedia]` | `Left` |
| bytes after the final `0` chunk | accepted, ignored | `Left` (or trailers, if supported) |
| many small chunks | per-chunk cap only; total can exceed 8 MiB | total cap |

The cause is `parse_chunk_size ""` returning `Some 0` (`hex_fold [] 0`) and
`dechunk_go` slicing `size + 2` without checking the two bytes.  **Fix:** reject
an empty size line, verify the CRLF after the data, reject trailing bytes
after the final chunk (or parse trailers), and enforce the total limit.  No
signature change, but stricter parsing can reject inputs that used to pass;
that is the point.

### B-05. `Http.parse_request` ignores `Transfer-Encoding` — **P0**

`request_body` (`http.marr:390`) only looks at `Content-Length`; the server's
`read_request` (`:555`) also computes the body length from `Content-Length`
alone.  A request with `Transfer-Encoding: chunked` is parsed with an empty
body; a request with both headers is parsed with the `Content-Length` body and
the chunked bytes are left unread:

```text
POST /x HTTP/1.1
Transfer-Encoding: chunked
Content-Length: 3

abc
```

*Reproduced:* `body: abc`.  Since the server closes after one request this is
not a keep-alive desync today, but it is the classic TE/CL ambiguity and it
will become one the moment keep-alive is added.  **Decision needed:** either
support chunked request bodies (and `read_request` reads to the `0` chunk) or
reject `Transfer-Encoding` and TE+CL with a clear `Left`.  Rejecting is the
smaller change and matches the documented "reads the body according to
`Content-Length`"; supporting is the more useful server.  See D7c.

### B-06. `Http` accepts any `HTTP/1.x` version — **P1**

`http.marr:218` and `:228` test `starts_with 'HTTP/1.'`.  `HTTP/1.99` is
accepted and reported as `HTTP/1.1` by `show_response` (the output is always
`HTTP/1.1`).  *Reproduced:* `parse_response` of `HTTP/1.99 200 OK` returns
`Right`.  **Fix:** accept exactly `HTTP/1.0` and `HTTP/1.1` (or parse the
minor and reject >1).  No API change.

### B-07. `Http.show_response` can emit both `Content-Length` and `Transfer-Encoding` — **P1**

`show_response` (`http.marr:455`) always calls
`ensure_header 'Content-Length'` and never chunks.  A handler that sets
`Transfer-Encoding: chunked` gets a response with both headers and an
unchunked body, which no conforming client will parse.  **Fix:** if the
handler sets a transfer encoding, either encode the body as chunks or reject
the response; otherwise add `Content-Length`.  This is part of the HTTP API
decision (D7d).

### B-08. `Http.serve` busy-loops on accept errors and never closes the listener — **P1**

`loop` (`http.marr:621`) retries `serve_once` immediately on every `Left`.
A persistent accept failure (for example `EMFILE`, or a listener that was
closed underneath the server) spins the CPU; the listener is never closed, so
the only exit is `System.exit`.  **Fix:** treat a failed accept as a terminal
`Left` after a bounded number of retries (or add a backoff), and close the
listener on exit.  A `serve_until`/`serve_n` variant would make this testable;
that is an API addition (D7e).

### B-09. `Http.parse_url` silently folds a fragment into the path or query — **P1**

`parse_url` (`http.marr:92-140`) splits the authority on the first `:` and the
remainder on the first `?`; `#` is not special.  `http://h/a#f` becomes path
`/a#f`, and `http://h?q#f` becomes query `q#f`.  The fragment is never sent to
a server.  There is also no IPv6 bracket handling (`[::1]:80` is split at the
first `:`), and userinfo is not recognised.  The documented shape
`http://host[:port][/path][?query]` does not include a fragment, so dropping
it would be correct; keeping it in the path is not.  **Decision needed:** drop
the fragment, add a `fragment` field to `Url`, or reject it; and either support
bracketed IPv6 or reject it explicitly.  Percent-decoding is not promised and
should stay raw (a server needs the encoded path), but the docs should say so.

### B-10. Text I/O is locale-dependent, not UTF-8 — **P1**

The language's strings are Unicode and the source loader reads UTF-8
(`src/Loader.hs`), but the text operations use the host locale:

- `File.read_file`/`write_file`/`append_file` use `Data.Text.IO`
  (`Interpreter.hs:1030-1050`);
- `Input.read_string` uses `getLine`, `read_all` uses `TIO.hGetContents`;
- `Output.say`/`sayn`/`esay` decode Text to `String` and use `putStr`/`hPutStr`;
- `Process` captures `String`.

Under `LC_ALL=C`, writing `chr 233` to a file returns
`commitAndReleaseBuffer: invalid argument (cannot encode character '\233')`
(*reproduced*); printing it fails the same way.  `app/stdlib/file.marr` says
"A text file is read and written as UTF-8 by the host", which is false when
the host locale is not UTF-8.  **Decision needed:** pin text files and the
three standard streams to UTF-8 (and decode process output explicitly), or
document locale dependence and point users at `read_bytes`/`write_bytes` and
`encoding`.  Pinning UTF-8 is the coherent choice for a language whose source
and string literals are UTF-8, but it changes host behaviour on non-UTF-8
systems.  See D4.

### B-11. `Path.reverse` is quadratic — **P2**

`app/stdlib/path.marr:96` is `array_concat [reverse rest, [x]]`, i.e.
`reverse rest ++ [x]`; the left operand is the long one, so every step copies
the whole accumulated suffix.  `basename`, `dirname` and `normalize` use it.
**Fix:** a tail-recursive accumulator (`foldl` with `Cons`) and no final
`++ [x]`.  No API change.

### B-12. `Array.last` and `Array.head`/`tail` report an empty array differently — **P1 (API inconsistency)**

`Array.last []` calls `at`, which performs catchable `Error`; `Array.head []`
and `Array.tail []` are pure and report diagnostic `E0020`.  Both are
documented, but a caller cannot handle "empty" uniformly.  **Decision:**
make `last` pure (`E0020`) and change its signature, add `last_opt`, or make
`head`/`tail` effectful.  See D14.

### B-13. `Net.send_text` may send fewer bytes than the text — **P1**

`net.marr:86` calls `send_bytes` once and returns its count.  `send_bytes` is
documented as a partial write; `send_all` exists precisely because of that.
`send_text` is the convenient API and almost every caller will treat `Right n`
as success.  **Decision:** make `send_text` loop and return
`Either[String; ()]`, add `send_text_all` and keep the partial primitive, or
document the partial write.  See D9.

### B-14. `Process` cannot capture binary or non-UTF-8 output — **P1**

`runProcessOp` (`Interpreter.hs:2366`) uses
`readCreateProcessWithExitCode` with `String`; the host decodes with the
locale and can fail on invalid bytes.  A command that writes a PNG or a
non-UTF-8 message cannot be captured.  The docs say "captures both streams"
without saying they are text.  **Decision:** add a `run_bytes` returning
`Bytes`, extend `Result` (breaking), or defer streaming/binary to the
concurrency release.  See D10.

### B-15. `Http.parse_request` drops bytes after the declared body — **P2**

`request_body` slices `n` bytes and ignores the rest of `bodyText`.  With
`read_request` the body is read exactly to `Content-Length`, so the extra
bytes stay in the socket; a direct `parse_request` on a raw message silently
drops them.  This is harmless while the server closes the connection, but it
is a desync waiting for keep-alive.  **Fix:** reject trailing bytes (or make
the server consume them).  Part of D7c.

---

## 3. Avoidable work

The following are not wrong results; they are places where the implementation
does much more work than the operation needs.  Most can be fixed without an
API change, and the source-level fixes are independent of D1/D3.

### P-01. Native arrays are linked lists — foundational

`VArray [Address]` (`Interpreter.hs:191`); `alen` is `length` (`:1839`),
`at` is `!!` (`:1871`), `take`/`drop` are list operations (`:1879`).  Native
arrays are lazy cells, which is correct, but they have no O(1) length or
index.  Consequences:

- `Array.last xs = at xs (alen xs - 1)` is O(n), not O(1);
- `Map.size` and `Set.size` are O(n), although the docs say O(1);
- any user loop with `at` is O(n²);
- `Regex` cannot fetch an instruction in O(1) (P-07);
- `Sort.chunks` calls `length` per chunk (P-06);
- `Http`/`Text` code that calls `alen` per element is quadratic.

A runtime representation with a contiguous vector of `Address` (with O(1)
length/index and O(1) slice views) would fix all of these without changing the
language surface; it is a large runtime change.  A separate opaque `Vector`
type is a new API.  Keeping the list and fixing each caller is the
conservative option.  **Decision D1.**

### P-02. Quadratic text building

Text `++` is strict and copies both operands, so `piece ++ recurse` is
quadratic.  The pattern appears in:

| Module | Code | Cost |
|---|---|---|
| `text` | `repeat` (`:100`), `fill_to` (`:106`) | O(n²) in output length |
| `format` | `format_go` (`:54`), `append`/`concat` via `array_concat` (`:38-40`) | O(n²) in template length |
| `json` | `str_go` (`:100`), `escape_chars` (`:452`), `take_number` (`:146`) | O(n²) per string/number |
| `csv` | `cur ++ c` in `csv_go`/`csv_quoted` (`:64-113`) | O(n²) per field |
| `encoding` | `decode_go` (`:88`), `encode_hex_go` (`:152`), `b64_encode_go` (`:191`) | O(n²) per string |
| `regex` | `replace_go` accumulator (`:552`) | O(n²) in output |
| `http` | `render_headers` (`:175`) | O(n²) in header count |

**Fix (no API):** accumulate pieces in a list and `join`/`concat` once, or
build reversed and reverse once.  This turns each into O(n) with the same
result.  `Format` also benefits from a list accumulator even if `Builder`
stays a list.

### P-03. `Text.index_of` is O(n²) and `Http.split_head` inherits it

`text.marr:68` tries every position and calls `native_sub i n hay`; `sub`
uses `T.drop`/`T.take`, both O(n) in code points, so the search is O(n²) even
for a one-character needle.  `Http.split_head` (`http.marr:196`) searches for
`\r\n\r\n` in the whole raw message, including the body, so parsing a large
response is quadratic in the body size.  **Fix (no API):** implement
`index_of` with `native_split needle hay` (a single O(n) split; an empty needle
is `Some 0`), or add a native index.  The split trick is exact for a non-empty
needle and returns the code-point length of the first piece.  This also fixes
`split_head`, `parse_chunk_size`, `Args` and `Path`.

### P-04. `slen` is O(n), and several loops call it per element

`Strings.slen` is `T.length`, which counts code points.  `Text.is_empty`
(`:33`) is therefore O(n), and `Path.last_dot` (`:101`) calls `slen s` on
every iteration, making it O(n²).  `Text.starts_with` (`:53`) and
`ends_with` (`:57`) call `slen` on both strings; `starts_with` can drop the
length check because `sub` already clamps, and `ends_with` needs a native
suffix test or an O(n) scan.  **Fix:** add a native `is_empty`/`null`, use
`T.null`; hold `slen` in a `val` in `last_dot`; add `starts_with`/`ends_with`
natives (N-01) or accept O(n) per call.

### P-05. `Map` and `Set` do not use their sorted invariant in several places

The representation is a sorted array plus a comparator (`map.marr:12-16`,
`set.marr:12-16`), and the docs state the costs honestly except for `size`:

- `Map.size`/`Set.size` are `alen`, O(n), but the docs say O(1) (P-01).
- `Map.lookup`/`member` (`:39`) use `array::find`, a linear scan, although
  the array is sorted by `cmp`.  Binary search is O(log n) and uses the same
  semantics.
- `Map.delete` (`:45`) filters the whole array; it could stop at the key.
- `Map.of_array` (`:54`) inserts n times: O(n²).  A stable sort by `cmp` plus
  a dedup that keeps the last pair is O(n log n) and preserves "last
  duplicate wins".
- `Map.map` (`:57`) and `Map.filter` (`:63`) rebuild through `insert`:
  O(n²).  Keys do not move, so mapping/filtering the array in place is O(n)
  and preserves sortedness.
- `Map.union` (`:75`) is n inserts into m: O(n·m).
- `Set.of_array` (`:86`) is n inserts: O(n²).
- `Set.union`/`intersection`/`difference`/`subset` (`:92-110`) are O(n·m)
  because each membership test scans; a merge is O(n+m) **when the two
  comparators agree**.
- `Set.map` needs the result comparator and still has to collapse duplicates;
  a stable sort by `cmpU` + dedup is O(n log n).
- `Set.filter` can filter in place O(n).

Binary search, `of_array`, `Map.map`/`filter`, `delete` early-stop and
`Set.filter` are unconditional wins with no API or semantic change.
`union`/`intersection`/`difference`/`subset` are only unconditional if the
comparators agree; the current docs explicitly support different comparators
(the result keeps `a`'s comparator and tests membership with `b`'s).  A fast
merge would change the result for mixed comparators, so it needs **D5**.

### P-06. `Sort.chunks` and the radix sort

`chunks` (`sort.marr:69`) calls `length l` for every chunk and then
`take size`/`drop size`: O(n²/32) just to split.  A single recursive splitter
that returns `(chunk, rest)` is O(n).  `radix_pass` (`:113`) filters the whole
list once per digit value (10 passes per digit), which is a large constant;
one pass into ten buckets is O(n) per digit.  `sort_by` (`:123`) converts the
array to a list and back, which is O(n) but allocates; `sort` is Int-only.
The hybrid itself (insertion sort on 32-element chunks + merge) is sound.

### P-07. `Regex` has no O(1) instruction fetch and re-scans suffixes

`nth_int` (`regex.marr:385`) walks a linked `[Int]` from the front on every
fetch; `class_has` does the same for each range.  `search_from` (`:511`) calls
`drop_chars start s` on every start, so the suffix scan alone is O(n²), before
`run_at` simulates the NFA from that start.  `replace_go` (`:552`) appends to
the result per match.  The NFA is still linear per start (no catastrophic
backtracking), but the whole match is O(n²·m) in the worst case.

Fixes that do not change the API: carry the suffix in `search_from` instead
of recomputing `drop_chars`, and accumulate replacement pieces.  O(1)
instruction fetch needs D1 (or a different compiled representation, which is
visible because `Regex.program` is a transparent `[Int]`).  The missing
syntax (`{n,m}`, `\d`/`\w`/`\s`, flags, captures) is documented as absent;
adding it is D12.

### P-08. `Encoding` pays a handler per arithmetic or indexing step

`idiv` (`encoding.marr:21`) wraps `/` in `under Error`; `code` (`:29`) wraps
`ord`; `char_of` (`:35`) wraps `chr`; `byte_at` (`:47`) wraps `at`.  A UTF-8
encode calls `idiv` several times per code point and `code` once; each call
installs and removes a handler.  `encode_chars` then builds an `[Int]` and
`pack` scans it again.  The result is correct but has a very large constant,
and `decode_go` adds the quadratic text append from P-02.

The biggest wins:

- accumulate decoded/encoded pieces and join once (P-02);
- precompute `slen` and indices instead of calling `idiv` in hot loops;
- a pure integer division/remainder native would remove the handlers
  (D3);
- a native UTF-8 encode/decode (`Data.Text.Encoding`) would remove the
  `[Int]` detour and give a strict decoder (N-12);
- `pad_count` (`:305`) calls `slen`/`sub` per trailing `=`, so a hostile
  string of `=` is O(n²); count from a single length.

### P-09. Non-tail recursion in `List`, `Iter`, `Io` and `Text`

`List.length`, `map`, `filter`, `append`, `take`, `drop`, `zip`, `any`, `all`,
`find`, `to_array` and `of_array`; `Iter.map`, `filter`, `take`, `drop`,
`zip`, `to_array`; `Io.collect`; `Text.lines_go` and `Path.normalize`'s
helpers are all non-tail.  They build one pending continuation/thunk per
element, so a long list or stream costs O(n) memory and cannot be used as a
constant-space loop.  `List.to_array` and `Iter.to_array` additionally build
through `array_concat [[x], rest]`, which is O(1) per step but forces the
whole recursion before the first cell is returned (non-tail).

Tail-recursive versions with an accumulator and one reverse are possible for
`length`, `map`, `filter`, `take`, `zip`, `to_array` and `collect` without
changing results.  `append` and `foldr` need more care (or a native list
builder).  This is an implementation choice, not an API change.

### P-10. `Http` accumulates and renders line by line

- `render_headers` (`:175`) is right-nested `++`, O(k²) in header count.
- `parse_header_lines` (`:244`) appends to `acc` with `array_concat`, O(k²).
- `dechunk_go` (`:327`) appends one element to `acc` per chunk, O(k²) in the
  number of chunks; a body of 8 MiB in 1-byte chunks is pathological.
- `read_until_close` (`:504`) calls `total_length chunks` on every read,
  O(k²) in the number of 64 KiB reads (small k).
- `read_headers`/`read_more` (`:526-555`) copy the whole accumulator on each
  read with `bytes_concat [acc, chunk]`; `read_more` asks for the whole
  remaining body, so the number of reads is small, but `read_headers` uses
  4 KiB reads and copies up to 64 KiB sixteen times.
- `show_response`/`exchange` encode the body once to measure it and again to
  send it.

Fixes: build headers with a list and join; carry a reversed chunk list and
`bytes_concat` once; compute the total from a counter; measure the body once.
No API change.

### P-11. `Args` accumulates by copying

`Args.go` (`args.marr:57`) appends every positional/flag with
`array_concat [acc, [x]]`, and `put_option` (`:93`) filters then appends for
every option.  A command line is short, so this is minor; a cons + reverse
would make it linear.

### P-12. Native string helpers

- `Strings.compare` (`Interpreter.hs:1727`) does `T.unpack` on both sides
  and compares `[Char]`; `T.compare` is the same order without the
  allocation.
- `Strings.chars` (`:1733`) allocates one `Text` per code point; the API
  requires it, but every parser that goes through `chars` pays it.
- `Strings.sub` (`:1695`) uses `T.drop`+`T.take`, O(n) in code points; it is
  the reason `Text.index_of` is quadratic.
- `Array.at` builds the error message with `length xs` twice, but only on the
  error path.
- `Array.foldr` (`:1856`) does `reverse xs` and then `foldM`; a direct fold
  would avoid the extra list, but the effect order must be checked before
  changing it.

### P-13. `Bytes.check` scans twice

`check` (`bytes.marr:61`) calls `first_bad` and then `of_array`, which scans
again and forces each element.  This is the documented 0.2.8.3 choice (a
single error message with the index); it is not a bug, but a native
`bytes_of_array` that reports the first bad index would halve the work.

### P-14. `Map`/`Set` transparency

The record fields are visible in 0.2.x (`docs/stdlib.md` says 0.3.1 makes
them opaque), so native `show` prints the comparator and native `==` compares
functions; the modules provide `show`/`equal`.  This is documented; no change
in this release.

### P-15. `Regex.find_all`/`replace` re-search from each match

`find_all_go` calls `search_from` from the end of the previous match; the
suffix is rescanned from there, which is the expected non-overlapping
algorithm but makes the worst case O(n²) even with an O(1) instruction fetch.
Documented as a Thompson NFA (no backtracking), not as linear.  No change
unless D12 chooses a native engine.

### P-16. `Sort.sort_by` round-trips through lists

`sort_by` (`:123`) does `to_array (timsort_by cmp (of_array xs))`: O(n)
allocation and two conversions.  A list-only or array-only implementation
would avoid it; the API is unchanged.

### P-17. `Text.repeat` can be a single native join

`repeat n s` is `s ++ repeat (n-1) s`; `join '' (replicate n s)` is O(n·|s|)
with the existing native join.  `fill_to` can build one repeated string and
slice it.  Both are source-only fixes.

---

## 4. Missing native operations and source workarounds

These are operations the source modules have to emulate, or cannot express
without losing information.  Each is an API addition and needs a decision;
the list is ordered by expected payoff.

| ID | Module | Missing | Current workaround | Cost |
|---|---|---|---|---|
| N-01 | `Strings` | `is_empty`, `starts_with`, `ends_with`, `index_of`, `lines`, `words` | `slen`, `sub`+`seq`, `index_of` via `sub`, `split`+filter | O(n)/O(n²) |
| N-02 | `Arrays` | O(1) `alen`/`at`; a builder or `of_list` | linked list; `array_concat [[x], rest]` | O(n), O(n²) loops |
| N-03 | `Bytes` | `append`, `find`, `split`, `starts_with` | `concat [[a],[b]]`, `to_array`+scan | O(n) copy/alloc |
| N-04 | `Net` | `recv_all`, `recv_line`, timeouts, `shutdown` | `recv_bytes` loop in the caller | unbounded blocking |
| N-05 | `Process` | binary capture, stdin, streaming | none | data loss |
| N-06 | `File` | `is_file`, `is_dir`, `walk`, `copy` | `file_exists`+`list_directory` | races, no types |
| N-07 | `Random` | seed/deterministic generator | none | untestable sequences |
| N-08 | `Time` | ISO/RFC parsing, timezone database | `from_unix_ms`/manual | gaps |
| N-09 | `Test` | effect-polymorphic cases | none | cannot test host modules |
| N-10 | `Http` | binary bodies, streaming, effectful handler, configurable limits, chunked writer | `String`, pure handler, constants | `Left`/unusable |
| N-11 | `Format` | opaque builder, numeric formatting | `[String]`, `show` | O(n²) |
| N-12 | `Encoding` | native UTF-8 encode/decode | `chars`+`[Int]`+handlers | large constant |
| N-13 | `Regex` | counted repetition, `\d`/`\w`/`\s`, flags, captures | rejected/absent | feature gap |
| N-14 | `Numbers` | pure division/remainder and pure indexing | `under Error` per call | handler churn |

N-14 deserves emphasis: `/` is effectful so a zero divisor is catchable, while
`%` is pure and reports E0020.  Every module that divides by a known non-zero
constant (`encoding`, `time`, `sort`, `http`, `json`) defines its own
`idiv` with `under Error`.  A pure `quot`/`rem` (E0020 on zero) would remove
that boilerplate and a handler per division.  This is a language/native
decision (D3), not something to slip in silently.

---

## 5. API decisions required

The findings below change semantics, names, signatures or observable
evaluation.  None is implemented.

### D1. Array representation

**Options:** (a) keep `VArray [Address]` and fix each caller; (b) make
`VArray` a contiguous vector of `Address` with O(1) length/index and O(1)
slice views; (c) add a separate opaque `Vector` type.

**Consequences:** (b) fixes `Array.at`, `Array.last`, `Map.size`/`Set.size`,
`Regex` instruction fetch and `Sort.chunks` at once, and keeps the language
surface; it is a large runtime change and slices can retain a large buffer.
(c) is a new API and leaves `[A]` as it is.  (a) is the conservative choice
but leaves `at` O(n) forever.  The recommendation is (b) if the runtime change
is acceptable for 0.2.8.4, otherwise (a) for this release and (c) later.

### D2. `Array.any`/`all` short-circuiting

**Options:** (a) keep the documented "applies the predicate to every element";
(b) short-circuit like `List`/`Iter` and `||`/`&&`; (c) add
`any_short`/`all_short`.

**Consequences:** (b) changes observable effects and cost; it makes `Array`
consistent with the other collections.  (a) is already documented.  (c) adds
names without changing the old ones.  This is a semantics choice; no
recommendation without a settled decision.

### D3. Pure division, remainder and indexing

**Options:** (a) add pure `quot`/`rem` natives (E0020 on zero) and a pure
`at`/`bytes_at` variant; (b) make `/` pure like `%` (language semantics
change); (c) keep the `under Error` wrappers.

**Consequences:** (a) removes boilerplate and handler churn without changing
`/`; names and types are not fixed here.  (b) makes division by zero
uncatchable and breaks programs that catch it.  (c) is the status quo.  The
recommendation is (a), with the names given in the implementation.

### D4. Text I/O encoding

**Options:** (a) pin UTF-8 for `File` text, stdin/stdout/stderr and process
text; (b) keep the host locale and document it; (c) keep locale for the
streams but pin `File`.

**Consequences:** (a) matches the source/string encoding and makes non-ASCII
work under `LC_ALL=C`; it changes host behaviour on systems that expect a
different locale.  (b) is the status quo but contradicts `file.marr` and the
language's UTF-8 story.  (c) is a compromise.  The recommendation is (a) for
`File` and the standard streams; `Process` binary capture is D10.

### D5. `Map`/`Set` operations with different comparators

**Options:** (a) keep the membership-based semantics (O(n·m)); (b) require
the same comparator for `union`/`intersection`/`difference`/`subset` and use
a linear merge (behaviour changes when comparators differ); (c) add fast
`merge`/`union_with` for the same-comparator case and keep the old
operations for mixed comparators.

**Consequences:** (b) is faster but silently changes results for the
documented mixed-comparator use.  (c) preserves both and adds API.  (a)
keeps the status quo.  Binary search, `of_array`, `Map.map`/`filter`,
`delete` early-stop and `Set.filter` are unaffected and should be done
regardless.

### D6. `Format.Builder`

**Options:** (a) keep `Builder = [String]` and make `format_go` accumulate
pieces (O(n) format; `append` still copies the left side); (b) make `Builder`
opaque with a native rope/builder (`append` O(1), `build` O(n)); (c) a
source-level difference list (a function in a record) with no native.

**Consequences:** (b) is the clean asymptotic fix and an API change; `Builder`
is currently transparent and `show`/`==` on it are structural.  (a) is
source-only and fixes `format` but not repeated `append`.  The recommendation
is (a) for this release and (b) if a builder is wanted.

### D7. `Http` API

The pieces are independent but share one surface:

- **a. Handler effects.** (a) keep `Request -> Response`; (b) change to
  `Request -> {R} Response` and make `serve`/`serve_once` carry `R`;
  (c) add `serve_with`/`serve_once_with` that take an effectful handler and
  leave the pure ones.
- **b. Binary bodies.** (a) keep `String`; (b) change `body` to `Bytes` and
  add `body_text`/`body_bytes`; (c) add a parallel `*_bytes` request/response
  and keep the text one.
- **c. Request transfer encoding.** Support chunked request bodies, or
  reject `Transfer-Encoding`/TE+CL.
- **d. Response transfer encoding.** Chunk the body when the handler sets
  `Transfer-Encoding`, or reject it; never emit both CL and TE.
- **e. Limits and server loop.** Fixed constants vs a `Limits` parameter;
  a way to stop `serve` and close the listener.

**Consequences:** (a) of each keeps compatibility; (b)/(c) is the useful API
but breaking.  The recommendation is `serve_with` + `body_bytes` fields (or
`Bytes` bodies in a new type) and rejecting TE until a chunked writer exists;
but the final API is a separate decision.

### D8. `Test` effect-polymorphic cases

**Options:** (a) keep `{Error; Output}`; (b) make `Case` and `run`
row-polymorphic (`Case R`, `run : [Case R] -> {R; Output} Report`), so a test
body may perform any effect the runner also performs; (c) add a second
`test_with`/`run_with` API.

**Consequences:** (b) enables `File`/`Net`/`Env`/`Process` tests and is the
natural fix; `run_main` would still be `{Output; System}` and would need the
test row to be handled or named.  (a) is the status quo and forces tests into
pure values.  (c) avoids breaking `Case`.

### D9. `Net.send_text`, `recv_all`, timeouts

**Options:** (a) add `send_text_all : Socket -> String -> {Net} Either[String; ()]`
and keep `send_text`; (b) change `send_text` to send all and return
`Either[String; ()]`; (c) document the partial write.  Add `recv_all` with a
cap and `recv_line` with a cap; connect/accept timeouts need native socket
options (later).

### D10. `Process` binary/stdin/streaming

**Options:** (a) add `run_bytes` with `Bytes` stdout/stderr and keep `run`;
(b) extend `Result` with bytes fields (breaking); (c) add a `run_with_stdin`
for text input and defer binary/streaming.

### D11. Package of native additions

Which of N-01..N-08, N-11..N-14 to add in 0.2.8.4, and their names.  The
recommended minimum: `Strings.is_empty`/`starts_with`/`ends_with`/`index_of`,
`Bytes.append`/`find`/`split`, `Net.recv_all`/`recv_line`, `File.is_file`/
`is_dir`/`walk`, a pure division native, and a seeded `Random`.  Everything
else can wait for 0.3.

### D12. `Regex` feature set

**Options:** (a) freeze the syntax for 0.2.x and document the gaps;
(b) add counted repetition and shorthand classes; (c) add flags/captures;
(d) replace with a native engine.  (a) is the conservative choice; the
current parser explicitly rejects `{n}` and does not have `\d`.

### D13. `Iter` additions

The source `iter.marr:83` has a TODO for `iterate`, `cycle`, `enumerate`,
`take_while`, `drop_while` and `chain`.  They are small source functions and
need no native; decide whether they belong to 0.2.8.4 or 0.3.

### D14. Empty-array error consistency

**Options:** (a) make `Array.last` pure (`E0020`) and change its signature;
(b) make `head`/`tail` effectful `{Error}`; (c) add `last_opt` and keep the
current split.  This is small but visible.

### D15. `app/stdlib/main.marr`

This is a demo module (it defines `main` and imports `json`/`map`), not a
library.  It is embedded with the other sources and `import main` would
collide with a program's `main`.  Remove it from `app/stdlib/` or move it to
the examples.  Housekeeping, no language decision.

---

## 6. Documentation gaps

The reference is unusually careful about costs and error messages; the
following statements are missing or wrong.

| ID | Where | Problem |
|---|---|---|
| DOC-01 | `docs/stdlib.md` Map/Set costs | says `size` is O(1); `Map.size`/`Set.size` call `alen`, which is O(n) |
| DOC-02 | `docs/stdlib.md` Arrays | does not say `alen`/`at` are O(n) or that `last` is O(n) |
| DOC-03 | `docs/stdlib.md` Text | does not state `index_of`/`repeat`/`fill_to`/`lines` costs; `is_empty` is O(n) |
| DOC-04 | `docs/stdlib.md` Format | does not state that `append` copies and `format` is quadratic |
| DOC-05 | `docs/stdlib.md` Encoding | does not state the `[Int]`/handler detour or the quadratic text paths |
| DOC-06 | `docs/stdlib.md` Http | doesn't mention fragment/percent/IPv6; TE+CL; lenient chunked; `serve` busy loop; CL+TE response |
| DOC-07 | `docs/stdlib.md` Net | `send_text` may write fewer bytes (only `send_bytes` is documented as partial) |
| DOC-08 | `docs/stdlib.md` Process | streams are text; binary/invalid UTF-8 is not described |
| DOC-09 | `docs/stdlib.md` Test | the `Case` limitation is described as "may perform Error and Output", not "cannot perform File/Net/..." |
| DOC-10 | `docs/stdlib.md` Iter | the TODO operations are absent from the API list (fine) but the gap is not stated |
| DOC-11 | `app/stdlib/file.marr` | says files are UTF-8; the host locale decides (B-10) |
| DOC-12 | `docs/stdlib.md` Map/Set | `Set.of_array`/`Set.map` do not say which duplicate wins; `Map.of_array` does |

The guide (`docs/guide/16-stdlib.md`) repeats the Http and Test claims and
should be updated with the reference.

---

## 7. Test gaps

`test/StdlibSpec.hs` has 44 `it` blocks and covers every module at least
once, but the failures are mostly happy-path examples.  Missing:

| ID | Area | Missing tests |
|---|---|---|
| T-01 | `Array` | no direct import; `last`/`find_index`/`index_of` and the empty-array error split are untested |
| T-02 | `Http` | malformed chunk size, missing data CRLF, trailing bytes after `0`, TE+CL request, `HTTP/1.99`, fragment URL, oversized body, CL+TE response |
| T-03 | `Net` | partial `send`, `send_text` short write, stale handle, double close, `recv_text` split code point |
| T-04 | `Encoding` | truncated sequences, surrogates, `0xF5..`, non-zero base64 unused bits, a property round-trip over random bytes |
| T-05 | `Json` | large integers, `-0`, deep nesting, duplicate keys beyond the one case, all escapes |
| T-06 | `Csv` | quoted CRLF, embedded CR, empty fields, a field that is only spaces |
| T-07 | `Regex` | leftmost-longest with several matches, anchors after `search_from`, nested quantifiers, all classes, a performance smoke test |
| T-08 | `Map`/`Set` | binary-search/merge results against a naive model; mixed comparators; `Set.map` duplicate winner |
| T-09 | `Process`/`File` | binary output, invalid UTF-8, cwd failure, missing executable, directory vs file |
| T-10 | all | no benchmarks for the 0.2.6.2 budgets; no property tests for the decoders and the parsers |

The suite is green at 789 examples on `0.2.8.3`; these gaps are additions,
not failures.

---

## 8. The open `0.2.6.2` performance budgets

`design/stdlib-0.2.8.md` says the `0.2.6.2` budgets are a separate task.  The
audit found enough avoidable work that the two should be coordinated:

- add a small benchmark set before changing representations: `Text.repeat`/
  `index_of`, `Encoding` UTF-8/hex/base64, `Json.parse_json` on a 1 MiB
  document, `Csv.parse_csv` on a wide table, `Regex` on a long non-match,
  `Map`/`Set` build+lookup, `Http.parse_response` on a 1 MiB body;
- record the current numbers on `0.2.8.3` as the baseline;
- re-run after P-01..P-10 and after any D1 decision;
- either close `0.2.6.2` with the measured budgets or explicitly re-scope it
  to 0.3.

This is a process decision, not a language one.

---

## 9. Order of work as carried out

The audit was frozen, then the changes landed in this order, with the suite
kept green (791 examples at the end):

1. **Clear bugs, no API change.**  B-01, B-02, B-03, B-06, B-11, B-15, and the
   source-level fixes behind B-04/B-05/B-07/B-09/B-10/B-13/B-14.
2. **No-API performance.**  P-02, P-03, P-04, P-05 (binary search in
   `Map.lookup`/`Map.member` and `Set.member`, `of_array` by sort + dedup,
   `delete` by binary descent, `Map.map`), P-06, P-09, P-10, P-11, P-12, P-17.
   `Map.filter` and `Set.filter` stay insert-based: the linear array-filter
   version cannot be typed in a row-polymorphic function in this release
   (`E0018`/`E0004`), so their documented cost remains O(n²).
3. **Documentation.**  DOC-01..DOC-12, including the costs, UTF-8, `Limits`,
   the new HTTP surface and the row-polymorphic `Test.Case`.
4. **API/native work.**  D1 and D3 first, then D7/D8/D9/D10, then the smaller
   D2/D5/D6/D11..D14.
5. **Tests.**  T-02 (HTTP URL/fragment/IPv6/credentials, chunked, limits),
   T-07 (Regex counted repetition and classes), T-08 (Map/Set against a naive
   model, mixed comparators), plus Iter, `Net.recv_all`/`recv_line`,
   `File.walk`/`is_file`/`is_dir` and `Random.seed`.
6. **Release checks.**  `stack test --fast` (791 examples), guide examples,
   `docs/stdlib.md`/`docs/guide/16-stdlib.md`, `CHANGELOG.md`, then the
   `0.2.8.4` commit and tag.

## 10. What remains after 0.2.8.4

- The `0.2.6.2` performance budgets are still unmeasured.  §8 lists the
  benchmark set; the numbers should be recorded against this release and the
  task either closed or re-scoped to 0.3.
- `Map.filter`, `Set.filter`, `Map.map`, `Set.map` and `union` remain
  O(n²).  A linear version needs either a language change that lets a
  row-polymorphic list accumulator be typed in a record field, or a native
  `filter` on the vector that returns a sorted array.  That is a design task,
  not a bug fix.
- Streaming and interactive processes still wait for the concurrency work;
  `run_with_stdin` covers only a child that finishes.
- HTTPS, keep-alive, redirects, cookies, compression and HTTP/2 are out of
  scope for this release.

## 11. The surface implemented in 0.2.8.4

### 11.1 Http (D7)

Bodies are `Bytes`; text is an explicit helper.  A handler may perform the
server's row.  The full module surface is:

```text
default_limits : () -> Limits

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

serve_once      : {| R} Listener -> (Request -> `R Response) -> {Net | `R} Either[String; ()]
serve_once_with : {| R} Limits -> Listener -> (Request -> `R Response) -> {Net | `R} Either[String; ()]
serve_n         : {| R} Limits -> Int -> Int -> (Request -> `R Response) -> {Net; Error | `R} ()
serve           : {| R} Int -> (Request -> `R Response) -> {Net; Error | `R} ()
close           : Listener -> {Net} ()
```

`Limits` is `#{val max_headers Int; val max_body Int}` and `default_limits ()`
is 64 KiB / 8 MiB.

Semantics fixed by the implementation:

- A URL may carry a fragment and a bracketed IPv6 host.  Credentials in the
  authority are rejected.  `https` remains unsupported.
- A request with `Transfer-Encoding` is rejected; a request body without
  `Content-Length`, or with bytes after the declared body, is rejected.
- A response understands `Content-Length`, `chunked` and read-until-close; any
  other transfer encoding is rejected.  A chunked body that exceeds `max_body`
  is rejected, and the strict dechunker rejects a missing CRLF and trailing
  bytes after the final chunk.
- `show_response` writes exactly one of `Content-Length` or
  `Transfer-Encoding: chunked`, never both, and always writes
  `Connection: close`.
- `serve_n` handles a bounded count (a non-positive count means "until accept
  fails"), closes the listener on every path and reports a bind/accept failure
  as `Error`.  `serve` is the unbounded default.
- There is no keep-alive, concurrency, HTTPS or HTTP/2.

### 11.2 Regex (D12)

`{n}`, `{n,}` and `{n,m}` are counted repetition; the upper bound is capped at
1000 and `m < n` is a syntax error.  `\d`, `\w` and `\s` are the ASCII
classes `[48,57]`, `[48,57,65,90,95,95,97,122]` and `[9,13,32,32]`, and work
inside and outside a character class.  There are no complements (`\D`, `\W`,
`\S`), flags or captures.

### 11.3 Iter (D13)

`iterate`, `cycle`, `enumerate`, `enumerate_from`, `take_while`, `drop_while`
and `chain` were added with the semantics in the reference: `enumerate` starts
at zero, `enumerate_from n` starts at `n`, and `cycle` of an empty stream is
`Done` rather than a busy loop.

### 11.4 Verification

The additions are covered in `test/StdlibSpec.hs`: the HTTP parser tests
exercise fragments, bracketed IPv6, credentials, chunked bodies and malformed
lengths; the Regex test exercises counted repetition and the ASCII classes;
the Map/Set test compares `of_array`, lookup, delete, union, map, filter and
the set operations against literal models, including mixed comparators; Iter,
`Net.recv_all`/`recv_line`, `File.walk`/`is_file`/`is_dir` and `Random.seed`
have direct examples.  The full suite is green at 791 examples.
