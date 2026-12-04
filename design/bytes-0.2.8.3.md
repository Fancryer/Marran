# Native `Bytes` — design for 0.2.8.3

Status: **implemented**, 2026-12-04.  The choices in §1 are the maintainer's
answers; §14 records the two consequences that were confirmed (accept version
1 and 2; canonical comma-only `parse` form).

## 1. Scope and decisions

`0.2.8.3` is group 7b of the standard-library line:

- replace the source alias `type Bytes = [Int]` with a native, opaque `Bytes`
  backed by one contiguous `ByteString`;
- add a native `Bytes` module beside the source `bytes` module; the source
  module keeps its API and wraps the primitives;
- move every byte-array path in the standard library to the new type, including
  code that currently uses `[Int]` directly rather than the `Bytes` alias;
- do **not** add a scalar `Byte` (0–255).  A scalar is wanted for the future
  FFI and, possibly, graphics; it is a later increment;
- add no language syntax and no new Haskell dependency.

The maintainer's decisions:

1. `show` prints a byte string as an array of lowercase, two-digit hex
   literals: `[0x00, 0x0a, 0xff]`.  `==` is structural; `===` is identity only,
   like `String` and `Int` (see §8).
2. There is no `from_array`; the array constructor is `of_array`, and an element
   outside 0–255 performs `Error`.  `check`, `to_array`, `at : {Error}` and the
   clamping `slice` stay.
3. Every place that handles byte arrays moves to `Bytes`, even if it uses
   `[Int]` directly today.
4. The native module is `Bytes` and its operations are named `bytes_*`.
5. `parse with [Bytes]` accepts the `show` form, so `show` followed by `parse`
   round-trips (see §11).
6. Ilyn gets a new `{tag: "bytes"}` production and `formatVersion` 2, rather
   than reusing a native reference (see §12).

The exit criterion is that bytes move between the program, the filesystem and
the network without one heap cell per element, and that the full suite is
green.

## 2. Why the alias is not enough

Today `app/stdlib/bytes.marr` declares `type Bytes = [Int]`.  A byte string is
therefore a boxed array: one heap cell per byte.  The native `File` and `Net`
operations already produce a `ByteString` internally, but they immediately
`unpack` it into `VArray` and pack it back on the way out.  `encoding` and the
internal `http` parser walk `[Int]`, so they inherit the same cost.

The alias is also a lie about the type: `Bytes`, `[Int]` and an arbitrary list
of integers are the same type, so a function that expects bytes cannot reject
an arbitrary integer array.

`0.2.8.3` makes `Bytes` its own type with a `ByteString` representation.  The
representation is hidden from user programs: they can name the type and pass it
around, but they construct it only through `of_array`/`check` and inspect it
only through the operations.

## 3. Representation

### 3.1 Type system

`Types.Typ` gains

```haskell
| TBytes
```

and `Types.TypeArg` gains `TABytes`.  `TBytes` is a base type like `TString`,
not a `TFlat`: `TFlat` is the existing name for a user-declared opaque type, and
`TypedIR` deliberately reports it as unsupported for `parse` and for a run-time
type representation.  A real base type keeps exhaustiveness useful and lets
`ShapeBytes` teach `parse` the canonical hex form in this release (§11).

The name `Bytes` becomes a built-in type name in `Elaborator`, next to `Int`,
`Float`, `Boolean`, `String`, `Nil` and `Nothing`:

```haskell
"Bytes" -> pure Types.TBytes
```

and the same in `elaborateTypeArg'`.  The source module re-exports the name
with a one-line alias:

```marr
type Bytes = Bytes
```

The right-hand `Bytes` resolves to the built-in type before the alias table is
consulted, exactly as `type Int = Int` re-exports the built-in `Int` today, so
the alias is not cyclic.  Its only purpose is to keep `import bytes [Bytes]`
working; a separate native-type import kind would be more machinery for the
same result.  The alias is transparent, but its body is already opaque, so a
user cannot construct a `Bytes` from a record or a list.

### 3.2 Runtime

`IntInterpreter.Value` gains

```haskell
| VBytes BS.ByteString
```

The value is immutable and is shared, never copied, by a snapshot: the existing
`freezeCell` fallback `_ -> share a` is the correct rule.  `isImmutableValue`
returns `True`.

The representation is a strict `ByteString`: a pointer, an offset and a length
over a contiguous buffer.  A slice is O(1) and shares the buffer; a
concatenation copies.  Both are invisible to a program because a byte string is
immutable, but a long-lived small slice can retain a large buffer, so the
reference documents that.

The interpreter stops converting at the file and network boundary:
`bytesAddress` becomes `alloc . VBytes`, and `readBytesValue` becomes a
`forceBytes` that accepts `VBytes`.  `to_array` is the only operation that
unpacks, and `of_array` the only one that packs.

### 3.3 Show, describe and equality

`Pretty Value`, `Stringify Value` and `describe` gain `VBytes` cases.  `show`
prints lowercase, two-digit `0x` literals, which are valid Mårran integer
literals:

```text
show (of_array [0, 10, 255])   //| [0x00, 0x0a, 0xff]
show (of_array [])             //| []
```

The text is diagnostic, not a `Bytes` literal: `[0x00, 0x0a]` is an `[Int]`
and still needs `of_array` to become bytes.  This keeps `show` unambiguous and
shorter than decimal for a byte-oriented reader.  It is a visible change from
the current alias, which prints `[0, 10, 255]`.

`==` compares the contents; two values of different length are not equal.
`===` is identity: it is true only when both sides are the same value, exactly
as for `String` and `Int`; see §8.

## 4. Native module and primitives

The native module is `Bytes`; the source module is `bytes`.  The native names
carry the module prefix because every native name is global:

```text
bytes_empty    : () -> Bytes
bytes_length   : Bytes -> Int
bytes_at       : Bytes -> Int -> {Error} Int
bytes_slice    : Int -> Int -> Bytes -> Bytes
bytes_concat   : [Bytes] -> Bytes
bytes_repeat   : Int -> Bytes -> Bytes
bytes_of_array : [Int] -> {Error} Bytes
bytes_to_array : Bytes -> [Int]
bytes_compare  : Bytes -> Bytes -> Int
```

- `bytes_empty ()` returns the empty byte string.
- `bytes_length` is O(1).
- `bytes_at` performs `Error` outside the range, like the array `at`; the
  message names the index and the length.
- `bytes_slice start len` is `take len (drop start)`: a negative or past-end
  start is clamped, and a non-positive length is empty.
- `bytes_concat` joins the parts into one new buffer.
- `bytes_repeat n` is empty for `n <= 0`.
- `bytes_of_array` checks each element; an element outside 0–255 performs
  `Error`.  The message names the operation and the offending value, as the
  current `readBytesValue` does.
- `bytes_to_array` returns a fresh `[Int]`; mutating it cannot change the byte
  string, and mutating the input of `of_array` cannot change it either.
- `bytes_compare` is lexicographic over unsigned bytes and returns `-1`, `0` or
  `1`.

`bytes_at` performs `Error`, so an internal loop over a byte string has an
`Error` row unless the loop handles it.  The source functions either guard the
index with `length` and wrap the whole loop in `under Error`/`try` (one
handler, not one per byte), or use a private total helper.  The public
signatures in §5 decide which, and none of them gains an unexpected `Error`.

## 5. Source `bytes` module

```marr
module Bytes [
  Bytes
  empty length at slice concat repeat
  of_array to_array
  is_byte check compare
]
```

```text
empty    : () -> Bytes
length   : Bytes -> Int
at       : Bytes -> Int -> {Error} Int
slice    : Int -> Int -> Bytes -> Bytes
concat   : [Bytes] -> Bytes
repeat   : Int -> Bytes -> Bytes

of_array : [Int] -> {Error} Bytes
to_array : Bytes -> [Int]

is_byte  : Int -> Boolean
check    : [Int] -> Either[String; Bytes]
compare  : Bytes -> Bytes -> Ordering
```

`of_array` is the new constructor.  `check` keeps its current contract and its
current message: it scans `[Int]` for the first bad element and returns
`Left "byte at index i is not in 0..255"`; on success it calls `of_array`,
which cannot fail.  Because `of_array` carries the `Error` row, `check` wraps
that one call in `under Error` and maps the unreachable failure to a `Left`;
its public row stays empty.  `of_array` is the direct, `Error`-performing
spelling for a caller that already has an `Error` row.

`at` delegates to `bytes_at`; `slice`, `concat` and `repeat` delegate to the
native operations.  `compare` maps `bytes_compare`'s `-1`/`0`/`1` to the
`Ordering` values.  `is_byte` stays a source predicate.

`to_array` is the explicit way back to `[Int]`; it is intended for interop and
for a caller that needs integer arithmetic on bytes, not for the hot path.

## 6. `File`

`read_bytes`, `write_bytes` and `append_bytes` keep their names and their
`Either` convention.  Their native schemes change from `[Int]` to `Bytes`, and
the interpreter passes the `ByteString` straight to `BS.readFile`/`writeFile`/
`appendFile`.  No source change is needed beyond the type in the signature.

## 7. `Net`

`send_bytes` and `recv_bytes` keep their names.  The native schemes change from
`[Int]` to `Bytes`; `NSB.send` and `NSB.recv` consume and produce the buffer
directly.  `send_text`, `send_all` and `recv_text` stay source functions.

`send_all` loops over the unwritten suffix with `slice n (length bs - n) bs`
instead of array `drop`; a slice is O(1).  `recv_text` decodes the returned
bytes; `recv_bytes` is the binary path.  The echo test in `StdlibSpec` sends a
byte string containing `0x00` and `0xff`, so the test proves the path is not
silently UTF-8.

## 8. Equality and `===`

- `==` is structural over the contents; two byte strings of different length
  are not equal.
- `===` is identity only, like `String` and `Int`: `a === b` is true only when
  both sides are the same value in the store.  Two separately built but equal
  byte strings are `==` and not `===`.  The existing `refEqAddr`/`refNeqAddr`
  already do this for every value, so `Bytes` needs no special case.

No snapshot copies a `VBytes`: the value is immutable, so `freezeCell` shares
it.  Sharing also keeps `===` stable across a snapshot: the original and the
snapshot see the same cell.

## 9. `encoding`

Every function keeps its public signature, including the pure rows:

- `encode_utf8` builds the output code units in a small `[Int]` and calls a
  private `pack` once; `pack` wraps `of_array` in `under Error` and falls back
  to `empty ()`.  The handler is unreachable because the encoder only emits
  0–255; it exists to keep the public row pure.
- `decode_utf8` walks the input with `at` and length guards and wraps the loop
  in `try`, mapping an impossible index failure to `Left`.  It does not
  unpack the input.
- `encode_hex` and `encode_base64` walk the input with `at`/`length`; each
  encoder wraps its loop in `under Error`, with the same unreachable fallback,
  to keep its row empty.
- `decode_hex`, `decode_base64` and `decode_base64url` build a small `[Int]`
  and call `pack` once at the end; their `Either` result is unchanged.
- `to_array` is not used on the hot path.

The result is one boxing pass at the construction of a new byte string rather
than a per-read unpack, and no `[Int]` in the interfaces.  0.2.8.4 can add a
builder if a benchmark shows the final pack is still expensive.

## 10. `http`

The internal parser moves from `[Int]` to `Bytes`:

- `find_crlf`, `find_sep`, `has_sep` scan with `length`/`at`;
- `dechunk_go` uses `slice` and returns `Bytes`;
- `read_until_close`, `read_headers` and `read_more` accumulate `[Bytes]` and
  `concat` once;
- `read_request` splits the header block with `slice`;
- `response_body` and `request_body` compare `length` and `slice` to the
  `Content-Length`;
- `show_request`/`show_response` and the client still encode text with
  `encode_utf8`.

The public types `Request.body` and `Response.body` remain `String`; converting
HTTP bodies to `Bytes` is a separate decision, not part of this increment.

The parser's public rows stay as they are.  A helper that uses `at` gets the
`Error` row internally and is wrapped once at the `Either`-returning boundary;
the alternative (a new total accessor in the public `bytes` API) is not needed.

## 11. `parse with [Bytes]`

`parse` is type-directed: `parse with [Bytes] text` builds a byte string from
text.  The accepted text is exactly the canonical `show` form, so `show` and
`parse` round-trip:

```marr
parse with [Bytes] '[0x00, 0x0a, 0xff]'   //| of_array [0, 10, 255]
parse with [Bytes] '[]'                   //| empty ()
```

- The text is a bracketed list with `,` separators and any whitespace.
- Every element is a lowercase, two-digit `0x` literal in `0x00`–`0xff`.
- `[]` is the empty byte string.
- A decimal element, a one-digit hex element, an uppercase digit or a value
  above `0xff` is a `parse` error that names the expected form.

The reader is a dedicated branch for `ShapeBytes`, chosen in `parseTextAs`
before `parseValueText` runs.  It is not an extension of `parseNumber`:
`parse with [Int]` keeps accepting decimal only, and the new syntax is scoped
to byte strings.  This also means the parser checks the 0–255 range while it
reads, so it can allocate `VBytes` directly without building an intermediate
`[Int]`.

`typeArgOfRep` maps a `ShapeBytes` back to `TABytes`, as it already does for
the other base shapes, so a `Bytes` type argument survives `with` and can be
named inside a type-directed function.

`show` already emits exactly this form (§3.3), so the round-trip is a test in
both directions.

## 12. Ilyn and artifacts

`TBytes` and `TABytes` are encoded with a new production:

```text
{ tag: "bytes" }
```

The document envelope's `formatVersion` becomes `2`.  The writer emits `2`; the
reader accepts `2` and keeps accepting `1`, whose documents cannot contain the
new tag.  A `2` document handed to a 0.2.8.2 reader is rejected by the existing
`version > 1` guard with "the interface uses a newer `formatVersion`", which is
a cache miss and a rebuild, not a wrong answer.

`docs/ilyn-schema.md` gains the `bytes` production in both the type and the
type-argument grammar, moves its status line to `0.2.8.3`, and states that
`formatVersion` 2 adds it.  The decoder maps `{tag:"bytes"}` to `TBytes` and
`TABytes` and never to `TFlat "Bytes"`.

The rejected alternative was the native reference
`{tag:"ref", ref:{native:"Bytes"}}` with no version bump.  It is smaller, but
it makes a base type look like a user-declared opaque type and leaves the
schema unable to say what a byte string is.  The versioned tag is the explicit
choice.

## 13. Tests and exit criteria

`test/BuiltinSpec.hs` keeps the table check: nine new native names, each with a
scheme and a value.

`test/StdlibSpec.hs`:

- **`bytes`**: `show` (including empty), `==`, `===` (same value true, equal
  but separate values false), `empty`, `length`, `at` inside and outside the
  range, `slice` (including a negative start and a past-end length), `concat`,
  `repeat`, `of_array` (valid and a bad element), `to_array` round-trip,
  `is_byte`, `check` (the exact existing message), `compare`.
- **`parse`**: `show` then `parse with [Bytes]` round-trips; `[]`, `0x00`,
  `0xff`; a decimal element, a one-digit hex element and `0x100` are errors.
- **type separation**: a program that passes `[Int]` where `Bytes` is expected
  is rejected; `[Int]` and `Bytes` do not unify.
- **`file`**: write, append and read bytes containing `0x00`, `0x80` and
  `0xff`; `read_bytes` returns `Bytes`; a missing file stays `Left`.
- **`encoding`**: UTF-8, hex and both base64 round-trips; the malformed UTF-8
  case; `show` of the encoded bytes uses the hex form.
- **`net`**: the loopback echo sends and receives a non-UTF-8 byte string;
  `send_all` still handles a partial write.
- **`http`**: the existing pure parse tests and the loopback client/server
  tests, with the internals now on `Bytes`.
- **Ilyn**: a unit that mentions `Bytes` writes `{tag:"bytes"}` and
  `formatVersion` 2, reads back unchanged, and is rejected as newer by a
  reader capped at version 1.

The suite is green, the native table check is green, and a search of
`app/stdlib` shows no byte path still passing `[Int]` across an interface.

## 14. Open points

The decisions are settled; two consequences were confirmed and implemented:

1. **Version-1 artifacts.**  The new reader accepts `formatVersion` 1 as well
   as 2, because a version-1 document cannot contain a byte string.  Accepting
   2 only and letting every old cache entry be a miss was the alternative.
2. **Canonical `parse` form.**  `parse with [Bytes]` accepts only the canonical
   `show` form: lowercase, two-digit `0x` literals separated by commas.
   Decimal (`[0, 10, 255]`), short hex (`[0x0, 0xa]`) and `;` separators are
   errors.  A more lenient reader that accepts any integer literal in 0–255
   was the alternative.

## 15. Implementation order

1. Core: `TBytes`/`TABytes`, `ShapeBytes`, `VBytes`, show/equality/describe,
   the built-in name in `Elaborator`, the Ilyn writer/reader and version 2.
2. Native `Bytes` table, `Scope` schemes and interpreter operations.
3. Source `bytes` rewrite; `check` and `of_array`; the re-export alias;
   `parse with [Bytes]`.
4. `File` and `Net` schemes and runtime; the loopback binary test.
5. `encoding` rewrite.
6. `http` rewrite.
7. Tests, docs, version and changelog.

Steps 1–3 are the risky ones because they touch the core type and value; the
rest is a mechanical move of the byte paths to the new operations.
