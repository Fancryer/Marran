# Structured hover

Status: **decision record**, 2026-12-30; assigned to `0.3.0.7`;
implemented in `0.3.0.7`; explicit signature line layout and VS Code alias expansion added in `0.3.0.9`.
This complements `design/doc-comments.md`, which owns comment attachment,
interface fields and escaping, and `design/release-0.3.0.md` §3.8, which
records the release scope.

## 1. Presentation

Hover is structured data, not a pre-rendered string.  The Markdown renderer
emits its sections in this fixed order:

1. A canonically formatted signature or declaration in a fenced code block
   tagged `marr`; the editor and documentation site syntax-highlight it with
   the Mårran grammar, while the renderer itself adds no ANSI colour.  Settled
   2027-01-01: the fence carries the `marr` info string explicitly so the
   highlight does not depend on auto-detection.  Settled 2027-01-02: signatures
   are laid out in the structured hover data by the language server, with
   explicit line breaks at the canonical width of 90 columns and the formatter's
   break rules; LSP hover, `morko doc` and the registry site share the same
   layout.  Settled 2027-01-02: when the VS Code extension opts in through
   `initializationOptions.interactiveHover`, a signature with expandable
   transparent type aliases is rendered as HTML (`supportHtml`) with
   theme-coloured tokens and `marr.expandAlias` command links; clicking an
   alias occurrence toggles its expansion by one level in place, nested aliases
   in the expansion get child occurrence ids, and each command link carries the
   current expanded id list so the extension does not keep stale state after a
   hover closes.  The extension fetches the re-rendered Markdown before
   triggering `editor.action.showHover` and anchors the request inside the
   hover's own token range, alternating the anchor character so VS Code runs
   the hover update again.  VS Code's synchronous hover pass would otherwise
   publish an empty result and hide the old hover before the asynchronous
   provider answers; the extension therefore supplies the new content as a
   one-shot decoration hover message on the token range for that pass and
   suppresses the matching asynchronous LSP hover request, so the content is
   replaced in place without a hide/reopen gap.  The expanded signature is
   laid out again with the same canonical width and explicit break rules as the
   collapsed signature, so expanding an alias reflows the declaration instead
   of producing a long horizontally scrolled line.  The signature is wrapped in
   one inline-block code background padded to a stable width (at least 80
   columns and at least the collapsed signature width), so the background spans
   the whole block rather than each line separately and does not shrink-wrap
   when aliases expand; 80 columns fits VS Code's minimum hover width at the
   default editor font.  The extension sets the Marran language default
   @editor.hover.above = false@ so hovers open below the anchor and expand
   downward in place, rather than flipping from above to below when the
   reformatted signature becomes taller; a user's explicit setting still wins.
   This interactive rendering is VS Code-only; other clients, and signatures
   with no expandable alias, keep the fenced `marr` block.
2. A `Defined in ...` line.  Settled 2026-12-30: `Defined in <module path>`
   for a project declaration; `Defined in <module> (<package> <version>)` for
   a package declaration; `Defined in @native <module>` for a native
   declaration; and `Defined in builtins` for a language builtin.  A re-export
   uses the declaring module and package, not the module that re-exports it.
3. The full attached documentation comment as description, escaped as plain
   text; for natives and language builtins, the description comes from their
   native/builtin table.
4. An optional `Examples` section.  Examples are ordered blocks: a code block
   is a code block, and any other block is text; the renderer preserves the
   order and renders text outside code fences.  Settled 2026-12-30: in
   `0.3.0.7` only native declarations have examples, taken from the native
   table; examples for ordinary modules wait for a structured source or the
   documentation-comment markup design.
5. An optional clickable `Source` link that opens the declaration's location
   in its module source file.  A link is omitted when no source target exists.
   Settled 2026-12-30: `Documentation` links are deferred until the full
   comment-markup design, so they can carry arbitrary clickable links with
   custom labels.

The order is stable across editors and consumers.  Every package-supplied
string is escaped as untrusted text, including documentation and examples.

## 2. What hover covers

| Cursor target | First section | `Defined in` | Description/docs | `Examples` | Links |
|---|---|---|---|---|---|
| Declared function or value | canonical scheme | module (+ package and version) | attached `doc` | none in `0.3.0.7` | `Source` at the declaration |
| Declared type, effect, row alias or enum | canonical declaration | module (+ package and version) | attached `doc` | none in `0.3.0.7` | `Source` at the declaration |
| Enum constructor | constructor signature | enum's module (+ package and version) | the constructor's own `doc` | none in `0.3.0.7` | `Source` at the case |
| Effect operation | operation signature | effect's module (+ package and version) | the operation's own `doc` | none in `0.3.0.7` | `Source` at the operation |
| Native function, type, effect or row | canonical signature | `@native <module>` | existing native description; docs if the native table carries them | native table when provided | `Source` only when a target exists |
| Language builtin type, effect or row | canonical spelling | builtin origin | the existing `BuiltinNames` description | none | none |
| Module header | module name | package and version when the module belongs to a package | the header's own `doc` | none in `0.3.0.7` | `Source` at the header |
| Record field | field name and type | record type's module (+ package and version) | the field's own `doc` | none in `0.3.0.7` | `Source` at the field |
| Record pattern field in `match` | field type | record type's module (+ package and version) | the field's own `doc` | none in `0.3.0.7` | `Source` at the field |
| Re-export | origin declaration | origin module (+ package and version) | origin `doc` | none in `0.3.0.7` | origin `Source` |
| Local binder, expression or type fallback | inferred type code block | none | none | none | none |

Local binders, expressions and unresolved type names keep the existing
type-only fallback; they never acquire a `Defined in` line, docs or links by
accident.

### 2.1 Control-flow and clause targets

Hover also answers on syntax positions that are not names, using the range of
the construct and the type of the highlighted expression or block:

| Target | Highlight range | Hover type |
|---|---|---|
| `if` keyword | the whole `if … then … else …` expression | type of the whole `if` expression |
| `then` keyword in `if` | the then-branch expression | type of the then branch |
| `else` keyword | the else-branch expression | type of the else branch |
| `match` keyword | the whole `match … to …` expression | type of the whole `match` expression |
| `if` keyword in a match or comprehension guard | the guard expression | `Boolean` (the guard's type) |
| an individual pattern in `match`, `let`, a lambda or a comprehension | that pattern | type of the pattern |
| `=>` in a match or handler clause | the whole expression/block to the right of `=>` | type of that expression/block |
| `handle` keyword | the whole `under … to … handle …` expression | type of the whole `under` expression |
| `under` keyword | the whole `under … to … handle …` expression | type of the whole `under` expression |
| `to` in `under … to BLOCK handle` | the handled block after `to` | type of that block |
| `then` in a handler clause | `then x` (the keyword and its binder) | type of `x`, the handled block's result |
| operation name in a handler clause | the operation name token | type of the operation |
| argument name in a handler clause | the argument name token | type of that argument |
| `let` or `in` keyword | the whole `let … in …` expression | type of the whole `let` expression |
| `using` or `in` keyword | the whole `using … in …` expression | type of the whole `using` expression |

The argument-name range is the name token itself; it must not cover the whole
`under` expression (a current regression).  A field name in a record pattern in
`match` is a field target: it shows the field's type, documentation, provenance
and `Source` like a path segment, while the rest of the pattern shows its
pattern type.  Pending rows in field and pattern types are kept.

`resume` gets no keyword hover; the expression to its right already answers
through the normal expression hover.  `match … to` gets no special hover on
`to`: the subject block between `match` and `to` is hovered as an ordinary
block, and no backward range covering `to` and the preceding block is created.
`|` at the start of a `match` clause is deferred to the backlog until
first-class patterns and branch environments exist; it will then show the
branch environment instead of a pattern type.

### 2.2 Path expressions

In a path expression such as `r@f1@f2`, each segment hovers on its own token:
the base `r` shows the type of `r`, and each `@field` segment shows the field's
type and its documentation when the field has one.  The same rule applies to
path expressions on the left of `:=`; every segment must answer, not only the
outermost base `r` (a current regression).

### 2.3 Pending rows

Every hover type that carries a pending row includes it in the rendered type:
declared signatures, expression/block types, patterns, fields, operation
names/arguments and the control-flow targets above.  No hover may silently
drop a pending row.

## 3. What improves

- Declared and imported names no longer show only a bare signature: they gain
  `Defined in` provenance and attached documentation, including through
  re-exports.
- Enum constructors and effect operations show their own documentation rather
  than inheriting the enclosing declaration's text.
- Native names stop showing only `builtin ... from @native ...`: they gain the
  canonical signature, description and `Defined in` origin.
- Language builtins use the same structured rendering instead of the
  `name — text` line.
- Module hover can report the package and version when the module is not from
  the project.
- Signature fences and plain-text escaping are shared by every renderer, so
  backticks and untrusted package text cannot break the Markdown.
- Local binder/expression/type fallbacks stay code-only, preserving their
  current precision.
- Control-flow keywords and clause punctuation (`if`/`then`/`else`, `match`,
  `handle`/`under`, `to`, `=>`, patterns) show the type and range of the
  construct they introduce instead of being ignored; handler operation names
  and arguments show their own types and only their own tokens.
- Path expressions answer on every segment, including on the left of `:=`,
  and field segments show field documentation.
- Record-pattern fields in `match` show the field's documentation and
  provenance, and nested patterns keep their types and pending rows.
- Pending rows are never dropped from hover types.
- Declaration, record-field, enum-constructor and effect-operation signatures
  keep local type aliases named instead of printing the elaborated record
  shape (fixed in `0.3.0.9`).
- In the VS Code hover, transparent type aliases in those signatures are
  clickable: one click expands that occurrence one level (with type arguments
  substituted) while other aliases stay collapsed, nested aliases remain
  clickable, and clicking the expanded alias collapses it.  The signature is
  reflowed after every toggle with the same explicit line breaks at 90 columns,
  so the hover does not grow a horizontal scrollbar.  The custom token colours
  follow the active theme through `--vscode-symbolIcon-*Foreground` variables.

## 4. Consumers

Settled 2026-12-30: all three consumers belong to `0.3.0.7`.

- The language server renders the structured hover as Markdown and returns it
  unchanged from `textDocument/hover`.
- `morko doc <name>` shows the same structure for a project declaration or a
  dependency already in the cache, without a network request for a cached
  package.
- `morko index site` renders the same documentation beside signatures on the
  registry pages.

## 5. Open questions before implementation

- Settled 2026-12-31: the structured model stores the source file, line and
  column; the LSP renderer emits a clickable source link and the registry site
  links to the package repository at `/blob/HEAD/<file>#L<line>`; if a source
  target is unavailable, omit the link.  Revised 2027-01-01: VS Code strips
  `vscode://` links from hover Markdown, so the LSP renderer emits a
  `command:marr.openSource` link carrying the absolute path (standard-library
  sources are materialised first) and one-based line and column; the extension
  registers that command and enables it in trusted hover Markdown.
- The storage format and source syntax for ordinary-module examples and
  documentation links, deferred until the comment-markup design or a separate
  structured field is decided.
- The syntax-target questions still open are none for the settled targets in
  §2.1; the remaining syntax backlog is recorded in §6.

## 6. Backlog

- **Branch-start `|` in `match`.**  Wait for first-class patterns and their
  branch environments; hover on `|` should then show the environment of the
  branch rather than only a pattern type.
