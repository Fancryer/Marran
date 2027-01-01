# Documentation comments

Status: **decision record**, 2026-12-14, refined 2026-12-30 and 2026-12-31;
assigned to `0.3.0.7`; implemented in `0.3.0.7`.  D1–D6 are accepted.  It changes no syntax:
the two comment forms stay exactly as the lexical chapter defines them, and
the lexer keeps skipping them.  The structured hover contract is in
`design/hover.md`.

## 1. The decision

Every comment is a candidate documentation comment.  Which one *is* a doc is
decided by where it stands, not by how it is written.

- A run of adjacent `//|` line comments immediately above a declaration is
  that declaration's documentation.  Each line loses the marker and one
  following space; the rest of the line is text.
- A single `/| … |\` block comment immediately above a declaration is the
  same.  The delimiters are removed, and the body keeps its relative
  indentation and its blank lines.
- The same rule attaches documentation to an enumeration case (`| Name ...`)
  or an effect operation (`name : ...`): a run of adjacent `//|` lines or one
  `/| … |\` block immediately above the case or operation is its
  documentation.  A declaration's doc does not include the docs of its cases
  or operations.
- The same rule attaches documentation to a module header (`module Name`)
  and to a record field inside a record type body.  A module's doc is the
  group immediately above its `module` line; a field's doc is the group
  immediately above that field in the record body, with the same blank-line
  break and nearest-group rule.  A single-line record has no place for a
  per-field comment, so its fields have no docs.
- A blank line between the comment and the declaration/case/operation breaks
  the attachment: the comment is then ordinary.
- A line-comment run and a block comment are never combined into one
  attachment.  When both appear adjacent, the nearest group is the doc (the
  block if it is directly above the declaration, otherwise the line run), and
  the other group is ordinary.  A doc is either a run of line comments or one
  block comment, never both.
- A comment anywhere else — inside a body, between statements, after an
  expression — is an ordinary comment.  The interface does not carry it and
  no hover shows it.
- The syntax does not change.  `//|` remains the only line comment,
  `/| … |\` the only block comment, and a plain `//` is still not a comment.

Rejected: a new prose form (`/|\ … /|\` or `//| … |\\`) and a plain `//`
comment for notes.  Marking a doc by position costs no surface and rewrites
nothing — the standard library already documents itself with `//|` above
declarations, so the existing text becomes documentation as it stands.

Settled 2026-12-31: the lexer keeps skipping comments in the token stream and
records them in a side channel (`lexFileWithComments`), so comment boundaries
and string literals use exactly the same lexical rules as the language.
`Docs` groups standalone comments (a comment sharing a line with code is
ordinary), applies the blank-line and nearest-group rules, and attaches the
group directly above an anchor.  Extraction and attachment are covered by
`DocsSpec` before the interface and hover layers consume them.

## 2. What the interface carries

The documentation is a string on a declaration, not source text of the
module: the reader must not need the source to show it.

- A top-level declaration gains a `doc` field, holding the text described
  above and nothing else.  A module header, a record field, an enumeration
  case and an effect operation may also carry their own `doc` field in their
  interface records.  There is no markup in it; see §4.
- `doc` is excluded from `publicHash`, next to `key`, `source`, `sourceHash`,
  `spans`, `display` and `deps`.  A typo fixed in a comment must not change
  the identity of a public surface or invalidate the interfaces of modules
  that depend on it.
- Adding the field bumps `formatVersion`.  Settled 2026-12-30: the current
  writer's version `3` is the baseline (the manual's `2` was stale after
  opaque types); with `doc` the writer emits `4`, the reader accepts versions
  `1`–`4`, and a version without `doc` reads as "no documentation".  Chapters
  13 and 14 are corrected to record 1–3 as read, 3 as the current baseline,
  and 4 as the version with `doc`.
- A re-export shows the documentation of the declaring module.  The reader
  already follows `origin` and `target` for the scheme; the doc follows the
  same chain.
- An enumeration or an effect documents the declaration itself.  Its cases
  and operations are derived from the declaration and may carry their own
  docs separately, by position, as described in §1.  A record type and its
  fields follow the same split: the type has its own doc and each field has
  its own doc.

## 3. Who reads it

Settled 2026-12-30: all three consumers belong to `0.3.0.7`; the presentation
and coverage table are in `design/hover.md`.

- The language server shows the doc in structured hover for the declaration
  (or case, operation, record field or module header) under the cursor:
  signature, `Defined in`, description, optional native `Examples`, and an
  optional clickable `Source` link to the declaration location.
- The registry site (`morko index site`) renders the same documentation beside
  signatures on package pages, with the same escaping and section order.
- `morko doc <name>` shows the same text and structure for a project
  declaration or a dependency from the cache, without a network request for a
  cached package.

## 4. What stays open

- **The release.**  Settled 2026-12-30: the feature lands in `0.3.0.7`.
- **Docs for cases and operations.**  Settled 2026-12-30: enumeration cases
  and effect operations may carry their own documentation; it is stored per
  case/operation in the interface and shown in hover.
- **A mixed run.**  Settled 2026-12-30: a line-comment run and a block
  comment are never combined; the nearest single group attaches as the doc.
- **Markup and a renderer.**  Decided for now: the text is plain, and every
  consumer shows it as text.  A markup subset (Markdown or something else)
  belongs to the far future and to its own design; when it comes, the
  interface keeps storing text and the renderer owns the presentation.
  Meanwhile every renderer escapes package-supplied text: a package comes
  from outside the compiler, so its documentation is untrusted input for the
  site, the editor and anything else that displays it.
- **Hover presentation and consumers.**  Settled 2026-12-30: the
  Haskell-like section order (signature, `Defined in`, description, optional
  `Examples`, optional clickable `Source`), the coverage table, and inclusion
  of `morko doc` and the registry site in `0.3.0.7`; see `design/hover.md`.
  Documentation attachment also covers record fields and module headers.
  In `0.3.0.7` only native declarations have examples; examples for ordinary
  modules and clickable `Documentation` links wait for the comment-markup
  design or a separate structured field.  The remaining questions (the exact
  `Source` URI mechanism and the future example/link storage) stay open
  there.
