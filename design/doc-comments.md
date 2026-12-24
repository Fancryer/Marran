# Documentation comments

Status: **decision record**, 2026-12-14.  D1–D6 are accepted; the feature is
not implemented and no release is assigned.  It changes no syntax: the two
comment forms stay exactly as `docs/syntax.md` §1.1 defines them, and the
lexer keeps skipping them.

## 1. The decision

Every comment is a candidate documentation comment.  Which one *is* a doc is
decided by where it stands, not by how it is written.

- A run of adjacent `//|` line comments immediately above a declaration is
  that declaration's documentation.  Each line loses the marker and one
  following space; the rest of the line is text.
- A single `/| … |\` block comment immediately above a declaration is the
  same.  The delimiters are removed, and the body keeps its relative
  indentation and its blank lines.
- A blank line between the comment and the declaration breaks the
  attachment: the comment is then ordinary.
- A comment anywhere else — inside a body, between statements, after an
  expression — is an ordinary comment.  The interface does not carry it and
  no hover shows it.
- The syntax does not change.  `//|` remains the only line comment,
  `/| … |\` the only block comment, and a plain `//` is still not a comment.

Rejected: a new prose form (`/|\ … /|\` or `//| … |\\`) and a plain `//`
comment for notes.  Marking a doc by position costs no surface and rewrites
nothing — the standard library already documents itself with `//|` above
declarations, so the existing text becomes documentation as it stands.

## 2. What the interface carries

The documentation is a string on a declaration, not source text of the
module: the reader must not need the source to show it.

- A top-level declaration gains a `doc` field, holding the text described
  above and nothing else.  There is no markup in it; see §4.
- `doc` is excluded from `publicHash`, next to `key`, `source`, `sourceHash`,
  `spans`, `display` and `deps`.  A typo fixed in a comment must not change
  the identity of a public surface or invalidate the interfaces of modules
  that depend on it.
- Adding the field bumps `formatVersion`; the reader keeps accepting every
  earlier version, and a version without `doc` reads as "no documentation".
- A re-export shows the documentation of the declaring module.  The reader
  already follows `origin` and `target` for the scheme; the doc follows the
  same chain.
- An enumeration or an effect documents the declaration.  Its cases and
  operations are derived from the declaration and carry no doc of their own.

## 3. Who reads it

- The language server shows the doc in hover for the declaration under the
  cursor.  Today hover shows the type only, because the model has no prose.
- The registry site renders it beside the signature of each declaration, once
  the site renders signatures at all
  (`design/morko-0.2.9.1.md`; the site itself is not implemented).
- `morko doc <name>` can show the same text for a dependency from the cache,
  which is the same rendering without the network.

## 4. What stays open

- **The release.**  The format changes, the compiler and the language server
  change, and nothing about this is urgent; it lands when a release needs it.
- **Docs for cases and operations.**  A comment between two constructors is
  inside the declaration, not above it, so by §1 it is ordinary.  Whether a
  constructor or an effect operation may carry its own doc is undecided, and
  it needs a place in the format if it is allowed.
- **A mixed run.**  §1 names a run of line comments and one block comment.
  Whether a block comment may follow a run of line comments in one
  attachment is undecided; until it is, that is two comments and the run
  above the declaration is the doc.
- **Markup and a renderer.**  Decided for now: the text is plain, and every
  consumer shows it as text.  A markup subset (Markdown or something else)
  belongs to the far future and to its own design; when it comes, the
  interface keeps storing text and the renderer owns the presentation.
  Meanwhile every renderer escapes package-supplied text: a package comes
  from outside the compiler, so its documentation is untrusted input for the
  site, the editor and anything else that displays it.
