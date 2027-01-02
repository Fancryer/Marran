# Changelog

## 0.1.10 - 2027-01-02

- Render hover signatures with theme-coloured HTML and make transparent type
  aliases clickable: clicking one expands that occurrence by one level in
  place, nested aliases stay clickable, and clicking again collapses it.  The
  signature is reformatted with explicit line breaks after each expansion,
  updates in place without a hide/reopen gap, and keeps its expanded state in
  the command links instead of leaking it to later hovers.
- Draw one code background around the whole signature block at a stable width
  instead of a separate strip for every line or shrink-wrapping when aliases
  expand.
- Default `editor.hover.above` to `false` for Marran so an expanded hover
  grows downward in place instead of jumping from above the line to below it.
- Add the compact Mårran emblem as the extension icon and as the light/dark
  default language icon for `.marr` files.

## 0.1.9 - 2027-01-01

- Make the `Source` link in structured hover clickable: register the
  `marr.openSource` command that opens the declaration file at its line and
  column, and allow that command in hover Markdown.
- Structured hover signatures and examples are fenced as `marr`, so VS Code
  highlights them with the Mårran grammar.

## 0.1.8 - 2026-12-26

- Highlight the 0.3.0.2 import surface: the `@package` scope marker, module
  and package aliases, selective lists and `[_]`, and remove the old `#`
  selector highlighting.

## 0.1.7 - 2026-12-24

- Follow the compiler rename to `marran` for the managed server executable,
  the `marr.serverExecutable` default and the PATH fallback.

## 0.1.6 - 2026-12-24

- Describe formatting and semantic tokens in the Marketplace overview and
  remove the stale note that semantic tokens are not implemented.
- Move the contributor building, publishing and development notes to
  `DEVELOPING.md`, out of the Marketplace overview.
- Rewrite the package description to match the current feature set.

## 0.1.5 - 2026-12-24

- Highlight signed numeric literals such as `-1`, `-3.5` and `-0x10` as part
  of the literal rather than as an operator followed by a number.

## 0.1.4 - 2026-12-24

- Highlight `opaque type`, `foreign` effects and types, `using`, and the C
  scalar types.
- Highlight `Bytes` as a built-in type.

## 0.1.3 - 2026-12-01

- Download the matching `marran-exe` from GitHub Releases into extension
  storage on first use, verify its SHA-256, and install it atomically.  A
  `stable` channel follows compiler releases and a `nightly` channel follows
  the newest development build; a new build offers to restart the server.
- Fall back to a configured or `PATH` executable when the managed server is
  unavailable, and allow the download to be turned off.

## 0.1.2 - 2026-12-01

- Highlight built-in types (`Int`, `Float`, `Boolean`, `String`, `Nothing`),
  effect and row constructors, and the operation at the head of a handler
  clause.
- Stop colouring `Nil` as a built-in type; it is a constructor of the list
  enum.
- Make word-based selection follow the lexer's names, including names made of
  operator characters.
- Follow `marran lsp` fixes: hover for local bindings and shadowed built-ins,
  a declared scheme for a top-level name, exact hover and definition ranges,
  parse errors at the token that caused them, and readable handler types in
  diagnostics.
- Do not treat a word inside a comment or a string as a name when hovering or
  going to definition.

Semantic tokens are not implemented yet; highlighting comes from the TextMate
grammar.

## 0.1.1

- Follow `marran lsp` 0.2.5.1: references, rename, code actions for undefined
  names, and analysis of a file that does not type-check yet.
- Describe the new requests in the feature list.

Semantic tokens are not implemented yet; highlighting comes from the TextMate
grammar.

## 0.1.0

- Merge the syntax highlighting of `fancryer.marr` into the language client, so
  one extension owns the `marr` language.
- Add a TextMate grammar for modules, declarations, effects, rows, enums,
  patterns, constructors, records, literals, comments and built-in types.
- Add a client for `marran lsp`: diagnostics, hover, go to definition,
  completion and document symbols.
- Report a missing `marran-exe` with an actionable message instead of failing
  silently.
- Publish through GitHub Actions Trusted Publishing instead of a long-lived
  Marketplace personal access token.

Semantic tokens are not implemented yet; highlighting comes from the TextMate
grammar.
