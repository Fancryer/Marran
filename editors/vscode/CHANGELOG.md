# Changelog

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
