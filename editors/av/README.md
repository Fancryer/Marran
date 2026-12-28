# Mårran Av

Syntax highlighting for the two [Av profiles](https://github.com/Fancryer/Marran/blob/0.3/docs/reference-manual/13-artifacts.md#131-the-av-data-profiles)
used by Mårran:

- `av` — the configuration profile used by `marr.av` and `morko.av`, and the
  `.av` files of the registry;
- `ilyn` — the strict interface profile used by `*.ilyn`, `morko.lock` and
  the `marr.bamse` index.

## Features

- `;` line comments, double-quoted strings with Av escapes, integer literals
  and the `true`/`false` booleans.
- Mapping and sequence punctuation.
- Known keys of the Mårran schemas highlighted as property names:
  configuration keys such as `inputFile`, `modules`, `warnings` and `foreign`;
  manifest and registry keys such as `marr`, `deps`, `sha256` and `yanked`;
  interface and lock keys such as `format`, `formatVersion`,
  `compilerVersion`, `units`, `publicHash` and `source`.
- Language association for `.av`, `.ilyn`, `morko.lock` and `marr.bamse`.
  Other `.bamse` files are binary archives and are left alone.

This extension is syntax highlighting only.  It does not parse or validate a
file, run the compiler, report diagnostics, provide completion or hover, or
start a language server.  Strings that mention Mårran names such as
`"Base::map"` stay strings.

## File associations

| Language id | Files |
|---|---|
| `av` | `*.av`, including `marr.av`, `morko.av` and registry entries and pages |
| `ilyn` | `*.ilyn`, `morko.lock` and the `marr.bamse` index |

The `av` grammar highlights the union of the configuration, manifest, entry
and generated-page keys because the registry stores the interface-profile
entries in `.av` files.  The `ilyn` grammar highlights the interface, lock and
BAMSE-index schemas.
