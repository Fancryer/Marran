# Mårran Av

Syntax highlighting for the two [Av profiles](https://github.com/Fancryer/Marran/blob/0.3/docs/av-profile.md)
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

## Building

Node.js 22 or newer is required by the current `@vscode/vsce`.

```sh
cd editors/av
npm install
npm run package
```

This writes a `.vsix` file.

## Publishing

The extension publishes through the same [Trusted
Publishing](https://code.visualstudio.com/api/working-with-extensions/publishing-extension#publish-with-github-actions-and-trusted-publishing)
workflow as the Mårran extension: `.github/workflows/publish-vscode.yml` runs
from the `Fancryer` publisher policy and selects this directory for `av-v*`
tags.  Tag the release commit whose `editors/av/package.json` version matches
the tag:

```sh
git tag av-v0.1.0
git push origin av-v0.1.0
```

The workflow verifies the tag against `package.json`, installs the locked
dependencies and runs `vsce publish --oidc`.  Alternatively, `npm run package`
writes a `.vsix` file that can be uploaded through **New extension** or
**Update** on the publisher management page.
