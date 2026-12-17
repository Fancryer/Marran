# Package file formats

Status: contract for `0.2.9.5`.  This page is the exact shape of the bytes the
package tooling reads and writes: `morko.av`, `morko.lock`, a registry's
`entries/`, and the pages it generates.  How to use them is in
[Packages and `morko`](morko.md); the Av profiles themselves, and the
configuration files of the compiler, are in
[The Av profiles of Mårran](av-profile.md).

| file | Av profile | written by | read by |
|---|---|---|---|
| `morko.av` | configuration | a person, or `morko add`/`remove` | the manifest reader |
| `morko.lock` | interface | `morko`, from a resolution | the lock reader, the loader |
| `entries/<name>/<version>.av` | interface | a person, or `morko publish` and `morko yank` | `morko index build`, `morko index check` |
| `index/<name>.av` | interface | `morko index build` | the resolver |
| `index.av` | interface | `morko index build` | the site; never a resolution |

## 1. What they share

All five are Av 0.2 in one of the two Mårran profiles.  The common rules are:

- An atom is `[A-Za-z_][A-Za-z0-9_]*`.  Everything else is a string: a package
  name (`my-pkg`), a version (`0.1.0`), a range (`^1.2`), a URL and a digest
  are written in quotes, because `-`, `.`, `^`, `~` and `:` are not atoms.
- A comment starts with `;` and runs to the end of the line.  Comments are
  free in `morko.av` and in `entries/`; a generated file has none.
- A schema is closed.  An unknown key, a repeated key and a value of the wrong
  type are errors, never a default — a typo cannot become a setting.
- The order of a list can be part of the format.  Every list that the tool
  writes — a lock's `packages` and `deps`, an entry's `deps`, a page's
  `versions`, the catalog — has one fixed order, and its reader checks it, so
  two writers of the same data cannot produce two spellings.  A `git` or
  `path` list in a manifest is the author's and is read in the order written.
- A generated file is not edited by hand.  `morko index check` renders what
  `entries/` says and compares byte for byte.

A bad file is reported with the compiler's diagnostic renderer: a message, the
file, the line and the column, and the quoted line.  `morko` errors carry no
code, because they are the package tool's own; the position is what makes them
actionable.

```text
error: `typo` is not a key here; expected `name`, `version`, `description`, `license`, `repository`, `marr` or `deps`
 --> ./morko.av:4:1
  |
4 | typo "x"
  | ^^^^
  |
```

## 2. `morko.av`

The manifest is the configuration profile: bare entries at the top level, the
colon optional, `;` comments allowed.  Its keys:

| key | type | required | meaning |
|---|---|---|---|
| `name` | string | yes | the package name (§4.2) |
| `version` | string | yes | semver 2.0, three numbers and an optional prerelease; no build metadata |
| `marr` | string | yes | the compiler range the package is written for |
| `description` | string | no | one line, republished by the index |
| `license` | string | no | the licence of this package |
| `repository` | string | no | where the source lives |
| `deps` | map | no | at most the three tables below |

`description`, `license` and `repository` are optional in a local project; a
published version carries all three, and `morko publish` refuses an entry
without them.  `marr` is read by the compiler, not by the resolver: a
compiler outside the range refuses to build the package and names the package,
the range and itself.

`deps` has three optional tables, and a dependency name occurs **once across
all of them**:

| table | shape |
|---|---|
| `registry` | a map from a package name to a range: `registry { map "^1.2"  "my-pkg" "^0.3" }` |
| `git` | a list of `{ name, url, rev }`, where `url` is `https://` and `rev` is a tag, a branch or a commit id |
| `path` | a list of `{ name, path }`, where `path` is relative to the manifest's directory |

A `git` or `path` dependency is a source for the same name, not a second
namespace: one program has one version of a package.  A repeated name, in one
table or across two, is an error that names both entries.  A `path`
dependency has no range; the version its own manifest declares is what the
lock records and what a drift breaks.

```av
; morko.av
name "tui"
version "0.1.0"
description "Widgets and a terminal driver"
license "MIT"
repository "https://github.com/Fancryer/marran-tui"
marr ">=0.2.9 <0.3"

deps {
  registry { map "^1.2" }
  git [
    { name "shared"  url "https://github.com/Fancryer/shared"  rev "v1.2" }
  ]
  path [
    { name "local"  path "../local" }
  ]
}
```

The ranges themselves are in [Packages §2](morko.md#2-morkoav); the grammar is
Cargo's, and a bare `1.2.3` means `^1.2.3`.

## 3. `morko.lock`

The lock is the interface profile: one map, `:` required, keys in the order of
the schema, every list sorted.  The same graph always writes the same bytes.

```av
{
  format: "morko-lock"
  formatVersion: 2
  packages: [
    {
      name: "local"
      version: "0.1.0"
      source: {
        kind: "path"
        path: "../local"
      }
      modules: "src"
      deps: ["map"]
    }
    {
      name: "map"
      version: "1.2.0"
      source: {
        kind: "registry"
        url: "https://example.test/map-1.2.0.tar.gz"
        sha256: "sha256:…"
      }
      modules: "."
      deps: []
    }
    {
      name: "shared"
      version: "0.4.1"
      source: {
        kind: "git"
        url: "https://github.com/Fancryer/shared"
        rev: "v1.2"
        commit: "9f2b91e…"
      }
      modules: "."
      deps: []
    }
    {
      name: "std.core"
      version: "0.2.9.5"
      source: {
        kind: "builtin"
      }
      modules: "src"
      deps: []
    }
  ]
}
```

| key | type | meaning |
|---|---|---|
| `format` | string | exactly `"morko-lock"` |
| `formatVersion` | integer | `2`; version `1` is still read, and another number is a read error naming both numbers |
| `packages` | list | one entry per resolved package, sorted by `name` |

A package has five fields: `name`, `version`, `source`, `modules` and `deps`.
`deps` is the list of package names it depends on, sorted, without ranges;
every name in it must also be a package of the same lock.  A name occurs once.
`modules` is the package's module directory, copied from its `marr.av`; an
absent key — every version-1 lock — means `.`.

`source` is a map whose `kind` decides the rest of its fields:

| `kind` | fields |
|---|---|
| `registry` | `url`, an `https://` tarball address; `sha256`, the digest of that tarball |
| `git` | `url`, the written `rev`, and `commit`, the 40-hex commit the revision resolved to |
| `path` | `path`, the directory relative to the manifest |
| `builtin` | nothing else: this compiler carries that package at that version |

A `builtin` entry is written when the standard-library packages of the lock are
exactly the compiler's snapshot; `morko fetch` creates no tree for it.  A lock
that names a standard-library package at another version turns the snapshot off
for the whole library, and such an entry is an ordinary `registry` entry.

The lock records the resolved graph and nothing else: no compiler version, no
manifest hash, no index snapshot.  It is committed for a program and for a
library, and it is excluded from a published tarball, so a consumer resolves
its own graph.

It is stale when, and only when, one of these holds:

1. a direct dependency of the manifest has no package in the lock;
2. a registry dependency's locked version does not satisfy its range;
3. a `git` or `path` dependency's source differs from the manifest (`url` and
   `rev`, or `path`), or the path package's own manifest declares another
   version;
4. a package in the lock is not reachable from the direct dependencies through
   `deps`.

The check reads the manifest, the lock and the manifests of path
dependencies — never the index, which is why `--offline` can answer it.

## 4. The registry repository

### 4.1. Layout

```text
entries/<name>/<version>.av   the source of truth, one file per version
index/<name>.av               generated: every entry of the package, oldest first
index.av                      generated: the catalog
```

`entries/` is the only part a person edits.  A directory is a package name and
a file is a version; a directory with no versions, a file that is not
`<version>.av`, an entry whose `name` is not its directory, and an entry whose
`version` is not its file name are all errors of `morko index build` and
`morko index check`.  Dotfiles are ignored, so `entries/.gitkeep` is fine.

### 4.2. Names

A name is 1–64 characters: a lowercase ASCII letter, then lowercase letters,
digits, `-` or `_`, with `-` and `_` as single separators — they never start,
end or repeat.  The only dotted form is `std.<name>`, and `std.` belongs to the
official standard library: only `https://github.com/Fancryer/Marran` may
publish such a name, which `morko publish` and `morko index check` enforce.
Every Mårran keyword is reserved, as are `native`, `std`, `marran`, `morko`
and `marr`.

The same rule is applied to a manifest, a lock and an entry, so a name that
cannot be typed in one place cannot arrive through another.

### 4.3. An entry

An entry is an Av map in the interface profile with exactly these keys; all are
required except `modules`, which defaults to `.`:

| key | type | constraint |
|---|---|---|
| `name` | string | a package name (§4.2); must equal the directory |
| `version` | string | semver with an optional fourth number; must equal the file name |
| `marr` | string | a compiler range |
| `url` | string | `https://`; the release tarball of this version |
| `sha256` | string | `sha256:` and 64 lowercase hex digits; the digest of that tarball |
| `description` | string | one line |
| `license` | string | the licence of this package |
| `repository` | string | where the source lives |
| `modules` | string | the module directory, defaulting to `.` when the key is absent |
| `deps` | list | `{ name, range }` records, sorted by name, no repeats, registry sources only |
| `yanked` | atom | `true` or `false` |

```av
{
  name: "tui"
  version: "0.1.0"
  marr: ">=0.2.9 <0.3"
  url: "https://github.com/Fancryer/marran-tui/releases/download/v0.1.0/tui-0.1.0.tar.gz"
  sha256: "sha256:…"
  description: "Widgets and a terminal driver"
  license: "MIT"
  repository: "https://github.com/Fancryer/marran-tui"
  modules: "src"
  deps: [
    {
      name: "map"
      range: "^1.2"
    }
  ]
  yanked: false
}
```

The resolver reads an entry instead of a tarball: `deps` and `marr` let it
decide without downloading anything, and `sha256` is the only integrity
anchor — it is checked when the tarball is fetched.  A published package may
not depend on a `path` or a `git` source: the registry could not check that
the bytes would still exist for a consumer.

`yanked` is always written, and is `false` when a version is first published,
so yanking a version is a one-line diff.  A version is never deleted.

### 4.4. The tarball

`morko publish` writes `<name>-<version>.tar.gz` itself rather than running the
`tar` on `PATH`, so the same tree has the same bytes and therefore the same
`sha256` on every machine:

- the archive is ustar; a path that does not fit the 100-byte name and 155-byte
  prefix fields gets a PAX `path` record in front of its header;
- the gzip wrapper uses stored deflate blocks, so no compression library is
  involved and no compressor version can change the bytes;
- paths are relative, use `/`, are sorted by their UTF-8 bytes, and a directory
  entry ends with `/`;
- a file has mode `0644`, a directory `0755`; uid and gid are `0` and mtime is
  `0` for every entry;
- `.git/`, `.marran/` and every `morko.lock` are left out, and `morko.av` is at
  the root;
- a symlink, a path that would contain `..`, and anything that is neither a
  regular file nor a directory are errors.

The asset name is fixed by the same rule as the URL in an entry, so the bytes
an author uploads are the bytes the index pins.

A reader does not trust the archive because its digest matched.  Before
extracting, `morko` lists the members with `tar -tzf` and `tar -tvzf` and
refuses an absolute path, a `..` component, and any member that is not a
regular file or a directory.  A hand-made tarball that breaks the rules above
is therefore refused instead of unpacked somewhere else.

## 5. Generated pages

`index/<name>.av` is what a resolution reads.  It carries the whole of every
entry rather than a list of numbers, so a dependency walk needs one request
per name and no second round trip:

```text
{
  name: "<name>"
  versions: [ <entry>, <entry>, … ]
}
```

Each `<entry>` is the whole value of §4.3 — `name`, `version`, `marr`, `url`,
`sha256`, `description`, `license`, `repository`, `modules`, `deps`, `yanked`
— and the generator writes it in a block, one field per line.  An entry written
before `modules` existed reads as `.`.

- `name` is a string; every entry in `versions` names that same package.
- `versions` is not empty, is ordered oldest first by semver — `0.9.0` before
  `0.10.0`, a prerelease before the release it leads to — and holds one entry
  per version.
- The reader is closed in the same way as the entry reader: a page that says
  something the generator would not have written is a failed read, not a
  surprise in a consumer's build.

`index.av` is the catalog for the site:

```av
{
  packages: [
    {
      name: "tui"
      version: "0.2.0"
      description: "Widgets and a terminal driver"
    }
  ]
}
```

It is sorted by name, and `version` is the newest version the package has by
semver.  It is for the front page and for a future search; a resolution never
reads it, and a wrong catalog cannot change a build.

`morko index build` writes both and removes a page whose entries are gone;
`morko index check` compares them with a fresh rendering byte for byte,
downloads every tarball, verifies its digest and its `morko.av`, and with
`--build` compiles the package.

## 6. Format versions

- `morko.lock` names its format (`format`, `formatVersion`), and the reader
  refuses a version it does not know.  This is the file a newer `morko` may
  need to change, so it is the one that says so.  Version 2 adds `modules` and
  `kind "builtin"`; version 1 is still read, with an absent `modules` as `.`,
  and a `morko` from `0.2.9.4` answers a version-2 file with "it reads version
  1" instead of a parse error.
- `morko.av` has no format field: it is written by a person, its keys are a
  closed schema, and an unknown key is an error in every version, so adding a
  key is already a change that an older tool reports rather than ignores.
- An index entry and a page have no format field either.  They are generated,
  and the registry's own CI runs the generator of the same `morko` that would
  read them, so the schema and the checker travel together.
- The document `morko list --format av` prints for a project names itself
  (`format "morko-list"`, `formatVersion 1`).  It is printed, never written, and
  nothing reads it back: the fields are the lock's plus `state`, so it is a way
  to see the lock through a parser rather than a new file.  The registry's
  `--format av` is the fetched page itself, described above.
- The caches (`$XDG_CACHE_HOME/marr/...`) are not a format.  They are a
  directory layout that a version may change; nothing in a project refers to
  one, and deleting the cache costs a download, never a build.

## 7. What a reader refuses

For every file above, these are read errors, not warnings and not defaults:

- Av that the profile does not accept — an unclosed map or list, a missing
  colon in the interface profile, a profile feature such as a float or an
  interpolation;
- a key outside the schema, and a key written twice;
- a value of the wrong type, a name that is not a package name, a version or a
  range that does not parse, a digest that is not `sha256:` and 64 lowercase
  hex digits, a `url` that is not `https://`;
- a list whose order or uniqueness the format fixes;
- for a generated file, any byte that differs from the rendering.
