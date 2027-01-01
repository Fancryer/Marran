# Packages and `morko`

Status: reference for `0.3.0`.  The design decisions behind it are in
`design/morko-0.2.9.1.md`; this page is the user-facing reference, and the
exact bytes of every file are in
[chapter 13](reference-manual/13-artifacts.md#134-package-files) of the reference manual.

The commands here work against an index you point at yourself
(`MORKO_REGISTRY`, section 5).  The hosted registry ships with the first
published package, which is the last stage of the line.

Two programs ship together:

| program | is |
|---|---|
| `marran` | the compiler.  It never reads `morko.av`, so a missing module is `cannot find the module`. |
| `morko` | the package manager.  It reads the manifest, the lock and the registry, and runs the compiler as a child process. |

A package problem and a type error are therefore never the same message, and a
package operation never hides inside the compiler.

```cli
morko check|fetch|build|add|remove|update [name]
      [--locked] [--offline] [--manifest FILE]
      [--color auto|always|never]
morko list [<name>] [--registry|--local] [--format av]
morko add <name>[@<range>]
morko add --path <dir> [<name>]
morko add --git <url> --rev <rev> <name>
morko init [DIR]
morko index build|check [--build]
morko index site --out DIR
morko doc <name>
morko docs --out DIR
morko publish [--dry-run] [--token TOKEN] [--index GIT-URL]
morko yank <name>@<version> [--dry-run] [--token TOKEN] [--index GIT-URL]
morko completions bash|zsh|fish|pwsh
morko --version | -V
```

Flags may appear before or after the command.  `--version` prints
`morko <version>` and needs neither a project nor a configuration; it is the
same number the compiler next to it reports.

## 1. Commands

| command | does |
|---|---|
| `morko check` | verifies that the lock is fresh and materialised, then runs `marran check`.  Never resolves and never fetches: a missing tree is reported with the `morko fetch` that would restore it. |
| `morko fetch` | downloads what the cache lacks and materialises `.marran/packages/` from the lock. |
| `morko build` | resolves when the lock is missing or stale, fetches, then runs `marran build`. |
| `morko add <name>[@<range>]` | declares a registry dependency, resolves and fetches.  Without a range it resolves with `*` and then records the version it found as `^x.y.z`. |
| `morko add --path <dir> [<name>]` | declares a path dependency.  Without a name it is read from that directory's manifest. |
| `morko add --git <url> --rev <rev> <name>` | declares a git dependency, clones it and pins the commit `rev` resolves to.  The name is explicit: the repository is not read until the manifest names it. |
| `morko remove <name>` | drops the dependency from whichever table declares it, then resolves. |
| `morko update [<name>]` | forgets the lock preference for one package or for all, then resolves. |
| `morko list [<name>]` | prints the project's packages, the registry catalog, or every version of one package.  Reads only: it resolves nothing, fetches nothing when the answer is the project's, and never writes. |
| `morko init [DIR]` | writes a package project: manifest, configuration, a program, a test and a lock resolved without the network. |
| `morko index build` | in a registry checkout, renders `index/<name>.av` and `index.av` from `entries/`. |
| `morko index check [--build]` | in a registry checkout, proves that the generated pages match `entries/`, downloads every tarball, verifies its digest and its `morko.av`; `--build` also builds each package. |
| `morko index site --out DIR` | in a registry checkout, renders the human-facing HTML site from `entries/` and the optional `docs/` documentation files into `DIR`. |
| `morko doc <name>` | shows the structured documentation of one project declaration or cached dependency. |
| `morko docs --out DIR` | writes the package's documentation file `DIR/<name>/<version>.av`. |
| `morko publish` | builds the tarball, uploads it to the author's release and opens the index pull request. |
| `morko yank <name>@<version>` | opens the index pull request that marks one version yanked. |
| `morko completions bash|zsh|fish|pwsh` | writes a completion script to standard output. |
| `morko --version` | prints the version shared with the compiler. |

`morko index` reads a registry repository rather than a project: it needs no
`morko.av`, no lock and no configuration, and it runs in the directory it was
started in.  `build` refuses to write anything while one entry is unreadable,
and removes a page whose entries are gone; `check` compares the pages byte for
byte, then checks the tarballs.  `--build` additionally resolves each package in
a scratch project and builds every `.marr` file with the compiler on `PATH`
when its `marr` range admits the running compiler; entries for another
compiler line stay checked for pages, tarballs and manifests but are not
built.  That is how the registry's own CI runs it.  It builds rather than
checks because a package is a library: `check` reads a module too, but a build
is what a consumer runs.  Dependencies of a package being built are resolved
against `MORKO_REGISTRY` or the built-in registry; no project configuration is
read.

`morko index site --out DIR` renders the human half of the same repository:
`index.html` with every package, its newest version and its description, and
one `<name>.html` per package with every version (each section carries an
anchor equal to its version, for example `#0.2.0`), its compiler range, licence,
repository, dependencies, tarball link and digest.  It reads `entries/` like
`index build`, and the output is deterministic, so two runs over the same tree
are the same bytes.  It writes only `*.html`: a page whose entries are gone is
removed, so a deploy that reuses a directory cannot serve a deleted package,
and other files in the directory are left alone, which is what lets the deploy
put the `.av` files beside the HTML.  The site is written at deploy time
rather than committed, so no generated HTML is reviewed in a pull request.

When `docs/<name>/<version>.av` exists beside `entries/`, the package page
shows the declaration documentation recorded for that version: each
declaration carries its signature, `Defined in ...`, description, examples and
optional `Source` link, rendered with the same section order and escaping as
editor hover.  A `Source` link points to the package repository at
`<repository>/blob/HEAD/<file>#L<line>`, using the source path recorded in the
documentation file; it is omitted when the declaration has no source
location.  A missing documentation file means that version has no recorded API
documentation; a present but unreadable file is a site error.  The format is
specified in [chapter 13](reference-manual/13-artifacts.md#1347-documentation-files).

`morko doc NAME` runs the compiler's `doc` command as a child process and
prints the same structured hover for one declaration of the project, or for a
dependency already in the cache without a network request.  `NAME` is a bare
name, `M::name` for a module, or `pkg::M::name` for a package.  `morko docs --out DIR`
runs the compiler's `docs` command for the checked project and writes the
package documentation file at `DIR/<package name>/<version>.av`, ready to be
placed in a registry's `docs/` directory beside `entries/`; the package name
and version come from the project manifest.

`morko init [DIR]` writes a package project at `DIR` — the current directory
when the name is omitted — and resolves its lock once without the network:
`std.core` and `std.test` at the compiler's version are recorded as `builtin`,
so the template builds before anything is downloaded.  The package name is the
directory name and is validated by the rules in section 8; a directory that is
not empty is refused rather than written over.  Its `marr.av` sets `modules
"src"` and lists all ten `warnings.unused` groups as `false`.  The file list is
in [the design §7](https://github.com/Fancryer/Marran/blob/0.3/design/stdlib-0.2.9.5.md).

`morko completions` writes the same kind of static script the compiler writes:
the commands, the flags, their fixed values and file paths, with no project,
lock or network read.  Install it where the shell looks for completions, for
example `morko completions bash > ~/.local/share/bash-completion/completions/morko`.

`morko list` answers three questions and touches the network only for the last
two.  Alone, it prints one row per package in the lock: the name, the version,
the source and whether the tree is on disk — `present` under
`.marran/packages/`, `missing` (`morko fetch` restores it), `in place` for a path
dependency and `—` for a builtin the compiler carries.  `--registry` prints the
catalog the index publishes as `NAME`, `VERSION`, `MARR` and `DESCRIPTION`: one
row per name with its newest version, that version's compiler range and its
description.  A name argument means the versions of that package, newest first,
with each entry's compiler range and whether it is yanked; `--local <name>` asks
the same question about the project's lock instead.  `--format av` prints a
document rather than a table: for the registry the fetched page itself, so the
bytes are the ones `morko index check` compares, and for the project a
`morko-list` document whose fields are the lock's plus the state.  `--offline`
with `--registry` fails immediately and names the registry, rather than printing
a stale page.

`--locked` and `--offline` are accepted by every command that may resolve or
fetch and make it fail instead: `--locked` refuses to resolve at all, and
`--offline` uses only what is on disk.

`--color` paints manifest and lock errors the way the compiler paints its own
diagnostics, with the same palette and the same policy: `auto` colours a
terminal, `NO_COLOR` and `CLICOLOR=0` turn it off, `CLICOLOR_FORCE` turns it on,
and the flag wins over the three variables.  A one-line `morko:` message has no
source line to quote and stays plain either way.

`add` and `remove` edit `morko.av` as text.  A dependency changes and every
other byte stays — comments, key order and layout are part of a file a person
wrote.  If the resolution that follows fails, the manifest is restored: a
command that failed leaves the project as it found it.

`morko build` passes no target to the compiler.  The entry file is the
compiler's own business (`inputFile` in `marr.av`, `main.marr` by default), so
Mörkö does not add a second rule.  The compiler's terminal is its own: its
diagnostics are printed by the compiler, in its order, and `morko` neither
collects nor reprints them.  Its exit code becomes `morko`'s.

## 2. `morko.av`

An Av document in the configuration profile: bare entries, `;` comments, and an
unknown key is an error.  A name, a version and a range are quoted strings
unless the text happens to be an Av atom: an atom cannot contain `-`, `.`, `^`
or `~`, so `my-pkg` and `std.core` are always strings.

```av
; morko.av
name "tui"
version "0.1.0"
description "Widgets and a terminal driver"
license "MIT"
repository "https://github.com/Fancryer/marran-tui"
marr ">=0.2.9 <0.3"

deps {
  registry { map "^1.2"  text "^0.4"  "my-pkg" "^0.3" }
  git [
    { name "shared"  url "https://github.com/Fancryer/shared"  rev "v1.2" }
  ]
  path [
    { name "local"  path "../local" }
  ]
}
```

- `name`, `version` and `marr` are required.  `description`, `license` and
  `repository` are optional locally; `publish` will require them.
- `version` is a semver core of three numbers with an optional fourth, and no
  build metadata.  The fourth number is for a package that wants to publish a
  fix without claiming a new minor: `0.2.9.5` is a version, it sorts after
  `0.2.9` and before `0.2.9.6`, and `^0.2.9.5` still means `<0.3.0`.
- `marr` is a compiler range.  The resolver does not read it; the compiler
  refuses to build when its own version is outside.
- `deps` holds up to three tables.  `registry` maps a name to a range, `path`
  lists directories relative to the manifest, and `git` lists an `https://`
  URL and a revision — a tag, a branch or a commit id.  A closed repository or
  a checkout on disk is a `path` dependency, because the URL has the same trust
  as the registry: HTTPS.
- A dependency name occurs once across all three tables: one program has one
  version of a package.

### Version ranges

The grammar is Cargo's.  `^`, `~`, `=`, `>=`, `>`, `<=`, `<` and `*` are the
operators, and a range is a conjunction written with spaces or commas.

| written | means |
|---|---|
| `1.2.3` | `^1.2.3` — at least `1.2.3`, below `2.0.0` |
| `1.2` | `>=1.2.0 <2.0.0` |
| `0.2.9` | `^0.2.9` — at least `0.2.9`, below `0.3.0` |
| `>=0.2.9 <0.3` | as written |
| `*` | any stable version |

A prerelease is selected only when a requirement names one (design D16).  Four
numbers are accepted anywhere three are: `>=0.2.9.5 <0.3` excludes `0.2.9` and
admits `0.2.9.6`, and a three-number version sorts below the same three with a
fourth.

## 3. `morko.lock`

Data-only Av (the `ilyn` profile: one map, `:` required, keys sorted), so the
same graph always writes the same bytes: packages are sorted by name and every
list is sorted.  It pins the graph and nothing else — not the compiler version
and not a hash of the manifest — so a comment edit cannot make it stale.

```av
{
  format: "morko-lock"
  formatVersion: 2
  packages: [
    {
      name: "tui"
      version: "0.1.0"
      source: {
        kind: "registry"
        url: "https://example.test/tui-0.1.0.tar.gz"
        sha256: "sha256:…"
      }
      modules: "src"
      deps: []
    }
  ]
}
```

`kind` is `registry` (with `url` and `sha256`), `path` (with `path`), `git`
(with `url` and `commit`) or `builtin` (with nothing else).  A `path`
dependency also records the version its own manifest declares, so a local edit
that changes it breaks the build loudly instead of being silently accepted.

`modules` is the package's module directory, copied from its `marr.av`
(section 7); an absent key means `.`.  A `builtin` entry names a package and a
version and nothing else: it means *this* compiler carries exactly that
version, so `morko fetch` creates no tree for it and the loader reads the
binary.  Version 1 of the format is still read — absent `modules` is `.`, and
no source is built in — while a `morko` from `0.2.9.4` says it reads version 1
instead of failing on a key it does not know.

The standard library is one snapshot: a lock whose standard-library packages
are all `builtin` at the compiler's version uses the binary, and a lock that
names any of them at another version turns the built-in set off for the whole
library, so every standard-library import comes from the locked trees.  A
`builtin` entry at a version this compiler does not carry is materialised from
the index like a registry package and verified against the entry's digest.
The built-in set is never a second answer beside the lock.

Commit the lock for a program and for a library.  It is not part of a published
tarball.

The lock is stale when, and only when, one of four things changed: a
dependency was added or removed in the manifest, a range no longer admits the
locked version, a path dependency's manifest changed its name or version, or
the lock cannot be read.  The check reads the manifest, the lock and the
manifests of path dependencies — never the index, which is what lets
`--offline` answer it.

## 4. Resolution

- Names are visited in ascending order, candidates in descending semver order,
  and nothing depends on directory order or on the network.
- One name, one version: every requirement on a name is merged and the
  candidates are the versions satisfying all of them.  An empty candidate set
  is an error naming each dependent with its range.
- A locked version is kept when it is among the candidates.  `update` drops
  that preference for the named package, or for all of them.
- A `git` or `path` dependency has exactly one candidate.
- A yanked version is not a candidate unless the lock already pins exactly it.
- Offline, if every version the cached pages offer is yanked, the resolver
  takes the highest and prints `warning: using yanked version X of ‘pkg’
  because --offline`.  It is a warning, not an error, and it never changes the
  exit code.

## 5. The registry and the caches

`morko` ships with one registry URL and reads `MORKO_REGISTRY` or `registry` in
the user configuration to replace it.  A project or a package cannot redirect
it.

The index is a git repository of pages rendered to a static site.  One page per
package name:

```av
{ name: "tui", versions: [ … ] }
```

where each entry carries `name`, `version`, `marr`, `url`, `sha256`,
`description`, `license`, `repository`, `modules`, `deps` and `yanked`.
`modules` is the package's module directory (`morko publish` writes it from
`marr.av`); an entry written before the key existed reads as `.`.  Versions are
listed oldest first by semver, so `0.9.0` precedes `0.10.0`, a prerelease
precedes the release it leads to, and three numbers precede the same three
with a fourth.

The HTML a person reads is generated from `entries/` at deploy time by
`morko index site` (section 1), not committed.  The root of the same site is
`index.av`, a catalog sorted by name:
`{ packages: [ { name, version, marr, description } ] }`, where `version` is the
newest one the package has and `marr` is that version's compiler range; `marr`
is required, so an index built before the field existed is rejected until
`morko index build` rewrites it.  It is for the site, `morko list --registry`
and a future search; a resolution never reads it.

Nothing is ever deleted from a cache:

| what | where |
|---|---|
| tarballs | `$XDG_CACHE_HOME/marr/packages/<sha256>/`, an extracted tree |
| git commits | `$XDG_CACHE_HOME/marr/git/<sha256(repository URL)>/<commit>/`, an extracted tree |
| pages | `$XDG_CACHE_HOME/marr/index/<sha256(registry URL)>/<name>.av` |

A page is refreshed on every online resolution with `If-None-Match` from the
validator saved beside it; a host that still has the same page answers `304`
and the file is left alone.  There is no TTL: the page a resolution sees is the
page the registry served at that moment.

A directory is named by the hex part of a digest.  The `sha256:` prefix belongs
to the digest a lock and an entry carry, not to a path: a colon is not a
character Windows allows in a file name, and the cache is one layout on every
platform.

A tarball is a package author's bytes, so `morko` reads the archive's own
listing before it extracts anything.  A member whose path is absolute, whose
path has a `..` component, or whose type is not a regular file or a directory
is refused, so a tarball cannot write outside its cache directory.  The digest
says which bytes arrived; this says what they may contain.

`fetch` copies a package into `<project>/.marran/packages/<name>/` — a copy and
not a symlink, so Windows behaves — and a `path` dependency is read where it
lives.  `.marran/` is a build directory and is not committed; `morko.lock` and
`morko fetch` reproduce it.

The bytes are moved by `curl`, `tar` and `git` from `PATH`.  There is no TLS
stack of our own, and a tool that cannot be started is reported by name.  A git
dependency is cloned once per commit: the revision is resolved to a commit, the
commit is checked out, and the tree is kept without `.git` so it looks exactly
like an extracted tarball.  The lock pins the commit, so a moved tag changes
the lock instead of the build.

## 6. Publishing

`morko publish` turns the project directory into one published version.  It
builds the archive itself, uploads it to the author's GitHub release and opens
a pull request against the index; it never merges, so a person reviews the
entry before the registry serves it.

The manifest must carry `description`, `license` and `repository`, and every
dependency must come from the registry: a published package cannot point at a
local directory or a repository whose bytes the index cannot check.

```cli
morko publish [--dry-run] [--token TOKEN] [--index GIT-URL]
morko yank <name>@<version> [--dry-run] [--token TOKEN] [--index GIT-URL]
```

- The asset is `<name>-<version>.tar.gz`.  The bytes are deterministic (sorted
  paths, fixed timestamps and owners, no symlinks, no `..`), so the same tree
  has the same `sha256`; `.git/`, `.marran/` and `morko.lock` are not part of a
  package.  The exact archive is in
  [the package tarball](reference-manual/13-artifacts.md#1345-the-package-tarball).
- The release is `v<version>` in the repository named by `repository`
  (`https://github.com/<owner>/<repo>`).  An existing release is used, a
  missing one is created, and a published version is immutable: an asset with
  the same name is accepted only when its `sha256` digest is the one this
  tarball has, and anything else is an error.  GitHub creates a missing tag at
  the default branch, so tag the commit first when the package is not the head.
- A run that stopped after uploading the asset or after pushing the branch
  finishes on the next run instead of refusing.  The asset is compared by its
  digest, so the same bytes are not uploaded twice; a branch that already
  carries the same entry is reused, its pages are rebuilt and the pull request
  is opened.  A branch with a different entry, or an asset with a different
  digest, is still an error: delete it on GitHub and run again.
- The entry is `entries/<name>/<version>.av`; the pull request also carries the
  regenerated `index/<name>.av` and `index.av`, because the index check
  requires them to match `entries/`.
- The token comes from `GITHUB_TOKEN` or `--token`.  It is sent in a header and
  is never written to the entry, the clone, the lock or a log.  A token that
  cannot push to the index forks it first; the pull request is opened either
  way.
- `--dry-run` prints the tarball, its digest, the release URL, the entry and
  the archive listing, and sends nothing.  It needs no token and reads no
  index, so a duplicate entry is reported by the real run rather than here.
- `--index` overrides the index repository.  The built-in one is
  `https://github.com/Fancryer/marran-index`; a registry mirror serves pages,
  not pull requests, so `MORKO_REGISTRY` does not move it.

`morko yank <name>@<version>` flips `yanked` to `true` in one entry and opens
the same kind of pull request.  The version stays in the index and keeps
working for a lock that already pins it; a new resolution avoids it.  Its
`--dry-run` reads the index to show the entry and the diff it would push, and
pushes nothing.

Neither command resolves the project: the bytes are the working tree and the
metadata is what the manifest says.  Run `morko build` first when the package
has dependencies that must compile.

`std.*` is published by the compiler's repository and by no other: the name
space is what makes `std.core` mean "the library this compiler carries", so
`morko publish` refuses a `std.*` name whose `repository` is not
`https://github.com/Fancryer/Marran`, and `morko index check` refuses such an
entry, naming the owner.  The check is in the index gate rather than in the
entry reader, so a local registry can still serve `std.*` fixtures.

## 7. How the compiler sees a package

The loader looks for a module next to the importer, in the project, in the
roots the lock names, in the bundled directories and finally in the standard
library compiled into the executable.

- A package module is named with `@package`: `import @tui Widgets` is
  `<root of tui>/<modules>/Widgets.marr`, where `modules` comes from the lock.
  `import @tui 'widgets/buttons/' [Buttons]` is
  `<root of tui>/<modules>/widgets/buttons/Buttons.marr`.  A bare name is never
  a package path, so a package's own imports stay relative to it; `import @tui`
  alone provides the package qualifier `tui::Module::name` on demand.
- `modules` is declared in the package's `marr.av` (`modules "src"`), and
  `morko` records it in the lock so the loader reads no package configuration.
  Absent means `.`, which is what every package written before `0.2.9.5`
  means.  The project's own `marr.av` may declare it too: a `tests.marr` at
  the root then imports a module from `src/` by its flat name.
- The directory resolves against the file that declares it, and containment
  is still checked against the package root: a module under `src/` may import
  `../shared` and stays inside the package.
- A module path two roots provide is an error naming both, not a precedence
  rule.
- Every file inside a package must stay inside that package after
  normalisation.  An absolute path, a `..` that leaves the root, and a symlink
  that resolves outside are errors — including a package's own imports, so a
  dependency cannot read the consumer's files with `import '../../secret'`.

The `@package` marker is the surface: a package name never contains a slash,
and `@tui/widgets` is rejected with the directory spelling
`import @tui 'widgets/' [Widgets]`.

## 8. Package names

A name is 1–64 characters: a lowercase letter first, then letters, digits, `-`
and `_`, and a separator never repeats and never ends the name.

`std.<name>` is reserved for the standard library, and so are `native`, `std`,
`marran`, `morko` and `marr`.  A `std.*` package is publishable only from
`https://github.com/Fancryer/Marran`; both `morko publish` and
`morko index check` refuse any other repository.
