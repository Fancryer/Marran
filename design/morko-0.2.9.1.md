# Mörkö: the package manager of `0.2.9.1`

Status: **design in progress**, 2026-12-13.  D1–D19 are accepted.  The
`0.3.x` surface directions in §11–§13 are fixed and their release is not
assigned; §14 is an idea and is only partly settled by §15; §15 is decided for
`0.3.x` on 2026-12-21 but not implemented.  The data model is implemented —
versions, package names, the manifest, the lock and its staleness check, an
index entry and the resolver, each with tests.  The `morko` binary serves
`check`, `fetch`, `build` and `update` over a `file://` or `https://` index,
with the page and tarball caches and materialisation under
`.marran/packages/`; `add`, `remove`, `publish`, `yank`, git dependencies and
the loader's package roots are not there yet.  No version is
opened: this note is the design the release will follow.  A decision here is
about the ecosystem, not the language: the surface is frozen until `0.3.0`
(ROADMAP, "The surface is frozen from `0.2.3.2`"), so no import form, type rule
or effect changes because of Mörkö.

## 1. Scope

Mörkö is the package manager: it resolves a dependency graph, fetches source
tarballs, verifies their checksums and tells the loader where the modules are.
The MVP is the one in `ROADMAP.md`:

- `morko.av` (manifest), `morko.lock` (lockfile);
- the `morko` binary beside `marran`, shipped in the same release;
- a registry index in a git repository, rendered to GitHub Pages;
- a semver resolver with one version per package name;
- checksums, path dependencies, git dependencies, registry dependencies;
- `publish` and `yank`;
- hosting: tarballs in the package owner's GitHub Releases, a mirror index on
  Codeberg.  No separate server is used.

The exit criterion of the release is the one in the roadmap: **a project
builds from the registry**.  That includes publishing at least one real
package, otherwise "from the registry" is untested.

Out of scope for `0.2.9.1`: prebuilt artifacts (D1), two versions of one
package in one program (D2), signatures, private registries, OCI/ORAS
distribution, a web UI.

## 2. Constraints the present system imposes

### 2.1 The front end has no separate compilation

`src/Loader.hs` builds the whole program from `.marr` sources: `searchCandidates`
finds a file for every import and `resolveGraph` settles the import graph from
those files.  The `ilyn` interface is written but never read by the checker
(`emitBundle` is `False` in `app/Main.hs:175`), and there is no path that
checks a module against a stored interface.  Consequence: **a dependency must
arrive as source**.  A registry of BAMSE archives alone would need an
interface-based checker, which is a `0.3.x` project.

### 2.2 Compiled artifacts are stamped and short-lived

Every `ilyn` and BAMSE archive carries `formatVersion`, `compilerVersion` and
`builtinVersion`; any mismatch is rejected as stale or unsupported
(`design/bamse-schema.md` BS11, `src/BamseBuild.hs:575,596`).  Consequence: a
compiled artifact is valid for exactly one compiler release, so the durable
unit of distribution is the source tarball and BAMSE stays a build product of
the project.

### 2.3 The surface is frozen

The syntax is frozen from `0.2.3.2` to `0.3.0`.  There is no package-qualified
import form and there cannot be one in `0.2.9.x`.  Packages are therefore
addressed by the module path the loader already understands; the registry's
naming rules have to carry the uniqueness that a new syntax would have carried.

### 2.4 Module identity is a path, qualification is a base name

A module's key is the path it was read from; the qualified spelling is the
file's base name (`import sub/aid` is used as `aid::aid`).  Two modules with
the same declared `module` name are accepted while neither is qualified, and
`Util::x` over both is an error: "`Util` names more than one imported module"
(checked on the `0.2.9.0` binary).  Consequence: **one version of a package
name per program** — two versions would produce identical module paths — and a
path collision must be a resolution error, not a silent precedence rule.

### 2.5 Natives live in the binary

Native modules are compiled into the executable (`src/Builtins.hs`,
`builtinVersion = 1`).  A third-party package cannot add a native module
before FFI (`0.3.0`); the stdlib packages of `0.2.9.5` are source packages that
require a compatible builtin table.

## 3. Decisions

| # | Decision | Status |
|---|---|---|
| D1 | A package ships **source only**: `.marr` files, `morko.av`, optional `README`/`LICENSE`.  BAMSE is built locally. | Accepted 2026-12-12 |
| D2 | **One version per package name** in a program.  Requirements that do not intersect are an error naming both dependents. | Accepted 2026-12-12 (forced by §2.4) |
| D3 | The manifest is a **separate `morko.av`** beside `marr.av`; the lockfile is **`morko.lock`**. | Accepted 2026-12-12 |
| D4 | Tarballs are **hosted by the package owner** (GitHub Releases by default, any `https` URL); the index stores the URL and the `sha256`.  The index is a **git repository** rendered to Pages; `publish` prepares a pull request and CI validates it. | Accepted 2026-12-12 |
| D5 | In the `0.2` line every module path of an external package **begins with the package name** (`tui/widgets`), because the frozen surface reaches a package only through a flat import; the package is materialised under its name, so the loader supplies the prefix.  The `@package` form of `0.3.0` (§11) selects the root explicitly and makes the prefix redundant.  The stdlib packages of `0.2.9.5` are exempt and keep their flat module names. | Accepted 2026-12-12; narrowed 2026-12-12 for `0.3.0` |
| D6 | The manifest declares a **`marr` range**; the lockfile pins **packages, not the compiler**. | Accepted 2026-12-12 |
| D7 | Resolver: a locked version is preferred while it satisfies the merged range, otherwise the highest satisfying version wins; names are visited in ascending order, so the result is deterministic; depth-first backtracking; one version per name; an empty intersection is an error naming both dependents; a yanked version is never a candidate except when the lock pins it or when an offline resolution has nothing else, which it reports as a warning (§7). | Accepted 2026-12-13 |
| D8 | An index entry carries the **dependency list and the `marr` range**, so resolution never downloads a tarball to learn its edges; every dependency is a registry name and range, because `publish` rejects a `path` or `git` dependency (§6.2). | Accepted 2026-12-13 |
| D9 | A fetched tarball is cached by `sha256` as an extracted tree; a git dependency is cached by repository URL and resolved commit, also as a tree; index pages are cached **per package name and registry** and refreshed on every online resolution; `fetch` **copies** the selected packages into `.marran/packages/<name>/`, while a `path` dependency is read in place; the lock and the caches are the only inputs of an offline resolution (§8.1). | Accepted 2026-12-13 |
| D10 | Two binaries from one repository: `marran` is the compiler and knows nothing about the manifest, `morko` is the package manager and owns `add/remove/update/fetch/build/publish/yank` (and `init` from `0.2.9.5`); `morko build` is the entry point of a project build (§8.3). | Accepted 2026-12-13 |
| D11 | A package name is 1–64 characters: a lowercase letter, then letters, digits, `-` or `_`, where `-` and `_` are single separators — they never start, end or repeat.  The only dotted form is `std.<name>`, reserved to the official stdlib.  Reserved: every Mårran keyword, `native`, `std`/`std.*`, `marran`, `morko`, `marr`.  Native module names differ by case and are not reserved; flat stdlib module names are module names, not package names. | Accepted 2026-12-12 |
| D12 | `morko.lock` is committed for programs **and** libraries; `publish` leaves it out of the tarball, so a fetched package has none and consumers resolve their own. | Accepted 2026-12-12 |
| D13 | The range language is caret, tilde, an exact version and `*`, with Cargo's `0.x` rules: `^0.2.9` is `>=0.2.9 <0.3`, `~1.2.3` is `>=1.2.3 <1.3`. | Accepted 2026-12-12 |
| D14 | `morko build` resolves and fetches when the lock is missing or stale, then runs the compiler; `marran build` never resolves and fails on a stale lock with a pointer to `morko fetch`; `--locked` and `--offline` forbid resolution and fail instead. | Accepted 2026-12-12; split by D10 on 2026-12-13 |
| D15 | `morko publish` uploads the tarball to the package owner's release with the token from the environment and opens the index pull request; `--dry-run` prints both without sending anything. | Accepted 2026-12-12 |
| D16 | A prerelease is written as ordinary semver (`0.3.0-rc.1`) and is selected only when a requirement names one; `morko add --pre` opts in. | Accepted 2026-12-12 |
| D17 | One registry URL is built in and `registry` in the user configuration (or `MORKO_REGISTRY`) replaces it; a named registry table is later.  A project or a package cannot redirect the registry. | Accepted 2026-12-12; variable renamed 2026-12-13 |
| D18 | A package's paths are **confined to its root**: after normalisation no candidate may leave the package directory.  Absolute paths, a `..` escape and, for a path dependency, a symlink that resolves outside are errors.  The rule covers the package's own imports, not only the consumer's `@package` unit. | Accepted 2026-12-13 |
| D19 | **`git`, `curl` and `tar` from `PATH`** are how `morko` moves bytes: a git dependency is a clone and a checkout, a tarball is a download and an extraction, an upload is a `curl` request.  No separate TLS stack is used.  A missing tool is an error naming it; `--offline` needs none of the three. | Accepted 2026-12-13 |

### 3.1 D1 and the sentence in `design/vm-0.2.9.md`

That note says "Mörkö delivers a BAMSE archive; TROLL executes it".  With D1
the MVP sentence is "Mörkö delivers source; the compiler produces the BAMSE
archive TROLL executes".  The old sentence describes the later stage in which
a package may ship BAMSE as an accelerator; that stage is not `0.2.9.1`.

### 3.2 D5, the stdlib of `0.2.9.5` and the `@` form

In the `0.2` line a package is materialised under its name in the packages
root (`.marran/packages/<name>/`), so its module paths are `<name>/<path>`
without a check in `publish`: the directory name is the prefix.  That is why
`import tui/widgets` works while the surface is frozen.

The prefix cannot be applied to the stdlib: its modules are imported as
`import map`, `import list`, `import text` in every existing program and in
the guide.  The eight stdlib packages are therefore named `std.core`,
`std.text`, … (D11; seven when this note was written, eight since
`design/stdlib-0.2.9.5.md`), and their module roots are added directly, so the
flat names keep working.  A third-party package may ship a file `map.marr`; its
module path is `<name>/map`, which cannot collide with the flat `map`.

`0.3.0` replaces the prefix with the marker: `@std.core map` is the unit `map`
relative to the `std.core` root, and `@tui Widgets` is `Widgets` relative to
the `tui` root.  No package is renamed, and the prefix rule is no longer part
of the surface.

Whether a project that depends on some `std.*` packages may still fall back to
the embedded copy of the others is a `0.2.9.5` decision (open point Q1).

## 4. The manifest: `morko.av`

An Av document in the configuration profile: bare entries, `;` comments,
unknown keys are errors, as in `marr.av` (same `E0022` convention, so a typo
never becomes a silent default).  A name, a version and a range are quoted
strings unless the text happens to be an Av atom: an atom cannot contain `-`,
`.`, `^` or `~`, so `my-pkg` and `std.core` are always strings.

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
    { name "shared"  url "https://github.com/Fancryer/shared"  rev "9f2b91e" }
  ]
  path [
    { name "local"  path "../local" }
  ]
}
```

Rules:

- `name`, `version` and `marr` are required.  `description`, `license` and
  `repository` are optional metadata that the index republishes; `publish`
  requires all three, a local project may omit them.
- `version` is semver without build metadata.  A published version is
  immutable; a yanked one is not deleted.  A prerelease is ordinary semver
  (`0.3.0-rc.1`) and is selected only when a requirement names one (D16).
- `marr` is a compiler range in the D13 language.  The resolver does not read
  it (§7); the compiler refuses to build when its own version is outside and
  names the package, the range and the compiler.
- `deps` holds up to three tables.  `registry` is a map from a name to a range;
  its key is an atom or a string, as above.  `git` is a list of tables with
  `name`, `url` and `rev`, where `rev` is a tag, a branch or a commit id, and
  `url` is an `https://` address — the same trust as the registry, and the
  reason a closed repository or a checkout on disk is a `path` dependency
  instead.  `path` is a list of tables with `name` and a `path` relative to the
  manifest's directory.
- A dependency name occurs **once across all three tables**.  A second
  occurrence, in any table, is an error naming both entries; inside
  `registry` a repeated key is an error of the reader, as in `marr.av`.
- The three tables are one namespace: a name says which package it is, and
  "one version per name" (D2) counts across them, so a `git` or a `path`
  dependency is just another source for that name.
- A `git` dependency is locked to the commit its `rev` resolves to; the lock
  stores the written `rev` and the resolved commit beside it (§5).  A `path`
  dependency has no range: its manifest is the source of truth, and a drift
  breaks the build loudly instead of being silently accepted.
- A package's modules are discovered from the tarball; the manifest does not
  list them and the package declares nothing about their paths.  The `0.2`
  line reaches them through the prefixed path (D5); `0.3.0` reaches them
  through the `@package` marker (§11).

## 5. The lockfile: `morko.lock`

Data-only Av (the `ilyn` profile: one map, `:` required, keys sorted), so it is
byte-stable and reviewable.

```av
{
  format: "morko-lock"
  formatVersion: 1
  packages: [
    {
      name: "local"
      version: "0.1.0"
      source: { kind: "path"  path: "../local" }
      deps: ["map"]
    }
    {
      name: "map"
      version: "1.2.0"
      source: { kind: "registry"  url: "https://…/map-1.2.0.tar.gz"
                sha256: "sha256:…" }
      deps: []
    }
    {
      name: "shared"
      version: "0.4.1"
      source: { kind: "git"  url: "https://github.com/Fancryer/shared"
                rev: "v1.2"  commit: "9f2b91e…" }
      deps: []
    }
  ]
}
```

- `packages` is sorted by `name`; `deps` is sorted; each `source` has exactly
  the fields of its kind.  The same graph always writes the same bytes.
- `registry` pins `url` and `sha256` — the two things the index entry gives.
  `git` pins the written `rev` and the resolved 40-hex `commit`, so a moved tag
  is visible as a lock change.  `path` pins the path and the version its
  manifest declared, and no checksum.
- The lock records the resolved graph, not the index snapshot: it is the
  resolver's result, and `--locked` refuses to change it.
- **Stale** is a property of the manifest and the lock, and it is one of four
  things: a direct dependency is absent from `packages`; a direct registry
  dependency's locked version falls outside its range; a direct `git` or `path`
  dependency's `source` differs from the manifest (`url`, `rev`, `path`), or the
  path package now declares another version; or a package in `packages` is
  unreachable from the direct dependencies through `deps`.  The check reads the
  manifest, the lock and the path manifests, never the index, so `--offline`
  can determine it.
- A change *inside* a fetched package cannot reach the lock: its `sha256` pins
  the tree and a registry version is immutable.  A path package's own
  dependency list can change under a lock; that is discovered by the next
  resolution (`build`, `update`), and it is the one thing `--locked` does not
  police.
- There is deliberately **no manifest hash**.  A hash would make a comment edit
  stale and cannot be produced without resolving, while the four conditions
  above are exactly the changes that alter the graph.
- The lock is committed for programs and for libraries (D12).  It is a
  development pin: `publish` excludes it from the tarball, so a fetched
  package carries none and its consumers resolve their own graph.
- The lock does not record the compiler version (D6).  Reproducibility of a
  source build is a property of the source and the toolchain, and pinning the
  compiler would make every upgrade a lock failure.

## 6. The registry

### 6.1 Identity and names

- A package name is 1–64 characters: a lowercase ASCII letter, then letters,
  digits, `-` or `_`, where `-` and `_` are single separators — they never
  start, end or repeat, so `my-pkg` and `my_pkg` are names and `my--pkg`,
  `my-_pkg`, `-my` and `my-` are not.  It is unique in the registry and is
  claimed by the first published version; it is never reassigned.
- The only dotted form is `std.<name>`, where the segment follows the same
  rules.  The `std.` prefix belongs to the official stdlib, so a third-party
  package can imitate neither the standard library nor a namespace.
- Reserved: every Mårran keyword (`as`, `demands`, `effect`, `else`, `end`,
  `ensures`, `enum`, `false`, `forall`, `funct`, `handle`, `if`, `imm`,
  `import`, `in`, `let`, `match`, `module`, `pattern`, `resume`, `row`,
  `then`, `to`, `true`, `type`, `under`, `unwinds`, `val`, `var`, `with`),
  `native`, `std` and the `std.` prefix, `marran`, `morko`, `marr`.  Native
  module names
  (`Numbers`, `Strings`, …) are capitalised and cannot collide with a
  lowercase package name; the flat stdlib module names (`map`, `list`, …) are
  module names, not package names, and D5 keeps a third-party path from
  occupying them.  A package called `http` is allowed and is imported as
  `@http …`, distinct from the stdlib module `http`.
- Yanking and deletion: `yanked` hides a version from new resolutions and
  keeps it available to an existing lock.  Deleting a version is not offered;
  a broken version is yanked.

### 6.2 The index and its entries

The index is a git repository with one source file per version and generated
pages:

```
entries/<name>/<version>.av     source of truth, one per version
index/<name>.av                 generated: the whole entries, oldest first (semver)
index.av                        generated: the catalog, one line per package
```

An entry is an Av map with fixed keys:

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
  deps: [ { name: "map"  range: "^1.2" } ]
  yanked: false
}
```

- It carries `deps` and `marr` so the resolver decides without downloading a
  tarball (D8); `sha256` is the only integrity anchor and is checked when the
  tarball is fetched.
- `deps` is sorted by `name` and holds registry names and ranges only: a
  published package may not depend on a `path` or a `git` source, because the
  index entry would then point outside the index, its CI could not guarantee
  that the source still exists, and a consumer's build would die with somebody
  else's repository.  Local projects keep both kinds; to share, a fork is
  published under its own name.
- `yanked` is always present and is `false` at publish, so flipping it is a
  one-line diff.  A version is never deleted; a broken one is yanked.
- `description`, `license` and `repository` are required at publish: an entry
  without them is a name with no owner and no legal statement.

The generated files are written by `morko index build` and proved by
`morko index check` (§8.3).  The checker renders what `entries/` says and
compares it byte for byte, so a page a person edited by hand is a failed check.
It then downloads every tarball, verifies the `sha256` the entry pins, reads
the `morko.av` inside and requires the same name, version, compiler range and
registry dependencies as the entry; `--build` resolves the package in a
scratch project and compiles every `.marr` file with the compiler on `PATH`.
The catalog is `{ packages: [ { name, version, description } ] }`, sorted by
name, where `version` is the newest one the package has; a resolution never
reads it.

The pages above are for `morko`, not for a person: a browser that opens
`index.av` sees Av, and the site's front page would be a 404.  `morko index
site --out DIR` renders the human-facing half at deploy time — `index.html`
and one `<name>.html` per package — from the same `entries/`, and the deploy
job serves those next to the `.av` files.  HTML is generated, never committed:
a pull request carries an entry and the pages the renderer would write, so
there is no second thing to review, two concurrent publications cannot
conflict in a page, and what a reader sees is what the commit's entries say.
The output is deterministic and carries no timestamp or tool version, which is
what makes it a function of `entries/` alone.  Every string that comes from an
entry is escaped: a description is package-supplied text, and a tag in it must
be shown, not obeyed.  The deploy step that calls it lands with the release that carries
the command — `0.2.9.3` — because the index's workflow installs a pinned
binary, and until that pin moves Pages serves the `.av` files alone.
`design/index-site.md` records the site's Northern theme, the per-package
`page` block in `morko.av` and the planned client-side search, sorting,
filtering and pagination.

`publish` (D15):

1. builds the tarball deterministically (sorted entries, fixed mode and mtime,
   no symlinks, no `..`), with `morko.av` at the root and no `.git/`,
   `.marran/` or `morko.lock`.  The bytes are written by `morko` itself: ustar
   with a PAX record for a long path, and a gzip wrapper with stored deflate
   blocks, so neither a `tar` nor a compressor version can change them;
2. uploads it to the package owner's release `v<version>` with the token from
   the environment.  An existing release is used, a missing one is created.  A
   version is immutable: an asset with the same name is accepted only when its
   digest is the one this tarball has (GitHub reports it as `sha256:`), and
   anything else is an error.  A run that stopped after uploading the asset
   resumes instead of refusing (amended 2026-12-14: the first published
   package hit a network failure between the upload and the pull request);
3. writes `entries/<name>/<version>.av`, regenerates the pages with the same
   renderer as `morko index build`, and opens a pull request against the index
   repository.  A branch that already carries the same entry is reused, with
   its pages rebuilt on top of it, so a repeated run only has to open the pull
   request; a branch with a different entry is an error.  A token that can
   push to the index opens the branch there; a token that cannot forks the
   index first.  `--index` overrides the built-in
   `https://github.com/Fancryer/marran-index`; the Pages address of D17 moves
   pages, not pull requests.

`yank <name>@<version>` reads the entry, flips `yanked`, and uses the same
branch, fork and pull-request flow.  For `publish`, `--dry-run` prints the
tarball, its digest, the archive list, the entry and the branch; for `yank` it
prints the entry it would write.  Neither sends anything or needs a token, and
the `publish` dry run reads no index, so a duplicate entry is reported by the
real run.  The token comes from `GITHUB_TOKEN` (or an explicit `--token`); the
tool never stores it.

CI on the index repository runs `morko index check --build`: the entry schema,
the reserved names, the generated pages, the tarball digest, the `morko.av`
inside it (same name, version, range and registry dependencies, no `path` or
`git` source) and a build of every module on a compiler inside the declared
`marr` range.  Nothing is merged by a machine.
There is no module-path check to run: with D5 narrowed and the `@package`
marker of §11, the package's files sit at its root and their paths are the
caller's business, not a naming scheme.

Mirrors: the index is an ordinary repository, so Codeberg hosts the same
content at another URL.  One URL is built in — the Pages address of the
index — and `registry` in the user configuration, or `MORKO_REGISTRY`,
replaces it (D17).  A table of named registries is later.

Trust for the MVP: HTTPS plus the `sha256` pinned in the index.  Signatures,
transparency logs and a review policy beyond CI are later.

### 6.3 How the bytes arrive (D19)

`morko` does not carry a TLS stack.  It runs the three tools every platform
already has:

- `curl` — everything that is read from the registry: the generated page of a
  package into the per-name cache of D9, and a tarball into the content-addressed
  cache.  A page is revalidated with `--etag-save`/`--etag-compare` and
  `--time-cond`, which is the `If-None-Match`/`If-Modified-Since` of D9; the
  GitHub API is `curl` as well, and `--upload-file` sends a release asset.
- `tar` — extraction of a verified tarball.
- `git` — a git dependency (§4) and `publish`.  A revision names a commit only
  inside the repository, so a `git` dependency is cloned, the revision resolved
  with `git rev-parse <rev>^{commit}` and that commit checked out; the cache
  (§8.1) then holds the tree, and the run after it needs no network.  `publish`
  uses the same tool for the fork, the branch and the pull request against the
  index repository.  A consumer of registry and path dependencies never needs
  it, because D9 keeps pages, not a clone.

The token travels as a `curl` header and is never written to disk or to the
lock.  A tool that is not on `PATH` is reported as itself: "`morko fetch` needs
`curl`".  `--offline` touches none of the three, which is why a machine without
them can still build from a warm cache.  Nothing reads a shell: each tool is
started with an argument vector, so a package name or a URL never becomes a
command.

## 7. Resolution (D7, implemented)

- Inputs: the manifest, the lock, the index pages of the packages reached and
  the cache.  Not the running compiler: `marr` is checked at build time (§4).
- Determinism: names are visited in ascending order, candidates in descending
  semver order, and nothing depends on directory order or on the network.  The
  same inputs write the same lock.
- One name, one version: every requirement on a name is merged, and the
  candidates are the versions that satisfy all of them.  An empty candidate set
  is an error naming each dependent with its range; there is no "pick one and
  hope" (D2).
- A locked version is kept when it is among the candidates; a name without a
  lock entry, or whose locked version falls outside the merged range, takes the
  highest candidate.  `update` drops that preference for the named package, or
  for all of them.
- A `git` or `path` dependency has exactly one candidate — the named commit or
  the checkout — and its declared version is checked against every merged
  requirement like any other.
- A yanked version is not a candidate unless the lock already pins exactly it.
  That is how an existing lock keeps working while new resolutions avoid it.
- The one exception is an offline resolution with no other candidate: if every
  version the cached pages offer is yanked, the resolver takes the highest of
  them and prints
  `warning: using yanked version 0.3.1 of `tui` because --offline`.  It is a
  warning and not an error, because `--offline` was explicitly selected, and
  the next online resolution replaces the choice.  A warning never changes the exit
  code.
- A prerelease is a candidate only when some requirement names one, or when
  `--pre` is given (D16).
- Backtracking is depth-first from the most recent choice; a failure prints the
  chain of requirements that emptied the intersection.  One version per name,
  no optional dependencies and no features keep the space small.
- `--locked` reads the lock, checks staleness (§5) and fails instead of
  resolving.  `--offline` uses only what is on disk — the lock, the index cache
  and the tarball cache (§8.1) — and fails when one of them lacks what the
  resolution needs.

## 8. Sources on disk and in the loader

### 8.1 Caches and materialisation (D9)

- The tarball cache is content-addressed:
  `$XDG_CACHE_HOME/marr/packages/<sha256>/`, or `~/.cache/marr/packages/…`
  when the variable is unset.  The directory holds the extracted tree, and
  `<sha256>` is the digest the index pins, so a corrupt or substituted tarball
  cannot land on the tree of a good one.
- The git cache is `$XDG_CACHE_HOME/marr/git/<sha256(url)>/<commit>/`: one
  directory per repository and commit, holding the checked-out tree without
  `.git`, so it looks exactly like an extracted tarball and `fetch` copies a
  package rather than a repository.  The commit is immutable, so a moved
  branch or tag cannot land on the tree an earlier resolution copied; a moved
  tag is visible in the lock (§5), which pins the commit the tag resolved to.
  The clone happens in a temporary directory beside the target and is renamed
  into place at the end, so a failed clone leaves the cache as it was.
- The index cache is `$XDG_CACHE_HOME/marr/index/<sha256(url)>/<name>.av`: one
  file per package name, the same page the registry serves.  It is keyed by the
  registry URL, so the override of D17 cannot mix two registries in one cache.
- Online, a resolution re-fetches every page it needs with `If-None-Match`
  from the validator saved beside it; a host that still has the same page
  returns `304` and the file is left alone, and a host without a validator
  sends the whole page.  There is no TTL and no background refresh: the page a
  resolution sees is the page the registry served at that moment, which is the
  property a TTL would take away.
- `--offline` serves those pages as they are.  A cached page may therefore name
  a version that has since been yanked, or miss one that has appeared.  A
  yanked version is still not a candidate; only when every candidate is yanked
  does an offline resolution take one, and then it says so (§7).  The lock
  still wins over both.
- `fetch` copies (not symlinks, so Windows behaves) the selected packages into
  `<project>/.marran/packages/<name>/`; the lockfile, not the cache, decides
  which version that is.  A package is copied whole, including its
  `morko.av`, so the loader and the stale check see the same tree.
- A `path` dependency is not copied: the loader reads it where it lives,
  confined by D18, so a local edit is visible without a fetch.
- `.marran/` is already a build directory and is ignored by version control;
  `morko.lock` and `fetch` reproduce it.  `--offline` uses the caches only.
- The MVP never evicts: a package manager that silently deleted a vendor tree
  would break `--offline` builds after an unrelated resolution.

### 8.2 The loader

- The search order gains package roots between the project and the bundled
  directories: next to the importer, the project directory, the package roots
  in lock order, the bundled directories, the embedded stdlib.
- A module path provided by two roots is an error naming both roots, not a
  precedence rule.  With D5 this cannot happen between two external packages;
  it can happen between a project file and a package, and that must be
  reported.  In `0.3.0` the `@package` marker selects the root, so the flat
  and the package namespace no longer compete for one spelling.
- A dependency's internal imports resolve next to the importer first, so a
  package can carry its own `tui/util` and cannot accidentally import the
  project's.  Consumer imports use the prefixed path (`import tui/widgets`)
  in `0.2`; `0.3.0` uses `@tui Widgets` (§11).
- **Containment (D18).**  Every candidate for a file inside a package must
  stay under that package's root after normalisation.  An absolute path, a
  `..` that leaves the root, and, for a path dependency, a symlink that
  resolves outside are errors.  The check covers the package's own imports,
  so a package cannot read the consumer's files with `import '../../secret'`;
  `searchCandidates` today would follow that path.
- The embedded stdlib stays the last resort, so a project without a manifest
  behaves exactly as it does today.
- `docs/guide/05-modules.md` says "A path is not a package name: there is no
  search path to configure".  The first half stays true and the second becomes
  false once packages are installed.  The chapter is updated in the stage that
  adds the roots, and it will still say that the language has no configurable
  search path: the roots come from the lockfile, not from a flag.

### 8.3 Commands (D10)

Two binaries from one repository and one release: `marran` is the compiler,
`morko` is the package manager.  A package operation never hides inside the
compiler, and the compiler never reads `morko.av`, so a missing module stays
`cannot find the module` instead of "your dependencies are stale".

The executable file is called `marran-exe` in the `0.2` line because hpack
names a component `<package>-exe` by default.  That is a convention, not a
requirement: Cabal accepts a package `Marran` with an executable `marran`
(checked on a scratch package), and it installs the binary under that name.
In the `0.3.0.x` releases the command becomes `marran`, the name this section
and D10 already use for the program.  `morko` is ready for it — it looks for
`marran` first and falls back to `marran-exe` — and `marran` is already
reserved as a package name, so no package can take the command's spelling.
Decided 2026-12-14.  Decided 2026-12-22: `marran-exe` is not kept as an
accepted alias; release assets, the smoke job and the VS Code extension use
`marran` in `0.3.0.1`.

| command | does |
|---|---|
| `morko add <name>[@<range>]` | adds a registry dependency, then resolves and fetches |
| `morko add --path <dir> [<name>]` | adds a path dependency; the name comes from the path's manifest when omitted |
| `morko add --git <url> --rev <rev> <name>` | adds a git dependency, then resolves and clones it; the name is explicit because the repository is not read until the manifest names it |
| `morko remove <name>` | drops the dependency from the manifest, then resolves |
| `morko update [<name>]` | forgets the lock preference for one package or for all, then resolves |
| `morko index build` | renders `index/<name>.av` and `index.av` from `entries/`; writes nothing if any entry is unreadable |
| `morko index check [--build]` | proves a registry pull request: the entries, the generated pages, every tarball and its manifest; `--build` also resolves and compiles each package |
| `morko fetch` | downloads what the cache lacks and materialises `.marran/packages/` from the lock |
| `morko build` | resolves and fetches when the lock is missing or stale (D14), then runs the compiler |
| `morko check` | never resolves and never fetches: verifies that the lock is fresh and materialised, then runs `marran check` |
| `morko publish` | uploads the tarball and opens the index pull request (D15) |
| `morko yank <name>@<version>` | opens the index pull request that flips `yanked` |
| `morko --version` | prints `morko <version>`; needs neither a project nor a configuration |

- `--locked` and `--offline` are accepted by every `morko` command that may
  resolve or fetch, and make it fail instead (D14).
- `add` writes the manifest and then runs the same resolution as `build`, so a
  range that cannot be satisfied fails at the command that introduced it,
  naming the conflict.
- `morko check` is the command a build server runs on a checkout with a
  committed lock and a warmed cache: it proves the graph is complete without
  touching the network, then delegates to `marran check`.
- `marran build` and `marran check` compile what is already materialised.  On a
  stale lock `marran build` fails and points at `morko fetch` rather than
  resolving behind the user's back.
- `morko index` reads a registry checkout, not a project: no manifest, no
  lock and no configuration, and it runs where it was started.  `build` is
  the local check before a pull request; `check` is what CI runs, and
  the two share the readers the resolver uses, so the generator and the
  consumer cannot drift apart.  `--build` resolves a package's dependencies
  against `MORKO_REGISTRY` or the built-in registry; the user configuration is
  not read, because an index is not a project.
- `morko init` arrives with the project template in `0.2.9.5`; `marran new`
  writes a bare project in the same release and has no manifest, so the two
  commands cover different ground (`design/stdlib-0.2.9.5.md` §6–7).  The
  template carries a
  `marr.av` with `inputFile` set for the layout it creates, so a project built
  by `init` compiles without a hand-edit of the compiler's configuration: a
  template that needs one is not a template.  It also carries `tests.marr`,
  the file `marran test` already looks for, with a `main` that calls
  `run_main`, so the first test run is green instead of "program not found".
  Decided 2026-12-14.  `marr.av` stays optional everywhere else, `tests.marr`
  stays a convention of the command rather than a name the compiler invents,
  and `marran` still never writes a file it reads.  The release number moved
  from `0.2.9.2` to `0.2.9.5` on 2026-12-14: publishing the first real package
  found that the index gate could not check a library, and that release took
  the number for the fixes.  The template itself is unchanged.
- Both binaries carry one version and ship in the same release assets.  `morko`
  reads the manifest, and the user configuration that `marran` already reads
  supplies the registry (D17).
- The assets stay one gzip per binary per platform —
  `marran-exe-<target>.gz` and `morko-exe-<target>.gz` — so nothing that
  already downloads the compiler changes; `server-manifest.json` keeps the
  compiler in `assets` and lists the package manager in a `morko` section of
  the same shape (`name`, `url`, `sha256`, `size`).  The release smoke test
  fetches both, checks both checksums and requires both to print the released
  version, so a release cannot carry half of a version.  Decided 2026-12-13.

## 9. Open points

- **Q1.** **Stdlib mixing** (`0.2.9.5`): when a project depends on some `std.*`
  packages, may the others still come from the embedded copy, or is the
  switch all-or-nothing?
- **Q2.** Signing the index: later, or a signed commit policy in the MVP?

## 10. Stages

| stage | content | gate |
|---|---|---|
| M0 | the `morko` binary, `morko.av`, `morko.lock`, ranges and the resolver, path dependencies, `morko build`/`fetch`/`check`, package roots and containment (D18) in the loader | unit tests for ranges and the resolver; a project builds through `morko build` from a path dependency; suite green and the differential byte-identical |
| M1 | registry dependencies over a local `file://` index, the index and tarball caches, `sha256`, `morko add`/`update`/`remove`, `--locked`, `--offline` | a project builds from a local index; suite green and the differential byte-identical |
| M2 | the hosted index on Pages and the Codeberg mirror, `morko index`, git dependencies | a project builds from Pages, and `morko index check --build` accepts the hosted repository |
| M3 | `morko publish`, `morko yank`, the index's pull-request gate, documentation | one real package published end to end |
| M4 | traversal and archive hardening, Windows paths, `--locked` and `--offline` in CI | the release checklist of the line |

The differential and the benchmark are unaffected by construction: Mörkö
changes where sources are found, not what the language means.  Both are still
run at M1 and M4 because the loader is part of every measurement.

M3 closed on 2026-12-14, later than planned and only after `0.2.9.2`: `range`
0.1.0 was published against `v0.2.9.1`, and the index gate then failed on
every module of it, because `marran check` required `module Main` and a
package is a library.  The release lets `check` read a module and makes the
gate build with `marran build`, `morko publish` resumes a run that stopped
between the upload and the pull request, and
[`Fancryer/marran-index#1`](https://github.com/Fancryer/marran-index/pull/1)
went green on `v0.2.9.2` and merged.  `morko add range` in an empty project,
`morko build` and a run of the result are the end-to-end proof required by the
gate.

## 11. Planned surface for `0.3.x`: `@package` imports

Not part of `0.2.9.1` and not implemented: the surface is frozen until
`0.3.0`.  The form is fixed now so that D5 is not a dead end and so that no
published package has to be renamed when the syntax lands.

A package marker names the package; what follows is an ordinary import unit.
The package is not a path prefix, so a slash never appears in its name:

```marr
import @tui Widgets                        //| <root>/Widgets.marr
import @tui Widgets [draw]                 //| the same, only draw
import @tui 'widgets/buttons/' [Buttons]   //| <root>/widgets/buttons/Buttons.marr
import @tui 'widgets/buttons/' [Buttons [draw] Util]
```

- `@` before the name marks a non-local scope, exactly as in `@native
  Numbers`.  The grammar generalises the existing marker from "the word must
  be `native`" to "any package name"; `native` stays reserved (D11).
- The unit after the marker keeps its existing shape: a module name with an
  optional export list, or a directory string with a bracketed list of units.
  No new production is needed, and there is no `@tui widgets/buttons` form:
  the path is a string, not part of the name.  `@tui/widgets` is therefore a
  name with a slash, and the error says to write `@tui 'widgets/' [Widgets]`.
- `import @tui` alone introduces the package qualifier for `tui::m::d`, as
  decided in §15; it does not import every declaration of every module.
  Modules of the package are resolved on demand.
- The unit's path is relative to the package root.  A candidate that is
  absolute, or that normalises outside the root, is an error; by D18 the same
  rule applies to the package's own imports, so a package cannot reach the
  consumer's files with `import '../../secret'`.
- A qualified name is still module-based (`Buttons::draw`) unless the package
  is named (`tui::Buttons::draw`, §14/§15).  Two packages with a module of the
  same name make the bare qualified name ambiguous; naming the package
  disambiguates it, and a module alias is still a possible shorthand.
- The directory form currently concatenates the string and the unit name, so
  `'lib' [Base]` looks for `libBase.marr`; the guide therefore writes
  `'lib/'`.  `0.3.0` fixes the join in `ImportDir` and makes the trailing `/`
  optional; until then the documented spelling keeps it.
- The release that carries the form is not assigned.  It belongs to `0.3.x`,
  where the surface may change again; `0.2.9.1` only needs the flat spelling
  D5 defines for the frozen surface.

## 12. Planned surface for `0.3.x`: qualified-only imports

Superseded as a syntax proposal by §15, which makes qualified-only imports the
default with `import m` and uses `[_]` for unqualified names.  This section is
kept for its rationale, the qualified-table design and the module alias
design; `import module m` is not adopted.

Also not part of `0.2.9.1`.  An import can bring a module into the table
without putting any of its names into the unqualified scope.

```marr
import module widgets             //| nothing unqualified; widgets::draw works
import module @tui widgets        //| the same, from a package
import module @tui widgets as W   //| W::draw only
import module widgets [draw]      //| only widgets::draw
```

This is the exact dual of the existing selective import.  Today an import has
two sets of names -- the unqualified one and the qualified one -- and
`import A [f]` narrows both.  The new mode empties the first and keeps the
second:

| form | unqualified | qualified |
|---|---|---|
| `import A` | every exported name | every exported name |
| `import A [f]` | `f` | `f` |
| `import module A` | none | every exported name |
| `import module A [f]` | none | `f` |

### 12.1 Why it is needed

Two whole-module imports that export the same name are rejected at import
time, even when every use is qualified:

```
error: two imports bring `f`: a.marr (a function) and b.marr (a function)
= write `as` in one of the import lists to keep both names
```

The two qualified spellings `a::f` and `b::f` are unambiguous, but the import
never gets that far.  Packages make the case ordinary: two packages can both
export `draw` or `map`.

### 12.2 What already works

Supplying the qualified spelling is the only new part; the resolver already
accepts a qualified name everywhere it needs to:

- types (`A::Point` in an annotation), values (`a::f`), enum constructors in
  expressions (`A::Red`);
- constructors in patterns, with the qualifier after the hash: `#A::Red`;
- effects in rows (`{EA::Math}`, `under EA::Math`) and operations
  (`ea::add`, `| ea::add a b =>` in a handler);
- record fields are structural, so `p@x` works even when `Point` and `x` are
  not imported at all.

The loader already computes an unqualified table and a qualified table
separately, so the mode is a flag on the import and an empty unqualified
contribution, not a new resolution rule.

### 12.3 The grammar

- `module` is already `KWModule`; `import module` is a syntax error today, so
  the marker costs no compatibility and reserves no new word.  The reading in
  the documentation is "import as a module": the module is in the table, its
  names are not in scope.
- The name list after the unit keeps its meaning and now narrows only the
  qualified set: `import module A [f]` leaves `A::f`.
- `as` after the unit (or after the list) names the module qualifier:
  `import module A as W` gives `W::f` and no `f`.  `as` inside the brackets
  still renames an imported name, so the two roles are distinguishable by
  position.
- The alias also makes the existing diagnostic honest: it already says "name
  one with `as`", but `import a as b` does not parse today.

### 12.4 Consequences to settle with the implementation

- Diagnostics: an unqualified use of a name that is present only through a
  qualified-only import should say "`f` is imported qualified only; write
  `A::f`", not "not declared or imported".
- Whether `import module @native Numbers` is allowed for uniformity; it would
  hide every native name except the qualified spelling.
- Whether an alias replaces the other spellings (`A::f` and `a::f` stop
  working) or is added beside them.  Replacement is the predictable rule and
  is the reason to have an alias at all; this is a proposal, not a decision.
- Completion and hover in the language server follow the same two tables, so
  a qualified-only module offers `A::f` and not `f`.

## 13. Planned surface for `0.3.x`: no `#` in imports

The single-name `#` form is removed; a selective import is always a list:

```marr
import Base              //| everything Base exports
import Base [map]        //| only map
import Base [map as transform]
import Base [funct map]  //| when `map` is also a type
```

`import Base#map` is gone.  It is already an alias for `import Base [map]`:
both parse to the same `ImportModule` with the same list, and `#` accepts a
kinded item too (`Base#funct map`), so it has no expressiveness of its own.
In Mårran `#` marks constructors and the `#{...}`/`#[...]` literals, so
`Base#map` reads as a constructor of `Base` rather than as an import.

### 13.1 Migration

The old spelling becomes a syntax error, which is loud rather than silent.
The parser knows the `#` token at that position, so it should not report a bare
`E0013`: it reports "`#` is no longer accepted in an import; write
`import Base [map]`".  `import Base#map as transform` becomes
`import Base [map as transform]`.

### 13.2 Why not `::`

`a::f` already means the qualified name, everywhere.  An import decides what
enters the unqualified scope, so `import a::f` reads as "take exactly the
qualified name" -- a qualified-only import of one name, `import module a [f]`
of §12 -- which is the opposite of what `#` did.  Replacing `#` with `::`
would silently change what the migrated line imports.  If a one-name
qualified-only shorthand is ever wanted, it is a separate form; §15 makes
`import a` itself qualified-only and does not add a `::` import spelling.

### 13.3 What the change touches

- `src/Parser.hs`, `importModuleNames`: drop the `symbol TSharp *> exportDecl`
  branch; the brackets become mandatory for a list.
- the grammar in `docs/syntax.md` (`name [ '#' export | '[' { export } ']' ]`)
  and its example block, `docs/names.md` §4, `docs/guide/05-modules.md` §3.
- four negative tests in `test/ImportSpec.hs` (`#hidden`, `#nosuch`, `#one`,
  `#hidden`).  No `.marr` in the repository uses the form, so nothing else
  needs migrating.

The release is `0.3.0`: `0.2.9.x` keeps `#`, because the surface is frozen.

## 14. Idea, partly decided: a package in a qualified name

Today `::` is binary: `Module::name`, and `qualifiedName` in `src/Parser.hs`
takes at most one `::`.  A package could add a third level, so that one
reference names all three:

```marr
import @tui widgets
...
widgets::draw              //| the module alone, as today
tui::widgets::draw         //| the same, with the package named
```

The reason to consider it is the collision §12 exists for: two packages may
ship a module called `widgets`, and `widgets::draw` is then ambiguous.  A third
segment would settle that at the reference, without a binder at the import.

§15 decides that `import @p` introduces the package qualifier so that
`p::m::d` works for modules of `p` without importing each module, and that
`import @p m` gives both `m::d` and `p::m::d`.  The points below are still
open language decisions.

1. **Does `tui::widgets::draw` stand alone?**  §15 makes the name work after
   `import @tui` without naming the module.  Whether a three-segment name can
   select a package and module with no import at all is still open.
2. **How is it parsed?**  `::` is one token and `qualifiedName` reads one
   optional continuation.  A chain `a::b::c` is either right-associative (a
   qualified name may continue) or a flat three-part production of its own;
   both change the grammar and every place that splits a qualified name.
3. **What may the package segment be?**  A bare name, or the `@`-marked form
   of §11 (`@tui::widgets::draw`)?  The second keeps one spelling for "this is
   a package" and puts `@` inside a reference; the first does not.
4. **How does it meet `as`?**  §12's `import module @tui widgets as W` already
   resolves the collision with `W::draw`, and a package-level `as`
   (`import @tui as T`) would give `T::widgets::draw` without widening `::`.
5. **Imports.**  Does a qualified selector inside an import list exist
   (`import a [m::d]`)?  Today an import list holds plain names.
6. **Diagnostics.**  Every message that prints `Module::name` must decide
   whether it prints the package as well, and when.

The alternative that needs no new grammar is §12's module `as`, plus a
package-level `as` if a package needs one binder rather than one per module.
The three-segment form is recorded because it is the natural reading of "fully
qualified", and because choosing the binder alone should be a decision rather
than an omission.  §15's proposal for qualified-only imports by default and
`import @p` would make the third segment part of normal module resolution
rather than only an alternative spelling.

## 15. Decided for `0.3.x`, not implemented: qualified-only imports by default

Decided 2026-12-21 for `0.3.0` or later; not implemented in `0.2.9.9`.  The
current `import` has two effects at once: it puts a module in the qualified
table and puts all of its exports, or a selected list, in the unqualified
scope.  This decision separates them and makes the qualified spelling the
default:

```marr
import m                 //| only m::d works; no unqualified names
import @p m              //| m::d and p::m::d; no unqualified names
import m [f g as h]      //| f, g (h) also enter the unqualified scope
import m [_]             //| every export also enters the unqualified scope
import @p m [_]          //| the same, from a package
import @p                //| the package qualifier for p::m::d
```

It replaces §12's `import module m` with the ordinary spelling and removes the
need for a `module` keyword in imports.  The decisions are:

1. **Additive selective imports.**  `import m` puts every export in the
   qualified table; `import m [f g as h]` adds `f` and `g` (as `h`) to the
   unqualified scope without narrowing the qualified table.  `m::d` remains
   available for names not listed in the brackets.  The same rule applies to
   `import @p m [f]` and to each module inside the directory form.
2. **Wildcard spelling and grammar.**  The wildcard is `[_]`, never a bare
   `_`.  It is allowed only as the sole element of a module's bracket list
   (`import m [_]`), not mixed with names (`[_ f]`), not kinded (`[funct _]`),
   and not after a package or native scope alone: `import @p [_]` and
   `import @native [_]` are not forms of this decision, and modules of a
   package or native scope are named individually.  `[_]` brings every export
   of the module into the unqualified scope while the module remains
   qualified.  In the directory form it is attached to a module name:
   `import 'lib/' [Base [_] Util]`.  Whether `import @native [_]` should exist
   as a temporary shortcut was left as a separate open point.
3. **Package qualifiers.**  `import @p` introduces the package qualifier for
   `p::m::d` for the modules of package `p`, without requiring `import @p m`
   for each module.  Modules are resolved and loaded on demand rather than
   requiring the whole package to be loaded eagerly.  `import @p m` gives both
   `m::d` and `p::m::d`.  If two imported packages provide a module `m`, the
   bare `m::d` is ambiguous and `p::m::d` / `q::m::d` disambiguate it.
4. **Native imports.**  `@native` is a scope marker, not a package named
   `native`.  `import @native` puts every native module in the qualified table
   under its bare module name, so `Numbers::+`, `Output::sayn` and
   `Bytes::append` work; `import @native Numbers` puts one module in the
   qualified table; `import @native Numbers [f]` and `import @native Numbers
   [_]` add unqualified names by the same rules as source modules.  Existing
   qualified spellings such as `Output::sayn` are preserved.

The decision is attractive for three reasons:

- It gives one rule for source modules, packages and native modules instead of
  a special `import module` form.
- It makes `Bytes::append` and `bytes::append` coexist without prefixes: the
  native module and the Mårran wrapper have different qualifiers, and
  `import @native` no longer dumps every native name into the unqualified
  scope.  Native prefixes such as `bytes_`, `file_`, `net_`, `process_` and
  `time_` could then be removed; removing them is not decided here.
- It works with package-qualified names `p::m::d` in §14: `import @p` names
  the package and `import @p m` gives both the package and the module spelling.

Still open, to be settled before implementation:

1. **Aliases and re-exports.**  Qualified-only imports make a module alias
   (`import m as M`, `import @p m as M`) more important; §12 proposed it, but
   it is not in the current grammar.  Modules without an export list re-export
   source declarations they imported; whether qualified-only imports are
   re-exported and what `import M [_]` then sees must be stated.
2. **Types and effects.**  With `import maybe` qualified-only, the type
   `Maybe`, its constructors and the effect `Output` need an unqualified
   import (`import maybe [Maybe]`, `import maybe [_]`, or a qualified effect
   spelling) before ordinary signatures can use them.  Constructor behaviour
   of `[_]` follows once this is settled.
3. **Native renaming and provisional status.**  Whether native prefixes are
   removed in the same release is undecided.  If native names are renamed in
   the release, every native module becomes a `provisional` name in chapter 10
   of the `0.2.9.9` manual.
4. **Surface and migration.**  Every existing `import Base` that relies on
   unqualified names changes meaning, including `import @native`,
   `import @native Module`, the directory form and most examples.  The change
   belongs to `0.3.0` or later and needs a migration note and a clear
   diagnostic for the old uses.  It also touches the parser, resolver,
   diagnostics, formatter and language server, and the table for `p::m::d` in
   §14.
