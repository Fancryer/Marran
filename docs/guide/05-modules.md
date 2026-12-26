# Programs, modules and imports

Every file starts with a module header.  A program is the module `Main`; every
other module is a library that `Main` imports, directly or through another
module.  This chapter splits one program into two files.

## 1. A module and its program

The module lives in `greeting.marr`:

```marr
--8<-- "app/marr/guide/05-modules/greeting.marr"
```

The header has three parts:

| Part | Meaning |
|---|---|
| `module Greeting` | the module's name.  It is what qualified references use, and it does not have to match the file name. |
| `[greet]` | the export list: only `greet` is visible to importers.  Everything else in the file is private. |
| `import @native Strings [++]` | the module's own imports.  They are not re-exported. |

The export list is whitespace-separated.  A name can carry its namespace, as
in `[funct greet type Point]`, and a missing namespace means "the name in
whichever namespace it lives".  A module without brackets exports its own
declarations only; imported names are not passed on unless an explicit export
list names them.  To re-export a declaration from a module imported qualified,
use a qualified group such as `Greeting [greet]` (or `@tui Widgets [draw]` for
a package module); its entries take the same kinds and `as` aliases as an
import list and do not enter this module's unqualified scope.

The program lives in `main.marr`:

```marr
--8<-- "app/marr/guide/05-modules/main.marr"
```

`import greeting [greet]` names the file without the `.marr` suffix and adds
`greet` to the unqualified scope.  Without the bracketed list,
`import greeting` would be qualified-only: `Greeting::greet 'Ada'` (or
`greeting::greet 'Ada'`) would work, while the bare `greet` would not.  The
module alias `import greeting as G` replaces both qualifier spellings with `G`.

Run the program:

```marr-sh
marran run main.marr
```

```text
Greetings, Ada
(done)
```

Only `Main` is run.  `greeting.marr` is a helper: it has no `main`, and that is
fine.  The language server is less strict and will check any module you open,
which is what a multi-file project needs.

## 2. How an import finds its file

`import greeting` looks for `greeting.marr` next to the importing file, then
in the bundled example directories.  A module under another directory is
imported in the directory form:

```marr
import 'lib/' [Base Util]
import 'lib' [Base Util]
```

That imports `lib/Base.marr` and `lib/Util.marr` relative to the importing
file; the trailing slash is optional.  A path is not a package name: the
language has no search path to configure, so the file name is part of the
interface between modules.  A dependency's files are found by a rule of their
own, and section 5 is about that.

The header name and the file name are separate.  A file `foo.marr` may open
with `module Bar`; `import foo` loads it, and both `Bar::f` and `foo::f` name
its exports.  Keeping the two names equal avoids confusing the next reader.

Imports belong to the header: they come after `module` and before the first
declaration.  An import that appears later is a syntax error.

## 3. Importing less

An import is qualified-only by default.  The bracketed forms add unqualified
names, and `as` after the module renames its qualifier:

```marr
import Base              //| qualified only: Base::map
import Base [map]        //| map and Base::map
import Base [map filter as keep]
import Base [_]          //| every export unqualified
import Base as B [map]   //| B::map and map
```

The bracket list takes the same export items as a module header, so
`filter as keep` is available under the new name.  A rename is local to the
importing module.  The list is additive: `import Base [map]` still lets
`Base::filter` resolve, because the qualified table holds every export of the
module.  `[_]` must be the only element of its list and cannot take a kind;
the old `#` selector (`import Base#map`) is no longer accepted.

Two imports that bring the same unqualified name in the same namespace are an
error; `as` in one of the lists resolves the clash.

## 4. The native scope

`@native` is a scope marker, not a package named `native`.  An import is
qualified-only there too:

```marr
import @native               //| every native module, qualified only
import @native Numbers       //| Numbers::+ and Numbers::pred
import @native Output [sayn] //| sayn and Output::sayn
import @native Numbers [_]   //| every Numbers export unqualified
```

That is how a program gets `sayn` and `Output` (module `Output`), `args`
(`System`), `read_int` (`Input`), the arithmetic helpers and the collections.
Native names resolve like declared names: `Output::sayn` is the qualified
spelling, and a local `val` can shadow one.  `import @native [_]` has no
shortcut: the wildcard applies to a named module.  Native operation names have
no module prefix: `Bytes::empty`, `File::exists`, `Time::ms`, `Net::connect`
and `Process::run` are the qualified spellings.  Chapter 16 lists the modules.

## 5. Packages

A file next to the program is one way to share code.  The other is a
**package**: a directory with its own `morko.av`, published under a name and
installed by the package manager.  A project declares what it needs in its own
`morko.av`:

```av
name "app"
version "0.1.0"
marr ">=0.2.9.5 <=0.3.0.3"

deps {
  registry { tui "^0.1.0" }
}
```

and `morko build` resolves the declaration, writes `morko.lock`, copies the
package into `.marran/packages/` and then runs the compiler.  The `@` marker
names the package explicitly; the unit after it is a module or directory
relative to the package's module root:

```marr
import @tui Widgets [draw]                  //| draw and Widgets::draw
import @tui 'widgets/buttons/' [Buttons]    //| Buttons::draw
import @tui as T Widgets as W               //| W::draw and T::W::draw
```

`import @tui` alone introduces the package qualifier for `tui::Widgets::draw`
and loads package modules on demand, when a qualified name needs them.
`import @tui Widgets` gives both `Widgets::draw` and `tui::Widgets::draw`; if
two imported packages provide a module of the same name, the bare qualifier is
ambiguous and the package-qualified spelling disambiguates it.  The package
name never contains a slash: `@tui/widgets` is a path written in the wrong
place, and the compiler tells you to write `import @tui 'widgets/' [Widgets]`.
The 0.2 package path prefix (`import tui/Widgets`) is no longer accepted; the
compiler names the `@package` spelling instead.  A package's own imports must
stay inside its root, and `import @tui` alone reads only the modules a
qualified name actually needs.

Where those trees are comes from `morko.lock` and from nothing else.  The
chapter's rule stands: there is no search path to configure, no flag and no
environment variable that adds a directory of modules.  A dependency is
declared in the manifest, installed by `morko`, and recorded in the lock that
travels with the project — which is the whole difference between a package and
a directory a compiler was told about.

The compiler itself never reads `morko.av`.  It compiles the modules that are
materialised, and a module that is not there is `cannot find the module`, not
"your dependencies are stale".  `morko check` verifies the graph and then runs
`marran check`; `morko build` is the command that installs and builds.  The
reference chapter [Packages and `morko`](../morko.md) describes the manifest,
the lock, the commands and the caches.

## 6. Next

The next chapter, *Values, literals and types*, describes what those names and
literals denote.
