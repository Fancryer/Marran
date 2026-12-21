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
| `import @native` | the module's own imports.  They are not re-exported. |

The export list is whitespace-separated.  A name can carry its namespace, as
in `[funct greet type Point]`, and a missing namespace means "the name in
whichever namespace it lives".  A module without brackets exports everything.

The program lives in `main.marr`:

```marr
--8<-- "app/marr/guide/05-modules/main.marr"
```

`import greeting` names the file, without the `.marr` suffix.  The imported
names can be used unqualified (`greet 'Ada'`) or qualified
(`Greeting::greet 'Ada'`).  Qualifying with the file name (`greeting::greet`)
resolves as well, because the loader registers both names; the header name is
the one a reader should use.

Run the program:

```marr-sh
marran-exe run main.marr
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
```

That imports `lib/Base.marr` and `lib/Util.marr` relative to the importing
file.  A path is not a package name: the language has no search path to
configure, so the file name is part of the interface between modules.  A
dependency's files are found by a rule of their own, and section 5 is about
that.

The header name and the file name are separate.  A file `foo.marr` may open
with `module Bar`; `import foo` loads it, and both `Bar::f` and `foo::f` name
its exports.  Keeping the two names equal avoids confusing the next reader.

Imports belong to the header: they come after `module` and before the first
declaration.  An import that appears later is a syntax error.

## 3. Importing less

An import can take one name, or a list with renames:

```marr
import Base              //| everything Base exports
import Base#map          //| only map
import Base [map filter as keep]
```

`import Base#map` brings `map` into scope unqualified.  The bracketed form
takes the same export items as a module header, so `filter as keep` is
available under the new name.  A rename is local to the importing module.

A selective import limits the module for both spellings: after
`import Base#map`, an unqualified `filter` is out of scope and `Base::filter`
is refused with a message that names the import list.  The whole-module form
is what brings everything.

## 4. The native scope

`import @native` imports the whole native library.  It can also name one
native module:

```marr
import @native Numbers
```

That is how a program gets `sayn` and `Output` (module `Output`), `args`
(`System`), `read_int` (`Input`), the arithmetic helpers and the collections.
Native names resolve like declared names: `Output::sayn` is the qualified
spelling, and a local `val` can shadow one.  Chapter 16 lists the modules.

## 5. Packages

A file next to the program is one way to share code.  The other is a
**package**: a directory with its own `morko.av`, published under a name and
installed by the package manager.  A project declares what it needs in its own
`morko.av`:

```av
name "app"
version "0.1.0"
marr "^0.2.9"

deps {
  registry { tui "^0.1.0" }
}
```

and `morko build` resolves the declaration, writes `morko.lock`, copies the
package into `.marran/packages/` and then runs the compiler.  In `0.2` a
package's modules are reached under the package's own name, because that is
where its tree lives:

```marr
import tui/widgets [draw]
```

`tui/widgets` means `widgets.marr` inside the tree of `tui`.  The prefix is
part of the path, not a separate namespace: the module's own header may still
be `module Widgets`, and `draw` is imported by name exactly as it is from a
local file.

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
