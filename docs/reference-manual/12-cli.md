# 12. Configuration and the command line

Status: normative for release `0.3.0`.

The executable is `marran` from `0.3.0.1` on; the `0.2` line called it
`marran-exe`.  It accepts an optional configuration, one command, and (for
`run` and `test`) the program's own arguments.

```cli
marran [--config FILE] [--input-file FILE | -i FILE]
           [--interpreter] [--vm-trace] [--color auto|always|never]
           [--warn unused.<group>] [--no-warn unused.<group>]
           COMMAND ...
marran --help | -h
marran --version | -V
```

## 12.1. Commands

| Command | Meaning |
|---|---|
| *(no command)* | run the configured program (the same as `run` with no target) |
| `run [FILE] [-- ARGS...]` | elaborate, type-check and run a program |
| `--run [FILE] [-- ARGS...]` | the long spelling of `run` |
| `test [FILE] [-- ARGS...]` | run a test program, defaulting to `tests.marr`; needs no built tree |
| `check [FILE]` | elaborate and type-check without running; the file may be a library |
| `build [FILE]` | write the `ilyn` and BAMSE artifacts of a program |
| `new NAME` | write a project: `marr.av`, `main.marr` and `.gitignore` |
| `fmt [--check] PATH...` | rewrite sources in the canonical layout, or report the files that are not |
| `doc NAME` | print the structured documentation of one declaration |
| `docs` | print the package documentation document for the checked project |
| `dump PHASE [--format FORMAT] [FILE]` | stop after one phase and print the result |
| `dump bamse [--check] [FILE|DIR]` | disassemble a BAMSE unit or tree, or validate it silently |
| `lsp` | run the language server on stdin/stdout |
| `completions SHELL` | write a completion script to standard output |
| `--help`, `-h` | print the usage and exit 0 |
| `--version`, `-V` | print the compiler version and exit |
| `bench [CRITERION_ARGS...]` | run the Criterion benchmark executable |
| `--bench [CRITERION_ARGS...]` | the long spelling of `bench` |
| `--bench-edges [CRITERION_ARGS...]` | run the edge-sweep benchmarks |

`completions` takes `bash`, `zsh`, `fish` or `pwsh` and writes one static
script to standard output; it writes no file and reads neither the project nor
the registry.  The script completes the commands, the flags, their fixed values
(the phases of `dump`, the two formats, the three colour modes) and file paths.
`--help` lists the same commands and flags, generated from the same table.

With no command at all, `marran` behaves like `run` with no target: it runs the
configured `inputFile` (or `main.marr` when none is configured).  The target is
`FILE` when given, otherwise the configured `inputFile`, and otherwise
`main.marr`.  A bare name is tried as written and then under the
bundled example directories (`app/marr`, `../app/marr`, `../../app/marr`); a
name that contains a path separator is used exactly as written.  The `.marr`
suffix is added when the target omits it.

`test` is the exception: its target is `FILE` when given, otherwise
`--input-file`, otherwise `tests.marr`.  The configured `inputFile` names the
program that `run` executes, not the test suite, so `test` does not consult it.
The test file is an ordinary program whose `main` calls `test.run_main`; there
is no discovery and no separate effect, and the per-case lines and the summary
go to standard output.  `test` does not inspect a report itself: it runs the
program exactly as `run` does, so the exit code is the program's own.
`test.run_main` calls `System.exit` with 0 when every case passed and 1 when
one failed.

`--` ends option parsing.  Arguments after it are passed to the program as
`System.args`; when any are given they replace the configured `args` for this
run.

`run` and `test` stream the program's output to standard output.  After the
program's `main` returns normally, the command prints the line `(done)` and
then writes the interfaces of §12.2; the line is CLI output, not part of the
program's output, and is absent when the run fails or when the program ends
itself with `System.exit` (as `test.run_main` does).  A failure to write the
interfaces after `(done)` is reported as `E0023` and exits 2.

`check` reads a module, not only a program: the file may be a library such as
`module List`, and the check covers that file and every module it imports.  A
file that is executed still has to be a program: `run`, `test` and `dump
interpret` require `module Main`, while `dump lex`, `parse`, `elaborate` and
`infer` read the file the way `check` does.

### 12.1.1. `new`

`new NAME` writes a project into `NAME/`: `marr.av` with `inputFile
"main.marr"` and all ten `warnings.unused` groups listed as `false`, the
quickstart program and a `.gitignore` for `.marran/`.  On success it prints
`created NAME`.  Nothing package-related is written — no `morko.av`, no lock —
and the compiler is not run.  The name is required; `.` and a path with no
final component are refused, and the directory must not exist, or must be
empty.  A `new` failure is reported on standard error and exits 2.

### 12.1.2. `dump`

| Phase | Stops after |
|---|---|
| `lex` | tokenisation |
| `parse` | parsing |
| `elaborate` | name resolution and elaboration |
| `infer` | type checking |
| `interpret` | parsing, checking and interpretation (the same as `run`, without program arguments) |
| `bamse` | reading and validating a BAMSE archive (the target is a `.bamse` unit, the `marr.bamse` index, or a project directory) |

`--format` selects `pretty` (the default) or `sexp` for the source phases; it
is accepted only after the phase name, before the target.  `bamse` has one
format: the disassembly specified in [chapter 13](13-artifacts.md) §13.3; with
`--check` it prints nothing and only reports the first problem as `E0024`.
Both writers are the ones the compiler uses internally; a dump is meant for
debugging and for tests, not as a stable machine format.

### 12.1.3. `build`

`build [FILE]` elaborates, type-checks and writes two artifact trees under
`.marran/`: `ilyn/` with the interface sidecars and `marr.ilyn`, and `bamse/`
with one `.bamse` unit per checking unit and the `marr.bamse` index.  It
writes the same files that `check` and `run` refresh, so a build is not a
separate compilation mode.  The `ilyn/` tree is written before the BAMSE tree
is planned and written.  A failure to plan or validate the BAMSE tree is
`E0024` and exits 1; a filesystem error writing it exits 2.

The code generator compiles a total, scalar subset that never performs an
effect earlier than the interpreter; everything else is interpreted.  A call
in a postponed position keeps its time through the delayed form, so an
operation or an effectful callee bound to a `val` runs when the binding is
forced.  A compiled unit carries its blocks and instruction stream, and the
entry unit whose `main` was compiled gets the executable flag and an entry
block.  `build` prints one `interpreted UNIT KIND NAME` line for each
declaration that stays with the interpreter, then a summary line
`declarations: N interpreted, M compiled`.  A normal `run` or `test` prints no
interpreted/compiled lines: what the program writes is what appears on standard
output, followed by the CLI's `(done)` line when the program returns normally
(§12.1).  `build` itself does not print `(done)`.

`dump bamse` with no target, or with a directory target, reads the tree in
`.marran/bamse/`: the default target is `.` and a directory target means
`DIR/.marran/bamse/marr.bamse`.  Without `--check` a tree or `marr.bamse`
index prints every unit's disassembly with a `== unit (file) ==` header; a
single `.bamse` unit prints its disassembly without that header.  With
`--check` a single unit validates its archive, and a tree or index validates
the index, every unit and the hashes that tie them together; both print
nothing on success.  An invalid, stale or unsupported archive is `E0024` and
exits 1.

### 12.1.4. `fmt`

`marran fmt PATH...` rewrites sources in place and says nothing when it
succeeds.  An explicit file path is formatted whatever its suffix; a directory
is walked in name order and contributes its `*.marr` files, skipping entries
whose names begin with `.` (including `.marran/`).  `fmt -` reads standard
input and writes the canonical text to standard output instead; `-` must be
the only path.  At least one path is required, and naming the same file twice
(after directory expansion) is refused.  Those usage problems exit 2.
`--check` is accepted anywhere among the paths and writes nothing: it names
every file that is not canonical, one per line, and exits 1.  `fmt - --check`
names `-` and exits 1 when the input would change, and prints nothing when it
would not.

The layout has width 90.  Every construct that fits is one line, however the
author split it; a construct that does not fit breaks where its rule says, with
the body at `base+2`, and `if`/`else`, the arms of `match` and `handle`, blocks,
lambdas and `let ... in` have a fixed shape.  Two files with the same abstract
syntax have the same canonical form.  A comment and a blank line stay where the
author put them.  A literal is copied from the source, so `0x20` stays
hexadecimal and an escape sequence keeps its spelling.  The sequence of tokens
does not change, and neither does the program.  The form is not configurable in
this release.

Every file is parsed before the first one is written, so a parse failure leaves
the tree alone and exits 3 with the diagnostic.  A file that cannot be read, or
that is not valid UTF-8, is reported the same way and also writes nothing: the
formatter works on text and does not guess at bytes.  The written file has no
trailing whitespace, ends at its last character with no final newline, and
uses LF on every platform: a file with CRLF is rewritten with LF.

The editor gets the same layout through `textDocument/formatting`; whether a
save formats is the editor's setting, not the server's.

### 12.1.5. `doc` and `docs`

`marran doc NAME` checks the project the same way `check` does and prints the
structured hover of one declaration as the Markdown the language server would
return, without running the program or writing artifacts.  `NAME` is `name`,
`M::name` for a module declaration or `pkg::M::name` for a package
declaration; an unknown or ambiguous name is reported on standard error and
exits 2.  `morko doc NAME` runs this command as a child process, so a project
declaration and a cached dependency use the same text and structure.

`marran docs` checks the project and writes the `morko-docs` documentation
document of all its declarations to standard output; `morko docs --out DIR`
captures that output into `DIR/<name>/<version>.av`.  The format is specified
in [chapter 13](13-artifacts.md) §13.4.7.

### 12.1.6. `lsp`

`marran lsp` speaks the Language Server Protocol over stdin/stdout.  It
takes no arguments and is meant to be started by an editor, not by hand; the
process reads JSON-RPC frames from stdin and must not print anything else
there.  Diagnostics and log messages reach the editor through the protocol,
and the server's own tracing goes to stderr.

The workspace folder sent in `initialize` is the project root: the server
changes to that directory, so bundled modules and `marr.av` are found the same
way as for `run` and `check`.  The root `marr.av` supplies the extra module
directories and the unused-warning settings, read as a project layer only; a
missing, unreadable or invalid file leaves the extra module directories empty
and every warning group off.  Every change rechecks the whole program after a
short delay; a newer change cancels a pending check, and a check that is
already running is not published if the document has moved on.  A
`$/cancelRequest` cancels pending work and invalidates checks in progress.

This release provides:

- diagnostics for open documents and the files they import;
- structured hover for declarations, types, effects, enums, constructors,
  effect operations, record fields, module headers, natives and built-ins:
  canonical signature, `Defined in ...`, full documentation, optional native
  `Examples`, optional `Source` link, with the exact name token as its range;
  code-only type hover for local bindings and expressions, and syntax-target
  hover on `if`/`then`/`else`, `match`, guards, patterns, `=>`, `handle`/
  `under`/`to`, handler `then`, operation and argument names and `let`/
  `using`/`in`, with the range of the highlighted construct or token
  ([`design/hover.md`](https://github.com/Fancryer/Marran/blob/0.3/design/hover.md));
  path segments answer on their own tokens, including on the left of `:=`,
  and pending rows are preserved in the rendered type;
- go to definition for names the elaborator resolved;
- completion for declarations and builtins;
- document symbols for top-level declarations, with the name token as the
  selection range;
- references to a top-level or local name, with and without the declaration;
- rename of a top-level or local name, constructor, record field or type
  variable, and prepare-rename, which refuses a built-in and an import alias
  spelling that is not the symbol's own name.  Only the name token is edited;
  in an import that renames the name with `as`, the imported spelling is
  renamed and the local alias is left alone; a module or package alias is a
  qualifier, not a declaration, and is left alone;
- code actions for `E0007`: the did-you-mean replacement the diagnostic carries
  and an `import` of a name another module in the checked program declares.
  A module reached under another directory is not suggested, because its import
  needs the directory form; a package module is offered with its `@package`
  spelling (`import @tui Widgets [name]`);
- formatting of the whole document in the canonical layout of `fmt`, which is
  what an editor's `format on save` asks for.  A document that does not parse
  is answered with null, so the editor leaves the text alone;
- semantic tokens for the checked file, full document only.  Only names are
  tokenised: declarations and references the checker resolved, module names
  and qualifiers, and built-in type and effect names; a name no declaration or
  import resolves is left out.  The kinds are the standard legend's namespace,
  type, enum, type parameter, parameter, variable, property, enum member and
  function; the modifiers are declaration, readonly for a non-function
  immutable binding, and default library for native or built-in spellings.
  The result id is the SHA-256 of the checked source text, and the server asks
  a capable client to refresh tokens after a check.

The server reads warning settings from the root `marr.av` and publishes
enabled unused-name warnings as diagnostics with severity Warning, tag
Unnecessary (`DiagnosticTag.Unnecessary`) and source `marran`.  They have no
error code and do not stop the analysis.

The server opens any module, not only `module Main`: like `check`, it reads
the file and the imports it reaches, which is what a multi-file project needs.
`run` and `test` still require a `Main` module, because that is a rule about
running a file rather than about reading it.

Hover uses the value scope, so a parameter, `val`, `let`, match pattern or
handler argument describes itself and not a built-in of the same spelling.  A
top-level name shows its declared scheme rather than the type instantiated at
that use; a binder that no expression uses takes its type from the bound
expression.  Name hover and go to definition only answer on a lexer name
token, so a word inside a comment or a string is not mistaken for a name;
syntax-target hover answers only on the tokens of its settled construct.  A
parse failure is reported at the token that caused it, not at the start of the
parse.

Names are resolved from the parsed syntax and the loader's tables.  Value
scopes are precise: a parameter, a `val`, a match pattern or a handler argument
shadows a top-level name of the same spelling, and a rename does not touch the
shadowed declaration.  Type and effect parameters are local binders too, so
they do not resolve to a top-level type of the same spelling.

The server keeps a bounded cache of at most eight whole-program analyses.  A
hit requires the document text, every imported file and the warning settings
to be unchanged, so the cache cannot serve a stale program; it avoids checking
the same text twice after a save or a reopen.  It does not make a change
cheaper: the checker rechecks the whole program.  Interfaces are not cached
and modules are not rebuilt incrementally.

## 12.2. Interfaces written by `run`, `test`, `check` and `build`

When `run` or `test` returns from the program normally, or `check` accepts a
file, the compiler writes its interfaces to `.marran/ilyn` relative to the
working directory:

- one file per compilation unit, usually one module;
- `marr.ilyn`, the project index.

A library writes the same interfaces as a program: they describe the unit, not
a run.  `build` writes the same `ilyn/` tree and then the BAMSE tree.  The
directory is generated and is not committed.  `dump` does not write
interfaces.  A write failure is reported as `E0023` and
exits 2; the file format and hashing rules are in
[chapter 13](13-artifacts.md) §13.2.

## 12.3. Options

| Option | Meaning |
|---|---|
| `--config FILE` | use `FILE` as the project configuration |
| `--input-file FILE`, `-i FILE` | set the source file when the command names no target |
| `--interpreter` | run `run` and `test` with the interpreter instead of TROLL |
| `--vm-trace` | write every TROLL instruction to standard error |
| `--color auto|always|never` | whether diagnostics on standard error carry colour |
| `--warn unused.<group>` | enable an unused-warning group; `--warn=unused.<group>` is also accepted |
| `--no-warn unused.<group>` | disable an unused-warning group; `--no-warn=unused.<group>` is also accepted |
| `--allow-foreign NAME` | add a logical foreign library to the allowlist; repeatable, one name per occurrence |
| `--help`, `-h` | print the usage and exit 0 |

The configuration, colour and warning options are global and appear before the
command.  `run` and `test` also accept `--interpreter` and `--vm-trace`
immediately after the command, before the target.  `dump PHASE` accepts
`--format` only after the phase, `dump bamse` accepts `--check` after `bamse`,
and `fmt` accepts `--check` anywhere among its paths.  `--help` or `-h`
anywhere before a `--` separator prints the usage and exits 0, even when other
arguments are present; a `--help` after `--` is a program argument.  A command
may appear only once.  An unknown option, an unknown dump phase or a missing
option argument is a usage error.  An unknown warning group is `E0022`, and a
`--warn` / `--no-warn` flag overrides the configuration files.  The `--color`
value is accepted in any case.

`--color` defaults to `auto`.  With `auto`, `CLICOLOR_FORCE` set to any value
other than `0` paints even a pipe and wins over the other variables;
otherwise `NO_COLOR` (set to anything) or `CLICOLOR=0` forces plain;
otherwise a diagnostic is painted when standard error is a terminal and
`TERM` is not `dumb`.  On Windows `auto` paints only where the console reads
escape sequences already, which is a Windows Terminal session (`WT_SESSION`)
or a `TERM` inherited from a POSIX layer, unless `CLICOLOR_FORCE` overrides
it; `--color=always` prints them anyway.  An explicit `--color=always` or
`--color=never` wins over the environment in either direction.  The language
server and a pipe are plain, so a redirected diagnostic is byte-for-byte what
earlier releases wrote.

`run` reads the tree `build` wrote under `.marran/bamse` and checks it against
the current sources; a missing, stale or invalid tree is `E0024` with a request
to run `build`, not a silent rebuild, and exits 1.  With a fresh tree it
executes TROLL when the code generator compiled the entry unit's `main`, and
falls back to the interpreter otherwise.  `test` plans its target in memory
instead and needs no built tree: the default `tests.marr` is not the tree
`build` writes for the configured input file, so it runs TROLL when compiled
and falls back to the interpreter otherwise.  `--interpreter`
deselects TROLL, needs no artifacts and runs the interpreter directly.
`--vm-trace` adds an instruction trace on standard error for a run that TROLL
performs, and reports the fallback there.  Neither flag changes standard
output, which is what keeps a differential run against the interpreter
byte-identical.

## 12.4. Configuration: `marr.av`

### 12.4.1. Schema

A configuration file is an Av document with bare entries at the top level, or
one map:

```av
; Mårran project
inputFile "src/Main.marr"
args ["--verbose", "input.dat"]
```

The colon and the comma between entries are optional.  A value is one atom,
string, integer, list or map; there is no application.  The Av profile is the
`marr.av` configuration profile of [chapter 13](13-artifacts.md) §13.1.

| Key | Type | Default | Meaning |
|---|---|---|---|
| `inputFile` | string | `main.marr` | the source file a command starts from |
| `modules` | string | `.` | the directory whose `*.marr` files are this project's modules |
| `args` | list of strings | `[]` | default arguments for a `run` or `test` program |
| `log` | map | unset | the `log.level` used by the command line |
| `warnings` | map | all off | opt-in unused-name warnings under `warnings.unused` |
| `foreign` | map | empty | project allowlist and manifest for `foreign` declarations; project layer only |
| `registry` | string | unset | the registry base used by `morko`; user configuration only |

`inputFile` and `modules` must not be empty strings.  `modules` names the
directory, relative to the file that declares it, whose `*.marr` files join
the search for a bare import; it is what lets a `tests.marr` at the root import
a module from `src/` by its flat name, and `morko` records it in the lock for a
dependency because the loader reads no package's configuration.  The built-in
default is `.`, but a project configuration that omits `modules` defaults it to
the directory containing that configuration file.  `modules` is a project key:
the user configuration may not set it, and doing so is an error.

`registry` is the registry base address read by `morko`; `MORKO_REGISTRY`
overrides it when set.  Only the user configuration may set `registry`; a
project configuration or the `MARR_CONFIG` file that sets it is an error.  Its
value must not be empty, must contain no whitespace after trimming, and must
begin with `https://` or `file://`.

`log` has one key, `level`, whose string value is stripped, lowercased and
checked against `debug`, `info`, `warn` and `error`.  When it is set, the
command line exports the normalised value as `MARR_LOG_LEVEL` before it runs
the program, so `log.default` picks it up; when it is absent, the caller's
`MARR_LOG_LEVEL` is left alone.  The command line only sets the variable for
`run` and `test`, not for `check`, `dump` or `lsp`.

Unknown keys, duplicate keys and values of the wrong type are configuration
errors (`E0022`).

`warnings` has one key, `unused`, a map from a warning group to `true` or
`false`:

```av
warnings {
  unused {
    bindings true
    parameters true
    patterns true
    declarations true
    effectOperations true
    effects true
    imports true
    typeVariables true
    constructors true
    fields true
  }
}
```

Every warning leaf defaults to false, so absent leaves are false unless a
lower layer enables them.  Layers merge per warning leaf, and the command line
overrides the files.  Unknown keys or groups and non-boolean leaves are
configuration errors (`E0022`).

`foreign` has two keys, both project-level: `allow` is a list of logical
library names, and `libs` maps a logical library name to a map with `file` and
`abi`.  The `file` is resolved relative to the directory containing the
`marr.av` that declares it, and `abi` must equal the compiler's FFI ABI version
(1 in `0.3.0`).  The user configuration may not set `foreign`; a package in
`morko.av` cannot grant permission.  `--allow-foreign=NAME` adds names to the
allowlist for one run but never supplies a `libs` entry.  Duplicate, unknown or
malformed keys are `E0022`.

```av
foreign {
  allow ["sqlite"]
  libs {
    sqlite {
      file "libsqlite3.so"
      abi 1
    }
  }
}
```

Relative paths in a configuration file are resolved against the directory of
that file, not against the working directory.  A path on the command line is
resolved against the working directory.

### 12.4.2. Search order

The project configuration is the first of:

1. `--config FILE`, when given;
2. `./marr.av`;
3. `marr.av` in the directory of the input file named by `--input-file`, or of
   `main.marr` when none is given, then in each parent directory.

The positional target is not consulted for this search.  If none exists,
there is no project layer.

The user configuration is always loaded on its own:

| Condition | Location |
|---|---|
| `XDG_CONFIG_HOME` is set and non-empty | `$XDG_CONFIG_HOME/marr/marr.av` |
| otherwise on Windows (`mingw32`), `APPDATA` is set and non-empty | `%APPDATA%\marr\marr.av` |
| otherwise | `~/.config/marr/marr.av` |

### 12.4.3. Layers

From weakest to strongest:

1. built-in defaults;
2. the user configuration;
3. the project configuration;
4. the file named by `MARR_CONFIG`;
5. the command line.

A layer only states the fields it changes.  Within `warnings.unused`, each
warning leaf merges independently: an absent leaf leaves the lower layer's
value in place, and the command line's `--warn` / `--no-warn` flags override
the files; when several command-line toggles name the same group, the later
one wins.  `MARR_CONFIG` names one extra file when it is set and non-empty; an
empty value is ignored.  Apart from the platform path variables
`XDG_CONFIG_HOME` and `APPDATA`, it is the only environment variable that
affects configuration resolution.  (`MARR_LOG_LEVEL` is exported from
`log.level` for the program; it is not a configuration input.)

### 12.4.4. Errors

A configuration problem is reported with the ordinary diagnostic renderer and
exit code `2`.  It never aborts through a Haskell exception.

## 12.5. Unused warnings

Unused-binding warnings are opt-in and off by default.  A group can be enabled
or disabled in `marr.av` under `warnings.unused` (§12.4.1) or with
`--warn unused.<group>` and `--no-warn unused.<group>`; the command line wins
over every configuration layer.  An unknown group is `E0022`.

| Group | Warns about |
|---|---|
| `bindings` | local `val`, `var` and `imm` and `let` bindings, except record-pattern bindings (`fields`) |
| `parameters` | function, lambda and handler parameters, and the `then`-binding |
| `patterns` | names bound in `match` patterns and `as` patterns |
| `declarations` | types, functions, enums, rows and effects |
| `effectOperations` | operations declared in effects and unused by the file |
| `effects` | concrete effect names in declared signature rows that the function body does not perform; row variables and `main` are skipped, and exported functions are still checked |
| `imports` | imported names and modules unused by the file |
| `typeVariables` | unused type, effect and row parameters |
| `constructors` | unused enum constructors |
| `fields` | named fields in record types and literals unused by access, update or destructuring, and record-pattern bindings in `let #{val x} = r` whose bound name is never used |

Visibility follows the module's exports: a declaration named in an explicit
export list is considered used, and so is every declaration in a library
module without an export list.  In `module Main` without an export list, only
declarations reachable from `main` are considered used.

With a group enabled, `check`, `run`, `test` and `build` print `warning: ...`
lines to standard error.  Standard output and exit codes are unchanged, and
warnings carry no error code and do not fail a command.  `dump` is untouched
and prints no warnings.  The language server reads the same settings from
`marr.av` and publishes warnings as diagnostics with severity Warning, tag
Unnecessary and source `marran`.

## 12.6. Exit codes

| Code | Meaning |
|---|---|
| `0` | success |
| `1` | the program failed at run time; a BAMSE artifact is missing, stale, invalid or cannot be built (`E0024`); `fmt --check` found a file that is not canonical |
| `2` | a usage or configuration error; a target or program was not found; `new` failed; or a filesystem error writing the interfaces (`E0023`) or the BAMSE tree |
| `3` | a lexer, parser, loader, elaboration or type error; or `fmt` cannot read, decode or parse a source |

A program that calls `System.exit` ends the process with its argument, so that
code can be any integer.  `lsp` exits with the language server's own code;
`--help`, `--version` and `completions` exit 0 when they succeed.

## 12.7. Conformance

An implementation must accept the commands, options, configuration keys,
defaults, search order, layers, warning groups, exit codes and file-discovery
rules stated in this chapter, and must reject unknown keys, options, phases,
warning groups and malformed values with the stated code.  The layout of `fmt`
and the protocol surface of `lsp` are required as stated; the exact bytes of
`dump` output are a debugging aid and are not a stable machine format.

## 12.8. Examples

Run the configured program with its configured arguments:

```marr-sh
marran run
```

Check a single file, ignoring the configured `inputFile`:

```marr-sh
marran check src/Main.marr
```

Print the typed program:

```marr-sh
marran dump infer --format pretty src/Main.marr
```

Pass arguments to the program:

```marr-sh
marran run src/Main.marr -- --verbose input.dat
```

Use a project configuration explicitly:

```marr-sh
marran --config tools/marr.av check src/Main.marr
```

Start the language server over stdio (normally done by an editor):

```marr-sh
marran lsp
```
