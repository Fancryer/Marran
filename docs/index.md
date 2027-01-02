<div class="hero" markdown>
![Mårran](assets/logo/marran-wordmark-light.svg){ .hero-wordmark .hero-wordmark--light }
![Mårran](assets/logo/marran-wordmark.svg){ .hero-wordmark .hero-wordmark--dark }
</div>

# Mårran

Mårran is a statically typed programming language with effect rows,
first-class handlers, mutable records and arrays, and a compiler that can emit
the `ilyn` interface format.  This site is the guide; the reference pages
under **Reference** describe the frozen surface and the configuration files.

<div class="grid cards" markdown>

-   **New here?** Start with [Installation](guide/01-installation.md) and work
    through the guide to the [worked program](guide/18-capstone.md).

-   **Looking for syntax?** The [grammar chapter](reference-manual/03-grammar.md)
    and [lexical chapter](reference-manual/02-lexical.md) are the complete
    surface that the compiler accepts.

-   **Working on an editor?** The
    [VS Code extension](guide/01-installation.md#5-install-the-editor-extension)
    installs the language server for you.

</div>

## Status

The site is versioned by release line; this is the `0.3.0` documentation.  It
adds `foreign` effects and types,
`opaque type`, `using` lifetimes, C scalar conversions and the `rec` and
signed-literal surface to the `0.2` line, `0.3.0.2` adds the qualified-only
import and package surface, `0.3.0.3` adds `module val` constants and
stabilizes the provisional standard-library modules, `0.3.0.4` cleans up the
native and standard-library names and stabilizes the documentation, `0.3.0.5`
adds the `morko index check` compatibility patch, `0.3.0.6` adds the
collection constructors, array comprehensions with multiple generators, finite
range literals/functions and array spread, `0.3.0.7` adds structured hover,
declaration documentation comments, `morko doc`/`morko docs` and documentation
on the registry site, `0.3.0.8` adds record patterns in `match` and qualified
names in backticked infix positions, and `0.3.0.9` is the release candidate
with versioned documentation, formatted hover signatures, interactive VS Code
alias expansion and the small standard-library refresh.  The
English normative [reference manual](reference-manual.md) specifies the
language, its file formats and its tools; known limitations and the deprecation
status are in [Known limitations and deprecations](limitations.md), and every
release is listed in [Release notes](release-notes.md).  The guide follows the
language of the release.  The release carries two programs of one version:
`marran`, the compiler, and `morko`, the package manager described in
[Packages and `morko`](morko.md).

The editor extension paints structure, keywords and literals with its TextMate
grammar and names with the language server's semantic tokens; a name the server
cannot resolve keeps the grammar's colour.

## Where the code lives

- [GitHub repository](https://github.com/Fancryer/Marran)
- [Compiler releases and server downloads](https://github.com/Fancryer/Marran/releases)
- [Roadmap](https://github.com/Fancryer/Marran/blob/0.3/ROADMAP.md)
- [Changelog](https://github.com/Fancryer/Marran/blob/0.3/CHANGELOG.md)
- [Release notes](release-notes.md)
