# Mårran

Mårran is a statically typed programming language with effect rows,
first-class handlers, mutable records and arrays, and a compiler that can emit
the `ilyn` interface format.  This site is the guide; the reference pages
under **Reference** describe the frozen surface and the configuration files.

<div class="grid cards" markdown>

-   **New here?** Start with [Installation](guide/01-installation.md) and work
    through the guide to the [worked program](guide/18-capstone.md).

-   **Looking for syntax?** The [syntax reference](syntax.md) is the complete
    surface that the compiler accepts.

-   **Working on an editor?** The
    [VS Code extension](guide/01-installation.md#5-install-the-editor-extension)
    installs the language server for you.

</div>

## Status

The site documents the `0.2.9` release line.  The current release is `0.2.9.7`,
an editor-facing release: a hover describes a built-in type or effect, an
imported `Bytes` is coloured like `String`, and a standard-library declaration
opens in a file that exists.  The guide follows the language of the release.
The release carries two programs of one version: `marran-exe`, the compiler,
and `morko`, the package manager described in [Packages and `morko`](morko.md).

The editor extension paints structure, keywords and literals with its TextMate
grammar and names with the language server's semantic tokens; a name the server
cannot resolve keeps the grammar's colour.

## Where the code lives

- [GitHub repository](https://github.com/Fancryer/Marran)
- [Compiler releases and server downloads](https://github.com/Fancryer/Marran/releases)
- [Roadmap](https://github.com/Fancryer/Marran/blob/0.2/ROADMAP.md)
- [Changelog](https://github.com/Fancryer/Marran/blob/0.2/CHANGELOG.md)
