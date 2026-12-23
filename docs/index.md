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

The site documents the `0.2.9` release line.  The current release is `0.2.9.9`,
the release candidate that closes the `0.2` line.  It completes the English
normative [reference manual](reference-manual.md), records the known
limitations and deprecation status in
[Known limitations and deprecations](limitations.md), and brings TROLL and the
interpreter into parity across the differential suite.  The guide follows the
language of the release.  The release carries two programs of one version:
`marran-exe`, the compiler, and `morko`, the package manager described in
[Packages and `morko`](morko.md).

The editor extension paints structure, keywords and literals with its TextMate
grammar and names with the language server's semantic tokens; a name the server
cannot resolve keeps the grammar's colour.

## Where the code lives

- [GitHub repository](https://github.com/Fancryer/Marran)
- [Compiler releases and server downloads](https://github.com/Fancryer/Marran/releases)
- [Roadmap](https://github.com/Fancryer/Marran/blob/0.3/ROADMAP.md)
- [Changelog](https://github.com/Fancryer/Marran/blob/0.3/CHANGELOG.md)
