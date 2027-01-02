"""A Pygments lexer for the Mårran language.

The lexer follows ``docs/reference-manual/02-lexical.md`` and ``03-grammar.md``; it is presentation only and does not
replace the parser.  Token classes are the standard Pygments ones, so the
Material theme colours them without a custom stylesheet.
"""

import re

from pygments.lexer import RegexLexer, bygroups, words
from pygments.token import (
    Comment,
    Keyword,
    Name,
    Number,
    Operator,
    Punctuation,
    String,
    Text,
    Whitespace,
)

__all__ = ["MarranLexer"]

_DECLARATIONS = (
    "as effect enum foreign funct imm import module opaque row type val var with"
)
_CONTROL = "else end forall handle if in let match rec resume then to under using"
_RESERVED = "demands ensures pattern unwinds"
_CONSTANTS = "false true"


class MarranLexer(RegexLexer):
    """Lexer for Mårran source files."""

    name = "Mårran"
    aliases = ["marr", "marran"]
    filenames = ["*.marr"]
    mimetypes = ["text/x-marran"]

    flags = re.MULTILINE

    tokens = {
        "root": [
            (r"\s+", Whitespace),
            # A line comment is `//|`; a plain `//` is not a comment.
            (r"//\|[^\n]*", Comment.Single),
            (r"/\|", Comment.Multiline, "block-comment"),
            # Strings are single-quoted and may contain any character.
            (r"'(?:\\[\s\S]|[^'\\])*'", String),
            (r"'(?:\\[\s\S]|[^'\\])*", String),
            # Hexadecimal floats and integers come before decimal numbers.
            (
                r"0[xX][0-9a-fA-F_]+(?:\.[0-9a-fA-F_]*)?[pP][+-]?\d[\d_]*",
                Number.Float,
            ),
            (r"0[xX][0-9a-fA-F_]+", Number.Hex),
            (
                r"\d[\d_]*(?:\.[\d_]+(?:[eE][+-]?\d[\d_]*)?|[eE][+-]?\d[\d_]*)",
                Number.Float,
            ),
            (r"\d[\d_]*", Number.Integer),
            # A leading minus attached to digits is part of the literal;
            # `- 1` remains the operator `-`.
            (
                r"-0[xX][0-9a-fA-F_]+(?:\.[0-9a-fA-F_]*)?[pP][+-]?\d[\d_]*",
                Number.Float,
            ),
            (r"-0[xX][0-9a-fA-F_]+", Number.Hex),
            (
                r"-\d[\d_]*(?:\.[\d_]+(?:[eE][+-]?\d[\d_]*)?|[eE][+-]?\d[\d_]*)",
                Number.Float,
            ),
            (r"-\d[\d_]*", Number.Integer),
            # Boolean literals and their Unicode aliases.
            (words(_CONSTANTS.split(), suffix=r"\b"), Keyword.Constant),
            (r"[⊤⊥]", Keyword.Constant),
            (r"∀", Keyword),
            (r"∈", Keyword),
            (words(_DECLARATIONS.split(), suffix=r"\b"), Keyword.Declaration),
            (words(_CONTROL.split(), suffix=r"\b"), Keyword),
            (words(_RESERVED.split(), suffix=r"\b"), Keyword.Reserved),
            # `@native` is a marker; `@field` is an access or an assignment path.
            (r"@native\b", Name.Decorator),
            (r"@[a-z_][A-Za-z0-9_]*", Name.Attribute),
            # Backticked infix names first; a lone backtick starts a type,
            # effect or row variable.
            (r"`[^\s`]+`", Name.Function),
            (r"`[A-Za-z_][A-Za-z0-9_]*", Name.Variable),
            # The module or package part of a qualified name.
            (r"([A-Za-z_][A-Za-z0-9_]*)(::)", bygroups(Name.Namespace, Operator)),
            # A constructor pattern, `#Some`.
            (r"(#)([A-Z][A-Za-z0-9_]*)", bygroups(Punctuation, Name.Class)),
            (r"#\{|#\[", Punctuation),
            (r"[A-Z][A-Za-z0-9_]*", Name.Class),
            (r"[a-z_][A-Za-z0-9_]*", Name),
            (r"\$\{", Operator),
            (r"[-+*/%|&^~<>=.!?]+", Operator),
            (r"::|:=|:", Operator),
            (r"\$", Operator),
            (r"[()\[\]{},;#@]", Punctuation),
            (r".", Text),
        ],
        "block-comment": [
            (r"\|\\", Comment.Multiline, "#pop"),
            (r"[^|]+", Comment.Multiline),
            (r"\|", Comment.Multiline),
        ],
    }
