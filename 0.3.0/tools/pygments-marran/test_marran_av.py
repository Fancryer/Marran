import unittest

from pygments import lex
from pygments.lexers import get_lexer_by_name
from pygments.token import (
    Comment,
    Error,
    Keyword,
    Name,
    Number,
    Punctuation,
    String,
)

from marran_av import MarranAvLexer


def tokens(source):
    return [(token, value) for token, value in lex(source, MarranAvLexer()) if value.strip()]


class MarranAvLexerTest(unittest.TestCase):
    def test_pygments_finds_the_lexer_by_alias(self):
        self.assertIsInstance(get_lexer_by_name("av"), MarranAvLexer)
        self.assertIsInstance(get_lexer_by_name("ilyn"), MarranAvLexer)

    def test_configuration_profile(self):
        source = '; Mårran project\ninputFile "src/Main.marr"\nargs ["--verbose"]\n'
        parts = tokens(source)
        self.assertIn((Comment.Single, "; Mårran project"), parts)
        self.assertIn((Name.Label, "inputFile"), parts)
        self.assertIn((String.Double, '"src/Main.marr"'), parts)
        self.assertIn((Name.Label, "args"), parts)
        self.assertIn((Punctuation, "["), parts)
        self.assertIn((String.Double, '"--verbose"'), parts)
        self.assertIn((Punctuation, "]"), parts)

    def test_interface_profile(self):
        source = '{\n  format: "ilyn"\n  formatVersion: 2\n  yanked: false\n}\n'
        parts = tokens(source)
        self.assertIn((Punctuation, "{"), parts)
        self.assertIn((Name.Label, "format"), parts)
        self.assertIn((Punctuation, ":"), parts)
        self.assertIn((String.Double, '"ilyn"'), parts)
        self.assertIn((Number.Integer, "2"), parts)
        self.assertIn((Keyword.Constant, "false"), parts)
        self.assertIn((Punctuation, "}"), parts)

    def test_nested_map_and_list(self):
        source = 'deps { registry { map "^1.2" } git [ { name "shared" } ] }'
        parts = tokens(source)
        self.assertIn((Name.Label, "deps"), parts)
        self.assertIn((Name.Label, "registry"), parts)
        self.assertIn((Name.Label, "map"), parts)
        self.assertIn((Name.Label, "name"), parts)
        self.assertIn((String.Double, '"shared"'), parts)

    def test_negative_integer_and_escaped_string(self):
        parts = tokens('offset -4\nnote "a \\"quoted\\" line\\n"')
        self.assertIn((Number.Integer, "-4"), parts)
        self.assertIn((String.Double, '"a \\"quoted\\" line\\n"'), parts)

    def test_no_error_tokens_in_document(self):
        source = '{\n  "key": ["a", 1, true]\n  other: { nested "x" }\n}\n'
        self.assertEqual([], [value for token, value in tokens(source) if token is Error])

    def test_colon_is_punctuation_not_key_text(self):
        parts = tokens('{ key: "value" }')
        self.assertIn((Punctuation, ":"), parts)


if __name__ == "__main__":
    unittest.main()
