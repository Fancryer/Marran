import unittest

from pygments import lex
from pygments.lexers import get_lexer_by_name
from pygments.token import Comment, Name, Operator, String

from marran_ebnf import MarranEbnfLexer


def tokens(source):
    return [(token, value) for token, value in lex(source, MarranEbnfLexer()) if value.strip()]


class MarranEbnfLexerTest(unittest.TestCase):
    def test_pygments_finds_the_lexer_by_alias(self):
        self.assertIsInstance(get_lexer_by_name("marr-ebnf"), MarranEbnfLexer)

    def test_reference_production(self):
        parts = tokens("line-comment ::= '//|' { any character }")
        self.assertIn((Name.Function, "line-comment"), parts)
        self.assertIn((Operator, "::="), parts)
        self.assertIn((String, "'//|'"), parts)

    def test_double_quoted_terminal(self):
        self.assertIn((String, '"\'"'), tokens('string ::= "\'" { string-char }'))

    def test_backslash_terminal_does_not_swallow_the_next_rule(self):
        parts = tokens(r"string-char ::= '\\' | any")
        self.assertIn((String, r"'\\'"), parts)
        self.assertIn((Name, "any"), parts)

    def test_pattern_layer_production(self):
        parts = tokens("environment:\n  '{' (int | float)*")
        self.assertIn((Name.Function, "environment"), parts)
        self.assertIn((Operator, ":"), parts)
        self.assertIn((String, "'{'"), parts)

    def test_line_comment(self):
        self.assertIn((Comment.Single, "// strict environment"), tokens("x // strict environment"))

    def test_no_error_tokens(self):
        from pygments.token import Error

        source = "type-variable ::= '`' name\ninfix-name ::= '`' name '`'"
        self.assertEqual([], [value for token, value in tokens(source) if token is Error])
