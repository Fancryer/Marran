import unittest

from pygments import lex
from pygments.lexers import get_lexer_by_name
from pygments.token import (
    Comment,
    Error,
    Generic,
    Name,
    Operator,
    Punctuation,
    String,
)

from marran_cli import MarranCliLexer, MarranShLexer


def tokens(source, lexer):
    return [
        (token, value)
        for token, value in lex(source, lexer)
        if value.strip()
    ]


class MarranCliLexerTest(unittest.TestCase):
    def test_pygments_finds_the_lexer_by_alias(self):
        self.assertIsInstance(get_lexer_by_name("cli"), MarranCliLexer)
        self.assertIsInstance(get_lexer_by_name("marr-cli"), MarranCliLexer)

    def test_usage_synopsis(self):
        source = (
            "morko check|fetch|build [name]\n"
            "      [--locked] [--manifest FILE]\n"
            "morko add <name>[@<range>]\n"
            "morko index build|check [--build]\n"
            "morko --version | -V\n"
            "morko list [--color auto|always|never]\n"
        )
        parts = tokens(source, MarranCliLexer())
        self.assertIn((Name.Function, "morko"), parts)
        self.assertIn((Name.Function, "check"), parts)
        self.assertIn((Operator, "|"), parts)
        self.assertIn((Name.Function, "fetch"), parts)
        self.assertIn((Name.Variable, "name"), parts)
        self.assertIn((Name.Attribute, "--locked"), parts)
        self.assertIn((Name.Variable, "FILE"), parts)
        self.assertIn((Name.Variable, "<name>"), parts)
        self.assertIn((Name.Variable, "<range>"), parts)
        self.assertIn((Punctuation, "@"), parts)
        self.assertIn((Name.Function, "index"), parts)
        self.assertIn((Name.Function, "build"), parts)
        self.assertIn((Name.Function, "check"), parts)
        self.assertIn((Name.Attribute, "--version"), parts)
        self.assertIn((Name.Attribute, "-V"), parts)
        self.assertIn((Name, "auto"), parts)
        self.assertIn((Name, "always"), parts)

    def test_synopsis_continuation_is_not_a_command(self):
        source = (
            "marran-exe [--config FILE] [--input-file FILE | -i FILE]\n"
            "           [--warn unused.<group>] COMMAND ...\n"
        )
        parts = tokens(source, MarranCliLexer())
        self.assertIn((Name.Function, "marran-exe"), parts)
        self.assertIn((Name.Variable, "COMMAND"), parts)
        self.assertIn((Punctuation, "..."), parts)
        self.assertIn((Name.Attribute, "--input-file"), parts)
        self.assertIn((Name.Variable, "<group>"), parts)

    def test_no_error_tokens(self):
        source = (
            "marran-exe [--config FILE] [--input-file FILE | -i FILE]\n"
            "           [--warn unused.<group>] COMMAND ...\n"
            "morko publish [--dry-run] [--token TOKEN] [--index GIT-URL]\n"
        )
        self.assertEqual(
            [],
            [value for token, value in tokens(source, MarranCliLexer()) if token is Error],
        )


class MarranShLexerTest(unittest.TestCase):
    def test_pygments_finds_the_lexer_by_alias(self):
        self.assertIsInstance(get_lexer_by_name("marr-sh"), MarranShLexer)
        self.assertIsInstance(get_lexer_by_name("marran-sh"), MarranShLexer)

    def test_command_subcommand_and_flags(self):
        parts = tokens(
            "marran-exe dump infer --format pretty src/Main.marr",
            MarranShLexer(),
        )
        self.assertIn((Name.Function, "marran-exe"), parts)
        self.assertIn((Name.Function, "dump"), parts)
        self.assertIn((Name.Attribute, "--format"), parts)
        self.assertIn((Name, "pretty"), parts)
        self.assertIn((Name, "src/Main.marr"), parts)

    def test_shell_example_with_pipe_and_comment(self):
        source = "printf '21\\n' | marran-exe run read_int.marr  # read one integer\n"
        parts = tokens(source, MarranShLexer())
        self.assertIn((Name.Function, "printf"), parts)
        self.assertIn((String.Single, "'21\\n'"), parts)
        self.assertIn((Operator, "|"), parts)
        self.assertIn((Name.Function, "marran-exe"), parts)
        self.assertIn((Comment.Single, "# read one integer"), parts)

    def test_variable_assignment_and_command_substitution(self):
        source = "sha=$(jq -r '.assets[\"linux-x64\"].sha256' server-manifest.json)\n"
        parts = tokens(source, MarranShLexer())
        self.assertIn((Name.Variable, "sha"), parts)
        self.assertIn((Operator, "="), parts)
        self.assertIn((Operator, "$("), parts)
        self.assertIn((Name.Function, "jq"), parts)
        self.assertIn((Name.Attribute, "-r"), parts)
        self.assertIn((String.Single, "'.assets[\"linux-x64\"].sha256'"), parts)

    def test_prompt(self):
        parts = tokens("$ marran-exe run hello.marr\n", MarranShLexer())
        self.assertIn((Generic.Prompt, "$ "), parts)
        self.assertIn((Name.Function, "marran-exe"), parts)
        self.assertIn((Name.Function, "run"), parts)

    def test_no_error_tokens(self):
        source = (
            "curl -fLO https://example.test/x.gz\n"
            "echo \"$sha  file\" | sha256sum -c -\n"
        )
        self.assertEqual(
            [],
            [value for token, value in tokens(source, MarranShLexer()) if token is Error],
        )


if __name__ == "__main__":
    unittest.main()
