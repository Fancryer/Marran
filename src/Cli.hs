{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The command line of the executable: @run@, @check@, @dump@, @bench@,
--   the legacy @--run@ and benchmark spellings, and the global configuration
--   options.  The parser is deliberately tiny; it is not a general option
--   library.
module Cli
  ( Command(..)
  , Phase(..)
  , OutputFormat(..)
  , Engine(..)
  , CliOptions(..)
  , WarningToggle(..)
  , parseCliOptions
  , testTarget
  , usage
  , marranCompletion
  ) where

import Data.Char (toLower)
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T

import Color (ColorChoice(..), parseColorChoice)
import Completions (CompletionSpec(..), OptionValue(..), Shell, helpSections, parseShell)

data Phase
  = PhaseLex
  | PhaseParse
  | PhaseElaborate
  | PhaseInfer
  | PhaseInterpret
  deriving (Eq, Show)

data OutputFormat
  = FormatPretty
  | FormatSexp
  deriving (Eq, Show)

data Command
  = CommandUnset
  | CommandRun (Maybe FilePath) [String]
  | CommandTest (Maybe FilePath) [String]
  | CommandCheck (Maybe FilePath)
  | CommandBuild (Maybe FilePath)
  | CommandDump Phase OutputFormat (Maybe FilePath)
  | CommandBamse (Maybe FilePath) Bool
  | CommandBench [String]
  | CommandEdges [String]
  | CommandLsp
  | CommandNew FilePath
  | CommandFmt Bool [FilePath]
  | CommandDoc T.Text
  | CommandDocs
  | CommandCompletions Shell
  | CommandHelp
  | CommandVersion
  deriving (Eq, Show)

-- | Which evaluator @run@ uses.
--
--   TROLL is the default from beta; @--interpreter@ selects the interpreter,
--   which is what a differential run compares against (Q24 a).
data Engine
  = EngineTroll
  | EngineInterpreter
  deriving (Eq, Show)

-- | One command line warning override.  The group is kept as the word the
--   reader wrote; "Config" validates it and turns it into an @E0022@.
data WarningToggle
  = WarnEnable T.Text
  | WarnDisable T.Text
  deriving (Eq, Show)

data CliOptions = CliOptions
  { cliConfig    :: Maybe FilePath
  , cliInputFile :: Maybe FilePath
  , cliEngine    :: Engine
  , cliVmTrace   :: Bool
  , cliColor     :: ColorChoice
  , cliCommand   :: Command
  , cliWarnings  :: [WarningToggle]
  , cliAllowForeign :: [T.Text]
  } deriving (Eq, Show)

parseCliOptions :: [String] -> Either String CliOptions
parseCliOptions args
  | helpRequested args =
      Right (defaultOptions { cliCommand = CommandHelp })
  | otherwise =
      finish <$> go defaultOptions args
  where
    finish opts = opts { cliCommand = case cliCommand opts of
      CommandUnset -> CommandRun Nothing []
      command -> command }
    defaultOptions = CliOptions
      { cliConfig = Nothing
      , cliInputFile = Nothing
      , cliEngine = EngineTroll
      , cliVmTrace = False
      , cliColor = ColorAuto
      , cliCommand = CommandUnset
      , cliWarnings = []
      , cliAllowForeign = []
      }

    go opts [] = Right opts
    go opts ("--config" : rest) = case rest of
      [] -> Left "`--config` needs a file"
      file : rest' -> go opts { cliConfig = Just file } rest'
    go opts ("--color" : rest) = case rest of
      [] -> Left "`--color` needs a value: auto, always or never"
      value : rest' -> color opts value rest'
    go opts (arg : rest)
      | Just value <- stripPrefix "--color=" arg = color opts value rest
    go opts ("--input-file" : rest) = inputFile opts rest
    go opts ("-i" : rest) = inputFile opts rest
    go opts ("--interpreter" : rest) =
      go opts { cliEngine = EngineInterpreter } rest
    go opts ("--vm-trace" : rest) = go opts { cliVmTrace = True } rest
    go opts ("--allow-foreign" : rest) = allowForeign opts rest
    go opts (arg : rest)
      | Just value <- stripPrefix "--allow-foreign=" arg =
          allowForeignValue opts value rest
    go opts ("--warn" : rest) = warn WarnEnable opts rest
    go opts ("--no-warn" : rest) = warn WarnDisable opts rest
    go opts (arg : rest)
      | Just value <- stripPrefix "--warn=" arg = warnValue WarnEnable opts value rest
    go opts (arg : rest)
      | Just value <- stripPrefix "--no-warn=" arg = warnValue WarnDisable opts value rest
    go opts ("run" : rest) = run opts rest
    go opts ("--run" : rest) = run opts rest
    go opts ("test" : rest) = test opts rest
    go opts ("check" : rest) = check opts rest
    go opts ("build" : rest) = build opts rest
    go opts ("dump" : rest) = dump opts rest
    go opts ("lsp" : rest) = lsp opts rest
    go opts ("new" : rest) = new opts rest
    go opts ("fmt" : rest) = fmt opts rest
    go opts ("doc" : rest) = doc opts rest
    go opts ("docs" : rest) = docs opts rest
    go opts ("completions" : rest) = completions opts rest
    go opts ("--version" : rest) = versionCommand opts rest
    go opts ("-V" : rest) = versionCommand opts rest
    go opts ("bench" : rest) = setCommand opts (CommandBench rest)
    go opts ("--bench" : rest) = setCommand opts (CommandBench rest)
    go opts ("--bench-edges" : rest) = setCommand opts (CommandEdges rest)
    go _ (arg : _)
      | "-" `isPrefixOf` arg = Left ("unknown option: " ++ arg)
    go _ (arg : _) = Left ("unexpected argument: " ++ arg)

    completions opts rest = case rest of
      [name] -> case parseShell name of
        Just shell -> setCommand opts (CommandCompletions shell)
        Nothing -> Left ("unknown shell `" <> name <> "`: expected bash, zsh, fish or pwsh")
      [] -> Left "`completions` needs a shell: bash, zsh, fish or pwsh"
      _ -> Left "`completions` takes one shell"

    inputFile opts rest = case rest of
      [] -> Left "`--input-file` needs a file"
      file : rest' -> go opts { cliInputFile = Just file } rest'

    color opts value rest = case parseColorChoice value of
      Just choice -> go opts { cliColor = choice } rest
      Nothing -> Left ("unknown colour mode `" ++ value ++ "`: expected auto, always or never")

    allowForeign opts rest = case rest of
      [] -> Left "`--allow-foreign` needs a logical library name"
      value : rest'
        | null value || "-" `isPrefixOf` value ->
            Left "`--allow-foreign` needs a logical library name"
        | otherwise -> allowForeignValue opts value rest'

    allowForeignValue opts value rest
      | null value = Left "`--allow-foreign` needs a logical library name"
      | otherwise =
          go opts { cliAllowForeign = cliAllowForeign opts <> [T.pack value] } rest

    warn toggle opts rest = case rest of
      [] -> Left "`--warn` and `--no-warn` need a warning group: unused.<group>"
      value : rest' -> warnValue toggle opts value rest'

    warnValue toggle opts value rest =
      go opts { cliWarnings = cliWarnings opts <> [toggle (T.pack value)] } rest

    run opts rest = do
      let (opts', rest') = engineFlags opts rest
      (target, rest'') <- targetArg rest'
      let (programArgs, rest''') = case rest'' of
            "--" : xs -> (xs, [])
            _ -> ([], rest'')
      noRest rest'''
      setCommand opts' (CommandRun target programArgs)

    test opts rest = do
      let (opts', rest') = engineFlags opts rest
      (target, rest'') <- targetArg rest'
      let (programArgs, rest''') = case rest'' of
            "--" : xs -> (xs, [])
            _ -> ([], rest'')
      noRest rest'''
      setCommand opts' (CommandTest target programArgs)

    engineFlags opts ("--interpreter" : rest) =
      engineFlags opts { cliEngine = EngineInterpreter } rest
    engineFlags opts ("--vm-trace" : rest) =
      engineFlags opts { cliVmTrace = True } rest
    engineFlags opts rest = (opts, rest)

    check opts rest = do
      (target, rest') <- targetArg rest
      noRest rest'
      setCommand opts (CommandCheck target)

    build opts rest = do
      (target, rest') <- targetArg rest
      noRest rest'
      setCommand opts (CommandBuild target)

    dump opts rest = case rest of
      [] -> Left "`dump` needs a phase: lex, parse, elaborate, infer, interpret or bamse"
      phaseName : rest'
        | map toLower phaseName == "bamse" -> do
            let (checkFlag, rest'') = case rest' of
                  "--check" : more -> (True, more)
                  _ -> (False, rest')
            (target, rest''') <- targetArg rest''
            noRest rest'''
            setCommand opts (CommandBamse target checkFlag)
        | otherwise -> case readPhase phaseName of
            Nothing -> Left ("unknown dump phase: " ++ phaseName)
            Just phase -> do
              (format, rest'') <- formatArg FormatPretty rest'
              (target, rest''') <- targetArg rest''
              noRest rest'''
              setCommand opts (CommandDump phase format target)

    formatArg _ ("--format" : rest) = case rest of
      [] -> Left "`--format` needs `pretty` or `sexp`"
      name : rest' -> case readFormat name of
        Just format' -> Right (format', rest')
        Nothing -> Left ("unknown format: " ++ name)
    formatArg format rest = Right (format, rest)

    lsp opts rest = do
      noRest rest
      setCommand opts CommandLsp

    -- `new` writes a directory; the name is the one argument and is not an
    -- option, so a flag here is a mistake rather than a project called `--x`.
    new opts rest = case rest of
      [name]
        | not ("-" `isPrefixOf` name) -> setCommand opts (CommandNew name)
      [] -> Left "`new` needs a project name"
      _ -> Left "`new` takes one project name"

    -- `fmt` takes any number of paths, and `--check` among them.
    fmt opts rest = do
      let (checking, paths) = fmtPaths False rest
      setCommand opts (CommandFmt checking paths)

    docs opts rest = do
      noRest rest
      setCommand opts CommandDocs

    doc opts rest = case rest of
      [name]
        | not ("-" `isPrefixOf` name) -> setCommand opts (CommandDoc (T.pack name))
      [] -> Left "`doc` needs a declaration name"
      _ -> Left "`doc` takes one declaration name"

    versionCommand opts rest = do
      noRest rest
      setCommand opts CommandVersion

    targetArg (arg : rest)
      | not ("-" `isPrefixOf` arg) = Right (Just arg, rest)
    targetArg rest = Right (Nothing, rest)

    noRest [] = Right ()
    noRest (arg : _) = Left ("unexpected argument: " ++ arg)

    setCommand opts command = case cliCommand opts of
      CommandUnset -> Right opts { cliCommand = command }
      _ -> Left "only one command may be given"

-- | The paths of @fmt@, with @--check@ taken out of the list wherever it
--   stands.  Everything else is a path, including @-@ for standard input.
fmtPaths :: Bool -> [String] -> (Bool, [FilePath])
fmtPaths asked [] = (asked, [])
fmtPaths _ ("--check" : rest) = fmtPaths True rest
fmtPaths asked (x : rest) =
  let (asked', paths) = fmtPaths asked rest
  in (asked', x : paths)

-- | @--help@ or @-h@ before the @--@ separator asks for the usage.  A
--   @--help@ after it belongs to the program and must reach it unchanged.
helpRequested :: [String] -> Bool
helpRequested [] = False
helpRequested ("--" : _) = False
helpRequested (arg : rest)
  | arg == "--help" || arg == "-h" = True
  | otherwise = helpRequested rest

readPhase :: String -> Maybe Phase
readPhase name = case map toLower name of
  "lex" -> Just PhaseLex
  "parse" -> Just PhaseParse
  "elaborate" -> Just PhaseElaborate
  "infer" -> Just PhaseInfer
  "interpret" -> Just PhaseInterpret
  _ -> Nothing

readFormat :: String -> Maybe OutputFormat
readFormat name = case map toLower name of
  "pretty" -> Just FormatPretty
  "sexp" -> Just FormatSexp
  _ -> Nothing

-- | The file @test@ runs.  A positional target wins, then an explicit
--   @--input-file@, then @tests.marr@.  The configured @inputFile@ is the
--   program that @run@ executes, not the test suite, so it is not consulted.
testTarget :: CliOptions -> Maybe FilePath -> FilePath
testTarget cli target =
  fromMaybe (fromMaybe "tests.marr" (cliInputFile cli)) target


-- | The words the completion scripts offer, and the help they print beside
--   them.  It is the one table both the generator and the tests read: a
--   command, flag or value that is added to the parser and forgotten here is a
--   missing completion, and the test in "CompletionsSpec" fails.
marranCompletion :: CompletionSpec
marranCompletion = CompletionSpec {
    specPrograms = ["marran"]
  , specCommands =
      [ ("run", "run a program")
      , ("test", "run the program's tests")
      , ("check", "check a program without running it")
      , ("build", "write the ILYN and BAMSE artifacts")
      , ("dump", "print one phase of the compiler")
      , ("lsp", "serve the language server on standard input")
      , ("new", "write a bare project")
      , ("fmt", "format source files")
      , ("doc", "show documentation for a declaration")
      , ("docs", "write the package documentation document")
      , ("completions", "write a completion script")
      , ("bench", "run the benchmarks")
      ]
  , specOptions =
      [ ("--config", "use FILE as the project configuration", PathValue "FILE")
      , ("--input-file", "set the source file when the command names no target", PathValue "FILE")
      , ("-i", "set the source file", PathValue "FILE")
      , ("--interpreter", "run with the interpreter instead of TROLL", NoValue)
      , ("--vm-trace", "write every TROLL instruction to standard error", NoValue)
      , ("--color", "when to paint diagnostics", FixedValues ["auto", "always", "never"])
      , ("--warn", "enable an unused warning group", WordValue "unused.<group>")
      , ("--no-warn", "disable an unused warning group", WordValue "unused.<group>")
      , ("--allow-foreign", "allow a logical foreign library", WordValue "NAME")
      , ("--format", "how to print a dump", FixedValues ["pretty", "sexp"])
      , ("--check", "check without writing", NoValue)
      , ("--run", "run a program", NoValue)
      , ("--bench", "run the benchmarks", NoValue)
      , ("--bench-edges", "run the edge benchmarks", NoValue)
      , ("--help", "print this help", NoValue)
      , ("-h", "print this help", NoValue)
      , ("--version", "print the version", NoValue)
      , ("-V", "print the version", NoValue)
      ]
  , specContexts =
      [ ("dump", ["lex", "parse", "elaborate", "infer", "interpret", "bamse"])
      , ("completions", ["bash", "zsh", "fish", "pwsh"])
      ]
  }

usage :: String
usage = unlines $
  [ "usage: marran [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--interpreter] [--vm-trace] [--warn unused.<group>]"
  , "                  [--allow-foreign NAME]"
  , "                  run [FILE] [-- PROGRAM_ARGS...]"
  , "       marran [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--interpreter] [--vm-trace] [--warn unused.<group>]"
  , "                  [--allow-foreign NAME]"
  , "                  --run [FILE] [-- PROGRAM_ARGS...]"
  , "       marran [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--interpreter] [--vm-trace] [--warn unused.<group>]"
  , "                  [--allow-foreign NAME]"
  , "                  test [FILE] [-- PROGRAM_ARGS...]"
  , "       marran [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--warn unused.<group>] [--allow-foreign NAME]"
  , "                  check [FILE]"
  , "       marran [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--warn unused.<group>] [--allow-foreign NAME]"
  , "                  build [FILE]"
  , "       marran [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--allow-foreign NAME]"
  , "                  dump PHASE [--format pretty|sexp] [FILE]"
  , "       marran dump bamse [--check] [FILE|DIR]"
  , "       marran lsp"
  , "       marran new NAME"
  , "       marran fmt [--check] FILE... | -"
  , "       marran doc NAME"
  , "       marran docs"
  , "       marran completions bash|zsh|fish|pwsh"
  , "       marran --help | -h"
  , "       marran --version | -V"
  , "       marran bench [CRITERION_ARGS...]"
  , "       marran --bench [CRITERION_ARGS...]"
  , "       marran --bench-edges [CRITERION_ARGS...]"
  , "       marran                         run the configured program"
  , ""
  , "phases: lex, parse, elaborate, infer, interpret, bamse"
  ]
  ++ map T.unpack (helpSections marranCompletion)
