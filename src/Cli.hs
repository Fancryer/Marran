{-# LANGUAGE LambdaCase #-}

-- | The command line of the executable: @run@, @check@, @dump@, @bench@,
--   the legacy @--run@ and benchmark spellings, and the global configuration
--   options.  The parser is deliberately tiny; it is not a general option
--   library.
module Cli
  ( Command(..)
  , Phase(..)
  , OutputFormat(..)
  , CliOptions(..)
  , parseCliOptions
  , testTarget
  , usage
  ) where

import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)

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
  = CommandSuite
  | CommandRun (Maybe FilePath) [String]
  | CommandTest (Maybe FilePath) [String]
  | CommandCheck (Maybe FilePath)
  | CommandBuild (Maybe FilePath)
  | CommandDump Phase OutputFormat (Maybe FilePath)
  | CommandBamse (Maybe FilePath) Bool
  | CommandBench [String]
  | CommandEdges [String]
  | CommandLsp
  | CommandVersion
  deriving (Eq, Show)

data CliOptions = CliOptions
  { cliConfig    :: Maybe FilePath
  , cliInputFile :: Maybe FilePath
  , cliCommand   :: Command
  } deriving (Eq, Show)

parseCliOptions :: [String] -> Either String CliOptions
parseCliOptions = go (CliOptions Nothing Nothing CommandSuite)
  where
    go opts [] = Right opts
    go opts ("--config" : rest) = case rest of
      [] -> Left "`--config` needs a file"
      file : rest' -> go opts { cliConfig = Just file } rest'
    go opts ("--input-file" : rest) = inputFile opts rest
    go opts ("-i" : rest) = inputFile opts rest
    go opts ("run" : rest) = run opts rest
    go opts ("--run" : rest) = run opts rest
    go opts ("test" : rest) = test opts rest
    go opts ("check" : rest) = check opts rest
    go opts ("build" : rest) = build opts rest
    go opts ("dump" : rest) = dump opts rest
    go opts ("lsp" : rest) = lsp opts rest
    go opts ("--version" : rest) = versionCommand opts rest
    go opts ("-V" : rest) = versionCommand opts rest
    go opts ("bench" : rest) = setCommand opts (CommandBench rest)
    go opts ("--bench" : rest) = setCommand opts (CommandBench rest)
    go opts ("--bench-edges" : rest) = setCommand opts (CommandEdges rest)
    go _ (arg : _)
      | "-" `isPrefixOf` arg = Left ("unknown option: " ++ arg)
    go _ (arg : _) = Left ("unexpected argument: " ++ arg)

    inputFile opts rest = case rest of
      [] -> Left "`--input-file` needs a file"
      file : rest' -> go opts { cliInputFile = Just file } rest'

    run opts rest = do
      (target, rest') <- targetArg rest
      let (programArgs, rest'') = case rest' of
            "--" : xs -> (xs, [])
            _ -> ([], rest')
      noRest rest''
      setCommand opts (CommandRun target programArgs)

    test opts rest = do
      (target, rest') <- targetArg rest
      let (programArgs, rest'') = case rest' of
            "--" : xs -> (xs, [])
            _ -> ([], rest')
      noRest rest''
      setCommand opts (CommandTest target programArgs)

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
            let (check, rest'') = case rest' of
                  "--check" : more -> (True, more)
                  _ -> (False, rest')
            (target, rest''') <- targetArg rest''
            noRest rest'''
            setCommand opts (CommandBamse target check)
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

    versionCommand opts rest = do
      noRest rest
      setCommand opts CommandVersion

    targetArg (arg : rest)
      | not ("-" `isPrefixOf` arg) = Right (Just arg, rest)
    targetArg rest = Right (Nothing, rest)

    noRest [] = Right ()
    noRest (arg : _) = Left ("unexpected argument: " ++ arg)

    setCommand opts command = case cliCommand opts of
      CommandSuite -> Right opts { cliCommand = command }
      _ -> Left "only one command may be given"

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

usage :: String
usage = unlines
  [ "usage: marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  run [FILE] [-- PROGRAM_ARGS...]"
  , "       marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  --run [FILE] [-- PROGRAM_ARGS...]"
  , "       marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  test [FILE] [-- PROGRAM_ARGS...]"
  , "       marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  check [FILE]"
  , "       marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  build [FILE]"
  , "       marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  dump PHASE [--format pretty|sexp] [FILE]"
  , "       marran-exe dump bamse [--check] [FILE|DIR]"
  , "       marran-exe lsp"
  , "       marran-exe --version | -V"
  , "       marran-exe bench [CRITERION_ARGS...]"
  , "       marran-exe --bench [CRITERION_ARGS...]"
  , "       marran-exe --bench-edges [CRITERION_ARGS...]"
  , "       marran-exe                         run the bundled examples"
  , ""
  , "phases: lex, parse, elaborate, infer, interpret, bamse"
  ]
