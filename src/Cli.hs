{-# LANGUAGE LambdaCase #-}

-- | The command line of the executable.  The parser is deliberately tiny: the
--   full @run@/@check@/@dump@/@bench@ set arrives in 0.2.4.1, while this slice
--   needs @--config@, @--input-file@ and the existing @--run@ and benchmark
--   commands.
module Cli
  ( Command(..)
  , CliOptions(..)
  , parseCliOptions
  , usage
  ) where

import Data.List (isPrefixOf)

data Command
  = CommandSuite
  | CommandBench [String]
  | CommandEdges [String]
  | CommandRun (Maybe FilePath)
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
    go opts ("--run" : rest) =
      case rest of
        target : rest'
          | not ("-" `isPrefixOf` target) ->
              if null rest'
                then setCommand opts (CommandRun (Just target))
                else Left ("unexpected argument after `--run`: " ++ unwords rest')
        _ -> go opts { cliCommand = CommandRun Nothing } rest
    go opts ("--bench" : rest) = setCommand opts (CommandBench rest)
    go opts ("--bench-edges" : rest) = setCommand opts (CommandEdges rest)
    go _ (arg : _)
      | "-" `isPrefixOf` arg = Left ("unknown option: " ++ arg)
    go _ (arg : _) = Left ("unexpected argument: " ++ arg)

    inputFile opts rest = case rest of
      [] -> Left "`--input-file` needs a file"
      file : rest' -> go opts { cliInputFile = Just file } rest'

    setCommand opts command = case cliCommand opts of
      CommandSuite -> Right opts { cliCommand = command }
      _ -> Left "only one command may be given"

usage :: String
usage = unlines
  [ "usage: marran-exe                         run the bundled example programs"
  , "       marran-exe --bench [--csv FILE]      the benchmark graphs"
  , "       marran-exe --bench-edges [--csv FILE] the wider edge sweep"
  , "       marran-exe [--config FILE] [--input-file FILE | -i FILE]"
  , "                  [--run [name|path]]       run a program: a name from"
  , "                                            app/marr, or any .marr file"
  ]
