{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import System.Environment (getArgs, withArgs)
import System.Exit (ExitCode(ExitFailure), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)

import Benchmark (runBenchmarks, runEdgeSweepBenchmarks)
import Cli
import Config
import Suite (Failure(..), checkProgram, dumpProgram, runProgramDetailed, runSuite)

main :: IO ()
main = getArgs >>= \case
  args -> case parseCliOptions args of
    Left err -> usageError err
    Right cli -> dispatch cli

dispatch :: CliOptions -> IO ()
dispatch cli = case cliCommand cli of
  CommandBench rest ->
    withArgs (criterionArgs rest) runBenchmarks
  CommandEdges rest ->
    withArgs (criterionArgs rest) runEdgeSweepBenchmarks
  CommandSuite
    | cliConfig cli == Nothing && cliInputFile cli == Nothing ->
        runSuite >>= unlessOk
    | otherwise ->
        runCommand cli Nothing []
  CommandRun target args ->
    runCommand cli target args
  CommandCheck target ->
    checkCommand cli target
  CommandDump phase format target ->
    dumpCommand cli phase format target

runCommand :: CliOptions -> Maybe FilePath -> [String] -> IO ()
runCommand cli target args = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
      programArgs = if null args then map T.unpack (cfgArgs cfg) else args
  runProgramDetailed name "" programArgs >>= \case
    Left failure -> failFailure failure
    Right out -> putStr out >> putStrLn "(done)"

checkCommand :: CliOptions -> Maybe FilePath -> IO ()
checkCommand cli target = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  checkProgram name >>= \case
    Left failure -> failFailure failure
    Right () -> pure ()

dumpCommand :: CliOptions -> Phase -> OutputFormat -> Maybe FilePath -> IO ()
dumpCommand cli phase format target = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  dumpProgram phase format name >>= \case
    Left failure -> failFailure failure
    Right out -> putStr out

withConfig :: CliOptions -> (Config -> IO ()) -> IO ()
withConfig cli action = resolveConfig cli >>= \case
  Left err -> do
    hPutStrLn stderr (T.unpack (renderConfigError err))
    exitWith (ExitFailure 2)
  Right cfg -> action cfg

failFailure :: Failure -> IO ()
failFailure failure = do
  hPutStrLn stderr (failureText failure)
  exitWith (ExitFailure (failureCode failure))

unlessOk :: Bool -> IO ()
unlessOk ok = unless ok exitFailure

usageError :: String -> IO ()
usageError message = do
  hPutStrLn stderr message
  hPutStrLn stderr usage
  exitWith (ExitFailure 2)

-- | Criterion accepts @--csv@ only as its first argument.
criterionArgs :: [String] -> [String]
criterionArgs args = case break (== "--csv") args of
  (before, "--csv" : file : after) -> "--csv" : file : before <> after
  _                                -> args
