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
import Suite (runProgramWithArgs, runSuite)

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
        runConfigured cli Nothing
  CommandRun target ->
    runConfigured cli target

runConfigured :: CliOptions -> Maybe FilePath -> IO ()
runConfigured cli target = do
  resolved <- resolveConfig cli
  case resolved of
    Left err -> do
      hPutStrLn stderr (T.unpack (renderConfigError err))
      exitWith (ExitFailure 2)
    Right cfg -> do
      let name = fromMaybe (cfgInputFile cfg) target
          args = map T.unpack (cfgArgs cfg)
      runProgramWithArgs name args >>= \case
        Left err -> hPutStrLn stderr err >> exitWith (ExitFailure 1)
        Right out -> putStr out >> putStrLn "(done)"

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
