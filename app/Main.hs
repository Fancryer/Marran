{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Version (showVersion)
import System.Environment (getArgs, withArgs)
import System.Exit (ExitCode(ExitFailure, ExitSuccess), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)

import Benchmark (runBenchmarks, runEdgeSweepBenchmarks)
import Cli
import Config
import qualified Ilyn
import Lsp.Server (runLanguageServer)
import Paths_Marran (version)
import Suite (Failure(..), checkProgram, dumpProgram, prepareInterfaces,
              programPath, runProgramDetailed, runSuite)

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
  CommandLsp ->
    runLanguageServer >>= \code ->
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
  CommandVersion ->
    putStrLn ("marran-exe " ++ showVersion version)

runCommand :: CliOptions -> Maybe FilePath -> [String] -> IO ()
runCommand cli target args = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
      programArgs = if null args then map T.unpack (cfgArgs cfg) else args
  runProgramDetailed name "" programArgs >>= \case
    Left failure -> failFailure failure
    Right out -> do
      putStr out >> putStrLn "(done)"
      writeIlyn name

checkCommand :: CliOptions -> Maybe FilePath -> IO ()
checkCommand cli target = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  checkProgram name >>= \case
    Left failure -> failFailure failure
    Right () -> writeIlyn name

-- | Write the @ilyn@ interfaces of a program that the front end accepted.
--   The command has already loaded it once; reloading keeps the emission out
--   of the interpreter's hot path and out of the test suite's synthetic
--   programs.
writeIlyn :: FilePath -> IO ()
writeIlyn name = programPath name >>= \case
  Nothing -> pure ()
  Just path -> do
    src <- TIO.readFile path
    prepareInterfaces path src >>= \case
      Left failure -> failFailure failure
      Right program -> do
        result <- try (Ilyn.emitProgram options program) :: IO (Either IOException ())
        case result of
          Left err -> failFailure (Failure 2 (T.unpack (renderIlynFailure err)))
          Right () -> pure ()
  where
    options = Ilyn.EmitOptions
      { Ilyn.emitCompilerVersion = Ilyn.defaultCompilerVersion
      , Ilyn.emitRoot = "."
      , Ilyn.emitBundle = False
      }
    renderIlynFailure err =
      "error[E0023] cannot write the ilyn interfaces\n  " <> T.pack (show err)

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
