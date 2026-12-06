{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Version (showVersion)
import System.Environment (getArgs, setEnv, withArgs)
import System.Exit (ExitCode(ExitFailure, ExitSuccess), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)

import Bamse (BamseError(..), disassemble, parseArchive, renderBamseError)
import Benchmark (runBenchmarks, runEdgeSweepBenchmarks)
import Cli
import Config
import qualified Ilyn
import Lsp.Server (runLanguageServer)
import Paths_Marran (version)
import Suite (Failure(..), checkProgram, dumpProgram, prepareInterfaces,
              programPath, runProgramStreaming, runSuite)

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
  CommandTest target args ->
    testCommand cli target args
  CommandCheck target ->
    checkCommand cli target
  CommandDump phase format target ->
    dumpCommand cli phase format target
  CommandBamse target check ->
    bamseCommand cli target check
  CommandLsp ->
    runLanguageServer >>= \code ->
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
  CommandVersion ->
    putStrLn ("marran-exe " ++ showVersion version)

runCommand :: CliOptions -> Maybe FilePath -> [String] -> IO ()
runCommand cli target args = withConfig cli $ \cfg ->
  runResolved cfg (fromMaybe (cfgInputFile cfg) target) args

-- | @test@ is @run@ with a different default file.  The configured
--   @inputFile@ names the program, not the tests, so an explicit target or
--   @--input-file@ is the only thing that can replace @tests.marr@.
testCommand :: CliOptions -> Maybe FilePath -> [String] -> IO ()
testCommand cli target args = withConfig cli $ \cfg ->
  runResolved cfg (testTarget cli target) args

runResolved :: Config -> FilePath -> [String] -> IO ()
runResolved cfg name args = do
  applyLogLevel cfg
  let programArgs = if null args then map T.unpack (cfgArgs cfg) else args
  runProgramStreaming name "" programArgs >>= \case
    Left failure -> failFailure failure
    Right _ -> do
      putStrLn "(done)"
      writeIlyn name

-- | The configuration is the bridge to the language: the CLI sets the
--   environment variable that @log.default@ reads.  An absent @log.level@
--   leaves the caller's environment alone.
applyLogLevel :: Config -> IO ()
applyLogLevel cfg = case cfgLogLevel cfg of
  Nothing -> pure ()
  Just level -> setEnv "MARR_LOG_LEVEL" (T.unpack level)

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

-- | @dump bamse@ reads one archive, validates it and either prints the
--   disassembly or, with @--check@, prints nothing.  A failure is @E0024@.
bamseCommand :: CliOptions -> Maybe FilePath -> Bool -> IO ()
bamseCommand cli target check = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  readResult <- try (BS.readFile name) :: IO (Either IOException BS.ByteString)
  case readResult of
    Left err ->
      failFailure (Failure 1 (T.unpack (renderBamseError name
        (BamseError Nothing (T.pack (show err))))))
    Right bytes -> case parseArchive bytes of
      Left err -> failFailure (Failure 1 (T.unpack (renderBamseError name err)))
      Right archive -> unless check (putStr (T.unpack (disassemble archive)))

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
