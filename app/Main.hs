{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless)
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, makeAbsolute)
import System.Environment (getArgs, setEnv, withArgs)
import System.Exit (ExitCode(ExitFailure, ExitSuccess), exitFailure, exitWith)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)

import Bamse (BamseError(..), disassemble, parseArchive, renderBamseError)
import BamseBuild (buildNotice, builtinVersion, planBuild, verifyArchive,
                   verifyUnitsAt, writeBuild)
import BamseIndex (Index(..), IndexUnit(..), parseIndex)
import Benchmark (runBenchmarks, runEdgeSweepBenchmarks)
import Cli
import Config
import qualified Ilyn
import Lsp.Server (runLanguageServer)
import Module (Program)
import FormatCli (runFmt)
import New (newProject, renderNewError)
import Release (releaseBanner)
import Suite (Failure(..), Backend(..), checkProgramKeepingIn, dumpProgramIn,
              frontendSourceIn, Frontend(..), FrontendFailure(..),
              programPath, runProgramStreamingKeepingOnIn, runSuite)
import qualified Types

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
  CommandBuild target ->
    buildCommand cli target
  CommandDump phase format target ->
    dumpCommand cli phase format target
  CommandBamse target check ->
    bamseCommand cli target check
  CommandLsp ->
    runLanguageServer >>= \code ->
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
  CommandNew target ->
    newCommand target
  CommandFmt check paths ->
    runFmt check paths
  CommandHelp ->
    putStr usage
  CommandVersion ->
    putStrLn ("marran-exe " ++ releaseBanner)

-- | @marran new@: write a bare project and say where it went.
newCommand :: FilePath -> IO ()
newCommand target = newProject target >>= \case
  Left err -> do
    hPutStrLn stderr (T.unpack (renderNewError err))
    exitWith (ExitFailure 2)
  Right () -> putStrLn ("created " ++ target)

runCommand :: CliOptions -> Maybe FilePath -> [String] -> IO ()
runCommand cli target args = withConfig cli $ \cfg ->
  runResolved (backendOf cli) cfg (fromMaybe (cfgInputFile cfg) target) args

-- | @test@ is @run@ with a different default file.  The configured
--   @inputFile@ names the program, not the tests, so an explicit target or
--   @--input-file@ is the only thing that can replace @tests.marr@.
testCommand :: CliOptions -> Maybe FilePath -> [String] -> IO ()
testCommand cli target args = withConfig cli $ \cfg ->
  runResolved (backendOf cli) cfg (testTarget cli target) args

-- | The evaluator @run@ uses: TROLL unless @--interpreter@ was given, with
--   @--vm-trace@ selecting the traced form of a TROLL run.  TROLL reads the
--   tree @build@ wrote, so the artifact the user inspected is the one that
--   runs.
backendOf :: CliOptions -> Backend
backendOf cli = case cliEngine cli of
  EngineInterpreter -> ViaInterpreter
  EngineTroll
    | cliVmTrace cli -> ViaTrollBuiltTraced
    | otherwise -> ViaTrollBuilt

runResolved :: Backend -> Config -> FilePath -> [String] -> IO ()
runResolved backend cfg name args = do
  applyLogLevel cfg
  let programArgs = if null args then map T.unpack (cfgArgs cfg) else args
  runProgramStreamingKeepingOnIn [cfgModules cfg] backend name "" programArgs >>= \case
    Left failure -> failFailure failure
    Right (_, elaborated) -> do
      putStrLn "(done)"
      writeIlynFor elaborated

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
  checkProgramKeepingIn [cfgModules cfg] name >>= \case
    Left failure -> failFailure failure
    Right program -> writeIlynFor program

-- | Build the @ilyn@ and BAMSE artifacts of a program.  The alpha @.1@
--   archive carries the canonical tables and the symbol table but no code;
--   'buildNotice' lists every declaration that stays interpreted (AO1).
buildCommand :: CliOptions -> Maybe FilePath -> IO ()
buildCommand cli target = withConfig cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  programPath name >>= \case
    Nothing -> failFailure (Failure 2 ("program not found: " ++ name))
    Just path -> do
      src <- TIO.readFile path
      frontendSourceIn [cfgModules cfg] path src >>= \case
        Left failure -> failFailure
          (Failure (frontFailureCode failure) (frontFailureText failure))
        Right front -> do
          let program = frontElaborated front
              typed = frontTyped front
          writeIlynFor program
          root <- makeAbsolute "."
          case planBuild root Ilyn.defaultCompilerVersion builtinVersion program typed of
            Left err ->
              failFailure (Failure 1 (T.unpack (renderBamseError path err)))
            Right plan -> do
              written <- try (writeBuild root plan)
                :: IO (Either IOException (Either BamseError ()))
              case written of
                Left err -> failFailure (Failure 2
                  ("error[E0024] cannot write the BAMSE units\n  "
                    <> show err))
                Right (Left err) ->
                  failFailure (Failure 1 (T.unpack (renderBamseError path err)))
                Right (Right ()) ->
                  mapM_ (putStrLn . T.unpack) (buildNotice plan)

-- | Write the @ilyn@ interfaces of a program the front end already accepted.
--   The caller hands over the elaborated program it checked; emitting the
--   interfaces is a reader of that program, not a second front end.
writeIlynFor :: Program Types.TopLevelStat -> IO ()
writeIlynFor program = do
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
  dumpProgramIn [cfgModules cfg] phase format name >>= \case
    Left failure -> failFailure failure
    Right out -> putStr out

-- | @dump bamse@ reads a unit or the @marr.bamse@ index, validates it and
--   either prints the disassembly or, with @--check@, prints nothing.  With
--   no target it uses the tree under @.marran/bamse@; a directory target is
--   read the same way.  A failure is @E0024@.
bamseCommand :: CliOptions -> Maybe FilePath -> Bool -> IO ()
bamseCommand cli target check = withConfig cli $ \_ ->
  bamsePath (fromMaybe "." target) >>= \path -> do
    readResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
    case readResult of
      Left err -> failFailure (Failure 1 (T.unpack (renderBamseError path
        (BamseError Nothing (T.pack (show err))))))
      Right bytes -> case parseArchive bytes of
        Right archive
          | check -> case verifyArchive archive of
              Left err ->
                failFailure (Failure 1 (T.unpack (renderBamseError path err)))
              Right () -> pure ()
          | otherwise -> putStr (T.unpack (disassemble archive))
        Left archiveErr -> case decodeIndex path bytes of
          Nothing ->
            failFailure (Failure 1 (T.unpack (renderBamseError path archiveErr)))
          Just index
            | check -> verifyUnitsAt (takeDirectory path) index >>= \case
                Left err ->
                  failFailure (Failure 1 (T.unpack (renderBamseError path err)))
                Right () -> pure ()
            | otherwise -> dumpIndex (takeDirectory path) index

-- | A directory target means its build tree, exactly as @build@ wrote it.
bamsePath :: FilePath -> IO FilePath
bamsePath name = do
  isDir <- doesDirectoryExist name
  pure (if isDir then name </> ".marran" </> "bamse" </> "marr.bamse" else name)

decodeIndex :: FilePath -> BS.ByteString -> Maybe Index
decodeIndex path bytes = case TE.decodeUtf8' bytes of
  Left _ -> Nothing
  Right txt -> either (const Nothing) Just (parseIndex path txt)

dumpIndex :: FilePath -> Index -> IO ()
dumpIndex dir index = forM_ (indexUnits index) $ \u -> do
  bytes <- BS.readFile (dir </> T.unpack (iuFile u))
  case parseArchive bytes of
    Left err ->
      failFailure (Failure 1 (T.unpack (renderBamseError (T.unpack (iuFile u)) err)))
    Right archive -> do
      putStrLn ("== " ++ T.unpack (iuUnit u) ++ " (" ++ T.unpack (iuFile u) ++ ") ==")
      putStr (T.unpack (disassemble archive))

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
