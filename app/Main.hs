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
import System.Exit (ExitCode(ExitFailure, ExitSuccess), exitWith)
import System.FilePath ((</>), takeDirectory)
import System.IO (hIsTerminalDevice, hPutStrLn, stderr)

import Bamse (BamseError(..), disassemble, parseArchive, renderBamseError)
import BamseBuild (buildNotice, builtinVersion, planBuild, verifyArchive,
                   verifyUnitsAt, writeBuild)
import BamseIndex (Index(..), IndexUnit(..), parseIndex)
import Benchmark (runBenchmarks, runEdgeSweepBenchmarks)
import Cli
import Color (styleOf)
import Completions (completionScript)
import Config
import ErrorContext (Diagnostic, Style, emptySourceMap, insertSource, renderDiagnosticsWith)
import qualified Ilyn
import qualified Loader
import Morko.Docs (DocDecl(..), renderDocsFile)
import Lsp.Analysis (allDocumentation, analysisOfElaborated, documentationByName, hoverMarkdown, sourceFor)
import Lsp.Server (runLanguageServer)
import qualified Lsp.StdlibCache as StdlibCache
import Module (Program)
import FormatCli (runFmt)
import New (newProject, renderNewError)
import Release (releaseBanner)
import Suite (Failure(..), Backend(..), checkProgramKeepingInWithProgramPolicy, dumpProgramInPolicy,
              frontendSourceInPolicy, Frontend(..), FrontendFailure(..),
              plainFailure, programPath, runProgramStreamingKeepingOnInWithProgramPolicy)
import qualified Types
import qualified Warnings

main :: IO ()
main = getArgs >>= \case
  args -> case parseCliOptions args of
    Left err -> usageError err
    Right cli -> dispatch cli

dispatch :: CliOptions -> IO ()
dispatch cli = do
  terminal <- hIsTerminalDevice stderr
  style <- styleOf terminal (cliColor cli)
  dispatchWith style cli

dispatchWith :: Style -> CliOptions -> IO ()
dispatchWith style cli = case cliCommand cli of
  CommandBench rest ->
    withArgs (criterionArgs rest) runBenchmarks
  CommandEdges rest ->
    withArgs (criterionArgs rest) runEdgeSweepBenchmarks
  CommandUnset ->
    runCommand style cli Nothing []
  CommandRun target args ->
    runCommand style cli target args
  CommandTest target args ->
    testCommand style cli target args
  CommandCheck target ->
    checkCommand style cli target
  CommandBuild target ->
    buildCommand style cli target
  CommandDump phase format target ->
    dumpCommand style cli phase format target
  CommandBamse target check ->
    bamseCommand style cli target check
  CommandLsp ->
    runLanguageServer >>= \code ->
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
  CommandNew target ->
    newCommand target
  CommandFmt check paths ->
    runFmt check paths
  CommandDoc name ->
    docCommand style cli name
  CommandDocs ->
    docsCommand style cli
  CommandCompletions shell ->
    putStr (T.unpack (completionScript marranCompletion shell))
  CommandHelp ->
    putStr usage
  CommandVersion ->
    putStrLn ("marran " ++ releaseBanner)

-- | @marran doc NAME@: show the structured hover of one declaration.  It
--   reads the program as a check does, without running or writing artifacts.
docCommand :: Style -> CliOptions -> T.Text -> IO ()
docCommand style cli name = withConfig style cli $ \cfg ->
  checkProgramKeepingInWithProgramPolicy (cfgForeign cfg) [cfgModules cfg]
    (cfgInputFile cfg) >>= \case
    Left failure -> failFailure style failure
    Right (elaborated, _, _) -> do
      let analysis = analysisOfElaborated elaborated Nothing
      case documentationByName analysis name of
        Left problem -> do
          hPutStrLn stderr (T.unpack problem)
          exitWith (ExitFailure 2)
        Right hover -> do
          opened <- StdlibCache.openableHover (sourceFor analysis) hover
          putStrLn (T.unpack (hoverMarkdown opened))

-- | @marran docs@: write the package documentation document (the
--   @docs/<name>/<version>.av@ format consumed by the registry site) for every
--   declaration in the checked program.
docsCommand :: Style -> CliOptions -> IO ()
docsCommand style cli = withConfig style cli $ \cfg ->
  checkProgramKeepingInWithProgramPolicy (cfgForeign cfg) [cfgModules cfg]
    (cfgInputFile cfg) >>= \case
    Left failure -> failFailure style failure
    Right (elaborated, _, _) -> do
      let analysis = analysisOfElaborated elaborated Nothing
          decls = [ DocDecl name hover | (name, hover) <- allDocumentation analysis ]
      putStr (T.unpack (renderDocsFile decls))

-- | @marran new@: write a bare project and say where it went.
newCommand :: FilePath -> IO ()
newCommand target = newProject target >>= \case
  Left err -> do
    hPutStrLn stderr (T.unpack (renderNewError err))
    exitWith (ExitFailure 2)
  Right () -> putStrLn ("created " ++ target)

runCommand :: Style -> CliOptions -> Maybe FilePath -> [String] -> IO ()
runCommand style cli target args = withConfig style cli $ \cfg ->
  runResolved style (backendOf cli) cfg (fromMaybe (cfgInputFile cfg) target) args

-- | @test@ is @run@ with a different default file.  The configured
--   @inputFile@ names the program, not the tests, so an explicit target or
--   @--input-file@ is the only thing that can replace @tests.marr@.
testCommand :: Style -> CliOptions -> Maybe FilePath -> [String] -> IO ()
testCommand style cli target args = withConfig style cli $ \cfg ->
  runResolved style (testBackendOf cli) cfg (testTarget cli target) args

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

-- | The evaluator @test@ uses.  The default @tests.marr@ is not the tree
--   @build@ writes for the configured input file, so @test@ plans its target
--   in memory instead of requiring a tree built for another entry.
testBackendOf :: CliOptions -> Backend
testBackendOf cli = case cliEngine cli of
  EngineInterpreter -> ViaInterpreter
  EngineTroll
    | cliVmTrace cli -> ViaTrollTraced
    | otherwise -> ViaTroll

runResolved :: Style -> Backend -> Config -> FilePath -> [String] -> IO ()
runResolved style backend cfg name args = do
  applyLogLevel cfg
  let programArgs = if null args then map T.unpack (cfgArgs cfg) else args
  runProgramStreamingKeepingOnInWithProgramPolicy (cfgForeign cfg)
    [cfgModules cfg] backend name "" programArgs >>= \case
    Left failure -> failFailure style failure
    Right (_, elaborated, program, sources) -> do
      renderWarnings style sources (Warnings.warningDiagnostics (cfgWarnings cfg) program)
      putStrLn "(done)"
      writeIlynFor style elaborated

-- | The configuration is the bridge to the language: the CLI sets the
--   environment variable that @log.default@ reads.  An absent @log.level@
--   leaves the caller's environment alone.
applyLogLevel :: Config -> IO ()
applyLogLevel cfg = case cfgLogLevel cfg of
  Nothing -> pure ()
  Just level -> setEnv "MARR_LOG_LEVEL" (T.unpack level)

checkCommand :: Style -> CliOptions -> Maybe FilePath -> IO ()
checkCommand style cli target = withConfig style cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  checkProgramKeepingInWithProgramPolicy (cfgForeign cfg) [cfgModules cfg] name >>= \case
    Left failure -> failFailure style failure
    Right (program, rawProgram, sources) -> do
      renderWarnings style sources (Warnings.warningDiagnostics (cfgWarnings cfg) rawProgram)
      writeIlynFor style program

-- | Build the @ilyn@ and BAMSE artifacts of a program.  The alpha @.1@
--   archive carries the canonical tables and the symbol table but no code;
--   'buildNotice' lists every declaration that stays interpreted (AO1).
buildCommand :: Style -> CliOptions -> Maybe FilePath -> IO ()
buildCommand style cli target = withConfig style cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  programPath name >>= \case
    Nothing -> failFailure style (plainFailure 2 ("program not found: " ++ name))
    Just path -> do
      loaded <- Loader.readSourceFile path
      case loaded of
        Left err -> failFailure style (plainFailure 2 (T.unpack err))
        Right src -> frontendSourceInPolicy (cfgForeign cfg) [cfgModules cfg] path src >>= \case
          Left failure -> failFrontendFailure style failure
          Right front -> do
            let program = frontElaborated front
                typed = frontTyped front
            renderWarnings style (frontSources front)
              (Warnings.warningDiagnostics (cfgWarnings cfg) (frontProgram front))
            writeIlynFor style program
            root <- makeAbsolute "."
            case planBuild root Ilyn.defaultCompilerVersion builtinVersion program typed of
              Left err ->
                failFailure style (plainFailure 1 (T.unpack (renderBamseError path err)))
              Right plan -> do
                written <- try (writeBuild root plan)
                  :: IO (Either IOException (Either BamseError ()))
                case written of
                  Left err -> failFailure style (plainFailure 2
                    ("error[E0024] cannot write the BAMSE units\n  "
                      <> show err))
                  Right (Left err) ->
                    failFailure style (plainFailure 1 (T.unpack (renderBamseError path err)))
                  Right (Right ()) ->
                    mapM_ (putStrLn . T.unpack) (buildNotice plan)

-- | Write the @ilyn@ interfaces of a program the front end already accepted.
--   The caller hands over the elaborated program it checked; emitting the
--   interfaces is a reader of that program, not a second front end.
writeIlynFor :: Style -> Program Types.TopLevelStat -> IO ()
writeIlynFor style program = do
  result <- try (Ilyn.emitProgram options program) :: IO (Either IOException ())
  case result of
    Left err -> failFailure style (plainFailure 2 (T.unpack (renderIlynFailure err)))
    Right () -> pure ()
  where
    options = Ilyn.EmitOptions
      { Ilyn.emitCompilerVersion = Ilyn.defaultCompilerVersion
      , Ilyn.emitRoot = "."
      , Ilyn.emitBundle = False
      }
    renderIlynFailure err =
      "error[E0023] cannot write the ilyn interfaces\n  " <> T.pack (show err)

dumpCommand :: Style -> CliOptions -> Phase -> OutputFormat -> Maybe FilePath -> IO ()
dumpCommand style cli phase format target = withConfig style cli $ \cfg -> do
  let name = fromMaybe (cfgInputFile cfg) target
  dumpProgramInPolicy (cfgForeign cfg) [cfgModules cfg] phase format name >>= \case
    Left failure -> failFailure style failure
    Right out -> putStr out

-- | @dump bamse@ reads a unit or the @marr.bamse@ index, validates it and
--   either prints the disassembly or, with @--check@, prints nothing.  With
--   no target it uses the tree under @.marran/bamse@; a directory target is
--   read the same way.  A failure is @E0024@.
bamseCommand :: Style -> CliOptions -> Maybe FilePath -> Bool -> IO ()
bamseCommand style cli target check = withConfig style cli $ \_ ->
  bamsePath (fromMaybe "." target) >>= \path -> do
    readResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
    case readResult of
      Left err -> failFailure style (plainFailure 1 (T.unpack (renderBamseError path
        (BamseError Nothing (T.pack (show err))))))
      Right bytes -> case parseArchive bytes of
        Right archive
          | check -> case verifyArchive archive of
              Left err ->
                failFailure style (plainFailure 1 (T.unpack (renderBamseError path err)))
              Right () -> pure ()
          | otherwise -> putStr (T.unpack (disassemble archive))
        Left archiveErr -> case decodeIndex path bytes of
          Nothing ->
            failFailure style (plainFailure 1 (T.unpack (renderBamseError path archiveErr)))
          Just index
            | check -> verifyUnitsAt (takeDirectory path) index >>= \case
                Left err ->
                  failFailure style (plainFailure 1 (T.unpack (renderBamseError path err)))
                Right () -> pure ()
            | otherwise -> dumpIndex style (takeDirectory path) index

-- | A directory target means its build tree, exactly as @build@ wrote it.
bamsePath :: FilePath -> IO FilePath
bamsePath name = do
  isDir <- doesDirectoryExist name
  pure (if isDir then name </> ".marran" </> "bamse" </> "marr.bamse" else name)

decodeIndex :: FilePath -> BS.ByteString -> Maybe Index
decodeIndex path bytes = case TE.decodeUtf8' bytes of
  Left _ -> Nothing
  Right txt -> either (const Nothing) Just (parseIndex path txt)

dumpIndex :: Style -> FilePath -> Index -> IO ()
dumpIndex style dir index = forM_ (indexUnits index) $ \u -> do
  bytes <- BS.readFile (dir </> T.unpack (iuFile u))
  case parseArchive bytes of
    Left err ->
      failFailure style (plainFailure 1 (T.unpack (renderBamseError (T.unpack (iuFile u)) err)))
    Right archive -> do
      putStrLn ("== " ++ T.unpack (iuUnit u) ++ " (" ++ T.unpack (iuFile u) ++ ") ==")
      putStr (T.unpack (disassemble archive))

withConfig :: Style -> CliOptions -> (Config -> IO ()) -> IO ()
withConfig style cli action = resolveConfig cli >>= \case
  Left err -> do
    TIO.hPutStrLn stderr (renderConfigErrorWith style err)
    exitWith (ExitFailure 2)
  Right cfg -> action cfg

failFailure :: Style -> Failure -> IO ()
failFailure style failure = do
  case failureDiagnostics failure of
    Just (sources, ds) -> TIO.hPutStrLn stderr (renderDiagnosticsWith style sources ds)
    Nothing -> hPutStrLn stderr (failureText failure)
  exitWith (ExitFailure (failureCode failure))

-- | The same for the structured failure of the front end, which keeps its
--   diagnostics and the text of every file they point at.
failFrontendFailure :: Style -> FrontendFailure -> IO ()
failFrontendFailure style failure = do
  let sources = foldl (\sm (p, t) -> insertSource (T.pack p) t sm)
        emptySourceMap (frontFailureSources failure)
  TIO.hPutStrLn stderr (renderDiagnosticsWith style sources (frontFailureDiagnostics failure))
  exitWith (ExitFailure (frontFailureCode failure))

-- | Warnings are advisory: they go to standard error and never change the
--   exit code or standard output of a successful command.
renderWarnings :: Style -> [(FilePath, T.Text)] -> [Diagnostic] -> IO ()
renderWarnings style sources diagnostics =
  unless (null diagnostics) $ do
    let sourceMap = foldl (\sm (p, t) -> insertSource (T.pack p) t sm)
          emptySourceMap sources
    TIO.hPutStrLn stderr (renderDiagnosticsWith style sourceMap diagnostics)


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
