{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The executable part of the test suite: every example program of the paper
--   is elaborated, type-checked and interpreted, and the lines it prints are
--   compared with the expected output.  The mutation-event check of the
--   interpreter is enabled for these runs, so an unlicensed event fails the
--   suite as well.  The module is used both by the executable (@marran@)
--   and by the Hspec driver, so @stack test@ covers the examples too.
module Suite (
    Case
  , cases
  , rejectedProgram
  , runSuite
  , runProgram
  , runProgramWithInput
  , runProgramWithArgs
  , runProgramDetailed
  , runProgramWithInputAndArgsOn
  , noCompiledMainMessage
  , runProgramStreaming
  , runProgramStreamingOn
  , runProgramStreamingKeepingOn
  , runProgramStreamingKeepingOnIn
  , runProgramStreamingKeepingOnInWithProgram
  , runProgramStreamingKeepingOnInWithProgramPolicy
  , Backend(..)
  , checkProgram
  , checkProgramKeeping
  , checkProgramKeepingIn
  , checkProgramKeepingInWithProgram
  , checkProgramKeepingInWithProgramPolicy
  , dumpProgram
  , dumpProgramIn
  , dumpProgramInPolicy
  , runUntilPhase
  , prepareInterfaces
  , prepareTyped
  , frontendSource
  , frontendSourceIn
  , frontendSourceInPolicy
  , elaborateProgramDiagnostics
  , Frontend(..)
  , FrontendFailure(..)
  , Failure(..)
  , plainFailure
  , failureFromDiagnostics
  , runSource
  , runSourceWithInput
  , runSourceWithArgs
  , runSourceWithPolicy
  , runSourceWithPolicyOn
  , runSourceOn
  , runSourceOnWithArgs
  , runSourceDetailedOn
  , withModuleHeader
  , programPath
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import Control.Exception (bracket, finally, try)
import Control.Monad (filterM, when)
import Control.Monad.State.Lazy (evalState)
import Control.Monad.Except (runExceptT)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, intercalate)
import System.Directory (doesFileExist, getTemporaryDirectory, makeAbsolute, removeFile)
import System.Environment (setEnv)
import System.IO
import GHC.IO.Handle (hDuplicate, hDuplicateTo)

import qualified Ast
import Builtins (moduleNames)
import qualified Types
import qualified TypedIR
import Cli (Phase(..), OutputFormat(..))
import Elaborator (elaborateProgram, initialElabState)
import ForeignPolicy (ForeignPolicy, ForeignError(..), checkForeignProgram)
import ErrorContext (
    insertSource, emptySourceMap,
    renderDiagnostics, diagnostic, Severity(SevError),
    errorDiagnosticWith, primaryLabel,
    Diagnostic(..), innermost, SourceMap
  )
import Infer (inferProgram)
import Interpreter (interpretProgramWithPolicy, InterpError(..), Value, errorCodeOf,
                    programMainSpan, runTopWithPolicy, useUtf8Streams,
                    Address, EnvId, Interp, evalProgram, findBindingEnvMaybe,
                    reportProgramEvents)
import Bamse (Archive, BamseError(..), Import(..), arcImports, arcMeta,
              arcStrings, metaEntryBlock, noEntry, renderBamseError)
import BamseBuild (BuiltUnit(..), bamseDirectory, builtinVersion, planBuild,
                   planUnits, readIndexAt, unitSourceHashes)
import BamseIndex (Index(..), IndexUnit(..))
import BamseLoad (Linked(..), linkArchives, loadTree)
import qualified Ilyn
import qualified Troll
import Lexer (LToken(..))
import Loader (LoadError(..), loadModuleTextIn, loadTextIn)
import Parser (parseTokensNamed)
import Sexp (Sexp(..))
import Span (isNoSpan)
import Module (Program(..), Unit(..))
import Unify (TypeCheckState(..), evalTypeCheckM, errorCode)
import Utils (Pretty(..))

-- | One runnable program and the lines it must print.
type Case = (FilePath, [String])

-- | The programs that must run, with their expected output.
cases :: [Case]
cases =
  [ ("scoping",           ["1"])
  , ("rebind_shared",     ["2"])
  , ("param_reentrancy",  ["3", "4", "3"])
  , ("counter",           ["1", "2"])
  , ("quote",             ["10", "30", "15", "45"])
  , ("imm_snapshot",      ["6"])
  , ("imm_make",          ["0", "0"])
  , ("imm_recursion",     ["15"])
  , ("row_poly",          ["hello", "42"])
  , ("compare",           [ "ok: 1 < 2"
                          , "ok: 2 < 1 is false"
                          , "ok: 2 < 2 is false"
                          , "ok: 2 > 1"
                          , "ok: 3 = 3"
                          ])
  , ("random_range",      ["ok"])
  , ("gene",              [])
  , ("under",             ["1"])
  , ("effect_in_function", ["3"])
  , ("empty_arrays",      ["[[1], []]", "[[], [1]]", "[]"])
  , ("record_update",     ["#{val a = 1; val b = 2}", "#{val a = 1; val b = 2; val c = 3}", "1", "#{val a = 10; val b = 2}", "1"])
  , ("path_assign",       ["2", "10", "21"])
  , ("short_circuit",    ["false"])
  , ("enums",             ["Some 5", "None", "5", "none", "cdef", "two"])
  , ("long_loop",         ["30000", "0", "300000"])
  , ("collections",       [ "5"
                          , "hello"
                          , "3"
                          , "4"
                          , "6"
                          , "2"
                          , "10"
                          , "1"
                          , "3"
                          , "[2, 3]"
                          , "[1, 2]"
                          , "[2, 3]"
                          , "[2, 4, 6]"
                          , "[2, 3]"
                          , "false"
                          , "true"
                          , "10"
                          , "24"
                          , "[1, 2, 3]"
                          , "[(1, a), (2, b)]"
                          , "20"
                          , "`at`: index 5 is out of range for an array of 1 element"
                          , "9"
                          ])
  , ("stdlib_effects",    [ "ok"
                          , "0"
                          , "true"
                          , "11"
                          , "42"
                          , "-4"
                          , "0"
                          , "false"
                          ])
  , ("stdlib",            [ "3 2 24 3 1"
                          , "3.75 0.25 3 3.0"
                          , "abcd 5 bcd [a, b, c] a-b"
                          , "x ABC abc true heLLo"
                          , "false true false true"
                          , "false true"
                          , "3 5"
                          ])
  ]

-- | The program that the type checker must reject; the error must name @Read@.
rejectedProgram :: FilePath
rejectedProgram = "imm_needs_read"

-- | The file a name refers to, if there is one.
--
--   @--run@ takes either the name of a bundled example (@guess@) or a path to
--   any Mårran file (@scratch/guess.marr@, @D:\scratch\guess.marr@).  A path
--   is tried as given first, so a file outside @app/marr@ -- and a name that
--   is relative to the reader's directory -- works; the bundled directories
--   are tried afterwards, which keeps the short form working from the
--   repository root and from a build directory.
programPath :: FilePath -> IO (Maybe FilePath)
programPath name = do
  let given = programFileName name
      -- A name with a separator is a path the reader wrote on purpose: looking
      -- for it under `app/marr` as well would be guessing.
      hasDir = any (`elem` ("/\\" :: String)) name
      candidates = [ given ]
        <> [ dir <> given | not hasDir
                          , dir <- ["app/marr/", "../app/marr/", "../../app/marr/"] ]
  found <- filterM doesFileExist candidates
  pure $ case found of
    (p:_) -> Just p
    []    -> Nothing

-- | The name a program is reported under when it cannot be found.
programFileName :: FilePath -> FilePath
programFileName name = if ".marr" `isSuffixOf` name then name else name <> ".marr"

data Failure = Failure
  { failureCode        :: Int
  , failureText        :: String
    -- | The same failure as structured diagnostics, when the text was rendered
    --   from them.  The command line paints these with its 'Style'; a caller
    --   that wants bytes, such as a test, keeps reading 'failureText'.
  , failureDiagnostics :: Maybe (SourceMap, [Diagnostic])
  } deriving (Eq, Show)

-- | A failure with no diagnostics of its own: a missing file, a broken
--   artifact, a compiler bug.
plainFailure :: Int -> String -> Failure
plainFailure code text = Failure code text Nothing

-- | A failure whose text is the plain rendering of its diagnostics.  The
--   rendering is kept as well, so a terminal can be given the same failure in
--   colour without the pipeline knowing anything about paint.
failureFromDiagnostics :: Int -> SourceMap -> [Diagnostic] -> Failure
failureFromDiagnostics code sources ds =
  Failure code (T.unpack (renderDiagnostics sources ds)) (Just (sources, ds))

-- | Elaborate, type-check and interpret a program.  Everything it prints is
--   captured and returned; the result is 'Left' on a parse, elaboration or
--   type error.
runProgram :: FilePath -> IO (Either String String)
runProgram name = runProgramWithInput name ""

-- | 'runProgram' with arguments handed to the interpreted program.
runProgramWithArgs :: FilePath -> [String] -> IO (Either String String)
runProgramWithArgs name args = runProgramWithInputAndArgs name "" args

-- | 'runProgram' with a fixed standard input.
--
--   A program that reads input (such as a loop driven by @read_int@) needs a
--   deterministic answer stream; the test harness redirects @stdin@ from a
--   temporary file for the duration of the run.
runProgramWithInput :: FilePath -> String -> IO (Either String String)
runProgramWithInput name input = runProgramWithInputAndArgs name input []

runProgramWithInputAndArgs :: FilePath -> String -> [String] -> IO (Either String String)
runProgramWithInputAndArgs name input args = do
  result <- runProgramDetailed name input args
  pure (either (Left . failureText) Right result)

-- | The same run, with the failure category the CLI needs for its exit code.
runProgramDetailed :: FilePath -> String -> [String] -> IO (Either Failure String)
runProgramDetailed name input args =
  programPath name >>= \case
    Nothing -> pure (Left (plainFailure 2 ("program not found: " ++ programFileName name)))
    Just path -> do
      src <- TE.decodeUtf8 <$> BS.readFile path
      runSourceDetailed path input args src

-- | 'runProgramDetailed' on a chosen evaluator.  The failure category is kept,
--   because the strict test helper has to tell the machine's "not compiled"
--   answer from an ordinary run failure.
runProgramWithInputAndArgsOn ::
     Backend -> FilePath -> String -> [String] -> IO (Either Failure String)
runProgramWithInputAndArgsOn backend name input args =
  programPath name >>= \case
    Nothing -> pure (Left (plainFailure 2 ("program not found: " ++ programFileName name)))
    Just path -> do
      src <- TE.decodeUtf8 <$> BS.readFile path
      runSourceDetailedOn backend path input args src

-- | The same run, but the program writes to the process's own standard
--   output instead of a temporary file.
--
--   The CLI uses this path so that @System.exit@, which ends the process
--   without returning, cannot discard output that was already written.  The
--   returned string is always empty; it exists so the failure category is the
--   same as 'runProgramDetailed'.
runProgramStreaming :: FilePath -> String -> [String] -> IO (Either Failure String)
runProgramStreaming = runProgramStreamingOn ViaInterpreter

-- | 'runProgramStreaming' with a chosen evaluator.
runProgramStreamingOn :: Backend -> FilePath -> String -> [String] -> IO (Either Failure String)
runProgramStreamingOn backend name input args =
  programPath name >>= \case
    Nothing -> pure (Left (plainFailure 2 ("program not found: " ++ programFileName name)))
    Just path -> do
      src <- TE.decodeUtf8 <$> BS.readFile path
      runSourceWithCaptureOn backend False path input args src

-- | 'runProgramStreamingOn', keeping the elaborated program for a caller that
--   emits the interfaces from it instead of running the front end again.
runProgramStreamingKeepingOn ::
     Backend
  -> FilePath
  -> String
  -> [String]
  -> IO (Either Failure (String, Program Types.TopLevelStat))
runProgramStreamingKeepingOn = runProgramStreamingKeepingOnIn []

-- | 'runProgramStreamingKeepingOn' with the project's module directories.
runProgramStreamingKeepingOnIn ::
     [FilePath]
  -> Backend
  -> FilePath
  -> String
  -> [String]
  -> IO (Either Failure (String, Program Types.TopLevelStat))
runProgramStreamingKeepingOnIn dirs backend name input args =
  fmap (fmap (\(out, elaborated, _, _) -> (out, elaborated)))
    (runProgramStreamingKeepingOnInWithProgram dirs backend name input args)

-- | 'runProgramStreamingKeepingOnIn', also keeping the raw loaded program and
--   the sources it was loaded from, so callers can analyse warnings without a
--   second front end run.
runProgramStreamingKeepingOnInWithProgram ::
     [FilePath]
  -> Backend
  -> FilePath
  -> String
  -> [String]
  -> IO (Either Failure
      (String, Program Types.TopLevelStat, Program Ast.TopLevelStat,
       [(FilePath, T.Text)]))
runProgramStreamingKeepingOnInWithProgram =
  runProgramStreamingKeepingOnInWithProgramWith Nothing

-- | 'runProgramStreamingKeepingOnInWithProgram' with the project's foreign
--   allowlist and manifest.
runProgramStreamingKeepingOnInWithProgramPolicy ::
     ForeignPolicy
  -> [FilePath]
  -> Backend
  -> FilePath
  -> String
  -> [String]
  -> IO (Either Failure
      (String, Program Types.TopLevelStat, Program Ast.TopLevelStat,
       [(FilePath, T.Text)]))
runProgramStreamingKeepingOnInWithProgramPolicy policy =
  runProgramStreamingKeepingOnInWithProgramWith (Just policy)

runProgramStreamingKeepingOnInWithProgramWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Backend
  -> FilePath
  -> String
  -> [String]
  -> IO (Either Failure
      (String, Program Types.TopLevelStat, Program Ast.TopLevelStat,
       [(FilePath, T.Text)]))
runProgramStreamingKeepingOnInWithProgramWith foreignPolicy dirs backend name input args =
  programPath name >>= \case
    Nothing -> pure (Left (plainFailure 2 ("program not found: " ++ programFileName name)))
    Just path -> do
      src <- TE.decodeUtf8 <$> BS.readFile path
      runSourceWithCaptureKeepingOnInWithProgramWith foreignPolicy
        dirs backend False path input args src

-- | Parse, elaborate and type-check without interpreting.  A library is
--   checkable where it is written: the @module Main@ rule belongs to running
--   a file, not to reading it.
checkProgram :: FilePath -> IO (Either Failure ())
checkProgram name = fmap (fmap (const ())) (checkProgramKeeping name)

-- | 'checkProgram', keeping the elaborated program.  The command line emits
--   the interfaces from it, so the front end runs once and the emission does
--   not have to parse and check every imported file again to find it.  A
--   library is emitted like any other unit: the interfaces describe the unit,
--   not a run.
checkProgramKeeping :: FilePath -> IO (Either Failure (Program Types.TopLevelStat))
checkProgramKeeping = checkProgramKeepingIn []

-- | 'checkProgramKeeping' with the project's module directories.
checkProgramKeepingIn :: [FilePath] -> FilePath -> IO (Either Failure (Program Types.TopLevelStat))
checkProgramKeepingIn dirs name =
  fmap (fmap (\(elaborated, _, _) -> elaborated))
    (checkProgramKeepingInWithProgram dirs name)

-- | 'checkProgramKeepingIn', also returning the raw loaded program and the
--   sources it came from for warning analysis.
checkProgramKeepingInWithProgram ::
     [FilePath]
  -> FilePath
  -> IO (Either Failure
       (Program Types.TopLevelStat, Program Ast.TopLevelStat,
        [(FilePath, T.Text)]))
checkProgramKeepingInWithProgram =
  checkProgramKeepingInWithProgramWith Nothing

-- | 'checkProgramKeepingInWithProgram' with the project's foreign policy.
checkProgramKeepingInWithProgramPolicy ::
     ForeignPolicy
  -> [FilePath]
  -> FilePath
  -> IO (Either Failure
       (Program Types.TopLevelStat, Program Ast.TopLevelStat,
        [(FilePath, T.Text)]))
checkProgramKeepingInWithProgramPolicy policy =
  checkProgramKeepingInWithProgramWith (Just policy)

checkProgramKeepingInWithProgramWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> FilePath
  -> IO (Either Failure
       (Program Types.TopLevelStat, Program Ast.TopLevelStat,
        [(FilePath, T.Text)]))
checkProgramKeepingInWithProgramWith foreignPolicy dirs name =
  programPath name >>= \case
    Nothing -> pure (Left (plainFailure 2 ("program not found: " ++ programFileName name)))
    Just path -> do
      src <- TE.decodeUtf8 <$> BS.readFile path
      checkSourceKeepingInWithProgram foreignPolicy dirs path src

-- | Run one phase and render its result.
dumpProgram :: Phase -> OutputFormat -> FilePath -> IO (Either Failure String)
dumpProgram = dumpProgramIn []

-- | 'dumpProgram' with the project's module directories.
dumpProgramIn :: [FilePath] -> Phase -> OutputFormat -> FilePath -> IO (Either Failure String)
dumpProgramIn = dumpProgramInWith Nothing

-- | 'dumpProgramIn' with the project's foreign policy.
dumpProgramInPolicy ::
     ForeignPolicy
  -> [FilePath]
  -> Phase
  -> OutputFormat
  -> FilePath
  -> IO (Either Failure String)
dumpProgramInPolicy policy = dumpProgramInWith (Just policy)

dumpProgramInWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Phase
  -> OutputFormat
  -> FilePath
  -> IO (Either Failure String)
dumpProgramInWith foreignPolicy dirs phase format name =
  programPath name >>= \case
    Nothing -> pure (Left (plainFailure 2 ("program not found: " ++ programFileName name)))
    Just path -> do
      src <- TE.decodeUtf8 <$> BS.readFile path
      runUntilPhaseIn foreignPolicy dirs phase format path src

-- | Interpret a source that is already a whole file.
--
--   A file read from disk must declare its module itself: the header is part
--   of the language, and a file without one is a syntax error, not an
--   anonymous program.  Tests build their programs differently -- see
--   'runSourceWithInput'.
runSource :: FilePath -> String -> T.Text -> IO (Either String String)
runSource path input src = runSourceWithArgs path input [] src

runSourceWithArgs :: FilePath -> String -> [String] -> T.Text -> IO (Either String String)
runSourceWithArgs path input args src = do
  result <- runSourceDetailed path input args src
  pure (either (Left . failureText) Right result)

-- | Run a source with the project's foreign allowlist and manifest.  This is
--   the policy-aware path an FFI test uses: the static check and the runtime
--   both see the same manifest.
runSourceWithPolicy ::
     ForeignPolicy
  -> [FilePath]
  -> FilePath
  -> String
  -> T.Text
  -> IO (Either String String)
runSourceWithPolicy policy dirs path input src =
  runSourceWithPolicyOn policy ViaInterpreter dirs path input src

-- | 'runSourceWithPolicy' on a chosen evaluator.
runSourceWithPolicyOn ::
     ForeignPolicy
  -> Backend
  -> [FilePath]
  -> FilePath
  -> String
  -> T.Text
  -> IO (Either String String)
runSourceWithPolicyOn policy backend dirs path input src = do
  result <- runSourceDetailedOnInWith (Just policy) dirs backend path input [] src
  pure (either (Left . failureText) Right result)

-- | Run a source with a chosen evaluator.
runSourceOn :: Backend -> FilePath -> String -> T.Text -> IO (Either String String)
runSourceOn backend path input src = runSourceOnWithArgs backend path input [] src

runSourceOnWithArgs :: Backend -> FilePath -> String -> [String] -> T.Text -> IO (Either String String)
runSourceOnWithArgs backend path input args src = do
  result <- runSourceDetailedOn backend path input args src
  pure (either (Left . failureText) Right result)

-- | What 'ViaTrollRequired' reports when the entry unit has no compiled
--   @main@.  The strict test helper recognises this exact text to decide
--   whether a program belongs on its list of programs the machine cannot run.
noCompiledMainMessage :: String
noCompiledMainMessage =
  "troll: the entry unit has no compiled main, and the caller required one"

-- | Which evaluator runs a program.
--
--   'ViaTroll' still falls back to the interpreter when the entry unit has no
--   compiled @main@: the compiled subset is a subset, and a program outside it is
--   interpreted exactly as before (AO1).  'ViaTrollTraced' adds the
--   @--vm-trace@ report on standard error, which is why it is a separate
--   constructor: a run without the flag must keep the interpreter's bytes.
--
--   The @Built@ pair reads the tree under @.marran\/bamse@ instead of planning
--   it in memory.  That is what the CLI does, so a run uses exactly the
--   archives @build@ wrote; the API and the test suite keep the in-memory form
--   because their programs do not have a project tree to build into.
data Backend
  = ViaInterpreter
  | ViaTroll
  | ViaTrollTraced
    -- | The machine, with no fallback for the entry unit: a program whose
    --   @main@ was not compiled is a failure rather than an interpreted run.
    --   A test that compares the two backends uses this so an equal result
    --   cannot quietly mean that both of them ran the interpreter.
  | ViaTrollRequired
  | ViaTrollBuilt
  | ViaTrollBuiltTraced
  deriving (Eq, Show)

runSourceDetailed :: FilePath -> String -> [String] -> T.Text -> IO (Either Failure String)
runSourceDetailed = runSourceDetailedOn ViaInterpreter

runSourceDetailedOn ::
     Backend
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure String)
runSourceDetailedOn = runSourceDetailedOnIn []

runSourceDetailedOnIn ::
     [FilePath]
  -> Backend
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure String)
runSourceDetailedOnIn = runSourceDetailedOnInWith Nothing

runSourceDetailedOnInWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Backend
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure String)
runSourceDetailedOnInWith foreignPolicy dirs backend path input args src =
  runSourceWithCaptureOnInWith foreignPolicy dirs backend True path input args src

runSourceWithCaptureOn ::
     Backend
  -> Bool
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure String)
runSourceWithCaptureOn backend capture path input args src =
  runSourceWithCaptureOnIn [] backend capture path input args src

runSourceWithCaptureOnIn ::
     [FilePath]
  -> Backend
  -> Bool
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure String)
runSourceWithCaptureOnIn dirs backend capture path input args src =
  runSourceWithCaptureOnInWith Nothing dirs backend capture path input args src

runSourceWithCaptureOnInWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Backend
  -> Bool
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure String)
runSourceWithCaptureOnInWith foreignPolicy dirs backend capture path input args src =
  fmap (fmap fst)
    (runSourceWithCaptureKeepingOnInWith foreignPolicy
      dirs backend capture path input args src)

runSourceWithCaptureKeepingOnInWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Backend
  -> Bool
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure (String, Program Types.TopLevelStat))
runSourceWithCaptureKeepingOnInWith foreignPolicy dirs backend capture path input args src =
  fmap (fmap (\(out, elaborated, _, _) -> (out, elaborated)))
    (runSourceWithCaptureKeepingOnInWithProgramWith foreignPolicy
      dirs backend capture path input args src)

runSourceWithCaptureKeepingOnInWithProgramWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Backend
  -> Bool
  -> FilePath
  -> String
  -> [String]
  -> T.Text
  -> IO (Either Failure
      (String, Program Types.TopLevelStat, Program Ast.TopLevelStat,
       [(FilePath, T.Text)]))
runSourceWithCaptureKeepingOnInWithProgramWith foreignPolicy
    dirs backend capture path input args src =
  loadStageIn dirs path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      case checkForeignLoaded foreignPolicy sources program of
        Left failure -> pure (Left failure)
        Right () -> do
          let sourcePairs = fileSources path src program
          elaborateStage sources program >>= \case
            Left failure -> pure (Left failure)
            Right elaborated ->
              inferStage sources elaborated >>= \case
                Left failure -> pure (Left failure)
                Right inferred -> do
                  result <- case backend of
                    ViaInterpreter ->
                      runNow sources (interpretProgramWithPolicy foreignPolicy inferred args)
                    ViaTroll -> troll False sources elaborated inferred
                    ViaTrollTraced -> troll True sources elaborated inferred
                    ViaTrollRequired -> trollRequired sources elaborated inferred
                    ViaTrollBuilt -> trollBuilt False sources elaborated inferred
                    ViaTrollBuiltTraced -> trollBuilt True sources elaborated inferred
                  pure (fmap (\out -> (out, elaborated, program, sourcePairs)) result)
  where
    troll traced sources elaborated inferred =
      vmArchive path elaborated inferred >>= \case
        Left failure -> pure (Left failure)
        Right Nothing -> do
          when traced $
            hPutStrLn stderr "troll: main is not compiled; running the interpreter"
          runNow sources (interpretProgramWithPolicy foreignPolicy inferred args)
        Right (Just arc) ->
          runNow sources (runArchiveWith foreignPolicy traced elaborated inferred args arc)

    -- The CLI reads the tree @build@ wrote.  The program is still loaded and
    -- checked, because the interpreted declarations the image falls back to
    -- live in its module environments; the tree only has to still describe the
    -- same sources.
    -- The same plan without the fallback for the entry unit.  A program the
    -- subset cannot compile is a build result the caller asked not to accept.
    trollRequired sources elaborated inferred =
      vmArchive path elaborated inferred >>= \case
        Left failure -> pure (Left failure)
        Right Nothing -> pure (Left (plainFailure 1 noCompiledMainMessage))
        Right (Just arc) ->
          runNow sources (runArchiveWith foreignPolicy False elaborated inferred args arc)

    trollBuilt traced sources elaborated inferred = do
      root <- makeAbsolute "."
      loadTree root >>= \case
        Left err -> pure (Left (bamseFailure (adviseBuild err)))
        Right linked -> treeIsFresh root elaborated >>= \case
          Left err -> pure (Left (bamseFailure err))
          Right () -> case metaEntryBlock (arcMeta (linkedImage linked)) of
            b | b == noEntry -> do
                  when traced $ hPutStrLn stderr
                    "troll: main is not compiled; running the interpreter"
                  runNow sources (interpretProgramWithPolicy foreignPolicy inferred args)
              | otherwise ->
                  runNow sources (runArchiveWith foreignPolicy traced elaborated inferred args
                                                     (linkedImage linked))

    treeIsFresh root elaborated =
      readIndexAt (bamseDirectory root) >>= \case
        Left err -> pure (Left (stale err))
        Right index ->
          let expected = Map.fromList (unitSourceHashes root elaborated)
              built = Map.fromList
                [ (iuUnit u, iuSourceHash u) | u <- indexUnits index ]
          in pure $ if expected == built
                      then Right ()
                      else Left (stale (BamseError Nothing "the tree is out of date"))
      where
        stale err = err { bamseMessage =
          bamseMessage err <> "; run `marran build` first" }

    bamseFailure err =
      plainFailure 1 (T.unpack (renderBamseError path err))

    adviseBuild err = err { bamseMessage =
      bamseMessage err <> "; run `marran build` first" }

    runNow sources action =
      if capture
        then do
          result <- captureStdoutWith (withStdin input action)
          case result of
            (Left err, _) -> pure (Left (interpFailure sources err))
            (Right _, out) -> pure (Right out)
        else do
          result <- withStdin input action
          case result of
            Left err -> pure (Left (interpFailure sources err))
            Right _ -> pure (Right "")

-- | The executable image of the entry unit, when the compiled subset compiled
--   @main@.  The plan's units are linked exactly as the CLI links the tree on
--   disk, so the in-memory path exercises the same linker.
--
--   A build that fails here is a BAMSE error (E0024), not an interpretation
--   failure: the program is well typed, and what could not be produced is the
--   archive.
vmArchive ::
     FilePath
  -> Program Types.TopLevelStat
  -> Program TypedIR.TopLevelStat
  -> IO (Either Failure (Maybe Archive))
vmArchive path elaborated inferred = do
  root <- makeAbsolute "."
  pure $ do
    plan <- case planBuild root Ilyn.defaultCompilerVersion builtinVersion
                         elaborated inferred of
      Left err -> Left (plainFailure 1 (T.unpack (renderBamseError path err)))
      Right plan -> Right plan
    linked <- case linkArchives
      [ (builtUnitKey u, builtUnitFile u, builtUnitArchive u)
      | u <- planUnits plan ] of
        Left err -> Left (plainFailure 1 (T.unpack (renderBamseError path err)))
        Right linked -> Right linked
    pure $ case metaEntryBlock (arcMeta (linkedImage linked)) of
      b | b == noEntry -> Nothing
        | otherwise -> Just (linkedImage linked)

runArchiveWith ::
     Maybe ForeignPolicy
  -> Bool
  -> Program Types.TopLevelStat
  -> Program TypedIR.TopLevelStat
  -> [String]
  -> Archive
  -> IO (Either InterpError Value)
runArchiveWith foreignPolicy traced elaborated inferred args arc = do
  useUtf8Streams
  projectRoot <- makeAbsolute "."
  runTopWithPolicy foreignPolicy (programMainSpan inferred) args $ \root -> do
    envs <- evalProgram inferred root
    fallbacks <- fallbackVector projectRoot root elaborated inferred envs arc
    value <- Troll.runArchiveWith traced root fallbacks arc
    -- The interpreter reports the mutation events it logged after @main@
    -- returns.  A machine run has to print the same line, or a program's
    -- bytes would depend on which engine ran it.
    reportProgramEvents inferred
    pure value

-- | Bind every @SYM @ function import to the interpreter declaration it names
--   (AB8).  The entry unit's code uses an import as a callee; the linker has
--   already checked that the name exists and has the right kind, so a missing
--   binding here is an internal error of the run, not a program error.
--
--   Imports of types, effects and rows have no run-time value and stay
--   'Nothing'; the code generator never emits a call to one.
fallbackVector ::
     FilePath
  -> EnvId
  -> Program Types.TopLevelStat
  -> Program TypedIR.TopLevelStat
  -> Map.Map FilePath EnvId
  -> Archive
  -> Interp (V.Vector (Maybe Address))
fallbackVector projectRoot _ elaborated inferred envs arc = do
  let ifaces = Ilyn.interfaceUnits projectRoot elaborated
      keyToPaths = Map.fromList
        [ (Ilyn.uiKey iface, unitPaths unit)
        | (unit, iface) <- zip (progUnits inferred) ifaces
        ]
      modulePaths = Map.fromList
        [ (Ilyn.moduleKeyOf projectRoot path, path)
        | unit <- progUnits inferred
        , path <- unitPaths unit
        ]
      -- An import row names the export the target publishes in one module;
      -- the interpreter binds the declaration's own name.  The two differ when
      -- the module renamed the declaration in its export list, and two modules
      -- of one cycle unit can publish the same name.
      declarations = Map.fromList
        [ ((Ilyn.uiKey iface, Ilyn.pubOrigin p, Ilyn.pubName p), Ilyn.pubTarget p)
        | iface <- ifaces
        , m <- Ilyn.uiModules iface
        , p <- Ilyn.miPublished m
        ]
  V.fromList <$> mapM (resolve keyToPaths modulePaths declarations) (arcImports arc)
  where
    resolve keyToPaths modulePaths declarations imp
      | importKind imp /= 1 && importKind imp /= 9 = pure Nothing
      | otherwise = do
          unitKey <- textAt (importUnit imp)
          moduleKey <- textAt (importModule imp)
          exported <- textAt (importName imp)
          let name = Map.findWithDefault exported
                       (unitKey, moduleKey, exported) declarations
              paths = case Map.lookup moduleKey modulePaths of
                Just path -> [path]
                Nothing -> Map.findWithDefault [] unitKey keyToPaths
          firstJustM [ lookupIn path name | path <- paths ]

    lookupIn path name = case Map.lookup path envs of
      Nothing -> pure Nothing
      Just eid -> fmap (fmap (\(_, _, a) -> a)) (findBindingEnvMaybe eid name)

    textAt i = case drop (fromIntegral i) (arcStrings arc) of
      (s : _) -> pure s
      [] -> pure ""

firstJustM :: [Interp (Maybe a)] -> Interp (Maybe a)
firstJustM [] = pure Nothing
firstJustM (action : rest) = action >>= \case
  Just x -> pure (Just x)
  Nothing -> firstJustM rest

-- | Check a file without running it.  The file may be a library: the
--   @module Main@ rule belongs to execution, not to reading a module.
checkSourceKeepingInWithProgram ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> FilePath
  -> T.Text
  -> IO (Either Failure
       (Program Types.TopLevelStat, Program Ast.TopLevelStat,
        [(FilePath, T.Text)]))
checkSourceKeepingInWithProgram foreignPolicy dirs path src =
  loadStageReadIn dirs path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      case checkForeignLoaded foreignPolicy sources program of
        Left failure -> pure (Left failure)
        Right () ->
          elaborateStage sources program >>= \case
            Left failure -> pure (Left failure)
            Right elaborated ->
              inferStage sources elaborated >>= \case
                Left failure -> pure (Left failure)
                Right _ -> pure (Right (elaborated, program, fileSources path src program))

-- | Parse, elaborate and type-check a source, returning the elaborated
--   program.  Interface emission needs exactly this stage; it is exported so
--   the CLI and a test can reach it without duplicating the pipeline.
prepareInterfaces ::
     FilePath
  -> T.Text
  -> IO (Either Failure (Program Types.TopLevelStat))
prepareInterfaces path src =
  loadStage path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      elaborateStage sources program >>= \case
        Left failure -> pure (Left failure)
        Right elaborated ->
          inferStage sources elaborated >>= \case
            Left failure -> pure (Left failure)
            Right _ -> pure (Right elaborated)

-- | Parse, elaborate and type-check a source, returning the inferred program.
--   The code generator needs the typed nodes; the interface emitter needs the
--   elaborated ones, so the two entry points share the same front end.
prepareTyped ::
     FilePath
  -> T.Text
  -> IO (Either Failure (Program TypedIR.TopLevelStat))
prepareTyped path src =
  loadStage path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      elaborateStage sources program >>= \case
        Left failure -> pure (Left failure)
        Right elaborated -> inferStage sources elaborated

-- | Run the front end up to and including one phase and render the result.
--   Every @dump@ phase goes through here; @check@ runs the same stages
--   ('checkSourceKeeping') and drops the rendering, so a phase cannot behave
--   one way when it is checked and another when it is printed.
runUntilPhase :: Phase -> OutputFormat -> FilePath -> T.Text -> IO (Either Failure String)
runUntilPhase = runUntilPhaseIn Nothing []

runUntilPhaseIn ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> Phase
  -> OutputFormat
  -> FilePath
  -> T.Text
  -> IO (Either Failure String)
runUntilPhaseIn foreignPolicy dirs phase format path src = case phase of
  PhaseLex -> pure $ case parseTokensNamed path src of
    Left err -> Left (plainFailure 3 err)
    Right tokens -> Right (renderLex format tokens)
  PhaseParse -> loadStageReadIn dirs path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      case checkForeignLoaded foreignPolicy sources program of
        Left failure -> pure (Left failure)
        Right () -> pure (Right (renderValue format program))
  PhaseElaborate -> loadStageReadIn dirs path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      case checkForeignLoaded foreignPolicy sources program of
        Left failure -> pure (Left failure)
        Right () ->
          elaborateStage sources program >>= \case
            Left failure -> pure (Left failure)
            Right elaborated -> pure (Right (renderValue format elaborated))
  PhaseInfer -> loadStageReadIn dirs path src >>= \case
    Left failure -> pure (Left failure)
    Right (sources, program) ->
      case checkForeignLoaded foreignPolicy sources program of
        Left failure -> pure (Left failure)
        Right () ->
          elaborateStage sources program >>= \case
            Left failure -> pure (Left failure)
            Right elaborated ->
              inferStage sources elaborated >>= \case
                Left failure -> pure (Left failure)
                Right inferred -> pure (Right (renderValue format inferred))
  PhaseInterpret ->
    runSourceDetailedOnInWith foreignPolicy dirs ViaInterpreter path "" [] src

-- | Load the file as a program: the path @run@ and @test@ take, which
--   requires @module Main@.
loadStage :: FilePath -> T.Text -> IO (Either Failure (SourceMap, Program Ast.TopLevelStat))
loadStage = loadStageIn []

-- | 'loadStage' with the project's module directories.
loadStageIn :: [FilePath] -> FilePath -> T.Text -> IO (Either Failure (SourceMap, Program Ast.TopLevelStat))
loadStageIn dirs path src = loadStageWith (loadTextIn dirs) path src

-- | Load the file as a module, which is what reading it means: @check@ and
--   the dump phases up to @infer@ take this path, so a library is checkable
--   where it is written and a package without a @Main@ can be checked at all.
-- | 'loadStageRead' with the project's module directories.
loadStageReadIn :: [FilePath] -> FilePath -> T.Text -> IO (Either Failure (SourceMap, Program Ast.TopLevelStat))
loadStageReadIn dirs path src = loadStageWith (loadModuleTextIn dirs) path src

loadStageWith ::
     (FilePath -> T.Text -> IO (Either LoadError (Program Ast.TopLevelStat)))
  -> FilePath
  -> T.Text
  -> IO (Either Failure (SourceMap, Program Ast.TopLevelStat))
loadStageWith loader path src = loader path src >>= \case
  Left err -> pure (Left (loadFailure path src err))
  Right program -> pure (Right (sourcesFor path src program, program))

-- | Every file of a loaded program, with the entry source the loader was
--   handed, so a diagnostic can quote any of them.
sourcesFor :: FilePath -> T.Text -> Program Ast.TopLevelStat -> SourceMap
sourcesFor path src program =
  foldl' (\sm (p, t) -> insertSource (T.pack p) t sm)
    (insertSource (T.pack path) src emptySourceMap)
    (fileSources path src program)

-- | The same files as pairs, for a caller that has to hand the text back to an
--   editor rather than render it.
fileSources :: FilePath -> T.Text -> Program Ast.TopLevelStat -> [(FilePath, T.Text)]
fileSources path src program = (path, src) : progSources program

-- | Apply the project's foreign policy after loading and before elaboration.
--   The caller passes 'Nothing' only where no policy was configured, such as
--   an editor test walking the front end directly.
checkForeignLoaded ::
     Maybe ForeignPolicy
  -> SourceMap
  -> Program Ast.TopLevelStat
  -> Either Failure ()
checkForeignLoaded Nothing _ _ = Right ()
checkForeignLoaded (Just policy) sources program =
  case checkForeignProgram policy program of
    [] -> Right ()
    errors -> Left $ failureFromDiagnostics 3 sources
      [ (diagnostic SevError Nothing (ferMessage e)) {
          diagLabels = [primaryLabel (ferSpan e) ""]
        , diagNotes = ferNotes e
        }
      | e <- errors
      ]

-- | The failure of the loader, as a diagnostic.  A parse failure arrives
--   already rendered, so its code and message are read back from the header the
--   parser wrote; every other load failure is one message and its span.
loadFailure :: FilePath -> T.Text -> LoadError -> Failure
loadFailure path src err =
  failureFromDiagnostics 3 sources (loadDiagnostics err)
  where
    sources = insertSource (T.pack path) src emptySourceMap

elaborateStage :: SourceMap -> Program Ast.TopLevelStat -> IO (Either Failure (Program Types.TopLevelStat))
elaborateStage sources program =
  pure $ case evalState (runExceptT (elaborateProgram program)) initialElabState of
    Left err -> Left $ failureFromDiagnostics 3 sources
      [diagnostic SevError Nothing (pretty err)]
    Right elaborated -> Right elaborated

inferStage :: SourceMap -> Program Types.TopLevelStat -> IO (Either Failure (Program TypedIR.TopLevelStat))
inferStage sources elaborated =
  pure $ case inferStageDiagnostics elaborated of
    Left ds -> Left (failureFromDiagnostics 3 sources ds)
    Right inferred -> Right inferred

-- | One front end run, keeping the checked programs so an editor can walk
--   them.  The server needs the same pipeline the CLI uses; this is that
--   pipeline without the interpretation and without rendering failures into
--   text first.
data Frontend = Frontend
  { frontElaborated :: Program Types.TopLevelStat
  , frontTyped      :: Program TypedIR.TopLevelStat
  , frontProgram    :: Program Ast.TopLevelStat
  , frontSources    :: [(FilePath, T.Text)]
  }

-- | A front end failure as structured diagnostics, with the rendered text the
--   command line would print kept alongside for @check@ and @run@.
data FrontendFailure = FrontendFailure
  { frontFailureCode        :: Int
  , frontFailureDiagnostics :: [Diagnostic]
  , frontFailureText        :: String
  , frontFailureSources     :: [(FilePath, T.Text)]
  }

frontendSource :: FilePath -> T.Text -> IO (Either FrontendFailure Frontend)
frontendSource = frontendSourceIn []

-- | 'frontendSource' with the project's module directories.
frontendSourceIn :: [FilePath] -> FilePath -> T.Text -> IO (Either FrontendFailure Frontend)
frontendSourceIn = frontendSourceInWith Nothing

-- | 'frontendSourceIn' with the project's foreign policy.
frontendSourceInPolicy ::
     ForeignPolicy
  -> [FilePath]
  -> FilePath
  -> T.Text
  -> IO (Either FrontendFailure Frontend)
frontendSourceInPolicy policy = frontendSourceInWith (Just policy)

frontendSourceInWith ::
     Maybe ForeignPolicy
  -> [FilePath]
  -> FilePath
  -> T.Text
  -> IO (Either FrontendFailure Frontend)
frontendSourceInWith foreignPolicy dirs path src =
  loadModuleTextIn dirs path src >>= \case
    Left err -> pure $ Left $ frontLoadFailure path src err
    Right program ->
      let sources = sourcesFor path src program
          sourcePairs = fileSources path src program
          failWith ds = Left $ FrontendFailure 3 ds (T.unpack (renderDiagnostics sources ds)) sourcePairs
      in case checkForeignLoaded foreignPolicy sources program of
        Left failure ->
          let ds = maybe [] snd (failureDiagnostics failure)
          in pure $ Left $ FrontendFailure 3 ds (failureText failure) sourcePairs
        Right () -> case elaborateProgramDiagnostics program of
          Left ds -> pure (failWith ds)
          Right elaborated -> case inferStageDiagnostics elaborated of
            Left ds -> pure (failWith ds)
            Right typed -> pure $ Right $ Frontend elaborated typed program sourcePairs

frontLoadFailure :: FilePath -> T.Text -> LoadError -> FrontendFailure
frontLoadFailure path src err =
  FrontendFailure 3 (loadDiagnostics err) (failureText (loadFailure path src err))
    [(path, src)]

loadDiagnostics :: LoadError -> [Diagnostic]
loadDiagnostics err
  -- The parser rendered a full diagnostic for the command line.  Split its
  -- header back into code and message; the editor draws the source line and
  -- the caret itself, from the label below.
  | "error" `T.isPrefixOf` leMessage err =
      let header = T.takeWhile (/= '\n') (leMessage err)
          (code, message) = parseHeader header
      in [(diagnostic SevError code message) {
            diagNotes = leNotes err
          , diagLabels = [primaryLabel (leSpan err) "" | not (isNoSpan (leSpan err))]
          }]
  | otherwise =
      [(diagnostic SevError Nothing (leMessage err)) {
          diagNotes = leNotes err
        , diagLabels = [primaryLabel (leSpan err) "" | not (isNoSpan (leSpan err))]
        }]
  where
    -- The parser renders `error[E0013]: message`; the editor shows the code
    -- and the message in its own fields and draws the caret from the label, so
    -- the quoted source below the header is redundant here.
    parseHeader header =
      case T.breakOn "]" header of
        (before, rest)
          | "[" `T.isInfixOf` before
          , "error[" `T.isPrefixOf` before ->
              let code = T.drop 1 (T.dropWhile (/= '[') before)
                  message = T.dropWhile (\c -> c == ']' || c == ':' || c == ' ') rest
              in (Just code, message)
        _ -> case T.breakOn ":" header of
          (_, rest) | T.null rest -> (Nothing, header)
          (_, rest) -> (Nothing, T.strip (T.drop 1 rest))

elaborateProgramDiagnostics ::
     Program Ast.TopLevelStat
  -> Either [Diagnostic] (Program Types.TopLevelStat)
elaborateProgramDiagnostics program =
  case evalState (runExceptT (elaborateProgram program)) initialElabState of
    Left err -> Left [diagnostic SevError Nothing (pretty err)]
    Right elaborated -> Right elaborated

inferStageDiagnostics ::
     Program Types.TopLevelStat
  -> Either [Diagnostic] (Program TypedIR.TopLevelStat)
inferStageDiagnostics elaborated =
  case evalTypeCheckM (inferProgram [] elaborated) (TypeCheckState (0, 0, 0) 0 [] [] mempty) of
    Left (stack, err) ->
      Left [errorDiagnosticWith (innermost stack) (errorCode err) (pretty err) stack]
    Right inferred -> Right inferred

interpFailure :: SourceMap -> InterpError -> Failure
interpFailure sources err = failureFromDiagnostics 1 sources
  [ (diagnostic SevError (errorCodeOf err) (pretty err)) {
      diagLabels = [primaryLabel (ieSpan err) ""]
    }
  ]

renderValue :: (Pretty a, Sexp a) => OutputFormat -> a -> String
renderValue FormatPretty = T.unpack . pretty
renderValue FormatSexp = sexp

renderLex :: OutputFormat -> [LToken] -> String
renderLex FormatPretty = T.unpack . T.unlines . map (pretty . ltToken)
renderLex FormatSexp = show

-- | 'runSource' for a program written inside a test.
--
--   The header is added when the source has none, so a test shows only the
--   part it is about; the preamble goes on the first line, which keeps the
--   line numbers of the test's own body as written.
runSourceWithInput :: FilePath -> String -> T.Text -> IO (Either String String)
runSourceWithInput path input src = runSource path input (withModuleHeader src)

-- | Put @module Main@ and a native import in front of a source that has no
--   header.
--
--   A test keeps a small program next to its assertion, and repeating the
--   header in every one of them would hide the program under boilerplate.  The
--   header goes on the first line and the program follows on the same line, so
--   the line numbers a test quotes for its own body do not move.
--
--   The native import is part of the preamble because a module sees only the
--   native modules it imported: a test that says @say@ wants the names of
--   @Output@, and spelling the whole native scope is what @import @native@ is
--   for.  A test about imports writes its own header instead.
withModuleHeader :: T.Text -> T.Text
withModuleHeader src
  | startsWithHeader src = src
  | otherwise = T.concat ["module Main ", nativePreamble, src]

-- | The native names every test preamble brings unqualified.  `import @native`
--   itself is qualified-only now, so the preamble names each native module and
--   asks for its exports unqualified; the whole preamble stays on the first
--   line so the test body keeps its own line numbers.
nativePreamble :: T.Text
nativePreamble = T.concat
  [ preambleLine m
  | m <- moduleNames
  ]
  where
    -- Bytes, File, Net and Process take names that the standard-library
    -- wrappers also export; a test that uses those native names imports the
    -- module it means itself.  Time only adds `ms`/`sleep` here, because the
    -- wrapper exports the other clocks under the same names.
    preambleLine m = case m of
      "Bytes" -> ""
      "File" -> ""
      "Net" -> ""
      "Process" -> ""
      "Time" -> "import @native Time [ms sleep] "
      -- `Strings` and `Arrays` both export `length`.  Tests keep the string
      -- one under its plain name and alias the array one, so a test body can
      -- name both without an `as` list of its own.
      "Arrays" ->
        "import @native Arrays [head tail empty length as array_length map \
        \filter any all foldl foldr concat zip at take drop prepend append] "
      _ -> T.concat ["import @native ", m, " [_] "]

-- | Does the source already declare its module?  Leading blank lines and the
--   @//|@ comments the examples start with are skipped, because the header is
--   the first thing the grammar wants to see, not the first line.
startsWithHeader :: T.Text -> Bool
startsWithHeader src = "module" `T.isPrefixOf` T.stripStart (stripLeadComments src)

-- | Drop the whole-line @//|@ comments at the top of a source.
stripLeadComments :: T.Text -> T.Text
stripLeadComments src =
  case T.lines src of
    [] -> src
    ls -> T.intercalate "\n" (go ls)
  where
    go (l : rest)
      | "//|" `T.isPrefixOf` T.stripStart l = go rest
      | T.null (T.strip l) = go rest
      | otherwise = l : rest
    go [] = []

-- | Run an action with @stdin@ reading from the given string.
withStdin :: String -> IO a -> IO a
withStdin input action
  | null input = action
  | otherwise = do
      tmp <- getTemporaryDirectory
      (path, h) <- openTempFile tmp "marran-in.txt"
      hPutStr h input
      hSetEncoding h utf8
      hClose h
      hin <- openFile path ReadMode
      saved <- hDuplicate stdin
      hDuplicateTo hin stdin
      -- Windows will not delete the file while a duplicate of it is still the
      -- process's standard input, so the console is restored before cleanup.
      result <- action `finally` hDuplicateTo saved stdin
      hClose saved
      hClose hin
      removeFile path
      pure result

-- | Run an action with @stdout@ redirected to a temporary file and return what
--   was written to it, together with the action's result.
captureStdoutWith :: IO a -> IO (a, String)
captureStdoutWith action = do
  tmp <- getTemporaryDirectory
  (path, h) <- openTempFile tmp "marran-out.txt"
  let cleanup = do
        hClose h
        r <- try (removeFile path) :: IO (Either IOError ())
        either (const (pure ())) pure r
  bracket (hDuplicate stdout) (\saved -> hDuplicateTo saved stdout >> hClose saved) $ \saved ->
    (do hDuplicateTo h stdout
        hSetEncoding stdout utf8
        hSetBuffering stdout LineBuffering
        result <- action
        hFlush stdout
        hDuplicateTo saved stdout
        hSeek h AbsoluteSeek 0
        out <- T.unpack <$> TIO.hGetContents h
        pure (result, out))
      `finally` cleanup

-- | Run the whole suite; returns 'True' when every check passes.
runSuite :: IO Bool
runSuite = do
  setEnv "MARRAN_CHECK_EVENTS" "1"
  putStrLn "Programs:"
  results <- mapM check cases
  rejectedOk <- checkRejected
  let failures = [ n | (n, ok) <- results, not ok ]
                  ++ [ rejectedProgram | not rejectedOk ]
      total = length cases + 1
  putStrLn ""
  if null failures
    then putStrLn $ "All " ++ show total ++ " programs behave as expected."
    else putStrLn $ "FAILED: " ++ intercalate ", " failures
  pure (null failures)

check :: Case -> IO (FilePath, Bool)
check (name, expected) = do
  r <- runProgram name
  let (ok, printed, note) = case r of
        Left err  -> (False, [] :: [String], take 300 err)
        Right out ->
          let ls = lines out
              violations = filter ("EVENT-VIOLATION" `isPrefixOf`) ls
              printed' = filter (not . isReportLine) ls
          in (null violations && printed' == expected, printed', intercalate "; " violations)
  putStrLn $ concat
    [ "  ", pad name
    , if ok then "ok  " else "FAILED"
    , " expected " ++ show expected
    , ", got " ++ show printed
    ]
  if null note then pure () else putStrLn $ "    " ++ note
  pure (name, ok)

checkRejected :: IO Bool
checkRejected = do
  r <- runProgram rejectedProgram
  let ok = case r of
        Left err -> "Read" `isInfixOf` err
        Right _  -> False
  putStrLn $ "  " ++ pad rejectedProgram
    ++ (if ok then "rejected, as intended" else "FAILED")
  case r of
    Left err | not ok -> putStrLn $ "    " ++ take 400 err
    Right out         -> putStrLn $ "    output: " ++ take 400 out
    _                 -> pure ()
  pure ok

-- | Lines of the interpreter's own report, not of the program.
isReportLine :: String -> Bool
isReportLine l = "EVENTS:" `isPrefixOf` l || "EVENT-VIOLATION" `isPrefixOf` l

pad :: String -> String
pad s = s ++ replicate (max 1 (18 - length s)) ' '
