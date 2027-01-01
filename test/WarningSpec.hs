{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Opt-in unused-name warnings: what each group reports, where it points,
--   and how the command line and language server expose the settings.
module WarningSpec (warningSpec) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (isDigit)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Clock (getMonotonicTime)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , findExecutable
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  , withCurrentDirectory
  )
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.IO
  ( Handle
  , hClose
  , hFlush
  , hSetBinaryMode
  , hWaitForInput
  , openTempFile
  )
import System.Process
  ( CreateProcess(..)
  , ProcessHandle
  , StdStream(..)
  , createProcess
  , getProcessExitCode
  , proc
  , readCreateProcessWithExitCode
  , terminateProcess
  )
import Test.Hspec

import qualified Language.LSP.Protocol.Types as L

import Config (WarningSettings(..), allWarningsOff)
import ErrorContext (Diagnostic(..), Label(..), Severity(..))
import Span (Span(..))
import Suite (Frontend(..), FrontendFailure(..), frontendSource, frontendSourceIn)
import qualified Warnings

warningSpec :: Spec
warningSpec = describe "unused warnings" $ do
  describe "settings" settingsSpec
  describe "bindings" bindingsSpec
  describe "parameters" parametersSpec
  describe "patterns" patternsSpec
  describe "declarations" declarationsSpec
  describe "effect operations" effectOperationsSpec
  describe "effects" effectsSpec
  describe "imports" importsSpec
  describe "type variables" typeVariablesSpec
  describe "constructors" constructorsSpec
  describe "fields" fieldsSpec
  describe "command line" commandSpec
  describe "language server" serverSpec

-- ---------------------------------------------------------------------------
-- Helpers

warningsOf :: WarningSettings -> T.Text -> IO [Diagnostic]
warningsOf settings src = frontendSource "main.marr" src >>= \case
  Left failure -> do
    expectationFailure ("fixture did not type-check: " <> frontFailureText failure)
    pure []
  Right front -> pure (Warnings.warningDiagnostics settings (frontProgram front))

warningsForFile :: WarningSettings -> FilePath -> T.Text -> IO [Diagnostic]
warningsForFile settings path src = frontendSourceIn [] path src >>= \case
  Left failure -> do
    expectationFailure ("fixture did not type-check: " <> frontFailureText failure)
    pure []
  Right front -> pure (Warnings.warningDiagnostics settings (frontProgram front))

warningRows :: [Diagnostic] -> [(T.Text, Int, Int, Int)]
warningRows = warningRowsFor "main.marr"

warningRowsFor :: FilePath -> [Diagnostic] -> [(T.Text, Int, Int, Int)]
warningRowsFor file ds =
  [ (diagMessage d, spanStartLine sp, spanStartColumn sp, spanEndColumn sp)
  | d <- ds
  , Label { labelSpan = sp } <- take 1 (diagLabels d)
  , T.pack file == spanFile sp
  ]

assertWarnings :: WarningSettings -> T.Text -> [(T.Text, Int, Int, Int)] -> Expectation
assertWarnings settings src expected = do
  ds <- warningsOf settings src
  warningRows ds `shouldBe` expected

messagesOf :: WarningSettings -> T.Text -> IO [T.Text]
messagesOf settings src = map diagMessage <$> warningsOf settings src

writeSource :: FilePath -> T.Text -> IO ()
writeSource path src = do
  createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path (TE.encodeUtf8 src)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "marran-warnings-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removePathForcibly path

withExe :: (FilePath -> IO ()) -> IO ()
withExe action = do
  fromEnv <- lookupEnv "MARRAN_EXE"
  found <- case fromEnv of
    Just path -> pure (Just path)
    Nothing -> findExecutable "marran"
  case found of
    Nothing -> pendingWith "set MARRAN_EXE to a built marran to run the command tests"
    Just path -> action path

-- ---------------------------------------------------------------------------
-- Settings

settingsSpec :: Spec
settingsSpec = describe "defaults and opt-in groups" $ do
  let src = T.unlines
        [ "module Main"
        , ""
        , "funct main (unused Int) : () ="
        , "  val dead = 1;"
        , "  ()"
        ]
  it "reports nothing when every group is off" $ do
    ds <- warningsOf allWarningsOff src
    ds `shouldBe` []

  it "reports only the enabled group" $ do
    ds <- warningsOf allWarningsOff { warnParameters = True } src
    map diagMessage ds `shouldBe` ["unused parameter `unused`"]

    ds' <- warningsOf allWarningsOff { warnBindings = True } src
    map diagMessage ds' `shouldBe` ["unused binding `dead`"]

  it "uses warning severity, no code and a primary label" $ do
    ds <- warningsOf allWarningsOff { warnBindings = True } src
    case ds of
      [d] -> do
        diagSeverity d `shouldBe` SevWarning
        diagCode d `shouldBe` Nothing
        map labelPrimary (diagLabels d) `shouldBe` [True]
      _ -> expectationFailure ("expected one warning, got " <> show (length ds))

-- ---------------------------------------------------------------------------
-- bindings

bindingsSpec :: Spec
bindingsSpec = describe "local bindings" $
  it "reports unused val, var, imm and let bindings at their names" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "funct main () : {Var} () ="
          , "  val used = 1;"
          , "  val unused = 2;"
          , "  var changed = 3;"
          , "  imm frozen = 4;"
          , "  let bound = used in bound;"
          , "  let loose = used in ();"
          , "  ()"
          ]
        expected =
          [ ("unused binding `unused`", 5, 7, 13)
          , ("unused binding `changed`", 6, 7, 14)
          , ("unused binding `frozen`", 7, 7, 13)
          , ("unused binding `loose`", 9, 7, 12)
          ]
    assertWarnings allWarningsOff { warnBindings = True } src expected

-- ---------------------------------------------------------------------------
-- parameters

parametersSpec :: Spec
parametersSpec = describe "function, lambda and handler parameters" $
  it "reports unused parameters and the then-binding" $ do
    let src = T.unlines
          [ "module Main"
          , "import @native Conv [show] import @native Output [sayn]"
          , ""
          , "effect Ask"
          , "  ask : Int -> Int"
          , "end"
          , ""
          , "funct f (used Int) (unused Int) : Int = used"
          , ""
          , "funct main () : {Output} () ="
          , "  val lam = {(a Int) (b Int) : Int = a};"
          , "  sayn (show (lam 1 2));"
          , "  sayn (under Ask to ask 1 handle | ask n => 0 | then t => 1)"
          ]
        expected =
          [ ("unused parameter `unused`", 8, 21, 27)
          , ("unused parameter `b`", 11, 23, 24)
          , ("unused parameter `n`", 13, 41, 42)
          , ("unused parameter `t`", 13, 55, 56)
          ]
    assertWarnings allWarningsOff { warnParameters = True } src expected

-- ---------------------------------------------------------------------------
-- patterns

patternsSpec :: Spec
patternsSpec = describe "match and as patterns" $ do
  it "reports unused names bound by a match pattern" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "funct main () : () ="
          , "  match (1, 2) to | (a, b) as whole => ()"
          ]
        expected =
          [ ("unused pattern `a`", 4, 22, 23)
          , ("unused pattern `b`", 4, 25, 26)
          , ("unused pattern `whole`", 4, 31, 36)
          ]
    assertWarnings allWarningsOff { warnPatterns = True } src expected

  it "reports an alias shared by alternative patterns once" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "funct same (n Int) : Boolean ="
          , "  match (n) to"
          , "  | 1 2 3 as small => true"
          , "  | _ => false"
          , ""
          , "funct main () : () = ()"
          ]
    assertWarnings allWarningsOff { warnPatterns = True } src
      [("unused pattern `small`", 5, 14, 19)]

-- ---------------------------------------------------------------------------
-- declarations

declarationsSpec :: Spec
declarationsSpec = describe "declarations and visibility" $ do
  it "reports unused types, functions, enums, rows and effects" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "type Unused = Int"
          , "type Used = Int"
          , "enum Color | Red | Blue"
          , "row UnusedRow = {Output}"
          , "effect UnusedEff"
          , "  ping : Int -> Int"
          , "end"
          , ""
          , "funct usedType (x Used) : Used = x"
          , "funct dead () : Int = 1"
          , "funct main () : Int = usedType 0"
          ]
        expected =
          [ ("unused declaration `Unused`", 3, 6, 12)
          , ("unused declaration `Color`", 5, 6, 11)
          , ("unused declaration `UnusedRow`", 6, 5, 14)
          , ("unused declaration `UnusedEff`", 7, 8, 17)
          , ("unused declaration `dead`", 12, 7, 11)
          ]
    assertWarnings allWarningsOff { warnDeclarations = True } src expected

  it "treats explicit exports as used and hidden declarations as unused" $ do
    let src = T.unlines
          [ "module Lib [kept]"
          , "funct kept () : Int = 1"
          , "funct hidden () : Int = 2"
          ]
    messagesOf allWarningsOff { warnDeclarations = True } src
      `shouldReturn` ["unused declaration `hidden`"]

  it "treats every declaration in a library without an export list as used" $ do
    let src = T.unlines
          [ "module Lib"
          , "funct one () : Int = 1"
          , "funct two () : Int = 2"
          ]
    messagesOf allWarningsOff { warnDeclarations = True } src
      `shouldReturn` []

  it "keeps only declarations reachable from main in module Main" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "funct helper () : Int = 1"
          , "funct dead () : Int = 2"
          , "funct main () : Int = helper ()"
          ]
    messagesOf allWarningsOff { warnDeclarations = True } src
      `shouldReturn` ["unused declaration `dead`"]

-- ---------------------------------------------------------------------------
-- effect operations

effectOperationsSpec :: Spec
effectOperationsSpec = describe "effect operations" $
  it "reports an operation declared in an effect and never used by the file" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "effect Ask"
          , "  ask : Int -> Int;"
          , "  never : Int -> Int"
          , "end"
          , ""
          , "funct main () : {Ask} Int = ask 1"
          ]
    assertWarnings allWarningsOff { warnEffectOperations = True } src
      [("unused effect operation `never`", 5, 3, 8)]

-- ---------------------------------------------------------------------------
-- effects

effectsSpec :: Spec
effectsSpec = describe "declared effect rows" $ do
  it "reports a concrete effect the body does not perform, even when exported" $ do
    let src = T.unlines
          [ "module Lib [loud]"
          , ""
          , "effect Ask"
          , "  ask : Int -> Int"
          , "end"
          , ""
          , "funct apply (f `A -> `R `B) (x `A) : `R `B = f x"
          , ""
          , "funct loud () : {Output} () = ()"
          , ""
          , "funct handles () : {} Int = under Ask to ask 1 handle | ask n => resume n"
          , ""
          , "funct uses () : {Ask} Int = ask 1"
          , ""
          , "funct poly {E} () : {E} () = ()"
          ]
    assertWarnings allWarningsOff { warnEffects = True } src
      [("unused effect `Output`", 9, 18, 24)]

  it "skips main" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "funct main () : {Output} () = ()"
          ]
    messagesOf allWarningsOff { warnEffects = True } src
      `shouldReturn` []

-- ---------------------------------------------------------------------------
-- imports

helperModule :: T.Text
helperModule = T.unlines
  [ "module Helper [funct thing funct other enum Color Red Blue]"
  , ""
  , "funct thing (x Int) : Int = x"
  , "funct other (x Int) : Int = x"
  , ""
  , "enum Color"
  , "  | Red"
  , "  | Blue"
  ]

warningsInProject :: WarningSettings -> [(FilePath, T.Text)] -> T.Text -> IO [Diagnostic]
warningsInProject settings files mainSrc = withTempDir $ \dir ->
  withCurrentDirectory dir $ do
    mapM_ (\(path, src) -> writeSource path src) files
    warningsForFile settings "main.marr" mainSrc

importsSpec :: Spec
importsSpec = describe "imported names and modules" $ do
  it "reports an unused explicit import at its local spelling" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import @native Numbers [+ ]"
          , "import helper [funct thing as t funct other enum Color Red Blue]"
          , ""
          , "funct main () : Int = + (t 1) (match Red to | #Red => 1 | #Blue => 2)"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    warningRows ds `shouldBe` [("unused import `other`", 3, 39, 44)]

  it "reports an unused alias at the alias name" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import helper [funct thing as unused_alias]"
          , "funct main () : Int = 0"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    warningRows ds `shouldBe` [("unused import `unused_alias`", 2, 31, 43)]

  it "reports an unused whole-module import at the module token" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import helper"
          , "funct main () : Int = 0"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    warningRows ds `shouldBe` [("unused import `helper`", 2, 8, 14)]

  it "counts an enum import used when one of its constructors is used" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import helper [enum Color funct Red funct Blue]"
          , ""
          , "funct main () : Color = Red"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    warningRows ds `shouldBe` [("unused import `Blue`", 2, 43, 47)]

  it "accepts a whole-module import used through a qualified name" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import @native Numbers [+]"
          , "import helper"
          , ""
          , "funct main () : Int = + (helper::thing 1) 0"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    ds `shouldBe` []

  it "accepts a module alias used through the alias" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import helper as h"
          , ""
          , "funct main () : Int = h::thing 1"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    ds `shouldBe` []

  it "accepts a qualified name used as a backtick infix operator" $ do
    let helper = T.unlines
          [ "module Helper [funct combine]"
          , ""
          , "funct combine (x Int) (y Int) : Int = x"
          ]
        mainSrc = T.unlines
          [ "module Main"
          , "import helper"
          , ""
          , "funct main (x Int) : Int = x `helper::combine` 0"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helper)] mainSrc
    ds `shouldBe` []

  it "accepts a module alias used as a backtick infix operator" $ do
    let helper = T.unlines
          [ "module Helper [funct combine]"
          , ""
          , "funct combine (x Int) (y Int) : Int = x"
          ]
        mainSrc = T.unlines
          [ "module Main"
          , "import helper as h"
          , ""
          , "funct main (x Int) : Int = x `h::combine` 0"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helper)] mainSrc
    ds `shouldBe` []

  it "accepts a wildcard import used through a qualified name" $ do
    let mainSrc = T.unlines
          [ "module Main"
          , "import helper [_]"
          , ""
          , "funct main () : Int = helper::thing 1"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] mainSrc
    ds `shouldBe` []

  it "skips bare @native and reports an unused native name" $ do
    let bare = T.unlines
          [ "module Main"
          , "import @native"
          , "funct main () : Int = 0"
          ]
        named = T.unlines
          [ "module Main"
          , "import @native Numbers [+]"
          , "funct main () : Int = 0"
          ]
    ds <- warningsOf allWarningsOff { warnImports = True } bare
    ds `shouldBe` []
    ds' <- warningsOf allWarningsOff { warnImports = True } named
    map diagMessage ds' `shouldBe` ["unused import `+`"]

  it "counts an import that the module re-exports as used" $ do
    let src = T.unlines
          [ "module Lib [funct t]"
          , "import helper [funct thing as t]"
          ]
    ds <- warningsInProject allWarningsOff { warnImports = True }
      [("helper.marr", helperModule)] src
    ds `shouldBe` []

-- ---------------------------------------------------------------------------
-- type variables

typeVariablesSpec :: Spec
typeVariablesSpec = describe "type, effect and row parameters" $
  it "reports unused parameters and accepts used effect parameters" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "type Pair [A B] = (A, B)"
          , "enum Box [T] | Empty | Full (val v T)"
          , "enum Phantom [U] | One"
          , "funct pick [X Y] (x X) : X = x"
          , "funct effs {E | R} () : () = ()"
          , "funct effUse {E} () : {E} () = ()"
          , "funct main () : () = ()"
          ]
        expected =
          [ ("unused type variable `U`", 5, 15, 16)
          , ("unused type variable `Y`", 6, 15, 16)
          , ("unused type variable `E`", 7, 13, 14)
          , ("unused type variable `R`", 7, 17, 18)
          ]
    assertWarnings allWarningsOff { warnTypeVariables = True } src expected

-- ---------------------------------------------------------------------------
-- constructors

constructorsSpec :: Spec
constructorsSpec = describe "enum constructors" $ do
  it "reports constructors not used by reachable declarations" $ do
    let src = T.unlines
          [ "module Main"
          , ""
          , "enum Color | Red | Green | Blue"
          , ""
          , "funct onlyRed () : Color = Red"
          , ""
          , "funct main () : Color = onlyRed ()"
          ]
    assertWarnings allWarningsOff { warnConstructors = True } src
      [ ("unused constructor `Green`", 3, 20, 25)
      , ("unused constructor `Blue`", 3, 28, 32)
      ]

  it "treats constructors exported by name or with their enum as used" $ do
    let withType = T.unlines
          [ "module Lib [Color]"
          , "enum Color | Red | Green | Blue"
          ]
        withCtor = T.unlines
          [ "module Lib [Red]"
          , "enum Color | Red | Green | Blue"
          ]
    ds <- warningsOf allWarningsOff { warnConstructors = True } withType
    ds `shouldBe` []
    messagesOf allWarningsOff { warnConstructors = True } withCtor
      `shouldReturn`
        [ "unused constructor `Green`"
        , "unused constructor `Blue`"
        ]

-- ---------------------------------------------------------------------------
-- fields

fieldsSpec :: Spec
fieldsSpec = describe "record fields and record-pattern bindings" $
  it "reports fields unused by access, update or destructuring" $ do
    let src = T.unlines
          [ "module Main"
          , "import @native Conv [show] import @native Output [sayn]"
          , ""
          , "type P = #{val used Int; val unused Int}"
          , "type Q = #{val onlyType Int}"
          , "type R = #{val updated Int; val dropped Int}"
          , ""
          , "funct useUpdated (rr R) : R = #{rr | val updated = 3}"
          , ""
          , "funct main () : {Output} () ="
          , "  val p = #{val used = 1; val unused = 2};"
          , "  sayn p@used;"
          , "  val r = #{val dest = 1; val dead = 2};"
          , "  let #{val dest; val dead} = r in sayn dest;"
          , "  val q = #{val built = 3};"
          , "  val rr = #{val updated = 1; val dropped = 2};"
          , "  useUpdated rr;"
          , "  ()"
          ]
        expected =
          [ ("unused field `unused`", 4, 30, 36)
          , ("unused field `onlyType`", 5, 16, 24)
          , ("unused field `dropped`", 6, 33, 40)
          , ("unused field `unused`", 11, 31, 37)
          , ("unused field `dead`", 14, 23, 27)
          , ("unused field `built`", 15, 17, 22)
          , ("unused field `dropped`", 16, 35, 42)
          ]
    assertWarnings allWarningsOff { warnFields = True } src expected

-- ---------------------------------------------------------------------------
-- command line

warningSource :: T.Text
warningSource = T.unlines
  [ "module Main"
  , ""
  , "funct main () : () ="
  , "  val unused = 1;"
  , "  ()"
  ]

runCli :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
runCli = runCliWith []

runCliWith :: [(String, String)] -> FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
runCliWith extra exe dir args = do
  base <- getEnvironment
  let childEnv =
        [ (key, value)
        | (key, value) <- base
        , key /= "MARR_CONFIG"
        , key /= "XDG_CONFIG_HOME"
        ] <> [("XDG_CONFIG_HOME", dir </> "xdg")] <> extra
  readCreateProcessWithExitCode
    (proc exe args) { cwd = Just dir, env = Just childEnv } ""

hasWarning :: String -> Bool
hasWarning err = "warning: unused binding `unused`" `isInfixOf` err

commandSpec :: Spec
commandSpec = describe "check, run, test and build" $ do
  it "prints warnings to stderr and keeps check's stdout and exit code" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file warningSource
      (code, out, err) <- runCli exe dir ["--warn", "unused.bindings", "check", file]
      code `shouldBe` ExitSuccess
      out `shouldBe` ""
      err `shouldSatisfy` hasWarning
      err `shouldSatisfy` ("warning: " `isInfixOf`)

  it "reads settings from marr.av and lets --no-warn override them" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file warningSource
      writeSource (dir </> "marr.av") (T.unlines
        [ "warnings {"
        , "  unused { bindings true }"
        , "}"
        ])
      (code, _, err) <- runCli exe dir ["check", file]
      code `shouldBe` ExitSuccess
      err `shouldSatisfy` hasWarning
      (code2, _, err2) <- runCli exe dir
        ["--no-warn", "unused.bindings", "check", file]
      code2 `shouldBe` ExitSuccess
      err2 `shouldBe` ""

  it "builds a UTF-8 source when the locale is not UTF-8" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file (T.unlines
        [ "module Main"
        , ""
        , "//| café"
        , "funct main () : () ="
        , "  ()"
        ])
      (code, _, err) <- runCliWith [("LC_ALL", "C")] exe dir ["build", file]
      code `shouldBe` ExitSuccess
      err `shouldBe` ""

  it "prints warnings for build, run and test with unchanged exit codes" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file warningSource
      (codeB, outB, errB) <- runCli exe dir ["--warn=unused.bindings", "build", file]
      codeB `shouldBe` ExitSuccess
      outB `shouldSatisfy` ("declarations:" `isInfixOf`)
      errB `shouldSatisfy` hasWarning
      (codeR, outR, errR) <- runCli exe dir ["--warn", "unused.bindings", "run", file]
      codeR `shouldBe` ExitSuccess
      outR `shouldSatisfy` ("(done)" `isInfixOf`)
      errR `shouldSatisfy` hasWarning
      (codeT, outT, errT) <- runCli exe dir ["--warn", "unused.bindings", "test", file]
      codeT `shouldBe` ExitSuccess
      outT `shouldSatisfy` ("(done)" `isInfixOf`)
      errT `shouldSatisfy` hasWarning

  it "leaves dump untouched and prints no warnings" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file warningSource
      (code, out, err) <- runCli exe dir
        ["--warn", "unused.bindings", "dump", "parse", "--format", "pretty", file]
      code `shouldBe` ExitSuccess
      out `shouldSatisfy` (not . null)
      err `shouldBe` ""

  it "reports an unknown warning group with E0022 and exit code 2" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file warningSource
      (code, _, err) <- runCli exe dir ["--warn", "unused.nope", "check", file]
      code `shouldBe` ExitFailure 2
      err `shouldSatisfy` ("E0022" `isInfixOf`)

-- ---------------------------------------------------------------------------
-- language server

serverSpec :: Spec
serverSpec = describe "marr.av warning settings" $ do
  it "publishes warnings with severity Warning and tag Unnecessary" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
          uri = fileUri file
      writeSource file warningSource
      writeSource (dir </> "marr.av") (T.unlines
        [ "warnings {"
        , "  unused { bindings true }"
        , "}"
        ])
      withLsp exe dir $ \hin hout -> do
        startSession hin hout dir
        sendJSON hin (didOpen uri warningSource)
        frame <- waitFor hout 120 $ \body ->
          has "textDocument/publishDiagnostics" body
            && has "unused binding `unused`" body
        frame `shouldSatisfy` isJust
        case frame of
          Nothing -> pure ()
          Just body -> do
            body `shouldSatisfy` has "\"severity\":2"
            body `shouldSatisfy` has "\"tags\":[1]"
            body `shouldSatisfy` has "\"source\":\"marran\""
        sendJSON hin (didChange uri clearSource)
        cleared <- waitFor hout 120 $ \body ->
          has "textDocument/publishDiagnostics" body
            && has "\"diagnostics\":[]" body
        cleared `shouldSatisfy` isJust
        shutdownServer hin hout

  it "publishes no warnings when marr.av leaves the group off" $
    withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
          uri = fileUri file
      writeSource file warningSource
      withLsp exe dir $ \hin hout -> do
        startSession hin hout dir
        sendJSON hin (didOpen uri warningSource)
        frame <- waitFor hout 120 $ \body ->
          has "textDocument/publishDiagnostics" body
            && has "\"diagnostics\":[]" body
        frame `shouldSatisfy` isJust
        shutdownServer hin hout

clearSource :: T.Text
clearSource = T.unlines
  [ "module Main"
  , ""
  , "funct main () : Int ="
  , "  val used = 1;"
  , "  used"
  ]

fileUri :: FilePath -> String
fileUri = T.unpack . L.getUri . L.filePathToUri

startSession :: Handle -> Handle -> FilePath -> IO ()
startSession hin hout dir = do
  sendJSON hin
    (concat
      [ "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{"
      , "\"processId\":null,\"rootUri\":\"", escape (fileUri dir)
      , "\",\"capabilities\":{}}}"
      ])
  initialized <- waitFor hout 40 $ \body ->
    has "\"id\":1" body && has "capabilities" body
  initialized `shouldSatisfy` isJust
  sendJSON hin "{\"jsonrpc\":\"2.0\",\"method\":\"initialized\",\"params\":{}}"

shutdownServer :: Handle -> Handle -> IO ()
shutdownServer hin hout = do
  sendJSON hin "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\",\"params\":null}"
  _ <- waitFor hout 20 (has "\"id\":2")
  sendJSON hin "{\"jsonrpc\":\"2.0\",\"method\":\"exit\",\"params\":null}"

withLsp :: FilePath -> FilePath -> (Handle -> Handle -> IO a) -> IO a
withLsp exe dir action =
  bracket start stop $ \(hin, hout, _) -> action hin hout
  where
    start = do
      (input, output, _, process) <- createProcess (proc exe ["lsp"])
        { cwd = Just dir
        , std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = Inherit
        }
      case (input, output) of
        (Just hin, Just hout) -> do
          hSetBinaryMode hin True
          hSetBinaryMode hout True
          pure (hin, hout, process)
        _ -> do
          ignoreIO (terminateProcess process)
          fail "lsp server did not get both pipes"
    stop (hin, hout, process) = do
      ignoreIO (hClose hin)
      ignoreIO (hClose hout)
      ignoreIO (terminateProcess process)
      ignoreIO (waitExit process 50)

waitExit :: ProcessHandle -> Int -> IO Bool
waitExit process remaining = do
  code <- getProcessExitCode process
  case code of
    Just _ -> pure True
    Nothing
      | remaining <= 0 -> pure False
      | otherwise -> threadDelay 10000 >> waitExit process (remaining - 1)

ignoreIO :: IO a -> IO ()
ignoreIO action = do
  _ <- try (action >> pure ()) :: IO (Either SomeException ())
  pure ()

sendJSON :: Handle -> String -> IO ()
sendJSON handle body = do
  let payload = BSC.pack body
      header = BSC.pack ("Content-Length: " ++ show (BSC.length payload) ++ "\r\n\r\n")
  BS.hPut handle header
  BS.hPut handle payload
  hFlush handle

didOpen :: String -> T.Text -> String
didOpen uri source = concat
  [ "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{"
  , "\"textDocument\":{\"uri\":\"", escape uri, "\",\"languageId\":\"marr\","
  , "\"version\":1,\"text\":\"", escape (T.unpack source), "\"}}}"
  ]

didChange :: String -> T.Text -> String
didChange uri source = concat
  [ "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didChange\",\"params\":{\"textDocument\":{\"uri\":\""
  , escape uri, "\",\"version\":2},\"contentChanges\":[{\"text\":\""
  , escape (T.unpack source), "\"}]}}"
  ]

escape :: String -> String
escape = concatMap escapeChar
  where
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar c = [c]

has :: BSC.ByteString -> BSC.ByteString -> Bool
has needle haystack = needle `BSC.isInfixOf` haystack

waitFor :: Handle -> Int -> (BSC.ByteString -> Bool) -> IO (Maybe BSC.ByteString)
waitFor handle seconds matches = do
  deadline <- deadlineIn seconds
  go deadline
  where
    go deadline = do
      now <- getMonotonicTime
      if now >= deadline
        then pure Nothing
        else do
          frame <- nextFrame handle (deadline - now)
          case frame of
            Just body | matches body -> pure (Just body)
            _ -> go deadline

deadlineIn :: Int -> IO Double
deadlineIn seconds = (+ fromIntegral seconds) <$> getMonotonicTime

nextFrame :: Handle -> Double -> IO (Maybe BSC.ByteString)
nextFrame handle seconds = do
  deadline <- (+ seconds) <$> getMonotonicTime
  header <- readHeader deadline
  case header of
    Nothing -> pure Nothing
    Just length' -> readBytes deadline length'
  where
    readHeader deadline = do
      header <- headerLength deadline 0
      case header of
        Nothing -> pure Nothing
        Just length' -> pure (Just length')

    headerLength deadline length' = do
      line <- readLine deadline
      case line of
        Nothing -> pure Nothing
        Just trimmed
          | BSC.null trimmed ->
              if length' == 0
                then headerLength deadline 0
                else pure (Just length')
          | otherwise -> headerLength deadline (maybe length' id (parseLength trimmed))

    readLine deadline = go deadline []
      where
        go limit acc = do
          byte <- nextByte limit
          case byte of
            Nothing -> pure Nothing
            Just byte'
              | byte' == '\n' -> pure (Just (stripCR (BSC.pack (reverse acc))))
              | otherwise -> go limit (byte' : acc)

    readBytes deadline count = go deadline count []
      where
        go _ 0 acc = pure (Just (BSC.pack (reverse acc)))
        go limit remaining acc = do
          byte <- nextByte limit
          case byte of
            Nothing -> pure Nothing
            Just byte' -> go limit (remaining - 1) (byte' : acc)

    nextByte deadline = do
      now <- getMonotonicTime
      if now >= deadline
        then pure Nothing
        else do
          ready <- hWaitForInput handle 0
          if ready
            then do
              byte <- BSC.hGet handle 1
              pure (if BSC.null byte then Nothing else Just (BSC.head byte))
            else threadDelay 5000 >> nextByte deadline

parseLength :: BSC.ByteString -> Maybe Int
parseLength line
  | "Content-Length:" `BSC.isPrefixOf` line =
      case BSC.dropWhile (not . isDigit) line of
        digits
          | BSC.null digits -> Nothing
          | otherwise -> case BSC.readInt digits of
              Just (n, _) -> Just n
              Nothing -> Nothing
  | otherwise = Nothing

stripCR :: BSC.ByteString -> BSC.ByteString
stripCR = BSC.dropWhileEnd (== '\r')
