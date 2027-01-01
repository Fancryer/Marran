{-# LANGUAGE OverloadedStrings #-}

module ConfigSpec (configSpec) where

import Control.Exception (finally)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  , withCurrentDirectory
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (dropTrailingPathSeparator, (</>), takeDirectory)
import System.IO (hClose, openTempFile)
import Test.Hspec

import Cli (CliOptions(..), Command(..), Engine(..), WarningToggle(..))
import Color (ColorChoice(ColorAuto))
import Config
import ForeignPolicy (ForeignLibrary(..), ForeignPolicy(..))

plain :: CliOptions
plain = CliOptions Nothing Nothing EngineTroll False ColorAuto (CommandRun Nothing []) [] []

withInput :: Maybe FilePath -> Maybe FilePath -> CliOptions
withInput config input = CliOptions config input EngineTroll False ColorAuto (CommandRun Nothing []) [] []

configSpec :: Spec
configSpec = describe "configuration" $ do
  registrySpec

  describe "unused warnings" $ do
    it "defaults every warning group to off" $
      allWarningsOff `shouldBe`
        WarningSettings False False False False False False False False False False

    it "reads the nested warnings.unused map" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file $ unlines
          [ "warnings {"
          , "  unused {"
          , "    bindings true"
          , "    parameters false"
          , "    patterns true"
          , "    declarations true"
          , "    effectOperations true"
          , "    effects true"
          , "    imports true"
          , "    typeVariables true"
          , "    constructors true"
          , "    fields true"
          , "  }"
          , "}"
          ]
        r <- parseConfigLayer file
        fmap cpWarnings r `shouldBe` Right WarningPatch
          { wpBindings = Just True
          , wpParameters = Just False
          , wpPatterns = Just True
          , wpDeclarations = Just True
          , wpEffectOperations = Just True
          , wpEffects = Just True
          , wpImports = Just True
          , wpTypeVariables = Just True
          , wpConstructors = Just True
          , wpFields = Just True
          }

    it "leaves absent warning leaves unset" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "warnings { unused { fields true } }"
        r <- parseConfigLayer file
        fmap cpWarnings r `shouldBe` Right
          emptyWarningPatch { wpFields = Just True }

    it "merges warning leaves independently across layers" $
      withTempDir $ \dir ->
      withCurrentDirectory dir $
      withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
      withEnv "MARR_CONFIG" (Just (dir </> "env" </> "marr.av")) $ do
        let userFile = dir </> "xdg" </> "marr" </> "marr.av"
            projectFile = dir </> "proj" </> "marr.av"
            envFile = dir </> "env" </> "marr.av"
        writeConfig userFile
          "warnings { unused { bindings true fields true } }"
        writeConfig projectFile
          "warnings { unused { bindings false constructors true } }"
        writeConfig envFile
          "warnings { unused { fields false } }"
        let cli = (withInput (Just projectFile) Nothing)
              { cliWarnings = [WarnDisable "unused.constructors"] }
        r <- resolveConfig cli
        fmap cfgWarnings r `shouldBe` Right
          allWarningsOff
            { warnBindings = False
            , warnConstructors = False
            , warnFields = False
            }
        r2 <- resolveConfig (withInput (Just projectFile) Nothing)
        fmap cfgWarnings r2 `shouldBe` Right
          allWarningsOff { warnConstructors = True, warnFields = False }

    it "applies command line warning toggles over files" $
      withTempDir $ \dir ->
      withCurrentDirectory dir $
      withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
      withEnv "MARR_CONFIG" Nothing $ do
        let projectFile = dir </> "marr.av"
        writeConfig projectFile "warnings { unused { bindings true } }"
        let cli = (withInput (Just projectFile) Nothing)
              { cliWarnings =
                  [ WarnEnable "unused.fields"
                  , WarnEnable "unused.bindings"
                  , WarnDisable "unused.bindings"
                  ]
              }
        r <- resolveConfig cli
        fmap cfgWarnings r `shouldBe` Right
          allWarningsOff { warnBindings = False, warnFields = True }

    it "reports an unknown warning group with E0022" $
      withTempDir $ \dir ->
      withCurrentDirectory dir $
      withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
      withEnv "MARR_CONFIG" Nothing $ do
        let cli = plain { cliWarnings = [WarnEnable "unused.nope"] }
        r <- resolveConfig cli
        case r of
          Left e -> do
            ceMessage e `shouldBe` "unknown warning group `unused.nope`"
            T.unpack (renderConfigError e) `shouldSatisfy` ("E0022" `isInfixOf`)
          Right _ -> expectationFailure "expected an unknown-group error"

    it "rejects a non-boolean warning leaf" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "warnings { unused { bindings \"yes\" } }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "`warnings.unused.bindings` must be `true` or `false`"
          Right _ -> expectationFailure "expected a warning type error"

    it "rejects a non-map warnings value" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "warnings true"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe` "`warnings` must be a map"
          Right _ -> expectationFailure "expected a warnings type error"

    it "rejects an unknown key in warnings" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "warnings { all true }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "unknown configuration key `all` in `warnings`"
          Right _ -> expectationFailure "expected an unknown-warnings-key error"

    it "rejects a duplicate key in warnings.unused" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file $ unlines
          [ "warnings {"
          , "  unused {"
          , "    fields true"
          , "    fields false"
          , "  }"
          , "}"
          ]
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "duplicate key `fields` in `warnings.unused`"
          Right _ -> expectationFailure "expected a duplicate-warning-key error"

  it "defaults to main.marr and no arguments" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" Nothing $ do
      r <- resolveConfig (plain)
      fmap cfgInputFile r `shouldBe` Right "main.marr"
      fmap cfgArgs r `shouldBe` Right []
      fmap cfgLogLevel r `shouldBe` Right Nothing

  it "reads log.level" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "log {\n  level \"info\"\n}\n"
      r <- parseConfigLayer file
      case r of
        Left e -> expectationFailure ("unexpected error: " <> T.unpack (ceMessage e))
        Right patch -> cpLogLevel patch `shouldBe` Just "info"

  it "normalises the case of log.level" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "log { level \"WARN\" }\n"
      r <- parseConfigLayer file
      case r of
        Left e -> expectationFailure ("unexpected error: " <> T.unpack (ceMessage e))
        Right patch -> cpLogLevel patch `shouldBe` Just "warn"

  it "merges log.level by the configuration layers" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" (Just (dir </> "env" </> "marr.av")) $ do
      let userFile = dir </> "xdg" </> "marr" </> "marr.av"
          projectFile = dir </> "proj" </> "marr.av"
          envFile = dir </> "env" </> "marr.av"
      writeConfig userFile "log { level \"debug\" }"
      writeConfig projectFile "log { level \"info\" }"
      writeConfig envFile "log { level \"error\" }"
      r <- resolveConfig (withInput (Just projectFile) Nothing)
      fmap cfgLogLevel r `shouldBe` Right (Just "error")

  it "reports an unknown log.level" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "log { level \"verbose\" }"
      r <- parseConfigLayer file
      case r of
        Left e ->
          ceMessage e `shouldBe`
            "`log.level` must be `debug`, `info`, `warn` or `error`"
        Right _ -> expectationFailure "expected an invalid-level error"

  it "reports a non-map log" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "log \"info\""
      r <- parseConfigLayer file
      case r of
        Left e -> ceMessage e `shouldBe` "`log` must be a map"
        Right _ -> expectationFailure "expected a log type error"

  it "reports an unknown key in log" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "log { format \"text\" }"
      r <- parseConfigLayer file
      case r of
        Left e ->
          ceMessage e `shouldBe` "unknown configuration key `format` in `log`"
        Right _ -> expectationFailure "expected an unknown-log-key error"

  it "reports a duplicate log.level" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "log { level \"info\"\nlevel \"warn\" }"
      r <- parseConfigLayer file
      case r of
        Left e -> ceMessage e `shouldBe` "duplicate key `level` in `log`"
        Right _ -> expectationFailure "expected a duplicate-log-key error"

  it "reads --config and resolves inputFile next to it" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" Nothing $ do
      let project = dir </> "proj"
          file = project </> "marr.av"
      writeConfig file "inputFile \"src/Main.marr\"\nargs [\"--x\", \"y\"]\n"
      r <- resolveConfig (withInput (Just file) Nothing)
      fmap cfgInputFile r `shouldBe` Right (project </> "src" </> "Main.marr")
      fmap cfgArgs r `shouldBe` Right ["--x", "y"]

  it "uses the layer order user < project < MARR_CONFIG < CLI" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" (Just (dir </> "env" </> "marr.av")) $ do
      let userFile = dir </> "xdg" </> "marr" </> "marr.av"
          projectFile = dir </> "proj" </> "marr.av"
          envFile = dir </> "env" </> "marr.av"
      writeConfig userFile "inputFile \"user.marr\""
      writeConfig projectFile "inputFile \"project.marr\""
      writeConfig envFile "inputFile \"env.marr\""
      cli <- resolveConfig (withInput (Just projectFile) (Just "cli.marr"))
      fmap cfgInputFile cli `shouldBe` Right "cli.marr"
      fromEnv <- resolveConfig (withInput (Just projectFile) Nothing)
      fmap cfgInputFile fromEnv `shouldBe` Right (dir </> "env" </> "env.marr")
      withEnv "MARR_CONFIG" Nothing $ do
        fromProject <- resolveConfig (withInput (Just projectFile) Nothing)
        fmap cfgInputFile fromProject `shouldBe` Right (dir </> "proj" </> "project.marr")
        fromUser <- resolveConfig (plain)
        fmap cfgInputFile fromUser
          `shouldBe` Right (dir </> "xdg" </> "marr" </> "user.marr")

  it "uses --input-file from the command line" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" Nothing $ do
      r <- resolveConfig (withInput Nothing (Just "cli.marr"))
      fmap cfgInputFile r `shouldBe` Right "cli.marr"

  it "reports an unknown key with E0022" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "nope 1"
      r <- parseConfigLayer file
      case r of
        Left e -> do
          ceMessage e `shouldBe` "unknown configuration key `nope`"
          T.unpack (renderConfigError e) `shouldSatisfy` ("E0022" `isInfixOf`)
        Right _ -> expectationFailure "expected an unknown-key error"

  it "reports a duplicate key" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "inputFile \"a\"\ninputFile \"b\""
      r <- parseConfigLayer file
      case r of
        Left e -> ceMessage e `shouldBe` "duplicate configuration key `inputFile`"
        Right _ -> expectationFailure "expected a duplicate-key error"

  it "reports a wrong value type" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "args \"x\""
      r <- parseConfigLayer file
      case r of
        Left e -> ceMessage e `shouldBe` "`args` must be a list of strings"
        Right _ -> expectationFailure "expected a type error"

  it "reports a missing --config file" $
    withTempDir $ \dir -> do
      r <- parseConfigLayer (dir </> "missing.av")
      r `shouldSatisfy` isLeft

  it "reports a missing MARR_CONFIG file" $
    withTempDir $ \dir ->
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" (Just (dir </> "missing.av")) $ do
      r <- resolveConfig (plain)
      r `shouldSatisfy` isLeft

  it "keeps modules at the configuration directory by default" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "inputFile \"main.marr\""
      r <- parseConfigLayer file
      fmap (fmap dropTrailingPathSeparator) (cpModules <$> r) `shouldBe` Right (Just dir)

  it "resolves modules next to the configuration file" $
    withTempDir $ \dir -> do
      let file = dir </> "nested" </> "marr.av"
      writeConfig file "modules \"src\""
      r <- parseConfigLayer file
      fmap cpModules r `shouldBe` Right (Just (dir </> "nested" </> "src"))

  it "refuses modules in the user configuration" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "modules \"src\""
      r <- parseUserConfigLayer file
      case r of
        Left e -> ceMessage e `shouldBe` "`modules` belongs in the project configuration"
        Right _ -> expectationFailure "expected a modules-layer error"

  it "reports a relative inputFile against the configuration directory" $
    withTempDir $ \dir -> do
      let file = dir </> "nested" </> "marr.av"
      writeConfig file "inputFile \"main.marr\""
      r <- parseConfigLayer file
      case r of
        Left e -> expectationFailure ("unexpected error: " <> T.unpack (ceMessage e))
        Right patch -> cpInputFile patch `shouldBe` Just (dir </> "nested" </> "main.marr")

  describe "foreign policy" $ do
    it "reads the allowlist and resolves manifest files against marr.av" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file $ unlines
          [ "foreign {"
          , "  allow [\"sqlite\"]"
          , "  libs {"
          , "    sqlite { file \"libsqlite3.so\" abi 1 }"
          , "  }"
          , "}"
          ]
        r <- parseConfigLayer file
        fmap cpForeign r `shouldBe` Right (Just ForeignPolicy
          { fpAllowed = Set.fromList ["sqlite"]
          , fpLibraries = Map.fromList
              [("sqlite", ForeignLibrary (dir </> "libsqlite3.so") 1)]
          })

    it "rejects a duplicate library in the allowlist" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { allow [\"sqlite\" \"sqlite\"] }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "duplicate library `sqlite` in `foreign.allow`"
          Right _ -> expectationFailure "expected a duplicate-allow error"

    it "rejects a duplicate library in the manifest" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file $ unlines
          [ "foreign { libs {"
          , "  sqlite { file \"a.so\" abi 1 }"
          , "  sqlite { file \"b.so\" abi 1 }"
          , "} }"
          ]
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "duplicate library `sqlite` in `foreign.libs`"
          Right _ -> expectationFailure "expected a duplicate-lib error"

    it "rejects duplicate and unknown keys in the foreign section" $ do
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { allow []\nallow [] }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe` "duplicate key `allow` in `foreign`"
          Right _ -> expectationFailure "expected a duplicate-key error"
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { nope [] }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "unknown configuration key `nope` in `foreign`"
          Right _ -> expectationFailure "expected an unknown-key error"

    it "validates the manifest entry types and required keys" $ do
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { allow \"sqlite\" }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "`foreign.allow` must be a list of strings"
          Right _ -> expectationFailure "expected an allowlist type error"
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { libs { sqlite { abi 1 } } }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "`foreign.libs.sqlite` must name a `file`"
          Right _ -> expectationFailure "expected a missing-file error"
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { libs { sqlite { file \"a.so\" } } }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "`foreign.libs.sqlite` must give an `abi`"
          Right _ -> expectationFailure "expected a missing-abi error"
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file
          "foreign { libs { sqlite { file \"a.so\" abi \"one\" } } }"
        r <- parseConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe` "`abi` must be an integer"
          Right _ -> expectationFailure "expected an abi type error"

    it "refuses the foreign section in the user configuration" $
      withTempDir $ \dir -> do
        let file = dir </> "marr.av"
        writeConfig file "foreign { allow [] }"
        r <- parseUserConfigLayer file
        case r of
          Left e -> ceMessage e `shouldBe`
            "`foreign` belongs in the project configuration"
          Right _ -> expectationFailure "expected a project-layer error"

    it "adds --allow-foreign names to the project allowlist without a manifest" $
      withTempDir $ \dir ->
      withCurrentDirectory dir $
      withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
      withEnv "MARR_CONFIG" Nothing $ do
        let projectFile = dir </> "marr.av"
        writeConfig projectFile $ unlines
          [ "foreign {"
          , "  allow [\"sqlite\"]"
          , "  libs { sqlite { file \"libsqlite3.so\" abi 1 } }"
          , "}"
          ]
        let cli = (withInput (Just projectFile) Nothing)
              { cliAllowForeign = ["extra"] }
        r <- resolveConfig cli
        fmap (fpAllowed . cfgForeign) r `shouldBe`
          Right (Set.fromList ["sqlite", "extra"])
        fmap (Map.keys . fpLibraries . cfgForeign) r `shouldBe` Right ["sqlite"]
        let cli2 = (withInput (Just projectFile) Nothing)
              { cliAllowForeign = ["only_cli"] }
        r2 <- resolveConfig cli2
        fmap (fpAllowed . cfgForeign) r2 `shouldBe`
          Right (Set.fromList ["sqlite", "only_cli"])
        fmap (Map.keys . fpLibraries . cfgForeign) r2 `shouldBe` Right ["sqlite"]

registrySpec :: Spec
registrySpec = describe "registry address" $ do
  it "is read from the user configuration" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "registry \"https://mirror.test/index/\""
      r <- parseUserConfigLayer file
      fmap cpRegistry r `shouldBe` Right (Just "https://mirror.test/index/")

  it "allows a local index over file://" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "registry \"file:///srv/index/\""
      r <- parseUserConfigLayer file
      fmap cpRegistry r `shouldBe` Right (Just "file:///srv/index/")

  it "is refused in a project file" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "registry \"https://mirror.test/index/\""
      r <- parseConfigLayer file
      case r of
        Left e -> ceMessage e `shouldBe` "`registry` belongs in the user configuration"
        Right _ -> expectationFailure "expected a registry-layer error"

  it "reports an address that is not a URL" $
    withTempDir $ \dir -> do
      let file = dir </> "marr.av"
      writeConfig file "registry \"mirror.test/index\""
      r <- parseUserConfigLayer file
      case r of
        Left e -> ceMessage e `shouldSatisfy` T.isInfixOf "`https://`"
        Right _ -> expectationFailure "expected a registry-address error"

  it "reaches the resolved configuration from the user layer" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $
    withEnv "XDG_CONFIG_HOME" (Just (dir </> "xdg")) $
    withEnv "MARR_CONFIG" Nothing $ do
      writeConfig (dir </> "xdg" </> "marr" </> "marr.av") "registry \"https://mirror.test/index\""
      r <- resolveConfig plain
      fmap cfgRegistry r `shouldBe` Right (Just "https://mirror.test/index")

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "marran-config-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removeDirectoryRecursive path

withEnv :: String -> Maybe String -> IO a -> IO a
withEnv key value action = do
  old <- lookupEnv key
  case value of
    Just v -> setEnv key v
    Nothing -> unsetEnv key
  action `finally` case old of
    Just v -> setEnv key v
    Nothing -> unsetEnv key

writeConfig :: FilePath -> String -> IO ()
writeConfig path body = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path body
