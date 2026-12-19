{-# LANGUAGE OverloadedStrings #-}

-- | The two commands that write a project: @marran new@ and @morko init@
--   (design §6, §7).
--
--   What a template promises is checked here: the files it writes, the lock
--   that @morko init@ resolves without a network, and the two ways a command
--   refuses to write over something that is already there.
module InitSpec (initSpec) where

import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , withCurrentDirectory
  )
import System.FilePath ((</>))
import Test.Hspec

import GitRepository (withTemporary)
import Loader (LoadError(..), loadProgram, loadProgramIn)
import Morko.Fetch (Fetcher(..))
import Morko.Init (InitError(..), initProject, renderInitError)
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..), parseLock)
import New (NewError(..), newProject, renderNewError)
import qualified StdlibSources
import Version (Version, parseVersion)

initSpec :: Spec
initSpec = describe "project templates" $ do
  describe "marran new" $ do
    it "writes a program and the configuration that points at it" $
      withTemporary $ \dir -> do
        let target = dir </> "hello"
        newProject target `shouldReturn` Right ()
        config <- TIO.readFile (target </> "marr.av")
        config `shouldBe` expectedConfig "main.marr" []
        program <- TIO.readFile (target </> "main.marr")
        program `shouldSatisfy` T.isInfixOf "module Main"
        program `shouldSatisfy` T.isInfixOf "import @native Output [sayn]"
        ignored <- TIO.readFile (target </> ".gitignore")
        ignored `shouldBe` ".marran/\n"
        loaded <- loadProgram (target </> "main.marr")
        case loaded of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right _ -> pure ()

    it "refuses the current directory" $
      withTemporary $ \dir ->
        withCurrent dir $ do
          outcome <- newProject "."
          outcome `shouldBe` Left NewCurrentDirectory
          renderNewError NewCurrentDirectory
            `shouldSatisfy` T.isInfixOf "name the project"

    it "refuses a directory that is not empty" $
      withTemporary $ \dir -> do
        let target = dir </> "hello"
        createDirectory target
        writeFile (target </> "keep.txt") ""
        newProject target `shouldReturn` Left (NewNotEmpty target)

    it "reads an empty existing directory as its own project" $
      withTemporary $ \dir -> do
        let target = dir </> "hello"
        createDirectory target
        newProject target `shouldReturn` Right ()

  describe "morko init" $ do
    it "writes a package project and locks it to the snapshot" $
      withTemporary $ \dir -> do
        let target = dir </> "widgets"
        initProject (fetcher dir) (Just (T.pack target)) `shouldReturn` Right ()
        forM_ templateFiles $ \name ->
          doesFileExist (target </> name) `shouldReturn` True
        manifest <- TIO.readFile (target </> "morko.av")
        manifest `shouldSatisfy` T.isInfixOf "name \"widgets\""
        config <- TIO.readFile (target </> "marr.av")
        config `shouldBe` expectedConfig "src/main.marr" ["modules \"src\""]
        manifest `shouldSatisfy` T.isInfixOf "version \"0.1.0\""
        manifest `shouldSatisfy` T.isInfixOf "marr \">="
        lockText <- TIO.readFile (target </> "morko.lock")
        lock <- case parseLock (target </> "morko.lock") lockText of
          Left err -> do
            expectationFailure (show err)
            fail "unreachable"
          Right parsed -> pure parsed
        map lockName (lockPackages lock) `shouldBe` ["std.core", "std.test"]
        map lockVersion (lockPackages lock) `shouldBe` replicate 2 builtinVersion
        map lockSource (lockPackages lock) `shouldBe` replicate 2 BuiltinLock
        map lockModules (lockPackages lock) `shouldBe` ["src", "src"]
        doesDirectoryExist (target </> ".marran" </> "packages") `shouldReturn` False

    it "writes a program and tests that the loader reads" $
      withTemporary $ \dir -> do
        let target = dir </> "widgets"
        initProject (fetcher dir) (Just (T.pack target)) `shouldReturn` Right ()
        program <- loadProgram (target </> "src" </> "main.marr")
        case program of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right _ -> pure ()
        tests <- loadProgramIn [target </> "src"] (target </> "tests.marr")
        case tests of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right _ -> pure ()

    it "refuses a name the registry keeps for itself" $
      withTemporary $ \dir -> do
        outcome <- initProject (fetcher dir) (Just (T.pack (dir </> "std.core")))
        case outcome of
          Left (InitName _ problem) -> problem `shouldSatisfy` T.isInfixOf "compiler's repository"
          _ -> expectationFailure ("expected a name refusal, got: " <> show outcome)

    it "refuses a directory that is not empty" $
      withTemporary $ \dir -> do
        let target = dir </> "widgets"
        createDirectoryIfMissing True target
        writeFile (target </> "keep.txt") ""
        initProject (fetcher dir) (Just (T.pack target))
          `shouldReturn` Left (InitNotEmpty target)

    it "says why a name is not a package name" $
      withTemporary $ \dir -> do
        outcome <- initProject (fetcher dir) (Just (T.pack (dir </> "Not A Name")))
        case outcome of
          Left err -> renderInitError err `shouldSatisfy` T.isInfixOf "not a package name"
          Right () -> expectationFailure "expected a name refusal"

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

expectedConfig :: Text -> [Text] -> Text
expectedConfig input extra =
  T.unlines
    ( [ "inputFile \"" <> input <> "\"" ]
    <> extra
    <> [ ""
       , "warnings {"
       , "  unused {"
       , "    bindings false"
       , "    parameters false"
       , "    patterns false"
       , "    declarations false"
       , "    effectOperations false"
       , "    effects false"
       , "    imports false"
       , "    typeVariables false"
       , "    constructors false"
       , "    fields false"
       , "  }"
       , "}"
       ]
    )

templateFiles :: [FilePath]
templateFiles =
  [ "morko.av"
  , "marr.av"
  , "morko.lock"
  , "src" </> "main.marr"
  , "tests.marr"
  , ".gitignore"
  ]

fetcher :: FilePath -> Fetcher
fetcher dir =
  Fetcher
    { fetcherCacheRoot = dir </> "cache"
    , fetcherRegistry = ""
    , fetcherOffline = True
    }

builtinVersion :: Version
builtinVersion = either (error . T.unpack) id (parseVersion StdlibSources.version)

-- | Run an action with the working directory changed, which is what
--   @marran new .@ has to answer for.
withCurrent :: FilePath -> IO a -> IO a
withCurrent dir action = withCurrentDirectory dir action
