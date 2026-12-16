{-# LANGUAGE OverloadedStrings #-}

-- | Package roots in the loader (design §8.2, D5, D18): a prefixed path
--   reaches a materialised package, a bare path does not, and a path two roots
--   provide is an error rather than a precedence rule.
module LoaderPackageSpec (loaderPackageSpec) where

import Control.Exception (finally)
import Data.List (isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

import Config
  ( applyPatch
  , cfgModules
  , defaultConfig
  , parseConfigLayer
  , renderConfigError
  )
import Loader (LoadError(..), loadProgram, loadProgramIn)
import Module (Program(..), Unit(..))
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..), renderLock)
import Version (mkVersion)

loaderPackageSpec :: Spec
loaderPackageSpec = describe "package roots" $ do
  it "reads a module through its package prefix" $
    withProject $ \dir -> do
      writePackage dir "tui"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

  it "does not read a package through a bare name" $
    withProject $ \dir -> do
      writePackage dir "tui"
      TIO.writeFile (dir </> "main.marr") (mainImporting "Tui")
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` missing "Tui"

  it "reports a path that is both a project file and a package file" $
    withProject $ \dir -> do
      writePackage dir "tui"
      createDirectoryIfMissing True (dir </> "tui")
      TIO.writeFile (dir </> "tui" </> "Tui.marr") "module Tui\n\nfunct value () : Int = 2\n"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` both "is both a project file and a file of package `tui`"

  it "says which module a package is missing" $
    withProject $ \dir -> do
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` missing "tui/Tui"

  it "refuses a package path that leaves its root" $
    withProject $ \dir -> do
      writePackage dir "tui"
      TIO.writeFile (dir </> "main.marr") (mainImporting "tui/../secret")
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` both "leaves package `tui`"

  it "reads a bare module from the project's module directory" $
    withTempDir $ \dir -> do
      createDirectoryIfMissing True (dir </> "src")
      TIO.writeFile (dir </> "marr.av") "modules \"src\"\n"
      TIO.writeFile
        (dir </> "src" </> "widgets.marr")
        "module Widgets [hit]\n\nfunct hit () : Int = 1\n"
      TIO.writeFile
        (dir </> "main.marr")
        "module Main\nimport widgets [hit]\n\nfunct main () : Int = hit ()\n"
      layer <- parseConfigLayer (dir </> "marr.av")
      case layer of
        Left err -> expectationFailure (T.unpack (renderConfigError err))
        Right patch -> do
          let modules = cfgModules (applyPatch defaultConfig patch)
          result <- loadProgramIn [modules] (dir </> "main.marr")
          case result of
            Left err -> expectationFailure (T.unpack (leMessage err))
            Right program -> do
              let paths = concatMap unitPaths (progUnits program)
              paths
                `shouldSatisfy` any (isSuffixOf ("src" </> "widgets.marr"))

  it "reads a path dependency where it lives" $
    withProjectLock $ \dir -> do
      let root = dir </> "vendor" </> "tui"
      createDirectoryIfMissing True root
      TIO.writeFile (root </> "Tui.marr") "module Tui\n\nfunct value () : Int = 1\n"
      TIO.writeFile (dir </> "morko.lock") (renderLock (Lock [pathPackage "tui" "vendor/tui"]))
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

mainImporting :: Text -> Text
mainImporting modulePath = T.unlines
  [ "module Main"
  , "import @native"
  , "import " <> modulePath
  , ""
  , "funct main () : {Output} () = sayn (Tui::value ())"
  ]

withProject :: (FilePath -> IO a) -> IO a
withProject action = withProjectLock $ \dir -> do
  writeLock dir
  action dir

-- | The same fixture, but the test writes its own lock: a path dependency is
--   rooted somewhere other than @.marran/packages/@.
withProjectLock :: (FilePath -> IO a) -> IO a
withProjectLock action = withTempDir $ \dir -> do
  TIO.writeFile (dir </> "main.marr") (mainImporting "tui/Tui")
  action dir

writePackage :: FilePath -> Text -> IO ()
writePackage dir name = do
  let root = dir </> ".marran" </> "packages" </> T.unpack name
  createDirectoryIfMissing True root
  TIO.writeFile (root </> "Tui.marr") "module Tui\n\nfunct value () : Int = 1\n"

writeLock :: FilePath -> IO ()
writeLock dir =
  TIO.writeFile (dir </> "morko.lock") (renderLock (Lock [package]))
  where
    package =
      LockPackage
        { lockName = "tui"
        , lockVersion = mkVersion 0 1 0 []
        , lockSource =
            RegistryLock
              "https://example.test/tui.tar.gz"
              ("sha256:" <> T.replicate 64 "a")
        , lockModules = "."
        , lockDeps = []
        }

pathPackage :: Text -> FilePath -> LockPackage
pathPackage name directory =
  LockPackage
    { lockName = name
    , lockVersion = mkVersion 0 1 0 []
    , lockSource = PathLock directory
    , lockModules = "."
    , lockDeps = []
    }

missing :: Text -> Either LoadError a -> Bool
missing name =
  either
    (\err -> T.isInfixOf ("cannot find the module `" <> name <> "`") (leMessage err))
    (const False)

both :: Text -> Either LoadError a -> Bool
both message = either (\err -> T.isInfixOf message (leMessage err)) (const False)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "loader-package-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removePathForcibly path
