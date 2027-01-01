{-# LANGUAGE OverloadedStrings #-}

-- | Package roots in the loader: the `@package` marker selects a package
--   root, `import @p` loads modules on demand, aliases replace the qualifier
--   or module segment, and a package's own imports stay inside its root.
module LoaderPackageSpec (loaderPackageSpec) where

import Control.Exception (IOException, finally, try)
import Control.Monad (forM_)
import Data.List (isSuffixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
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
  it "reads a module through its package scope" $
    withProject $ \dir -> do
      writePackage dir "tui"
      writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

  it "does not read a package through a bare name" $
    withProject $ \dir -> do
      writePackage dir "tui"
      writeMain dir $ mainImporting "import Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` missing "Tui"

  it "lets an explicit package scope select the package over a project file" $
    withProject $ \dir -> do
      writePackage dir "tui"
      createDirectoryIfMissing True (dir </> "tui")
      TIO.writeFile (dir </> "tui" </> "Tui.marr") "module Tui\n\nfunct value () : Int = 2\n"
      writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
      -- The explicit `@tui` selects the package root; a project file with
      -- the same module name is not a competing provider of that spelling.
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

  it "rejects the old package path prefix with the @package spelling" $
    withProject $ \dir -> do
      writePackage dir "tui"
      writeMain dir $ mainImporting "import tui/Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      case result of
        Left err -> do
          leMessage err `shouldSatisfy`
            T.isInfixOf "`tui/Tui` is not a local module; package modules use `@package`"
          leNotes err `shouldSatisfy` any (T.isInfixOf "import @tui Tui")
        Right _ -> expectationFailure "the 0.2 package path prefix is no longer a surface"

  it "explains that native is a scope marker, not a package" $
    withTempDir $ \dir -> do
      writeMain dir $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , ""
        , "funct main () : {Output} () = sayn (native::Output::sayn ())"
        ]
      result <- loadProgram (dir </> "main.marr")
      case result of
        Left err -> do
          leMessage err `shouldSatisfy`
            T.isInfixOf "`native` is not a package; `@native` is a scope marker"
          leNotes err `shouldSatisfy` any (T.isInfixOf "Output::sayn")
        Right _ -> expectationFailure "native:: was accepted as a package qualifier"

  it "says which module a package is missing" $
    withProject $ \dir -> do
      writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` both "cannot find the module `Tui` in package `tui`"

  it "refuses a package path that leaves its root" $
    withProject $ \dir -> do
      writePackage dir "tui"
      writeMain dir $ mainImporting "import @tui '../secret/' [Secret]" "Secret::value ()"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` both "leaves package `tui`"

  it "confines a package's own imports to its root" $
    withProject $ \dir -> do
      writePackageModule dir "tui" "Tui.marr" $ T.unlines
        [ "module Tui"
        , "import '../secret/' [Secret]"
        , ""
        , "funct value () : Int = Secret::value ()"
        ]
      writePackageModule dir "secret" "Secret.marr" "module Secret\n\nfunct value () : Int = 1\n"
      writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` both "leaves package `tui`"

  it "does not let a package import the project's module by bare name" $
    withProject $ \dir -> do
      writePackageModule dir "tui" "Tui.marr" $ T.unlines
        [ "module Tui"
        , "import secret"
        , ""
        , "funct value () : Int = secret::value ()"
        ]
      TIO.writeFile (dir </> "secret.marr") "module Secret\n\nfunct value () : Int = 1\n"
      writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` missing "secret"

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
    withTempDir $ \dir -> do
      let root = dir </> "vendor" </> "tui"
      createDirectoryIfMissing True root
      TIO.writeFile (root </> "Tui.marr") "module Tui\n\nfunct value () : Int = 1\n"
      TIO.writeFile (dir </> "morko.lock") (renderLock (Lock [pathPackage "tui" "vendor/tui"]))
      writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

  it "refuses a symlink inside a package that leaves its root" $
    withTempDir $ \dir -> do
      let root = dir </> "vendor" </> "tui"
      createDirectoryIfMissing True root
      TIO.writeFile (dir </> "secret.marr") "module Secret\n\nfunct value () : Int = 1\n"
      TIO.writeFile (root </> "Tui.marr") "module Tui\n\nimport leak\n\nfunct value () : Int = leak::value ()\n"
      made <- try (createFileLink (dir </> "secret.marr") (root </> "leak.marr")) ::
        IO (Either IOException ())
      case made of
        Left _ -> pendingWith "this machine does not let the test make a symlink"
        Right () -> do
          TIO.writeFile (dir </> "morko.lock") (renderLock (Lock [pathPackage "tui" "vendor/tui"]))
          writeMain dir $ mainImporting "import @tui Tui" "Tui::value ()"
          result <- loadProgram (dir </> "main.marr")
          result `shouldSatisfy` both "leaves package `tui`"

  it "loads a package module on demand for `import @tui`" $
    withProject $ \dir -> do
      writePackage dir "tui"
      writePackageModule dir "tui" "Broken.marr" "module Broken\nfunct oops (\n"
      writeMain dir $ mainImporting "import @tui" "tui::Tui::value ()"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

  it "reports a package module loaded on demand that does not exist" $
    withProject $ \dir -> do
      writePackage dir "tui"
      writeMain dir $ mainImporting "import @tui" "tui::Missing::value ()"
      result <- loadProgram (dir </> "main.marr")
      result `shouldSatisfy` both "cannot find the module `Missing` in package `tui`"

  it "re-exports a package module selected by a package scope" $
    withProject $ \dir -> do
      writePackage dir "tui"
      let middle = T.unlines
            [ "module Middle [@tui Tui [funct value]]"
            , "import @tui"
            ]
      TIO.writeFile (dir </> "Middle.marr") middle
      writeMain dir $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import Middle [value]"
        , ""
        , "funct main () : {Output} () = sayn (value ())"
        ]
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 3

  it "reads a package module under both the module and package qualifiers" $
    withProject $ \dir -> do
      writePackageModule dir "tui" "Widgets.marr" $ T.unlines
        [ "module Widgets [funct draw]"
        , "funct draw () : Int = 3"
        ]
      writeMain dir $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import @tui Widgets"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (Widgets::draw ());"
        , "  sayn (tui::Widgets::draw ())"
        ]
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

  it "replaces the package qualifier with a package alias" $
    withProject $ \dir -> do
      writePackageModule dir "tui" "Widgets.marr" $ T.unlines
        [ "module Widgets [funct draw]"
        , "funct draw () : Int = 3"
        ]
      writeMain dir $ mainImporting "import @tui as T" "T::Widgets::draw ()"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2
      writeMain dir $ mainImporting "import @tui as T" "tui::Widgets::draw ()"
      hidden <- loadProgram (dir </> "main.marr")
      hidden `shouldSatisfy` both "the package `tui` is not imported"

  it "replaces the module segment in both spellings with a module alias" $
    withProject $ \dir -> do
      writePackageModule dir "tui" "Widgets.marr" $ T.unlines
        [ "module Widgets [funct draw]"
        , "funct draw () : Int = 3"
        ]
      writeMain dir $ mainImporting "import @tui Widgets as W" "W::draw ()"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2
      writeMain dir $ mainImporting "import @tui Widgets as W" "tui::W::draw ()"
      packaged <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) packaged `shouldBe` Just 2
      writeMain dir $ mainImporting "import @tui Widgets as W" "tui::Widgets::draw ()"
      hidden <- loadProgram (dir </> "main.marr")
      hidden `shouldSatisfy` both "the module `tui::Widgets` is not imported"

  it "combines package and module aliases in one import" $
    withProject $ \dir -> do
      writePackageModule dir "tui" "Widgets.marr" $ T.unlines
        [ "module Widgets [funct draw]"
        , "funct draw () : Int = 3"
        ]
      writeMain dir $ mainImporting "import @tui as T Widgets as W" "T::W::draw ()"
      result <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2
      writeMain dir $ mainImporting "import @tui as T Widgets as W" "W::draw ()"
      bare <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) bare `shouldBe` Just 2
      writeMain dir $ mainImporting "import @tui as T Widgets as W" "Widgets::draw ()"
      hidden <- loadProgram (dir </> "main.marr")
      hidden `shouldSatisfy` both "the module `Widgets` is not imported"

  it "reports two packages providing one module name as ambiguous" $
    withProjectFor ["a", "b"] $ \dir -> do
      writePackageModule dir "a" "Widgets.marr" $ T.unlines
        [ "module Widgets [funct draw]"
        , "funct draw () : Int = 1"
        ]
      writePackageModule dir "b" "Widgets.marr" $ T.unlines
        [ "module Widgets [funct draw]"
        , "funct draw () : Int = 2"
        ]
      writeMain dir $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import @a Widgets"
        , "import @b Widgets"
        , ""
        , "funct main () : {Output} () = sayn (Widgets::draw ())"
        ]
      result <- loadProgram (dir </> "main.marr")
      case result of
        Left err -> do
          leMessage err `shouldSatisfy`
            T.isInfixOf "`Widgets` names more than one imported module"
          leNotes err `shouldSatisfy`
            any (T.isInfixOf "`a::Widgets::draw` names the module of package `a`")
          leNotes err `shouldSatisfy`
            any (T.isInfixOf "`b::Widgets::draw` names the module of package `b`")
        Right _ -> expectationFailure "an ambiguous bare module qualifier must be a diagnostic"
      writeMain dir $ mainImporting "import @a Widgets" "a::Widgets::draw ()"
      first <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) first `shouldBe` Just 2
      writeMain dir $ mainImporting "import @b Widgets" "b::Widgets::draw ()"
      second <- loadProgram (dir </> "main.marr")
      either (const Nothing) (Just . length . progUnits) second `shouldBe` Just 2

  it "reads a standard-library package through its package scope" $
    withTempDir $ \dir -> do
      writeMain dir $ T.unlines
        [ "module Main"
        , "import @std.system args"
        , ""
        , "funct main () : () = ()"
        ]
      result <- loadProgram (dir </> "main.marr")
      case result of
        Left err -> expectationFailure (T.unpack (leMessage err))
        Right program ->
          map T.pack (concatMap unitPaths (progUnits program))
            `shouldSatisfy` any (T.isSuffixOf (T.pack ("std.system" </> "src" </> "args.marr")))

  it "reads a nested package directory with or without a trailing slash" $
    withProject $ \dir -> do
      writePackageModule dir "tui" ("widgets" </> "Buttons.marr") $ T.unlines
        [ "module Buttons [funct draw]"
        , "funct draw () : Int = 3"
        ]
      forM_ ["import @tui 'widgets/' [Buttons]", "import @tui 'widgets' [Buttons]"] $ \line -> do
        writeMain dir $ mainImporting line "Buttons::draw ()"
        result <- loadProgram (dir </> "main.marr")
        either (const Nothing) (Just . length . progUnits) result `shouldBe` Just 2

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

mainImporting :: Text -> Text -> Text
mainImporting importLine value = T.unlines
  [ "module Main"
  , "import @native Output [sayn]"
  , importLine
  , ""
  , "funct main () : {Output} () = sayn (" <> value <> ")"
  ]

writeMain :: FilePath -> Text -> IO ()
writeMain dir source = TIO.writeFile (dir </> "main.marr") source

withProject :: (FilePath -> IO a) -> IO a
withProject = withProjectFor ["tui"]

withProjectFor :: [Text] -> (FilePath -> IO a) -> IO a
withProjectFor packages action = withTempDir $ \dir -> do
  writeLockFor dir packages
  action dir

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "loader-package-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removePathForcibly path

writePackage :: FilePath -> Text -> IO ()
writePackage dir name =
  writePackageModule dir name "Tui.marr" "module Tui\n\nfunct value () : Int = 1\n"

writePackageModule :: FilePath -> Text -> FilePath -> Text -> IO ()
writePackageModule dir pkg relative source = do
  let root = dir </> ".marran" </> "packages" </> T.unpack pkg
      target = root </> relative
  createDirectoryIfMissing True (takeDirectory target)
  TIO.writeFile target source

writeLockFor :: FilePath -> [Text] -> IO ()
writeLockFor dir names =
  TIO.writeFile (dir </> "morko.lock") (renderLock (Lock (map registryPackage names)))

registryPackage :: Text -> LockPackage
registryPackage name =
  LockPackage
    { lockName = name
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
