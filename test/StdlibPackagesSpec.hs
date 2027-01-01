{-# LANGUAGE OverloadedStrings #-}

-- | The standard library as eight packages (design §1, §3, §9).
--
--   The compiler suite is the only harness these packages have: their tests
--   are the modules compiled by "StdlibSpec" and "StdlibVmSpec", and the checks
--   here cover the properties the registry cannot see — one module name in one
--   package, one version for the set, and a lock that either names the
--   snapshot exactly or replaces the whole library.
module StdlibPackagesSpec (stdlibPackagesSpec) where

import Control.Monad (forM_)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath (normalise, (</>))
import Test.Hspec

import GitRepository (withTemporary)
import Loader (LoadError(..), loadProgram)
import Module (Program(..), Unit(..))
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..), renderLock)
import Morko.Manifest (Manifest(..), parseManifest)
import qualified StdlibSources
import Version (mkVersion, mkVersion4, renderRange, satisfiesAny)

stdlibPackagesSpec :: Spec
stdlibPackagesSpec = describe "standard-library packages" $ do
  describe "the set" $ do
    it "ships the eight packages of the design" $ do
      map fst StdlibSources.packages
        `shouldBe` [ "std.containers"
                   , "std.core"
                   , "std.math"
                   , "std.net"
                   , "std.regex"
                   , "std.system"
                   , "std.test"
                   , "std.text"
                   ]

    it "declares one version for the whole library" $ do
      let versions = [version | (_, version, _) <- StdlibSources.builtin]
      length versions `shouldBe` 8
      versions `shouldBe` replicate 8 StdlibSources.version

    it "keeps every module in one package" $ do
      let modules = Map.elems StdlibSources.modulePaths
      length modules `shouldBe` length (unique modules)

    it "carries the module count of the design" $ do
      let count name =
            length
              [ ()
              | path <- Map.elems StdlibSources.modulePaths
              , T.pack ("packages/" <> T.unpack name <> "/") `T.isPrefixOf` T.pack path
              ]
      map count (map fst StdlibSources.packages)
        `shouldBe` [6, 4, 2, 2, 1, 8, 1, 7]

    it "puts each module under its package's module directory" $ do
      forM_ (Map.toList StdlibSources.modulePaths) $ \(moduleName, path) -> do
        let dirs = Map.toList StdlibSources.packageModules
            owners =
              [ name
              | (name, dir) <- dirs
              , T.pack ("packages/" <> T.unpack name <> "/" <> dir <> "/") `T.isPrefixOf` T.pack path
              ]
        length owners `shouldBe` 1
        let owner = case owners of
              (o : _) -> o
              [] -> error "StdlibPackagesSpec: module has no owner package"
            dir = maybe "." id (Map.lookup owner StdlibSources.packageModules)
        T.pack path
          `shouldBe` T.pack
            ("packages/" <> T.unpack owner <> "/" <> dir <> "/" <> T.unpack moduleName <> ".marr")

    it "pins every standard-library dependency exactly" $ do
      forM_ StdlibSources.builtin $ \(_, _, deps) ->
        forM_ deps $ \(_, range) -> do
          T.take 1 range `shouldBe` "="
          range `shouldBe` ("=" <> StdlibSources.version)

    it "declares a compiler range that admits 0.3.0.6 and later 0.3.0.x" $ do
      forM_ StdlibSources.builtin $ \(name, _, _) -> do
        let path = "packages" </> T.unpack name </> "morko.av"
        source <- TIO.readFile path
        manifest <- case parseManifest path source of
          Left err -> do
            expectationFailure (show err)
            fail "unreachable"
          Right parsed -> pure parsed
        renderRange (manifestMarr manifest) `shouldBe` ">=0.3.0.6 <0.4.0"
        manifestMarr manifest `satisfiesAny` mkVersion4 0 3 0 6 [] `shouldBe` True
        manifestMarr manifest `satisfiesAny` mkVersion4 0 3 0 7 [] `shouldBe` True
        manifestMarr manifest `satisfiesAny` mkVersion4 0 3 0 8 [] `shouldBe` True
        manifestMarr manifest `satisfiesAny` mkVersion4 0 4 0 0 [] `shouldBe` False

  describe "a bare import from the built-in set" $ do
    it "spells every path the way the graph does" $
      withTemporary $ \dir -> do
        let main = dir </> "main.marr"
        TIO.writeFile main
          "module Main\nimport maybe [Maybe Some None]\n\nfunct main () : () = ()\n"
        result <- loadProgram main
        case result of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right program ->
            concatMap unitPaths (progUnits program)
              `shouldSatisfy` all (\path -> normalise path == path)

  describe "a lock that turns the built-in set off" $ do
    it "reads every flat import from the locked trees" $
      withLockedProject $ \project -> do
        result <- loadProgram (project </> "main.marr")
        case result of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right program -> do
            let paths = concatMap unitPaths (progUnits program)
            paths
              `shouldSatisfy` elem
                (project </> ".marran" </> "packages" </> "std.containers" </> "src" </> "list.marr")
            paths
              `shouldSatisfy` elem
                (project </> ".marran" </> "packages" </> "std.core" </> "src" </> "maybe.marr")
            map T.pack paths `shouldSatisfy` all (T.isPrefixOf (T.pack project))

    it "answers a module the lock does not carry with a missing-module error" $
      withFixtureProject $ \_ project -> do
        TIO.writeFile (project </> "lone.marr") loneProgram
        result <- loadProgram (project </> "lone.marr")
        case result of
          Right _ ->
            expectationFailure "`list` came from the built-in set, which the lock turned off"
          Left err -> do
            leMessage err `shouldSatisfy` T.isInfixOf "cannot find the module `list`"
            leNotes err
              `shouldSatisfy` any (T.isInfixOf "pins the standard library at std.core 0.9.9")

    it "reads a standard package through its package scope from the locked tree" $ do
      withLockedProject $ \project -> do
        TIO.writeFile (project </> "main.marr") $ T.unlines
          [ "module Main"
          , "import @std.containers list [map]"
          , ""
          , "funct main () : () = ()"
          ]
        result <- loadProgram (project </> "main.marr")
        case result of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right program ->
            map T.pack (concatMap unitPaths (progUnits program))
              `shouldSatisfy` elem
                (T.pack (project </> ".marran" </> "packages" </> "std.containers" </> "src" </> "list.marr"))

    it "reads a fixture package through its locked module directory" $
      withFixtureProject $ \_ project -> do
        result <- loadProgram (project </> "main.marr")
        case result of
          Left err -> expectationFailure (T.unpack (leMessage err))
          Right program -> do
            let paths = map T.pack (concatMap unitPaths (progUnits program))
            paths `shouldSatisfy` any (T.isSuffixOf (T.pack ("text" </> "src" </> "text.marr")))
            paths `shouldSatisfy` any (T.isSuffixOf (T.pack ("core" </> "src" </> "maybe.marr")))
            length paths `shouldBe` 3

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

mainProgram :: Text
mainProgram =
  T.unlines
    [ "module Main"
    , "import list [map]"
    , ""
    , "funct main () : () = ()"
    ]

loneProgram :: Text
loneProgram =
  T.unlines
    [ "module Main"
    , "import list [map]"
    , ""
    , "funct main () : () = ()"
    ]

-- | A project whose lock names all eight at the compiler's version as ordinary
--   registry entries: the whole library comes from the trees, not the binary.
withLockedProject :: (FilePath -> IO a) -> IO a
withLockedProject action = withTemporary $ \root -> do
  let project = root </> "app"
      packages = [name | (name, _, _) <- StdlibSources.builtin]
  createDirectoryIfMissing True project
  forM_ packages $ \name ->
    copyTree
      ("packages" </> T.unpack name)
      (project </> ".marran" </> "packages" </> T.unpack name)
  TIO.writeFile (project </> "main.marr") mainProgram
  TIO.writeFile (project </> "morko.lock") (renderLock (Lock (map entry packages)))
  action project
  where
    entry name =
      LockPackage
        { lockName = name
        , lockVersion = mkVersion 0 2 9 []
        , lockSource =
            RegistryLock
              ("https://example.test/" <> name <> ".tar.gz")
              ("sha256:" <> T.replicate 64 "a")
        , lockModules = "src"
        , lockDeps = []
        }

-- | A project whose lock turns the built-in set off with a path fixture at
--   another version: @std.text@ is a one-module package that imports
--   @std.core@, and neither is the snapshot.
withFixtureProject :: (FilePath -> FilePath -> IO a) -> IO a
withFixtureProject action = withTemporary $ \root -> do
  let project = root </> "app"
      core = root </> "core"
      text = root </> "text"
  createDirectoryIfMissing True project
  writeCore core
  writeText text
  TIO.writeFile (project </> "main.marr")
    (T.unlines
      [ "module Main"
      , "import text [hello]"
      , ""
      , "funct main () : Int = hello ()"
      ])
  TIO.writeFile (project </> "morko.lock")
    (renderLock
      (Lock
        [ LockPackage "std.core" (mkVersion 0 9 9 []) (PathLock "../core") "src" []
        , LockPackage "std.text" (mkVersion 0 9 9 []) (PathLock "../text") "src" []
        ]))
  action root project

writeCore :: FilePath -> IO ()
writeCore root = do
  createDirectoryIfMissing True (root </> "src")
  TIO.writeFile (root </> "marr.av") "modules \"src\"\n"
  TIO.writeFile (root </> "morko.av")
    (T.unlines
      [ "name \"std.core\""
      , "version \"0.9.9\""
      , "marr \"^0.2.9\""
      ])
  TIO.writeFile (root </> "src" </> "maybe.marr")
    (T.unlines
      [ "module Maybe [thing]"
      , ""
      , "funct thing () : Int = 1"
      ])

writeText :: FilePath -> IO ()
writeText root = do
  createDirectoryIfMissing True (root </> "src")
  TIO.writeFile (root </> "marr.av") "modules \"src\"\n"
  TIO.writeFile (root </> "morko.av")
    (T.unlines
      [ "name \"std.text\""
      , "version \"0.9.9\""
      , "marr \"^0.2.9\""
      ])
  TIO.writeFile (root </> "src" </> "text.marr")
    (T.unlines
      [ "module Text [hello]"
      , "import maybe [thing]"
      , ""
      , "funct hello () : Int = thing ()"
      ])

-- | Copy a tree, so a test never shares the repository's files with a loader.
copyTree :: FilePath -> FilePath -> IO ()
copyTree source target = do
  createDirectoryIfMissing True target
  entries <- listDirectory source
  forM_ entries $ \name -> do
    directory <- doesDirectoryExist (source </> name)
    if directory
      then copyTree (source </> name) (target </> name)
      else do
        there <- doesFileExist (source </> name)
        if there then copyFile (source </> name) (target </> name) else pure ()

copyFile :: FilePath -> FilePath -> IO ()
copyFile source target = do
  text <- TIO.readFile source
  TIO.writeFile target text

-- | Distinct elements, keeping the first occurrence.
unique :: Ord a => [a] -> [a]
unique = go []
  where
    go seen [] = reverse seen
    go seen (x : rest)
      | x `elem` seen = go seen rest
      | otherwise = go (x : seen) rest
