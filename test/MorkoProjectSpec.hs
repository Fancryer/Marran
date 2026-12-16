{-# LANGUAGE OverloadedStrings #-}

-- | A whole project over a @file://@ index and a warm tarball cache: resolve,
--   write the lock, materialise, and refuse to resolve when the lock must
--   answer.
module MorkoProjectSpec (morkoProjectSpec) where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, openTempFile)
import System.Process (createProcess, proc, waitForProcess)
import Test.Hspec

import GitRepository (withRepository)
import Ilyn (hashBytes)
import Morko.Cache (projectPackagesDir)
import Morko.Fetch (Fetcher(..), installArchive)
import Morko.Index (IndexEntry(..))
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..))
import Morko.Manifest
  ( DepSource(..)
  , Dependency(..)
  , Manifest(..)
  , parseManifest
  )
import Morko.Page (PackagePage(..), renderPage)
import Morko.Project
import qualified StdlibSources
import Version (Range, Version, mkVersion, parseRange, parseVersion, renderVersion)

morkoProjectSpec :: Spec
morkoProjectSpec = describe "project" $ do
  it "resolves a registry dependency and writes the lock" $
    withProject $ \dir project cache _prepared -> do
      resolved <- resolveOnce dir project cache
      case resolved of
        Left err -> expectationFailure ("unexpected error: " <> T.unpack (renderProjectError err))
        Right (lock, warnings) -> do
          map lockName (lockPackages lock) `shouldBe` ["tui"]
          fmap lockVersion (findLock "tui" lock) `shouldBe` Just (mkVersion 0 1 1 [])
          warnings `shouldBe` []
          exists <- doesFileExist (project </> "morko.lock")
          exists `shouldBe` True

  it "keeps a fresh lock without reading the index" $
    withProject $ \dir project cache _prepared -> do
      locked <- resolveOnce dir project cache
      locked `shouldSatisfy` isRight
      removePathForcibly (registryOf dir)
      again <- resolveOnce dir project cache
      fmap (map lockVersion . lockPackages . fst) again `shouldBe` Right [mkVersion 0 1 1 []]

  it "refuses a stale lock under --locked" $
    withProject $ \dir project cache _prepared -> do
      _ <- resolveOnce dir project cache
      loaded <- loadProject project
      case loaded of
        Left err -> expectationFailure ("load failed: " <> T.unpack (renderProjectError err))
        Right loadedProject -> do
          fresh <- resolveProject (fetcher dir cache) True Set.empty loadedProject
          fresh `shouldSatisfy` isRight
          let changed =
                loadedProject
                  {projectManifest = (projectManifest loadedProject) {manifestDependencies = []}}
          stale <- resolveProject (fetcher dir cache) True Set.empty changed
          stale `shouldSatisfy` isStale

  it "materialises the selected package inside the project" $
    withProject $ \dir project cache _prepared -> do
      locked <- resolveOnce dir project cache
      case locked of
        Left err -> expectationFailure ("resolution failed: " <> T.unpack (renderProjectError err))
        Right (lock, _) -> do
          fetched <- materialise (fetcher dir cache) project lock
          fetched `shouldBe` Right ()
          manifestCopied <- doesFileExist (projectPackagesDir project </> "tui" </> "morko.av")
          manifestCopied `shouldBe` True
          moduleCopied <- doesFileExist (projectPackagesDir project </> "tui" </> "Tui.marr")
          moduleCopied `shouldBe` True

  it "resolves, locks and materialises a git dependency" $
    withRepository $ \dir repo -> do
      let projectDir = dir </> "app"
          cache = dir </> "cache"
      createDirectoryIfMissing True projectDir
      -- The reader requires an https url; the fetching layer takes the path
      -- of a repository as it is, so the fixture swaps the address only.
      manifest <- case parseManifest "morko.av" gitManifestText of
        Left err -> do
          expectationFailure ("expected a manifest, got: " <> show err)
          fail "unreachable"
        Right parsed ->
          pure
            parsed
              { manifestDependencies =
                  [Dependency "shared" (GitSource (T.pack repo) "v1")]
              }
      let project = Project {projectRoot = projectDir, projectManifest = manifest, projectLock = Nothing}
      resolved <- resolveProject (fetcher dir cache) False Set.empty project
      case resolved of
        Left err -> expectationFailure ("unexpected error: " <> T.unpack (renderProjectError err))
        Right (lock, _) -> do
          case fmap lockSource (findLock "shared" lock) of
            Just (GitLock url rev commit) -> do
              url `shouldBe` T.pack repo
              rev `shouldBe` "v1"
              T.length commit `shouldBe` 40
            other -> expectationFailure ("unexpected source: " <> show other)
          fetched <- materialise (fetcher dir cache) projectDir lock
          fetched `shouldBe` Right ()
          manifestCopied <- doesFileExist (projectPackagesDir projectDir </> "shared" </> "morko.av")
          manifestCopied `shouldBe` True
          repositoryCopied <- doesDirectoryExist (projectPackagesDir projectDir </> "shared" </> ".git")
          repositoryCopied `shouldBe` False
          -- The commit is cached, so the tree survives the repository.
          removePathForcibly repo
          again <- materialise (fetcher dir cache) projectDir lock
          again `shouldBe` Right ()

  it "reports the trees a cold project is missing, and none once fetched" $
    withProject $ \dir project cache _prepared -> do
      locked <- resolveOnce dir project cache
      case locked of
        Left err -> expectationFailure ("resolution failed: " <> T.unpack (renderProjectError err))
        Right (lock, _) -> do
          cold <- missingTrees project lock
          cold `shouldBe` ["tui"]
          fetched <- materialise (fetcher dir cache) project lock
          fetched `shouldBe` Right ()
          warm <- missingTrees project lock
          warm `shouldBe` []

  it "moves a package when it is updated" $
    withProject $ \dir project cache prepared -> do
      locked <- resolveOnce dir project cache
      locked `shouldSatisfy` isRight
      newest <- prepareVersion dir cache "tui" (mkVersion 0 1 2 [])
      writePage dir "tui" (prepared <> [newest])
      loaded <- loadProject project
      case loaded of
        Left err -> expectationFailure ("load failed: " <> T.unpack (renderProjectError err))
        Right loadedProject -> do
          moved <- resolveProject (fetcher dir cache) False (Set.singleton "tui") loadedProject
          fmap (map lockVersion . lockPackages . fst) moved `shouldBe` Right [mkVersion 0 1 2 []]

  it "leaves a carried built-in entry to the binary" $ withTempDir $ \dir -> do
    let lock = Lock [LockPackage "std.core" builtinVersion' BuiltinLock "src" []]
    missingTrees dir lock `shouldReturn` []
    materialise (fetcher dir (dir </> "cache")) dir lock `shouldReturn` Right ()
    doesDirectoryExist (projectPackagesDir dir </> "std.core") `shouldReturn` False

  it "fetches a built-in entry this compiler does not carry" $
    withProject $ \dir project cache _prepared -> do
      (version, digest) <- prepareVersion dir cache "std.core" (mkVersion 0 9 0 [])
      writePage dir "std.core" [(version, digest)]
      let lock = Lock [LockPackage "std.core" version BuiltinLock "src" []]
      missingTrees project lock `shouldReturn` ["std.core"]
      fetched <- materialise (fetcher dir cache) project lock
      fetched `shouldBe` Right ()
      manifestCopied <- doesFileExist (projectPackagesDir project </> "std.core" </> "morko.av")
      manifestCopied `shouldBe` True

  it "reports a built-in version the index does not have" $
    withProject $ \dir project cache _prepared -> do
      writePage dir "std.core" [(mkVersion 0 9 0 [], "sha256:" <> T.replicate 64 "b")]
      let version = mkVersion 0 9 1 []
          lock = Lock [LockPackage "std.core" version BuiltinLock "src" []]
      materialise (fetcher dir cache) project lock
        `shouldReturn` Left (ProjectNoIndexedVersion "std.core" version)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

gitManifestText :: Text
gitManifestText =
  T.unlines
    [ "name \"app\""
    , "version \"0.1.0\""
    , "marr \"^0.2.9\""
    , "deps {"
    , "  git [ { name \"shared\"  url \"https://example.test/shared\"  rev \"v1\" } ]"
    , "}"
    ]

manifestText :: Text
manifestText =
  T.unlines
    [ "name \"app\""
    , "version \"0.1.0\""
    , "marr \"^0.2.9\""
    , "deps {"
    , "  registry { \"tui\" \"^0.1\" }"
    , "}"
    ]

fetcher :: FilePath -> FilePath -> Fetcher
fetcher dir cache =
  Fetcher
    { fetcherCacheRoot = cache
    , fetcherRegistry = "file://" <> T.pack (registryOf dir)
    , fetcherOffline = False
    }

registryOf :: FilePath -> FilePath
registryOf dir = dir </> "index"

withProject :: (FilePath -> FilePath -> FilePath -> [(Version, Text)] -> IO a) -> IO a
withProject action = withTempDir $ \dir -> do
  let project = dir </> "app"
      cache = dir </> "cache"
  createDirectoryIfMissing True project
  createDirectoryIfMissing True cache
  createDirectoryIfMissing True (registryOf dir)
  writeFile (project </> "morko.av") (T.unpack manifestText)
  older <- prepareVersion dir cache "tui" (mkVersion 0 1 0 [])
  middle <- prepareVersion dir cache "tui" (mkVersion 0 1 1 [])
  writePage dir "tui" [older, middle]
  action dir project cache [older, middle]

prepareVersion :: FilePath -> FilePath -> Text -> Version -> IO (Version, Text)
prepareVersion dir cache name version = do
  let buildDir = dir </> "build"
      source = buildDir </> T.unpack name <> "-" <> T.unpack (renderVersion version)
      archive = buildDir </> T.unpack name <> "-" <> T.unpack (renderVersion version) <> ".tar.gz"
  createDirectoryIfMissing True source
  writeFile (source </> "morko.av") (T.unpack (packageManifest name version))
  writeFile (source </> "Tui.marr") "module Tui where\n"
  makeArchive source archive
  digest <- hashBytes <$> BS.readFile archive
  _ <- installArchive cache archive digest
  pure (version, digest)

writePage :: FilePath -> Text -> [(Version, Text)] -> IO ()
writePage dir name versions =
  writeFile
    (registryOf dir </> T.unpack name <> ".av")
    (T.unpack (renderPage (PackagePage name [entry name version digest | (version, digest) <- versions])))

packageManifest :: Text -> Version -> Text
packageManifest name version =
  T.unlines
    [ "name \"" <> name <> "\""
    , "version \"" <> renderVersion version <> "\""
    , "marr \"^0.2.9\""
    ]

entry :: Text -> Version -> Text -> IndexEntry
entry name version digest =
  IndexEntry
    { entryName = name
    , entryVersion = version
    , entryMarr = range "^0.2.9"
    , entryUrl = "https://example.test/" <> name <> "/x.tar.gz"
    , entrySha256 = digest
    , entryDescription = name
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/" <> name
    , entryModules = "."
    , entryDeps = []
    , entryYanked = False
    }

resolveOnce :: FilePath -> FilePath -> FilePath -> IO (Either ProjectError (Lock, [Text]))
resolveOnce dir project cache = do
  loaded <- loadProject project
  case loaded of
    Left err -> pure (Left err)
    Right loadedProject -> resolveProject (fetcher dir cache) False Set.empty loadedProject

findLock :: Text -> Lock -> Maybe LockPackage
findLock name lock = case [p | p <- lockPackages lock, lockName p == name] of
  package : _ -> Just package
  [] -> Nothing

makeArchive :: FilePath -> FilePath -> IO ()
makeArchive source archive = do
  createDirectoryIfMissing True (takeDirectory archive)
  (_, _, _, handle) <- createProcess (proc "tar" ["-czf", archive, "-C", source, "."])
  exitCode <- waitForProcess handle
  exitCode `shouldBe` ExitSuccess

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "morko-project-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removePathForcibly path

isRight :: Either a b -> Bool
isRight = either (const False) (const True)

isStale :: Either ProjectError a -> Bool
isStale = either (\err -> case err of ProjectStale _ -> True; _ -> False) (const False)

builtinVersion' :: Version
builtinVersion' = either (error . T.unpack) id (parseVersion StdlibSources.version)

range :: Text -> Range
range = either (error . T.unpack) id . parseRange
