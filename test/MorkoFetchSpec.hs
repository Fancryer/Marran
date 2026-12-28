{-# LANGUAGE OverloadedStrings #-}

-- | The fetch layer, with a @file://@ index and a tarball built in the test
--   directory: no network and no curl.  The git tests build a repository with
--   the @git@ on @PATH@ and skip their subject rather than the suite when it is
--   not there.
module MorkoFetchSpec (morkoFetchSpec) where

import Control.Exception (IOException, finally, try)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (createProcess, proc, waitForProcess)
import Test.Hspec

import GitRepository (gitIn, skipWithoutGit, withRepository, withTemporary)
import Ilyn (hashBytes)
import Morko.Cache (indexPagePath, tarballCacheDir)
import Morko.Fetch
import Morko.Index (IndexEntry(..))
import Morko.Page (CatalogEntry(..), PackagePage(..), renderCatalog, renderPage)
import Version (Range, Version, mkVersion, parseRange, renderRange)

morkoFetchSpec :: Spec
morkoFetchSpec = describe "fetch" $ do
  describe "pages from a local index" $ do
    it "reads the page and leaves a cached copy" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        writePage registry "tui"
        result <- fetchPage (local registry cache) "tui"
        map entryVersion <$> result `shouldBe` Right [mkVersion 0 1 0 [], mkVersion 0 2 0 []]
        cachedPage <- BS.readFile (indexPagePath cache ("file://" <> T.pack registry) "tui")
        BS.length cachedPage `shouldSatisfy` (> 0)

    it "reads the cache when the run is offline" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        writePage registry "tui"
        _ <- fetchPage (local registry cache) "tui"
        removePathForcibly registry
        result <- fetchPage ((local registry cache) {fetcherOffline = True}) "tui"
        map entryName <$> result `shouldBe` Right ["tui", "tui"]

    it "says the page is not cached when offline and never fetched" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        result <- fetchPage ((local registry cache) {fetcherOffline = True}) "tui"
        result `shouldSatisfy` isNoPage

    it "says the local index has no page" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        createDirectoryIfMissing True registry
        result <- fetchPage (local registry cache) "tui"
        result `shouldSatisfy` isNoPage

    it "rejects a page about another package" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        createDirectoryIfMissing True registry
        writeFile (registry </> "tui.av") (T.unpack (renderPage (PackagePage "core" [entry "core" (mkVersion 0 1 0 [])])))
        result <- fetchPage (local registry cache) "tui"
        result `shouldSatisfy` isBadPage "not `tui`"

    it "rejects malformed Av" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        createDirectoryIfMissing True registry
        writeFile (registry </> "tui.av") "{ name: \"tui\""
        result <- fetchPage (local registry cache) "tui"
        result `shouldSatisfy` isBadPage ""

  describe "the catalog" $ do
    it "reads index.av as the catalog" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        writeCatalog registry
        result <- fetchCatalog (local registry cache)
        map catalogName <$> result `shouldBe` Right ["range", "tui"]
        map catalogVersion <$> result `shouldBe`
          Right [mkVersion 0 1 0 [], mkVersion 0 2 0 []]
        map (renderRange . catalogMarr) <$> result `shouldBe`
          Right [">=0.2.9 <0.3.0", ">=0.2.9 <0.3.0"]

    it "returns the text it read, so `list --format av` prints the page" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        writePage registry "tui"
        source <- readFile (registry </> "tui.av")
        result <- fetchPageText (local registry cache) "tui"
        snd <$> result `shouldBe` Right (T.pack source)

    it "says the local index has no catalog" $
      withTempDir $ \dir -> do
        let registry = dir </> "index"
            cache = dir </> "cache"
        createDirectoryIfMissing True registry
        result <- fetchCatalog (local registry cache)
        result `shouldSatisfy` isNoPage

  describe "tarballs" $ do
    it "extracts a verified archive into the content-addressed cache" $
      withTempDir $ \dir -> do
        let source = dir </> "package"
            archive = dir </> "tui.tar.gz"
            cache = dir </> "cache"
        writePackageDir source
        makeArchive source archive
        digest <- hashBytes <$> BS.readFile archive
        result <- installArchive cache archive digest
        fmap (const ()) result `shouldBe` Right ()
        names <- listDirectory (tarballCacheDir cache digest)
        names `shouldContain` ["morko.av"]

    it "refuses an archive that is not the pinned one" $
      withTempDir $ \dir -> do
        let source = dir </> "package"
            archive = dir </> "tui.tar.gz"
            cache = dir </> "cache"
        writePackageDir source
        makeArchive source archive
        let digest = "sha256:" <> T.replicate 64 "0"
        result <- installArchive cache archive digest
        result `shouldSatisfy` isDigestError
        exists <- doesDirectoryExist (tarballCacheDir cache digest)
        exists `shouldBe` False

    it "does not download offline" $
      withTempDir $ \dir -> do
        let cache = dir </> "cache"
            fetcher = Fetcher cache "file://" True
            digest = "sha256:" <> T.replicate 64 "0"
        result <- fetchTarball fetcher "https://example.test/x.tar.gz" digest
        result `shouldSatisfy` isOffline

    it "takes the extracted tree when it is already cached" $
      withTempDir $ \dir -> do
        let source = dir </> "package"
            archive = dir </> "tui.tar.gz"
            cache = dir </> "cache"
        writePackageDir source
        makeArchive source archive
        digest <- hashBytes <$> BS.readFile archive
        _ <- installArchive cache archive digest
        result <- fetchTarball (Fetcher cache "file://" True) "https://example.test/x.tar.gz" digest
        result `shouldBe` Right (tarballCacheDir cache digest)

  describe "archive members" $ do
    it "accepts a package listing" $ do
      archiveProblem
        ["morko.av", "src/", "src/Widgets.marr"]
        [ "-rw-r--r-- 0/0 12 1970-01-01 00:00 morko.av"
        , "drwxr-xr-x 0/0 0 1970-01-01 00:00 src/"
        , "-rw-r--r-- 0/0 12 1970-01-01 00:00 src/Widgets.marr"
        ]
        `shouldBe` Nothing

    it "accepts the `./` prefix tar writes by itself" $
      archiveProblem
        ["./morko.av", "./src/", "./src/Widgets.marr"]
        [ "-rw-r--r-- 0/0 12 1970-01-01 00:00 ./morko.av"
        , "drwxr-xr-x 0/0 0 1970-01-01 00:00 ./src/"
        , "-rw-r--r-- 0/0 12 1970-01-01 00:00 ./src/Widgets.marr"
        ]
        `shouldBe` Nothing

    it "accepts a component that merely contains dots" $
      archiveProblem ["a..b/c.marr"] ["-rw-r--r-- 0/0 1 1970 a..b/c.marr"]
        `shouldBe` Nothing

    it "refuses an absolute path" $ do
      let problem = archiveProblem ["morko.av", "/etc/passwd"] ["-rw", "-rw"]
      problem `shouldSatisfy` mentions "absolute"
      problem `shouldSatisfy` mentions "/etc/passwd"

    it "refuses a Windows absolute path" $
      archiveProblem ["C:/Users/x"] ["-rw"]
        `shouldSatisfy` mentions "absolute"

    it "refuses a member that leaves the root" $
      map (\name -> archiveProblem [name] ["-rw"]) ["../escape", "a/../../b", "a\\..\\b"]
        `shouldSatisfy` all (mentions "leaves its root")

    it "refuses a symlink, a hardlink, a device and a fifo" $
      map (\kind -> archiveProblem ["x"] [kind <> " rest"])
        ["lrwxrwxrwx", "hrw-r--r--", "crw-rw-rw-", "prw-rw-rw-"]
        `shouldSatisfy` all (mentions "not a file or a directory")

    it "reports a path problem before a type problem" $
      archiveProblem ["/etc/passwd"] ["lrwxrwxrwx"]
        `shouldSatisfy` mentions "absolute"

    it "refuses a symlink before extracting the archive" $
      withTempDir $ \dir -> do
        let source = dir </> "package"
            archive = dir </> "link.tar.gz"
            cache = dir </> "cache"
        writePackageDir source
        created <-
          try (createFileLink "/etc/passwd" (source </> "link")) ::
            IO (Either IOException ())
        case created of
          Left _ -> pendingWith "this machine does not let the test make a symlink"
          Right () -> do
            makeArchive source archive
            digest <- hashBytes <$> BS.readFile archive
            result <- installArchive cache archive digest
            result `shouldSatisfy` isUnsafe
            exists <- doesDirectoryExist (tarballCacheDir cache digest)
            exists `shouldBe` False

  describe "git dependencies" $ do
    it "resolves a revision to a commit and keeps the tree without the repository" $
      withRepository $ \dir repo -> do
        result <- resolveGitRev (local "" (dir </> "cache")) (T.pack repo) "v1"
        case result of
          Left err -> expectationFailure (T.unpack (renderFetchError err))
          Right (tree, commit) -> do
            T.length commit `shouldBe` 40
            manifest <- doesFileExist (tree </> "morko.av")
            manifest `shouldBe` True
            repository <- doesDirectoryExist (tree </> ".git")
            repository `shouldBe` False

    it "reads a commit from the cache after the repository is gone" $
      withRepository $ \dir repo -> do
        resolved <- resolveGitRev (local "" (dir </> "cache")) (T.pack repo) "v1"
        case resolved of
          Left err -> expectationFailure (T.unpack (renderFetchError err))
          Right (tree, commit) -> do
            removePathForcibly repo
            again <- fetchGitCommit (local "" (dir </> "cache")) (T.pack repo) commit
            again `shouldBe` Right tree

    it "resolves the commit behind a tag, not the tag itself" $
      withRepository $ \dir repo -> do
        resolved <- resolveGitRev (local "" (dir </> "cache")) (T.pack repo) "v1"
        case resolved of
          Left err -> expectationFailure (T.unpack (renderFetchError err))
          Right (_, commit) -> do
            named <- gitIn "rev-parse --verify v1^{commit}" repo
            commit `shouldBe` T.strip (T.pack named)

    it "says a revision names no commit" $
      withRepository $ \dir repo -> do
        result <- resolveGitRev (local "" (dir </> "cache")) (T.pack repo) "v9"
        result `shouldSatisfy` isBadRevision "v9"

    it "does not clone offline" $
      withTemporary $ \dir ->
        skipWithoutGit $ do
          result <-
            fetchGitCommit
              (Fetcher (dir </> "cache") "file://" True)
              "https://example.test/shared"
              (T.replicate 40 "a")
          result `shouldSatisfy` isOfflineGit

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

local :: FilePath -> FilePath -> Fetcher
local registry cache =
  Fetcher
    { fetcherCacheRoot = cache
    , fetcherRegistry = "file://" <> T.pack registry
    , fetcherOffline = False
    }

-- | The catalog @index.av@ at the root of the local index.
writeCatalog :: FilePath -> IO ()
writeCatalog registry = do
  createDirectoryIfMissing True registry
  BS.writeFile (registry </> "index.av") (TE.encodeUtf8 (renderCatalog
    [ CatalogEntry "range" (mkVersion 0 1 0 []) (range ">=0.2.9 <0.3.0") "Intervals."
    , CatalogEntry "tui" (mkVersion 0 2 0 []) (range ">=0.2.9 <0.3.0") "Terminal."
    ]))

writePage :: FilePath -> T.Text -> IO ()
writePage registry name = do
  createDirectoryIfMissing True registry
  let page =
        PackagePage
          { pageName = name
          , pageVersions = [entry name (mkVersion 0 1 0 []), entry name (mkVersion 0 2 0 [])]
          }
  BS.writeFile (registry </> T.unpack name <> ".av") (TE.encodeUtf8 (renderPage page))

entry :: T.Text -> Version -> IndexEntry
entry name version =
  IndexEntry
    { entryName = name
    , entryVersion = version
    , entryMarr = range "^0.2.9"
    , entryUrl = "https://example.test/" <> name <> "/x.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "a"
    , entryDescription = name
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/" <> name
    , entryModules = "."
    , entryDeps = []
    , entryYanked = False
    }

writePackageDir :: FilePath -> IO ()
writePackageDir directory = do
  createDirectoryIfMissing True (directory </> "src")
  writeFile (directory </> "morko.av") "name \"tui\"\nversion \"0.1.0\"\nmarr \"^0.2.9\"\n"
  writeFile (directory </> "src" </> "Tui.marr") "module Tui where\n"

makeArchive :: FilePath -> FilePath -> IO ()
makeArchive source archive = do
  (_, _, _, handle) <-
    createProcess (proc "tar" ["-czf", archive, "-C", source, "."])
  exitCode <- waitForProcess handle
  exitCode `shouldBe` ExitSuccess

isNoPage :: Either FetchError a -> Bool
isNoPage = fetchError (\err -> case err of FetchNoPage _ _ -> True; _ -> False)

isBadPage :: T.Text -> Either FetchError a -> Bool
isBadPage needle =
  fetchError (\err -> case err of FetchBadPage message -> T.isInfixOf needle message; _ -> False)

isUnsafe :: Either FetchError a -> Bool
isUnsafe = fetchError (\err -> case err of FetchUnsafe _ -> True; _ -> False)

mentions :: T.Text -> Maybe T.Text -> Bool
mentions needle = maybe False (T.isInfixOf needle)

isDigestError :: Either FetchError a -> Bool
isDigestError = fetchError (\err -> case err of FetchDigest _ _ _ -> True; _ -> False)

isOffline :: Either FetchError a -> Bool
isOffline = fetchError (\err -> case err of FetchOffline _ -> True; _ -> False)

isOfflineGit :: Either FetchError a -> Bool
isOfflineGit = fetchError (\err -> case err of FetchOfflineGit _ -> True; _ -> False)

isBadRevision :: T.Text -> Either FetchError a -> Bool
isBadRevision needle =
  fetchError (\err -> case err of FetchBadRevision _ rev _ -> rev == needle; _ -> False)

fetchError :: (FetchError -> Bool) -> Either FetchError a -> Bool
fetchError predicate = either predicate (const False)

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "morko-fetch-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removePathForcibly path

range :: T.Text -> Range
range = either (error . T.unpack) id . parseRange
