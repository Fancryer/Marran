{-# LANGUAGE OverloadedStrings #-}

-- | The fetch layer, with a @file://@ index and a tarball built in the test
--   directory: no network and no curl.
module MorkoFetchSpec (morkoFetchSpec) where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (proc, waitForProcess, createProcess)
import Test.Hspec

import Ilyn (hashBytes)
import Morko.Cache (indexPagePath, tarballCacheDir)
import Morko.Fetch
import Morko.Index (IndexEntry(..))
import Morko.Page (PackagePage(..), renderPage)
import Version (Range, Version, mkVersion, parseRange)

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

writePage :: FilePath -> T.Text -> IO ()
writePage registry name = do
  createDirectoryIfMissing True registry
  let page =
        PackagePage
          { pageName = name
          , pageVersions = [entry name (mkVersion 0 1 0 []), entry name (mkVersion 0 2 0 [])]
          }
  writeFile (registry </> T.unpack name <> ".av") (T.unpack (renderPage page))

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

isDigestError :: Either FetchError a -> Bool
isDigestError = fetchError (\err -> case err of FetchDigest _ _ _ -> True; _ -> False)

isOffline :: Either FetchError a -> Bool
isOffline = fetchError (\err -> case err of FetchOffline _ -> True; _ -> False)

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
