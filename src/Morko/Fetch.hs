{-# LANGUAGE OverloadedStrings #-}

-- | Getting bytes onto disk: one page, one tarball (design §6.3, §8.1).
--
--   A page is fetched over @https://@ with its saved validator, or read from a
--   @file://@ index while that index is still a directory.  A tarball is
--   downloaded, checked against the digest the index pins, and only then
--   extracted into the content-addressed cache.  A digest that does not match
--   leaves the cache as it was: the extraction happens in a temporary
--   directory that is renamed into place at the end.
--
--   Offline, nothing is fetched: a page comes from its cache file and a
--   tarball from its cache directory, or the answer is that the cache lacks it.
module Morko.Fetch (
  Fetcher(..),
  FetchError(..),
  renderFetchError,
  fetchPage,
  fetchTarball,
  installArchive
) where

import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , removeFile
  , removePathForcibly
  , renameDirectory
  )
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hClose, openTempFile)

import Ilyn (hashBytes)
import Morko.Cache (indexEtagPath, indexPagePath, tarballCacheDir)
import Morko.Error (renderMorkoError)
import Morko.Index (IndexEntry)
import Morko.Page (PackagePage(..), parsePage)
import Morko.Registry (pageUrl)
import Morko.Tool
  ( ToolError
  , curlDownload
  , curlPage
  , renderToolError
  , runCommand
  , tarExtract
  )

-- | What one run is allowed to do.
data Fetcher = Fetcher
  { fetcherCacheRoot :: FilePath
  , fetcherRegistry :: Text
  , fetcherOffline :: Bool
  } deriving (Eq, Show)

data FetchError
  = -- | No page for this name, and why.
    FetchNoPage Text Text
  | -- | A tool could not run or failed.
    FetchTool ToolError
  | -- | The page is not a page.
    FetchBadPage Text
  | -- | The tarball is not the one the index pinned.
    FetchDigest Text Text Text
  | -- | The cache has no tarball and fetching is not allowed.
    FetchOffline Text
  | -- | The local disk refused to cooperate.
    FetchIo FilePath Text
  deriving (Eq, Show)

renderFetchError :: FetchError -> Text
renderFetchError err = case err of
  FetchNoPage name reason -> "no page for `" <> name <> "`: " <> reason
  FetchTool toolError -> renderToolError toolError
  FetchBadPage text -> text
  FetchDigest where_ expected actual ->
    "the tarball at " <> where_ <> " is not " <> expected <> " (it is " <> actual <> ")"
  FetchOffline digest ->
    "`" <> digest <> "` is not in the tarball cache, and the run is offline"
  FetchIo path reason -> "cannot use " <> T.pack path <> ": " <> reason

-- ---------------------------------------------------------------------------
-- Pages
-- ---------------------------------------------------------------------------

-- | The entries of one package.
fetchPage :: Fetcher -> Text -> IO (Either FetchError [IndexEntry])
fetchPage fetcher name = do
  let root = fetcherCacheRoot fetcher
      registry = fetcherRegistry fetcher
      cached = indexPagePath root registry name
  if fetcherOffline fetcher
    then readCached name cached
    else case T.stripPrefix "file://" registry of
      Just directory -> readLocal name (T.unpack directory </> T.unpack name <> ".av") cached
      Nothing -> fetchRemote name (pageUrl registry name) cached
  where
    root = fetcherCacheRoot fetcher
    registry = fetcherRegistry fetcher

    fetchRemote name url cached = do
      parent <- ensureParent cached
      case parent of
        Left err -> pure (Left err)
        Right () -> do
          fetched <- runCommand (curlPage url (indexEtagPath root registry name) cached)
          case fetched of
            Left toolError -> pure (Left (FetchTool toolError))
            Right _ -> readCached name cached

    readLocal name source cached = do
      exists <- doesFileExist source
      if not exists
        then pure (Left (FetchNoPage name ("there is no " <> T.pack source)))
        else do
          read <- try (BS.readFile source) :: IO (Either IOException ByteString)
          case read of
            Left ioError -> pure (Left (FetchIo source (T.pack (show ioError))))
            Right bytes -> do
              _ <- ensureParent cached
              written <- try (BS.writeFile cached bytes) :: IO (Either IOException ())
              case written of
                Left ioError -> pure (Left (FetchIo cached (T.pack (show ioError))))
                Right () -> parseCached name cached

    readCached name cached = do
      exists <- doesFileExist cached
      if exists then parseCached name cached else pure (Left (FetchNoPage name "it is not cached"))

    parseCached name cached = do
      read <- try (BS.readFile cached) :: IO (Either IOException ByteString)
      pure $ case read of
        Left ioError -> Left (FetchIo cached (T.pack (show ioError)))
        Right bytes -> case decode cached bytes of
          Left reason -> Left (FetchBadPage reason)
          Right source -> case parsePage cached source of
            Left pageError -> Left (FetchBadPage (renderMorkoError pageError))
            Right page
              | pageName page /= name ->
                  Left (FetchBadPage ("the page is about `" <> pageName page <> "`, not `" <> name <> "`"))
              | otherwise -> Right (pageVersions page)

    decode cached bytes = case TE.decodeUtf8' bytes of
      Left _ -> Left ("the page " <> T.pack cached <> " is not UTF-8")
      Right source -> Right source

ensureParent :: FilePath -> IO (Either FetchError ())
ensureParent path = do
  created <- try (createDirectoryIfMissing True (takeDirectory path)) :: IO (Either IOException ())
  pure $ case created of
    Left ioError -> Left (FetchIo (takeDirectory path) (T.pack (show ioError)))
    Right () -> Right ()

-- ---------------------------------------------------------------------------
-- Tarballs
-- ---------------------------------------------------------------------------

-- | The extracted tree of one tarball, fetching it when the run may.
fetchTarball :: Fetcher -> Text -> Text -> IO (Either FetchError FilePath)
fetchTarball fetcher url digest = do
  let root = fetcherCacheRoot fetcher
      target = tarballCacheDir root digest
  cached <- doesDirectoryExist target
  if cached
    then pure (Right target)
    else
      if fetcherOffline fetcher
        then pure (Left (FetchOffline digest))
        else download root url digest target

download :: FilePath -> Text -> Text -> FilePath -> IO (Either FetchError FilePath)
download root url digest target = do
  let archiveDir = root </> "downloads"
  prepared <- ensureParent (archiveDir </> "archive")
  case prepared of
    Left err -> pure (Left err)
    Right () ->
      withTempFile archiveDir "morko-" $ \archive -> do
        fetched <- runCommand (curlDownload url archive)
        case fetched of
          Left toolError -> pure (Left (FetchTool toolError))
          Right _ -> installArchiveInto root archive digest target

-- | Verify an archive already on disk and extract it into the cache, where
--   @target@ is the content-addressed directory.
installArchive :: FilePath -> FilePath -> Text -> IO (Either FetchError FilePath)
installArchive root archive digest =
  installArchiveInto root archive digest (tarballCacheDir root digest)

installArchiveInto :: FilePath -> FilePath -> Text -> FilePath -> IO (Either FetchError FilePath)
installArchiveInto _ archive digest target = do
  read <- try (BS.readFile archive) :: IO (Either IOException ByteString)
  case read of
    Left ioError -> pure (Left (FetchIo archive (T.pack (show ioError))))
    Right bytes
      | hashBytes bytes /= digest ->
          pure (Left (FetchDigest (T.pack (takeFileName archive)) digest (hashBytes bytes)))
      | otherwise -> extract archive target

extract :: FilePath -> FilePath -> IO (Either FetchError FilePath)
extract archive target = do
  createDirectoryIfMissing True (takeDirectory target)
  withTempDirectory (takeDirectory target) "morko-" $ \staging -> do
    result <- runCommand (tarExtract archive staging)
    case result of
      Left toolError -> pure (Left (FetchTool toolError))
      Right _ -> do
        moved <- try (renameDirectory staging target) :: IO (Either IOException ())
        pure $ case moved of
          Left ioError -> Left (FetchIo target (T.pack (show ioError)))
          Right () -> Right target

withTempFile :: FilePath -> String -> (FilePath -> IO a) -> IO a
withTempFile directory template action = do
  (path, handle) <- openTempFile directory template
  hClose handle
  bracket (pure path) (ignoring . removeFile) action

withTempDirectory :: FilePath -> String -> (FilePath -> IO a) -> IO a
withTempDirectory directory template action = do
  (path, handle) <- openTempFile directory template
  hClose handle
  let made = path <> ".d"
  createDirectory made
  bracket (pure made) (ignoring . removePathForcibly) action

ignoring :: IO () -> IO ()
ignoring action = do
  _ <- try action :: IO (Either IOException ())
  pure ()
