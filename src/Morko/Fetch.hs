{-# LANGUAGE OverloadedStrings #-}

-- | Getting bytes onto disk: one page, one tarball, one commit (design §6.3,
--   §8.1).
--
--   A page is fetched over @https://@ with its saved validator, or read from a
--   @file://@ index while that index is still a directory.  A tarball is
--   downloaded, checked against the digest the index pins, and only then
--   extracted into the content-addressed cache.  A git dependency is cloned,
--   its revision resolved to a commit, and the commit checked out into
--   @git/<sha256(url)>/<commit>/@.  A digest that does not match and a clone
--   that fails leave the cache as it was: everything happens in a temporary
--   directory that is renamed into place at the end.
--
--   A clone keeps the repository only long enough to check the commit out: the
--   cache entry is the tree, without @.git@, so it looks exactly like an
--   extracted tarball and @fetch@ copies a package and never a repository.
--
--   Offline, nothing is fetched: a page comes from its cache file, a tarball
--   from its cache directory and a commit from the git cache, or the answer is
--   that the cache lacks it.
module Morko.Fetch (
  Fetcher(..),
  FetchError(..),
  renderFetchError,
  fetchPage,
  fetchPageText,
  fetchCatalog,
  fetchCatalogText,
  fetchTarball,
  fetchGitCommit,
  resolveGitRev,
  installArchive,
  archiveProblem
) where

import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAscii, isAlpha, isHexDigit)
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
import Morko.Cache (gitCacheBase, gitCacheDir, indexEtagPath, indexPagePath, tarballCacheDir)
import Morko.Error (renderMorkoError)
import Morko.Index (IndexEntry)
import Morko.Page (CatalogEntry, PackagePage(..), parseCatalog, parsePage)
import Morko.Registry (normaliseBase, pageUrl)
import Morko.Tool
  ( Command
  , ToolError(..)
  , curlDownload
  , curlPage
  , gitCheckout
  , gitClone
  , gitRevParse
  , renderToolError
  , runCommand
  , tarExtract
  , tarList
  , tarListVerbose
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
  | -- | A git revision does not name a commit.
    FetchBadRevision Text Text Text
  | -- | The git cache lacks a tree and cloning is not allowed; the text says
    --   what would have needed the clone.
    FetchOfflineGit Text
  | -- | The archive claims a member @fetch@ refuses to write.
    FetchUnsafe Text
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
  FetchBadRevision url rev said ->
    "`" <> rev <> "` of " <> url <> " does not name a commit"
      <> (if T.null (T.strip said) then "" else ": git said `" <> T.strip said <> "`")
  FetchOfflineGit text -> text
  FetchUnsafe text -> text
  FetchIo path reason -> "cannot use " <> T.pack path <> ": " <> reason

-- ---------------------------------------------------------------------------
-- Pages
-- ---------------------------------------------------------------------------

-- | The entries of one package.
fetchPage :: Fetcher -> Text -> IO (Either FetchError [IndexEntry])
fetchPage fetcher name = do
  fetched <- fetchPageText fetcher name
  pure $ case fetched of
    Left err -> Left err
    Right (cached, source) -> case parsePage cached source of
      Left pageError -> Left (FetchBadPage (renderMorkoError pageError))
      Right page
        | pageName page /= name ->
            Left (FetchBadPage ("the page is about `" <> pageName page <> "`, not `" <> name <> "`"))
        | otherwise -> Right (pageVersions page)

-- | The text of one package page, as the registry published it, with the file
--   it was read from.  @list --format av@ prints this text unchanged.
fetchPageText :: Fetcher -> Text -> IO (Either FetchError (FilePath, Text))
fetchPageText fetcher name =
  fetchText fetcher name (indexPagePath root registry name) (pageUrl registry name)
  where
    root = fetcherCacheRoot fetcher
    registry = fetcherRegistry fetcher

-- | The catalog at the root of the registry.
fetchCatalog :: Fetcher -> IO (Either FetchError [CatalogEntry])
fetchCatalog fetcher = do
  fetched <- fetchCatalogText fetcher
  pure $ case fetched of
    Left err -> Left err
    Right (cached, source) -> case parseCatalog cached source of
      Left pageError -> Left (FetchBadPage (renderMorkoError pageError))
      Right entries -> Right entries

-- | The text of the catalog, @index.av@, and the file it was read from.
fetchCatalogText :: Fetcher -> IO (Either FetchError (FilePath, Text))
fetchCatalogText fetcher =
  fetchText fetcher "index" (indexPagePath root registry "index")
    (normaliseBase registry <> "index.av")
  where
    root = fetcherCacheRoot fetcher
    registry = fetcherRegistry fetcher

-- | One page: from the cache while offline, from a local index when the
--   registry is a @file://@ directory, or from the network.
fetchText :: Fetcher -> Text -> FilePath -> Text -> IO (Either FetchError (FilePath, Text))
fetchText fetcher name cached url
  | fetcherOffline fetcher = readCached
  | Just directory <- T.stripPrefix "file://" (fetcherRegistry fetcher) =
      readLocal (T.unpack directory </> T.unpack name <> ".av")
  | otherwise = fetchRemote
  where
    root = fetcherCacheRoot fetcher
    registry = fetcherRegistry fetcher

    fetchRemote = do
      parent <- ensureParent cached
      case parent of
        Left err -> pure (Left err)
        Right () -> do
          fetched <- runCommand (curlPage url (indexEtagPath root registry name) cached)
          case fetched of
            Left toolError -> pure (Left (FetchTool toolError))
            Right _ -> readCached

    readLocal source = do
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
                Right () -> readCached

    readCached = do
      exists <- doesFileExist cached
      if not exists
        then pure (Left (FetchNoPage name "it is not cached"))
        else do
          read <- try (BS.readFile cached) :: IO (Either IOException ByteString)
          pure $ case read of
            Left ioError -> Left (FetchIo cached (T.pack (show ioError)))
            Right bytes -> case TE.decodeUtf8' bytes of
              Left _ -> Left (FetchBadPage ("the page " <> T.pack cached <> " is not UTF-8"))
              Right source -> Right (cached, source)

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
  stored <- try (BS.readFile archive) :: IO (Either IOException ByteString)
  case stored of
    Left failure -> pure (Left (FetchIo archive (T.pack (show failure))))
    Right bytes
      | hashBytes bytes /= digest ->
          pure (Left (FetchDigest (T.pack (takeFileName archive)) digest (hashBytes bytes)))
      | otherwise -> extract archive target

extract :: FilePath -> FilePath -> IO (Either FetchError FilePath)
extract archive target = do
  createDirectoryIfMissing True (takeDirectory target)
  -- The digest proves which bytes arrived, not what they contain.  A tarball
  --   is written by the package's author, so its members are read first and
  --   nothing is extracted when one of them would leave the staging directory.
  checked <- checkArchive archive
  case checked of
    Left err -> pure (Left err)
    Right () ->
      withTempDirectory (takeDirectory target) "morko-" $ \staging -> do
        result <- runCommand (tarExtract archive staging)
        case result of
          Left toolError -> pure (Left (FetchTool toolError))
          Right _ -> do
            moved <- try (renameDirectory staging target) :: IO (Either IOException ())
            pure $ case moved of
              Left failure -> Left (FetchIo target (T.pack (show failure)))
              Right () -> Right target

-- | Ask @tar@ what the archive holds and refuse it before extraction.
checkArchive :: FilePath -> IO (Either FetchError ())
checkArchive archive = do
  names <- listing (tarList archive)
  types <- listing (tarListVerbose archive)
  pure $ do
    names' <- names
    types' <- types
    case archiveProblem names' types' of
      Nothing -> Right ()
      Just problem -> Left (FetchUnsafe problem)
  where
    listing :: Command -> IO (Either FetchError [Text])
    listing command = do
      outcome <- runCommand command
      pure $ case outcome of
        Left toolError -> Left (FetchTool toolError)
        Right output -> Right (T.lines output)

-- | The rule an archive's own listing has to pass.  Both lists come from
--   @tar@ with the same member order: the names, and the verbose lines whose
--   first character says the type.  A member whose path is absolute, whose
--   path has a @..@ component, or whose type is not a file or a directory is
--   refused.  A name is split on both separators because @tar@ on Windows
--   reads @\\@ as one.
archiveProblem :: [Text] -> [Text] -> Maybe Text
archiveProblem names types =
  firstJust (map nameProblem (filter (not . T.null) names))
    `orElse` firstJust (map typeProblem (filter (not . T.null) types))
  where
    orElse (Just problem) _ = Just problem
    orElse Nothing other = other

    firstJust = foldr (\item rest -> item `orElse` rest) Nothing

    nameProblem name
      | absolute name =
          Just ("the tarball has an absolute member `" <> T.take 120 name <> "`")
      | ".." `elem` components name =
          Just ("the tarball has a member that leaves its root: `" <> T.take 120 name <> "`")
      | otherwise = Nothing

    typeProblem line = case T.uncons line of
      Nothing -> Nothing
      Just (kind, _)
        | kind == '-' || kind == 'd' -> Nothing
        | otherwise ->
            Just
              ( "the tarball has a member that is not a file or a directory: `"
                  <> T.take 120 (T.dropWhileEnd (== ' ') line)
                  <> "`"
              )

    absolute name =
      case T.uncons name of
        Just (c, _) | c == '/' || c == '\\' -> True
        _ -> case T.uncons name of
          Just (drive, rest) ->
            isAscii drive
              && isAlpha drive
              && case T.uncons rest of
                Just (':', _) -> True
                _ -> False
          Nothing -> False

    components name = filter (not . T.null) (T.split (\c -> c == '/' || c == '\\') name)

-- ---------------------------------------------------------------------------
-- Git
-- ---------------------------------------------------------------------------

-- | The tree of one commit, from the cache or from a clone.
fetchGitCommit :: Fetcher -> Text -> Text -> IO (Either FetchError FilePath)
fetchGitCommit fetcher url commit = do
  let base = gitCacheBase (fetcherCacheRoot fetcher) url
      target = gitCacheDir (fetcherCacheRoot fetcher) url commit
  cached <- doesDirectoryExist target
  if cached
    then pure (Right target)
    else
      if fetcherOffline fetcher
        then
          pure
            ( Left
                ( FetchOfflineGit
                    ( "the commit " <> commit <> " of " <> url
                        <> " is not in the git cache, and the run is offline"
                    )
                )
            )
        else do
          prepared <- ensureDirectory base
          case prepared of
            Left err -> pure (Left err)
            Right () ->
              withTempDirectory base "morko-" $ \staging ->
                withClone url staging (checkOut staging commit target)

-- | The tree a revision names, and the commit it resolved to, so the lock can
--   pin both the written revision and the commit behind it.
resolveGitRev :: Fetcher -> Text -> Text -> IO (Either FetchError (FilePath, Text))
resolveGitRev fetcher url rev = do
  let base = gitCacheBase (fetcherCacheRoot fetcher) url
  if fetcherOffline fetcher
    then
      pure
        ( Left
            ( FetchOfflineGit
                ("resolving `" <> rev <> "` of " <> url <> " needs a clone, and the run is offline")
            )
        )
    else do
      prepared <- ensureDirectory base
      case prepared of
        Left err -> pure (Left err)
        Right () ->
          withTempDirectory base "morko-" $ \staging ->
            withClone url staging $ do
              resolved <- runCommand (gitRevParse staging rev)
              case resolved of
                Left toolError -> case toolError of
                  ToolUnavailable _ _ -> pure (Left (FetchTool toolError))
                  -- @git rev-parse --verify@ exits non-zero for a revision it
                  -- cannot find, and that is a fact about the manifest rather
                  -- than a failure of the tool: it is reported as the bad
                  -- revision it is, with git's own words at the end.
                  ToolFailed _ _ said -> pure (Left (FetchBadRevision url rev said))
                Right output
                  | not (looksLikeCommit (T.strip output)) ->
                      pure (Left (FetchBadRevision url rev (T.strip output)))
                  | otherwise -> do
                      let commit = T.strip output
                          target = base </> T.unpack commit
                      cached <- doesDirectoryExist target
                      if cached
                        then pure (Right (target, commit))
                        else fmap (fmap (\tree -> (tree, commit))) (checkOut staging commit target)

-- | Check a commit out in a clone and put the tree where the commit belongs.
checkOut :: FilePath -> Text -> FilePath -> IO (Either FetchError FilePath)
checkOut staging commit target = do
  checked <- runCommand (gitCheckout staging commit)
  case checked of
    Left toolError -> pure (Left (FetchTool toolError))
    Right _ -> do
      cleared <- forgetRepository staging
      case cleared of
        Left err -> pure (Left err)
        Right () -> placeTree staging target

-- | A clone, and the action that uses it.  The clone is the reason a git
--   dependency needs the network at all, so its failure is reported as the
--   tool failure it is.
withClone :: Text -> FilePath -> IO (Either FetchError a) -> IO (Either FetchError a)
withClone url directory action = do
  cloned <- runCommand (gitClone url directory)
  case cloned of
    Left toolError -> pure (Left (FetchTool toolError))
    Right _ -> action

-- | Drop the repository and keep the tree: the cache entry is a checkout, and
--   a package copied out of it must not drag a @.git@ into the project.
forgetRepository :: FilePath -> IO (Either FetchError ())
forgetRepository directory = do
  let repository = directory </> ".git"
  removed <- try (removePathForcibly repository) :: IO (Either IOException ())
  pure $ case removed of
    Left ioError -> Left (FetchIo repository (T.pack (show ioError)))
    Right () -> Right ()

looksLikeCommit :: Text -> Bool
looksLikeCommit commit = T.length commit == 40 && T.all isHexDigit commit

ensureDirectory :: FilePath -> IO (Either FetchError ())
ensureDirectory path = do
  created <- try (createDirectoryIfMissing True path) :: IO (Either IOException ())
  pure $ case created of
    Left ioError -> Left (FetchIo path (T.pack (show ioError)))
    Right () -> Right ()

placeTree :: FilePath -> FilePath -> IO (Either FetchError FilePath)
placeTree staging target = do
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
