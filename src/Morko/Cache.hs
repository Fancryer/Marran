{-# LANGUAGE OverloadedStrings #-}

-- | Where @morko@ keeps what it downloaded (design §8.1, D9).
--
--   Three content-addressed areas under one root:
--
--   * @packages/<sha256>/@ — the extracted tree of one tarball, keyed by the
--     digest the index pins, so a corrupt or substituted download cannot land
--     on the tree of a good one;
--   * @git/<sha256(url)>/<commit>/@ — the tree of one commit of a git
--     dependency.  The repository is keyed by its URL and the tree by the
--     commit a revision resolved to, which is immutable, so a moved branch
--     cannot land on the tree an earlier resolution copied;
--   * @index/<sha256(url)>/<name>.av@ — the page the registry serves for one
--     package, keyed by the registry URL, so changing the registry (D17)
--     cannot mix two registries in one cache.
--
--   Next to a page sits its validator, @<name>.etag@, which is what the next
--   online resolution sends as @If-None-Match@.
--
--   Nothing here evicts: a package manager that silently deleted a vendor tree
--   would break an offline build after an unrelated resolution.
module Morko.Cache (
  cacheRoot,
  tarballCacheDir,
  gitCacheBase,
  gitCacheDir,
  indexCacheDir,
  indexPagePath,
  indexEtagPath,
  projectPackagesDir
) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Ilyn (sha256Hex)
import System.Directory (getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Info (os)

-- | @$XDG_CACHE_HOME/marr@, or the platform's equivalent.
cacheRoot :: IO FilePath
cacheRoot = do
  xdg <- lookupEnv "XDG_CACHE_HOME"
  local <- lookupEnv "LOCALAPPDATA"
  home <- getHomeDirectory
  pure $ case () of
    _ | Just x <- xdg, not (null x) -> x </> "marr"
      | os == "mingw32", Just l <- local, not (null l) -> l </> "marr"
      | otherwise -> home </> ".cache" </> "marr"

-- | The extracted tree of one tarball.  The digest is the @sha256:@ form the
--   index and the lock carry; the directory name is the hex part, since a
--   colon is not portable in a path.
tarballCacheDir :: FilePath -> Text -> FilePath
tarballCacheDir root digest = root </> "packages" </> T.unpack (stripDigest digest)

-- | The directory one repository's trees share: a directory per URL, named by
--   the hex digest of the URL, so two repositories cannot collide.  The digest
--   is spelled without its @sha256:@ prefix: a colon is not portable in a path,
--   and a Windows cache could not create the directory.
gitCacheBase :: FilePath -> Text -> FilePath
gitCacheBase root url = root </> "git" </> T.unpack (stripDigest (sha256Hex (TE.encodeUtf8 url)))

-- | The tree of one commit.  A commit is 40 hex digits, so the last component
--   is a plain name that cannot escape the directory.
gitCacheDir :: FilePath -> Text -> Text -> FilePath
gitCacheDir root url commit = gitCacheBase root url </> T.unpack commit

-- | The page cache of one registry: a directory per registry URL.
indexCacheDir :: FilePath -> Text -> FilePath
indexCacheDir root url = root </> "index" </> T.unpack (stripDigest (sha256Hex (TE.encodeUtf8 url)))

-- | One package page.  The name is already a package name, so it has no
--   separator that could escape the directory.
indexPagePath :: FilePath -> Text -> Text -> FilePath
indexPagePath root url name = indexCacheDir root url </> (T.unpack name <> ".av")

-- | The validator saved next to a page.  Losing it only costs one full page.
indexEtagPath :: FilePath -> Text -> Text -> FilePath
indexEtagPath root url name = indexCacheDir root url </> (T.unpack name <> ".etag")

-- | Where @fetch@ materialises the selected packages: inside the project, not
--   in the user's cache, because the loader reads the project's own tree.
projectPackagesDir :: FilePath -> FilePath
projectPackagesDir project = project </> ".marran" </> "packages"

stripDigest :: Text -> Text
stripDigest digest = case T.stripPrefix "sha256:" digest of
  Just hex -> hex
  Nothing -> digest
