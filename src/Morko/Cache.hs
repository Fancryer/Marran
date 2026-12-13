{-# LANGUAGE OverloadedStrings #-}

-- | Where @morko@ keeps what it downloaded (design §8.1, D9).
--
--   Two content-addressed areas under one root:
--
--   * @packages/<sha256>/@ — the extracted tree of one tarball, keyed by the
--     digest the index pins, so a corrupt or substituted download cannot land
--     on the tree of a good one;
--   * @index/<sha256(url)>/@ — a clone of the registry repository, keyed by the
--     URL, so changing the registry (D17) cannot mix two indexes in one cache.
--
--   Nothing here evicts: a package manager that silently deleted a vendor tree
--   would break an offline build after an unrelated resolution.
module Morko.Cache (
  cacheRoot,
  tarballCacheDir,
  indexCloneDir,
  indexPagePath,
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

-- | The clone of the registry repository for one URL.
indexCloneDir :: FilePath -> Text -> FilePath
indexCloneDir root url = root </> "index" </> T.unpack (sha256Hex (TE.encodeUtf8 url))

-- | One package page inside the clone.  The name is already a package name,
--   so it has no separator that could escape the directory.
indexPagePath :: FilePath -> Text -> FilePath
indexPagePath clone name = clone </> "index" </> (T.unpack name <> ".av")

-- | Where @fetch@ materialises the selected packages: inside the project, not
--   in the user's cache, because the loader reads the project's own tree.
projectPackagesDir :: FilePath -> FilePath
projectPackagesDir project = project </> ".marran" </> "packages"

stripDigest :: Text -> Text
stripDigest digest = case T.stripPrefix "sha256:" digest of
  Just hex -> hex
  Nothing -> digest
