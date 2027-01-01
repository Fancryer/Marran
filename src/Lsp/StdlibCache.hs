{-# LANGUAGE OverloadedStrings #-}

-- | An openable path for a standard-library source compiled into the server.
--
--   The loader names an embedded module by the path the compiler was built
--   from, @packages\/std.text\/src\/bytes.marr@.  That path is meaningful in
--   a checkout and nowhere else: a project root has no @packages\/@ tree, so
--   go to definition used to open a file that did not exist.  The same bytes
--   are already in the executable, so the server writes the one file the
--   editor asked for to the user's cache and hands back that path.
module Lsp.StdlibCache (
    materializeAt
  , openable
  , openableAt
  , openableHover
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (
    createDirectoryIfMissing, doesFileExist, makeAbsolute, removeFile, renameFile
  )
import System.FilePath (isAbsolute, normalise, takeDirectory, (</>))
import System.IO (hClose, openBinaryTempFile)

import Documentation (Hover(..), HoverSource(..))
import qualified Morko.Cache as Cache
import Release (releaseBanner)
import qualified StdlibSources

-- | A path the editor can open for one embedded source.
--
--   A file that exists in the project wins: a checkout of the compiler has the
--   real source at the same relative path, and a project that keeps its own
--   @packages\/std.*@ tree should be read there.
openable :: (FilePath -> Maybe T.Text) -> FilePath -> IO FilePath
openable sourceOf file = do
  root <- Cache.cacheRoot
  openableAt (root </> "stdlib" </> releaseBanner) sourceOf file

-- | 'openable' with the cache directory supplied, which lets a test write
--   under a temporary directory instead of the user's cache.
openableAt :: FilePath -> (FilePath -> Maybe T.Text) -> FilePath -> IO FilePath
openableAt root sourceOf file = do
  absolute <- if isAbsolute file then pure (normalise file) else makeAbsolute file
  exists <- doesFileExist absolute
  if exists
    then pure absolute
    else case sourceOf file of
      Just source | StdlibSources.isEmbeddedPath file -> materializeAt root file source
      _ -> pure absolute

-- | The testable half: /root/ is the directory the relative path is kept
--   under.
materializeAt :: FilePath -> FilePath -> T.Text -> IO FilePath
materializeAt root file source = do
  let target = root </> file
  writeIfChanged target source
  pure target

-- | Keep the file's bytes equal to the UTF-8 encoding of the source.  Reading
--   and writing text through a handle would depend on the locale and would
--   translate line endings on Windows, and the ranges the compiler reported
--   are offsets into these bytes.
writeIfChanged :: FilePath -> T.Text -> IO ()
writeIfChanged target source = do
  let bytes = TE.encodeUtf8 source
  exists <- doesFileExist target
  same <- if exists then (== bytes) <$> BS.readFile target else pure False
  if same then pure () else write bytes
  where
    write bytes = do
      createDirectoryIfMissing True (takeDirectory target)
      (temporary, handle) <- openBinaryTempFile (takeDirectory target) ".stdlib"
      BS.hPut handle bytes
      hClose handle
      -- A rename over an existing file fails on Windows.  Another server
      -- instance may have written the same cache entry between the check
      -- above and here, so a losing race is not an error.
      written <- try (replace temporary) :: IO (Either IOException ())
      case written of
        Right () -> pure ()
        Left _ -> do
          present <- doesFileExist target
          if present then removeFile temporary else ioError (userError "cannot write the standard-library cache")

    replace temporary = do
      exists <- doesFileExist target
      if exists then removeFile target else pure ()
      renameFile temporary target

-- | Resolve a hover's @Source@ path the same way go to definition does.
openableHover :: (FilePath -> Maybe T.Text) -> Hover -> IO Hover
openableHover sourceOf hover = case hoverSource hover of
  Nothing -> pure hover
  Just source -> do
    file <- openable sourceOf (hoverSourceFile source)
    pure hover {hoverSource = Just source {hoverSourceFile = file}}
