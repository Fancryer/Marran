{-# LANGUAGE OverloadedStrings #-}

-- | The directory a package keeps its modules in, as its own @marr.av@ says.
--
--   @morko@ copies the value into the lock (P11) and into an index entry (§5),
--   so the loader and the resolver never read a package's configuration:
--   @modules@ is spelled once, by the package, and travels with the package.
--
--   The value is a path inside the package.  An absolute path, or one that
--   leaves the package, is refused here: a tarball comes from a registry, and
--   a module directory that points outside its own tree would make the search
--   depend on the machine that unpacks it.
module Morko.Modules (readModules) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute, normalise, splitDirectories, (</>))

import Av (Entry(..), Value(..), ValueNode(..))
import qualified Av

-- | The module directory the package at @root@ declares, defaulting to @.@
--   when there is no @marr.av@ or it says nothing about modules.
readModules :: FilePath -> IO (Either Text FilePath)
readModules root = do
  let path = root </> "marr.av"
  exists <- doesFileExist path
  if not exists
    then pure (Right ".")
    else do
      raw <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      pure $ case raw of
        Left err -> Left ("cannot read `" <> T.pack path <> "`: " <> T.pack (show err))
        Right bytes -> case TE.decodeUtf8' bytes of
          Left err -> Left ("`" <> T.pack path <> "` is not UTF-8: " <> T.pack (show err))
          Right source -> case Av.parseDocument Av.ConfigProfile path source of
            Left err -> Left ("`" <> T.pack path <> "` cannot be read: " <> Av.aeMessage err)
            Right (Value _ (VMap fields)) ->
              case [entryValue e | e <- fields, entryKey e == "modules"] of
                [] -> Right "."
                [Value _ (VString dir)] -> checkDir path dir
                other : _ -> Left
                  ( "`modules` in `" <> T.pack path <> "` is a string, not "
                      <> Av.valueKind other
                  )
            Right _ -> Left ("`" <> T.pack path <> "` is not a map")

checkDir :: FilePath -> Text -> Either Text FilePath
checkDir path dir
  | T.null dir = Left ("`modules` in `" <> T.pack path <> "` is empty")
  | isAbsolute raw = Left ("`modules` in `" <> T.pack path <> "` is an absolute path: `" <> dir <> "`")
  | escapes = Left ("`modules` in `" <> T.pack path <> "` leaves the package: `" <> dir <> "`")
  | otherwise = Right (normalise raw)
  where
    raw = T.unpack dir
    escapes = go 0 (splitDirectories (normalise raw))
    go :: Int -> [FilePath] -> Bool
    go _ [] = False
    go depth (part : rest)
      | part == ".." = depth <= 0 || go (depth - 1) rest
      | part == "." = go depth rest
      | otherwise = go (depth + 1) rest
