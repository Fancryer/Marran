{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The standard-library packages that travel inside the executable.
--
--   A downloaded @marran-exe@ has no @packages/@ next to it, so the loader
--   falls back to this map when the search on disk finds nothing (D11 of
--   @design\/stdlib-0.2.6.md@, P4 of @design\/stdlib-0.2.9.5.md@).  The files
--   are read at compile time and each one is registered as a build dependency:
--   editing a @.marr@ file or a package's @marr.av@ rebuilds the library
--   instead of leaving a stale copy inside the binary.
--
--   The map's key is the path from the repository root, the same spelling a
--   checkout uses, so a node path and a diagnostic read the same in a
--   downloaded compiler and in the tree it was built from.
module StdlibSources
  ( sources
  , modulePaths
  , version
  , packages
  , packageModules
  , builtin
  , isEmbeddedPath
  ) where

import qualified Data.ByteString as BS
import Data.List (isPrefixOf, sort)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH (Exp, Q, listE, runIO)
import Language.Haskell.TH.Syntax (addDependentFile, lift)
import System.Directory (listDirectory)
import System.FilePath (dropExtension, pathSeparator, takeExtension)

import Av (Entry(..), Value(..), ValueNode(..))
import qualified Av

-- | The path the loader uses for a stdlib module, mapped to its source.
sources :: Map FilePath Text
-- | The same data keyed by module name, which is what a bare import needs.
modulePaths :: Map Text FilePath
-- | The version all eight packages declare: one snapshot, one number.
version :: Text
-- | Each package's directory, in name order.
packages :: [(Text, FilePath)]
-- | The directory each package keeps its modules in, keyed by name.
packageModules :: Map Text FilePath
-- | The built-in packages as a resolver sees them: name, version, and the
--   registry dependencies the package's own @morko.av@ declares.  This is what
--   lets @morko init@ write a lock and @morko check@ answer offline.
builtin :: [(Text, Text, [(Text, Text)])]
(sources, modulePaths, version, packages, packageModules, builtin) = $(do
    let modulePath name dir file =
          "packages/" <> name <> "/" <> normalizeDir dir <> file
        normalizeDir "." = ""
        normalizeDir dir = if last dir == '/' then dir else dir <> "/"

    let readOne name dir file = do
          let path = modulePath name dir file
          raw <- runIO (BS.readFile path)
          addDependentFile path
          case TE.decodeUtf8' raw of
            Left err -> fail $ "StdlibSources: " <> path <> " is not UTF-8: " <> show err
            Right src -> [| ($(lift path), $(lift src)) |]

    let moduleDir path = do
          raw <- runIO (BS.readFile path)
          addDependentFile path
          case TE.decodeUtf8' raw of
            Left err -> fail $ "StdlibSources: " <> path <> " is not UTF-8: " <> show err
            Right src -> case Av.parseDocument Av.ConfigProfile path src of
              Left err -> fail $ "StdlibSources: " <> path <> ": " <> show (Av.aeMessage err)
              Right value -> pure (findModules path value)

        findModules path (Value _ (VMap fields)) =
          case [entryValue e | e <- fields, entryKey e == "modules"] of
            [] -> "."
            Value _ (VString dir) : _ -> T.unpack dir
            other : _ -> fail $ "StdlibSources: " <> path
              <> ": `modules` is a string, not " <> show (Av.valueKind other)
        findModules path _ = fail $ "StdlibSources: " <> path <> " is not a map"

    let manifestInfo path = do
          raw <- runIO (BS.readFile path)
          addDependentFile path
          case TE.decodeUtf8' raw of
            Left err -> fail $ "StdlibSources: " <> path <> " is not UTF-8: " <> show err
            Right src -> case Av.parseDocument Av.ConfigProfile path src of
              Left err -> fail $ "StdlibSources: " <> path <> ": " <> show (Av.aeMessage err)
              Right (Value _ (VMap fields)) -> do
                packageVersion <- case [entryValue e | e <- fields, entryKey e == "version"] of
                  Value _ (VString v) : _ -> pure v
                  _ -> fail $ "StdlibSources: " <> path <> " has no `version`"
                let deps = case [entryValue e | e <- fields, entryKey e == "deps"] of
                      Value _ (VMap depFields) : _ ->
                        case [entryValue e | e <- depFields, entryKey e == "registry"] of
                          Value _ (VMap registryFields) : _ ->
                            [ (entryKey e, range)
                            | e <- registryFields
                            , Just range <- [stringOf e]
                            ]
                          _ -> []
                      _ -> []
                pure (packageVersion, deps)
              Right _ -> fail $ "StdlibSources: " <> path <> " is not a map"

        stringOf e = case entryValue e of
          Value _ (VString v) -> Just v
          _ -> Nothing

    let readPackage name = do
          let directory = "packages/" <> name
          dir <- moduleDir (directory <> "/marr.av")
          (packageVersion, deps) <- manifestInfo (directory <> "/morko.av")
          modules <- runIO $ do
            found <- listDirectory (directory <> "/" <> dir)
            pure (sort [m | m <- found, takeExtension m == ".marr"])
          srcEntries <- mapM (readOne name dir) modules
          pathEntries <- mapM
            (\m -> [| ($(lift (T.pack (dropExtension m))), $(lift (modulePath name dir m))) |])
            modules
          pure (srcEntries, pathEntries, packageVersion, dir, deps)

    names <- runIO (sort . filter ("std." `isPrefixOf`) <$> listDirectory "packages")
    results <- mapM readPackage names
    versions <- case [v | (_, _, v, _, _) <- results] of
      [] -> fail "StdlibSources: no `packages/std.*` directories"
      first : rest
        | all (== first) rest -> pure first
        | otherwise -> fail $ "StdlibSources: the packages declare different versions: "
            <> show [v | (_, _, v, _, _) <- results]
    [| ( Map.fromList $(listE (map pure (concat [e | (e, _, _, _, _) <- results])))
       , Map.fromList $(listE (map pure (concat [e | (_, e, _, _, _) <- results])))
       , $(lift versions)
       , $(lift [(T.pack name, "packages/" <> name) | name <- names])
       , Map.fromList $(listE
           [ let key = T.pack name
                 value = dir
             in [| ($(lift key), $(lift value)) |]
           | (name, (_, _, _, dir, _)) <- zip names results
           ])
       , $(lift
           [ (T.pack name, v, [(dep, range) | (dep, range) <- deps])
           | (name, (_, _, v, _, deps)) <- zip names results
           ])
       ) |])

-- | Whether a path names a source compiled into this executable.  The map's
--   spelling uses @/@, while a graph path uses the platform's separator.
isEmbeddedPath :: FilePath -> Bool
isEmbeddedPath path =
  Map.member path sources || Map.member (map slash path) sources
  where
    slash c = if c == pathSeparator then '/' else c
