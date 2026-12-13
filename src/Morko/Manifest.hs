{-# LANGUAGE OverloadedStrings #-}

-- | The manifest, @morko.av@ (design §4).
--
--   A manifest is the Av configuration profile with a fixed set of keys, so a
--   typo is an error rather than a default.  The reader checks the document
--   itself and nothing else: whether a version exists, whether a name is free
--   and whether a git revision resolves are questions for the registry and the
--   network, and they are answered where they are asked.
--
--   Every dependency name occurs once across the three tables, because the
--   name is the identity of a package and one program has one version of it
--   (D2).  Parsing is therefore where a manifest that says two different
--   things about one package stops.
module Morko.Manifest (
  Manifest(..),
  Dependency(..),
  DepSource(..),
  ManifestError,
  manifestErrorFile,
  manifestErrorSource,
  manifestErrorSpan,
  manifestErrorMessage,
  parseManifest,
  renderManifestError
) where

import Control.Monad (forM, forM_, unless)
import Data.Text (Text)
import qualified Data.Text as T

import Av (Entry(..), Value(..), ValueNode(..), parseDocument)
import qualified Av
import Morko.Av (asList, asMap, entryString, findEntry, knownKeys, noDuplicateKeys)
import Morko.Error (MorkoError(..), morkoErrorAt, morkoErrorNoSpan, renderMorkoError)
import Morko.Name (packageNameProblem)
import Span (Span, noSpan)
import Version (Range, Version, parseRange, parseVersion)

-- | A parsed manifest.  The metadata is optional in a local project and
--   required by @morko publish@, which checks it when it has something to
--   publish.
data Manifest = Manifest
  { manifestName :: Text
  , manifestVersion :: Version
  , manifestMarr :: Range
  , manifestDescription :: Maybe Text
  , manifestLicense :: Maybe Text
  , manifestRepository :: Maybe Text
  , manifestDependencies :: [Dependency]
  } deriving (Eq, Show)

-- | One dependency: a name and where it comes from.  The name is unique
--   across the whole manifest.
data Dependency = Dependency
  { dependencyName :: Text
  , dependencySource :: DepSource
  } deriving (Eq, Show)

data DepSource
  = RegistrySource Range
  | GitSource Text Text
  | PathSource FilePath
  deriving (Eq, Show)

-- | A manifest error is the package tooling's ordinary error: a file, its
--   text, the region and a message.
type ManifestError = MorkoError

manifestErrorFile :: ManifestError -> FilePath
manifestErrorFile = meFile

manifestErrorSource :: ManifestError -> Text
manifestErrorSource = meSource

manifestErrorSpan :: ManifestError -> Maybe Span
manifestErrorSpan = meSpan

manifestErrorMessage :: ManifestError -> Text
manifestErrorMessage = meMessage

-- | Read a manifest.  The text is passed in rather than read from disk so a
--   test can write a manifest as a string.
parseManifest :: FilePath -> Text -> Either ManifestError Manifest
parseManifest path source = do
  value <- case parseDocument Av.ConfigProfile path source of
    Left err -> Left (morkoErrorAt path source (Av.aeSpan err) (Av.aeMessage err))
    Right parsed -> Right parsed
  entries <- case valueNode value of
    VMap es -> Right es
    _ -> Left (errorAt path source (valueSpan value) "`morko.av` is a map of entries")
  buildManifest path source entries

buildManifest :: FilePath -> Text -> [Entry] -> Either ManifestError Manifest
buildManifest path source entries = do
  noDuplicateKeys path source entries
  knownKeys path source manifestKeys entries
  nameEntry <- requiredEntry path source "name" entries
  name <- entryString path source nameEntry
  case packageNameProblem name of
    Just problem -> Left (errorAt path source (entryKeySpan nameEntry) problem)
    Nothing -> Right ()
  versionEntry <- requiredEntry path source "version" entries
  versionText <- entryString path source versionEntry
  version <- case parseVersion versionText of
    Left problem -> Left (badValue path source (valueSpan (entryValue versionEntry)) "version" problem)
    Right parsed -> Right parsed
  marrEntry <- requiredEntry path source "marr" entries
  marrText <- entryString path source marrEntry
  marr <- case parseRange marrText of
    Left problem -> Left (badValue path source (valueSpan (entryValue marrEntry)) "marr" problem)
    Right parsed -> Right parsed
  description <- optionalString path source "description" entries
  license <- optionalString path source "license" entries
  repository <- optionalString path source "repository" entries
  dependencies <- parseDependencies path source entries
  pure
    Manifest
      { manifestName = name
      , manifestVersion = version
      , manifestMarr = marr
      , manifestDescription = description
      , manifestLicense = license
      , manifestRepository = repository
      , manifestDependencies = dependencies
      }

manifestKeys :: [Text]
manifestKeys = ["name", "version", "description", "license", "repository", "marr", "deps"]

-- | One dependency with the position that declared it, so a duplicate can
--   point at the second spelling.
data LocatedDependency = LocatedDependency
  { locatedName :: Text
  , locatedSpan :: Span
  , locatedSource :: DepSource
  }

parseDependencies :: FilePath -> Text -> [Entry] -> Either ManifestError [Dependency]
parseDependencies path source entries = case findEntry "deps" entries of
  Nothing -> Right []
  Just depsEntry -> do
    tables <- asMap path source "deps" (entryValue depsEntry)
    noDuplicateKeys path source tables
    knownKeys path source ["registry", "git", "path"] tables
    registry <- maybe (Right []) (parseRegistry path source) (findEntry "registry" tables)
    git <- maybe (Right []) (parseGit path source) (findEntry "git" tables)
    pathDeps <- maybe (Right []) (parsePath path source) (findEntry "path" tables)
    let allDeps = registry ++ git ++ pathDeps
    uniqueNames path source allDeps
    pure [Dependency (locatedName d) (locatedSource d) | d <- allDeps]

parseRegistry :: FilePath -> Text -> Entry -> Either ManifestError [LocatedDependency]
parseRegistry path source entry = do
  entries <- asMap path source "deps.registry" (entryValue entry)
  noDuplicateKeys path source entries
  forM entries $ \e -> do
    checkDependencyName path source (entryKeySpan e) (entryKey e)
    range <- rangeValue path source "deps.registry" e
    pure (LocatedDependency (entryKey e) (entryKeySpan e) (RegistrySource range))

parseGit :: FilePath -> Text -> Entry -> Either ManifestError [LocatedDependency]
parseGit path source entry = do
  values <- asList path source "deps.git" (entryValue entry)
  forM values $ \value -> do
    fields <- asMap path source "a `deps.git` entry" value
    noDuplicateKeys path source fields
    knownKeys path source ["name", "url", "rev"] fields
    name <- tableString path source "name" fields
    checkDependencyName path source (tableSpan "name" fields) name
    url <- tableString path source "url" fields
    unless (T.isPrefixOf "https://" url) $
      Left (errorAt path source (tableSpan "url" fields) "`url` is an `https://` address")
    rev <- tableString path source "rev" fields
    pure (LocatedDependency name (valueSpan value) (GitSource url rev))

parsePath :: FilePath -> Text -> Entry -> Either ManifestError [LocatedDependency]
parsePath path source entry = do
  values <- asList path source "deps.path" (entryValue entry)
  forM values $ \value -> do
    fields <- asMap path source "a `deps.path` entry" value
    noDuplicateKeys path source fields
    knownKeys path source ["name", "path"] fields
    name <- tableString path source "name" fields
    checkDependencyName path source (tableSpan "name" fields) name
    directory <- tableString path source "path" fields
    pure (LocatedDependency name (valueSpan value) (PathSource (T.unpack directory)))

-- | A name is one identity across the three tables (D2, §4).
uniqueNames :: FilePath -> Text -> [LocatedDependency] -> Either ManifestError ()
uniqueNames path source deps =
  forM_ [(first, second) | (index, first) <- zip [0 :: Int ..] deps, second <- drop (index + 1) deps] $
    \(first, second) ->
      if locatedName first == locatedName second
        then
          Left
            ( errorAt path source (locatedSpan second)
                ( "`" <> locatedName second <> "` is declared twice: as "
                    <> sourceName (locatedSource first)
                    <> " and as "
                    <> sourceName (locatedSource second)
                )
            )
        else Right ()
  where
    sourceName (RegistrySource _) = "registry"
    sourceName (GitSource _ _) = "git"
    sourceName (PathSource _) = "path"

-- | A small set of readers over the Av tree.  Each one names the place it is
--   reading, so the message says what was expected rather than what was found.
requiredEntry :: FilePath -> Text -> Text -> [Entry] -> Either ManifestError Entry
requiredEntry path source key entries = case findEntry key entries of
  Just entry -> Right entry
  Nothing -> Left (morkoErrorNoSpan path source ("`morko.av` has no `" <> key <> "`"))

optionalString :: FilePath -> Text -> Text -> [Entry] -> Either ManifestError (Maybe Text)
optionalString path source key entries = case findEntry key entries of
  Nothing -> Right Nothing
  Just entry -> Just <$> entryString path source entry

rangeValue :: FilePath -> Text -> Text -> Entry -> Either ManifestError Range
rangeValue path source where_ entry = do
  text <- entryString path source entry
  case parseRange text of
    Left problem -> Left (badValue path source (valueSpan (entryValue entry)) where_ problem)
    Right range -> Right range

tableString :: FilePath -> Text -> Text -> [Entry] -> Either ManifestError Text
tableString path source key fields = do
  entry <- requiredEntry path source key fields
  entryString path source entry

tableSpan :: Text -> [Entry] -> Span
tableSpan key fields = case findEntry key fields of
  Just entry -> entryKeySpan entry
  Nothing -> noSpan

checkDependencyName :: FilePath -> Text -> Span -> Text -> Either ManifestError ()
checkDependencyName path source span_ name = case packageNameProblem name of
  Nothing -> Right ()
  Just problem -> Left (errorAt path source span_ problem)

badValue :: FilePath -> Text -> Span -> Text -> Text -> ManifestError
badValue path source span_ key problem =
  errorAt path source span_ ("`" <> key <> "` cannot be read: " <> problem)

errorAt :: FilePath -> Text -> Span -> Text -> ManifestError
errorAt = morkoErrorAt

-- | Render a manifest error as the compiler renders its own diagnostics.
renderManifestError :: ManifestError -> Text
renderManifestError = renderMorkoError
