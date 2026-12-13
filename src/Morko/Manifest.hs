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
  ManifestError(..),
  parseManifest,
  renderManifestError
) where

import Control.Monad (forM, forM_, unless)
import Data.Text (Text)
import qualified Data.Text as T

import Av (Entry(..), Value(..), ValueNode(..), parseDocument)
import qualified Av
import ErrorContext
  ( Diagnostic(..)
  , Severity(SevError)
  , diagnostic
  , emptySourceMap
  , insertSource
  , primaryLabel
  , renderDiagnostic
  )
import Morko.Name (packageNameProblem)
import Span (Span, isNoSpan, noSpan)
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

-- | A manifest error, with the file and the text so it can be rendered the
--   same way as a diagnostic from the compiler.
data ManifestError = ManifestError
  { manifestErrorFile :: FilePath
  , manifestErrorSource :: Text
  , manifestErrorSpan :: Maybe Span
  , manifestErrorMessage :: Text
  } deriving (Eq, Show)

-- | Read a manifest.  The text is passed in rather than read from disk so a
--   test can write a manifest as a string.
parseManifest :: FilePath -> Text -> Either ManifestError Manifest
parseManifest path source = do
  value <- case parseDocument Av.ConfigProfile path source of
    Left err -> Left (ManifestError path source (Just (Av.aeSpan err)) (Av.aeMessage err))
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
  name <- stringValue path source nameEntry
  case packageNameProblem name of
    Just problem -> Left (errorAt path source (entryKeySpan nameEntry) problem)
    Nothing -> Right ()
  versionEntry <- requiredEntry path source "version" entries
  versionText <- stringValue path source versionEntry
  version <- case parseVersion versionText of
    Left problem -> Left (badValue path source (valueSpan (entryValue versionEntry)) "version" problem)
    Right parsed -> Right parsed
  marrEntry <- requiredEntry path source "marr" entries
  marrText <- stringValue path source marrEntry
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
    tables <- mapEntries path source "deps" depsEntry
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
  entries <- mapEntries path source "deps.registry" entry
  noDuplicateKeys path source entries
  forM entries $ \e -> do
    checkDependencyName path source (entryKeySpan e) (entryKey e)
    range <- rangeValue path source "deps.registry" e
    pure (LocatedDependency (entryKey e) (entryKeySpan e) (RegistrySource range))

parseGit :: FilePath -> Text -> Entry -> Either ManifestError [LocatedDependency]
parseGit path source entry = do
  values <- listValues path source "deps.git" entry
  forM values $ \value -> do
    fields <- mapEntries path source "a `deps.git` entry" (entryFromValue value)
    noDuplicateKeys path source fields
    knownKeys path source ["name", "url", "rev"] fields
    name <- tableString path source "name" fields
    checkDependencyName path source (tableSpan "name" fields) name
    url <- tableString path source "url" fields
    rev <- tableString path source "rev" fields
    pure (LocatedDependency name (valueSpan value) (GitSource url rev))

parsePath :: FilePath -> Text -> Entry -> Either ManifestError [LocatedDependency]
parsePath path source entry = do
  values <- listValues path source "deps.path" entry
  forM values $ \value -> do
    fields <- mapEntries path source "a `deps.path` entry" (entryFromValue value)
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
  Nothing -> Left (ManifestError path source Nothing ("`morko.av` has no `" <> key <> "`"))

optionalString :: FilePath -> Text -> Text -> [Entry] -> Either ManifestError (Maybe Text)
optionalString path source key entries = case findEntry key entries of
  Nothing -> Right Nothing
  Just entry -> Just <$> stringValue path source entry

stringValue :: FilePath -> Text -> Entry -> Either ManifestError Text
stringValue path source entry = case valueNode (entryValue entry) of
  VString text -> Right text
  _ ->
    Left
      ( errorAt path source (valueSpan (entryValue entry))
          ("`" <> entryKey entry <> "` is a string")
      )

rangeValue :: FilePath -> Text -> Text -> Entry -> Either ManifestError Range
rangeValue path source where_ entry = do
  text <- stringValue path source entry
  case parseRange text of
    Left problem -> Left (badValue path source (valueSpan (entryValue entry)) where_ problem)
    Right range -> Right range

mapEntries :: FilePath -> Text -> Text -> Entry -> Either ManifestError [Entry]
mapEntries path source where_ entry = case valueNode (entryValue entry) of
  VMap entries -> Right entries
  _ -> Left (errorAt path source (valueSpan (entryValue entry)) (where_ <> " is a map"))

listValues :: FilePath -> Text -> Text -> Entry -> Either ManifestError [Value]
listValues path source where_ entry = case valueNode (entryValue entry) of
  VList values -> Right values
  _ -> Left (errorAt path source (valueSpan (entryValue entry)) (where_ <> " is a list"))

-- | A list element as a table.  The element has no key of its own, so the
--   entry wrapper carries the position and an empty name.
entryFromValue :: Value -> Entry
entryFromValue value = Entry {entryKey = "", entryKeySpan = valueSpan value, entryValue = value}

tableString :: FilePath -> Text -> Text -> [Entry] -> Either ManifestError Text
tableString path source key fields = do
  entry <- requiredEntry path source key fields
  stringValue path source entry

tableSpan :: Text -> [Entry] -> Span
tableSpan key fields = case findEntry key fields of
  Just entry -> entryKeySpan entry
  Nothing -> noSpan

findEntry :: Text -> [Entry] -> Maybe Entry
findEntry key = go
  where
    go [] = Nothing
    go (entry : rest)
      | entryKey entry == key = Just entry
      | otherwise = go rest

noDuplicateKeys :: FilePath -> Text -> [Entry] -> Either ManifestError ()
noDuplicateKeys path source entries =
  forM_ [(first, second) | (index, first) <- zip [0 :: Int ..] entries, second <- drop (index + 1) entries] $
    \(first, second) ->
      if entryKey first == entryKey second
        then
          Left
            ( errorAt path source (entryKeySpan second)
                ("`" <> entryKey second <> "` is written twice")
            )
        else Right ()

knownKeys :: FilePath -> Text -> [Text] -> [Entry] -> Either ManifestError ()
knownKeys path source allowed entries =
  forM_ entries $ \entry ->
    unless (entryKey entry `elem` allowed) $
      Left
        ( errorAt path source (entryKeySpan entry)
            ("`" <> entryKey entry <> "` is not a key here; expected " <> listed allowed)
        )

listed :: [Text] -> Text
listed keys = case keys of
  [] -> "nothing"
  [one] -> "`" <> one <> "`"
  many -> T.intercalate ", " (map quoted (init many)) <> " or " <> quoted (last many)
  where
    quoted key = "`" <> key <> "`"

checkDependencyName :: FilePath -> Text -> Span -> Text -> Either ManifestError ()
checkDependencyName path source span_ name = case packageNameProblem name of
  Nothing -> Right ()
  Just problem -> Left (errorAt path source span_ problem)

badValue :: FilePath -> Text -> Span -> Text -> Text -> ManifestError
badValue path source span_ key problem =
  errorAt path source span_ ("`" <> key <> "` cannot be read: " <> problem)

-- | A span-free error still needs the source, so the two constructors stay in
--   one place.
errorAt :: FilePath -> Text -> Span -> Text -> ManifestError
errorAt path source span_ message = ManifestError path source (Just span_) message

-- | Render a manifest error as the compiler renders its own diagnostics.
renderManifestError :: ManifestError -> Text
renderManifestError err =
  let base = diagnostic SevError Nothing (manifestErrorMessage err)
      labelled = case manifestErrorSpan err of
        Just span_ | not (isNoSpan span_) -> base {diagLabels = [primaryLabel span_ ""]}
        _ -> base
      sourceMap = insertSource (T.pack (manifestErrorFile err)) (manifestErrorSource err) emptySourceMap
  in renderDiagnostic sourceMap labelled
