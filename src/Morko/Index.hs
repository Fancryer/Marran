{-# LANGUAGE OverloadedStrings #-}

-- | One index entry: @entries/@<name>@/@<version>@.av@ (design §6.2).
--
--   The entry is what the resolver reads instead of a tarball (D8): it carries
--   the dependency list, the compiler range, the tarball URL and its digest.
--   Because it is generated and reviewed, the schema is closed and the bytes
--   are canonical, so a wrong entry is a failed read rather than a resolution
--   that surprises somebody.
--
--   Nothing here fetches.  The reader takes the text of one entry and says
--   what it means.
module Morko.Index (
  IndexEntry(..),
  IndexError,
  parseEntry,
  parseEntryValue,
  entryAsValue,
  renderEntry
) where

import Control.Monad (forM, forM_, unless, when)
import Data.List (sort, sortOn)
import Data.Text (Text)
import qualified Data.Text as T

import Av (Entry(..), Value(..), ValueNode(..))
import qualified Av
import Ilyn (decodeHash, list, obj, renderDocument, text)
import Morko.Av
  ( asList
  , asMap
  , entryString
  , findEntry
  , knownKeys
  , noDuplicateKeys
  )
import Morko.Error (MorkoError, morkoErrorAt, morkoErrorNoSpan)
import Morko.Name (packageNameProblem)
import Span (Span, noSpan)
import Version (Range, Version, parseRange, parseVersion, renderRange, renderVersion)

-- | A published version of a package.
data IndexEntry = IndexEntry
  { entryName :: Text
  , entryVersion :: Version
  , entryMarr :: Range
  , entryUrl :: Text
  , entrySha256 :: Text
  , entryDescription :: Text
  , entryLicense :: Text
  , entryRepository :: Text
  , entryModules :: FilePath
  , entryDeps :: [(Text, Range)]
  , entryYanked :: Bool
  } deriving (Eq, Show)

type IndexError = MorkoError

entryKeys :: [Text]
entryKeys =
  [ "name"
  , "version"
  , "marr"
  , "url"
  , "sha256"
  , "description"
  , "license"
  , "repository"
  , "modules"
  , "deps"
  , "yanked"
  ]

-- | Read one entry from its own file.  The file name is only used in
--   diagnostics.
parseEntry :: FilePath -> Text -> Either IndexError IndexEntry
parseEntry file source = do
  value <- case Av.parseDocument Av.InterfaceProfile file source of
    Left err -> Left (morkoErrorAt file source (Av.aeSpan err) (Av.aeMessage err))
    Right parsed -> Right parsed
  parseEntryValue file source value

-- | Read one entry that is already parsed, as an item of a generated page.
--   The source text is only there for the spans in diagnostics.
parseEntryValue :: FilePath -> Text -> Value -> Either IndexError IndexEntry
parseEntryValue file source value = do
  fields <- asMap file source "an index entry" value
  noDuplicateKeys file source fields
  knownKeys file source entryKeys fields
  name <- requiredString file source "name" fields
  checkName file source (keySpan "name" fields) name
  versionText <- requiredString file source "version" fields
  version <- case parseVersion versionText of
    Left problem -> Left (badValue file source (keySpan "version" fields) "version" problem)
    Right parsed -> Right parsed
  marrText <- requiredString file source "marr" fields
  marr <- case parseRange marrText of
    Left problem -> Left (badValue file source (keySpan "marr" fields) "marr" problem)
    Right parsed -> Right parsed
  url <- requiredString file source "url" fields
  unless (T.isPrefixOf "https://" url) $
    Left (morkoErrorAt file source (keySpan "url" fields) "`url` is an `https://` address")
  digest <- requiredString file source "sha256" fields
  unless (isJustHash digest) $
    Left
      ( morkoErrorAt file source (keySpan "sha256" fields)
          "`sha256` is `sha256:` and 64 lowercase hex digits"
      )
  description <- requiredString file source "description" fields
  license <- requiredString file source "license" fields
  repository <- requiredString file source "repository" fields
  modules <- optionalString file source "modules" fields
  deps <- parseDeps file source =<< requiredEntry file source "deps" fields
  yanked <- parseYanked file source =<< requiredEntry file source "yanked" fields
  pure
    IndexEntry
      { entryName = name
      , entryVersion = version
      , entryMarr = marr
      , entryUrl = url
      , entrySha256 = digest
      , entryDescription = description
      , entryLicense = license
      , entryRepository = repository
      , entryModules = maybe "." T.unpack modules
      , entryDeps = deps
      , entryYanked = yanked
      }

-- | Dependencies are registry names and ranges only; a `path` or a `git`
--   source cannot be published (D8), and the list is sorted so two entries of
--   one version cannot differ in order.
parseDeps :: FilePath -> Text -> Entry -> Either IndexError [(Text, Range)]
parseDeps file source entry = do
  values <- asList file source "`deps`" (entryValue entry)
  deps <- forM values $ \value -> do
    fields <- asMap file source "a `deps` entry" value
    noDuplicateKeys file source fields
    knownKeys file source ["name", "range"] fields
    name <- requiredString file source "name" fields
    checkName file source (keySpan "name" fields) name
    rangeText <- requiredString file source "range" fields
    range <- case parseRange rangeText of
      Left problem -> Left (badValue file source (keySpan "range" fields) "range" problem)
      Right parsed -> Right parsed
    pure (name, range)
  let names = map fst deps
  forM_ [(first, second) | (index, first) <- zip [0 :: Int ..] names, second <- drop (index + 1) names] $
    \(first, second) ->
      when (first == second) $
        Left (morkoErrorNoSpan file source ("`" <> first <> "` is a dependency twice"))
  unless (names == sort names) $
    Left (morkoErrorNoSpan file source "`deps` is sorted by name")
  pure deps

parseYanked :: FilePath -> Text -> Entry -> Either IndexError Bool
parseYanked file source entry = case valueNode (entryValue entry) of
  VAtom "true" -> Right True
  VAtom "false" -> Right False
  _ ->
    Left
      ( morkoErrorAt file source (valueSpan (entryValue entry))
          "`yanked` is `true` or `false`"
      )

checkName :: FilePath -> Text -> Span -> Text -> Either IndexError ()
checkName file source span_ name = case packageNameProblem name of
  Nothing -> Right ()
  Just problem -> Left (morkoErrorAt file source span_ problem)

requiredEntry :: FilePath -> Text -> Text -> [Entry] -> Either IndexError Entry
requiredEntry file source key fields = case findEntry key fields of
  Just entry -> Right entry
  Nothing -> Left (morkoErrorNoSpan file source ("an index entry has no `" <> key <> "`"))

requiredString :: FilePath -> Text -> Text -> [Entry] -> Either IndexError Text
requiredString file source key fields = entryString file source =<< requiredEntry file source key fields

-- | An optional string field.  A package that keeps its modules at its root
--   says nothing, so old entries and the common case read the same.
optionalString :: FilePath -> Text -> Text -> [Entry] -> Either IndexError (Maybe Text)
optionalString file source key fields = case findEntry key fields of
  Nothing -> Right Nothing
  Just entry -> fmap Just (entryString file source entry)

keySpan :: Text -> [Entry] -> Span
keySpan key fields = case findEntry key fields of
  Just entry -> entryKeySpan entry
  Nothing -> noSpan

badValue :: FilePath -> Text -> Span -> Text -> Text -> IndexError
badValue file source span_ key problem =
  morkoErrorAt file source span_ ("`" <> key <> "` cannot be read: " <> problem)

isJustHash :: Text -> Bool
isJustHash text = case decodeHash text of
  Just _ -> True
  Nothing -> False

-- | The canonical text @publish@ writes, so an entry diff is one line per
--   changed field.
renderEntry :: IndexEntry -> Text
renderEntry = renderDocument . entryAsValue

-- | The value of one entry, for a generated page that lists entries.
entryAsValue :: IndexEntry -> Value
entryAsValue entry =
  obj
    [ ("name", text (entryName entry))
    , ("version", text (renderVersion (entryVersion entry)))
    , ("marr", text (renderRange (entryMarr entry)))
    , ("url", text (entryUrl entry))
    , ("sha256", text (entrySha256 entry))
    , ("description", text (entryDescription entry))
    , ("license", text (entryLicense entry))
    , ("repository", text (entryRepository entry))
    , ("modules", text (T.pack (entryModules entry)))
    , ("deps", list (map depValue (sortOn fst (entryDeps entry))))
    , ("yanked", yanked)
    ]
  where
    depValue (name, range) =
      obj [("name", text name), ("range", text (renderRange range))]
    yanked = Value noSpan (VAtom (if entryYanked entry then "true" else "false"))
