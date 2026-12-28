{-# LANGUAGE OverloadedStrings #-}

-- | A generated page: @index/@<name>@.av@ (design §6.2).
--
--   The page is what a resolution reads, so it carries the whole of every
--   entry rather than a list of numbers: one request per name, and the
--   resolver's dependency walk needs no second round trip.  It is generated
--   from @entries/@<name>@/@<version>@.av@, which stay the source of truth, and
--   it is deterministic — versions oldest first — so a new version is one
--   appended block in a diff.
--
--   The reader is closed in the same way as the entry reader: a page that says
--   something else than the generator would have written is a failed read, not
--   a surprise in the resolver.
module Morko.Page (
  PackagePage(..),
  CatalogEntry(..),
  PageError,
  parsePage,
  parseCatalog,
  renderPage,
  renderCatalog
) where

import Control.Monad (forM, forM_, unless, when)
import Data.List (nub, sortOn)
import Data.Text (Text)

import qualified Av
import Ilyn (list, obj, renderDocument, text)
import Morko.Av (asList, asMap, findEntry, knownKeys, noDuplicateKeys)
import Morko.Error (MorkoError, morkoErrorAt, morkoErrorNoSpan)
import Morko.Index (IndexEntry(..), entryAsValue, parseEntryValue)
import Version (Range, Version, parseRange, parseVersion, renderRange, renderVersion)

-- | Every version of one package, oldest first.
data PackagePage = PackagePage
  { pageName :: Text
  , pageVersions :: [IndexEntry]
  } deriving (Eq, Show)

type PageError = MorkoError

pageKeys :: [Text]
pageKeys = ["name", "versions"]

-- | Read one page.  The file name is only used in diagnostics.
parsePage :: FilePath -> Text -> Either PageError PackagePage
parsePage file source = do
  value <- case Av.parseDocument Av.InterfaceProfile file source of
    Left err -> Left (morkoErrorAt file source (Av.aeSpan err) (Av.aeMessage err))
    Right parsed -> Right parsed
  fields <- asMap file source "an index page" value
  noDuplicateKeys file source fields
  knownKeys file source pageKeys fields
  name <- case findEntry "name" fields of
    Nothing -> Left (morkoErrorNoSpan file source "an index page has no `name`")
    Just entry -> case Av.valueNode (Av.entryValue entry) of
      Av.VString nameText -> Right nameText
      _ -> Left (morkoErrorAt file source (Av.valueSpan (Av.entryValue entry)) "`name` is a string")
  versionsSpan <- case findEntry "versions" fields of
    Nothing -> Left (morkoErrorNoSpan file source "an index page has no `versions`")
    Just entry -> Right (Av.valueSpan (Av.entryValue entry))
  values <- case findEntry "versions" fields of
    Nothing -> Left (morkoErrorNoSpan file source "an index page has no `versions`")
    Just entry -> asList file source "`versions`" (Av.entryValue entry)
  versions <- forM values $ \item -> do
    parsed <- parseEntryValue file source item
    unless (entryName parsed == name) $
      Left
        ( morkoErrorAt file source (Av.valueSpan item)
            ("`" <> entryName parsed <> "` is an entry of `" <> name <> "`")
        )
    pure parsed
  unless (not (null versions)) $
    Left (morkoErrorAt file source versionsSpan "`versions` is not empty")
  -- The order is semver, which is what 'renderPage' writes: @0.9.0@ comes
  --   before @0.10.0@, and a prerelease comes before the release it leads to.
  --   Comparing the rendered text would disagree with the generator on both.
  when (versions /= sortOn entryVersion versions) $
    Left (morkoErrorAt file source versionsSpan "`versions` is oldest first")
  forM_ (zip versions (drop 1 versions)) $ \(first, second) ->
    when (entryVersion first == entryVersion second) $
      Left
        ( morkoErrorAt file source versionsSpan
            ("`" <> renderVersion (entryVersion first) <> "` is written twice")
        )
  pure (PackagePage name versions)

-- | One line of the index catalog: the name, its newest version, that
--   version's compiler range and what the package says it is.  The catalog is
--   for the site's front page, @morko list --registry@ and a future search; a
--   resolution never reads it.
data CatalogEntry = CatalogEntry
  { catalogName :: Text
  , catalogVersion :: Version
  , catalogMarr :: Range
  , catalogDescription :: Text
  } deriving (Eq, Show)

-- | Read the catalog at the root of the index: one line per package, its
--   newest version and its description.  A resolution never reads it, so the
--   reader only checks what the table needs.
parseCatalog :: FilePath -> Text -> Either PageError [CatalogEntry]
parseCatalog file source = do
  value <- case Av.parseDocument Av.InterfaceProfile file source of
    Left err -> Left (morkoErrorAt file source (Av.aeSpan err) (Av.aeMessage err))
    Right parsed -> Right parsed
  fields <- asMap file source "the index catalog" value
  noDuplicateKeys file source fields
  knownKeys file source catalogKeys fields
  packagesSpan <- case findEntry "packages" fields of
    Nothing -> Left (morkoErrorNoSpan file source "the index catalog has no `packages`")
    Just entry -> Right (Av.valueSpan (Av.entryValue entry))
  values <- case findEntry "packages" fields of
    Nothing -> Left (morkoErrorNoSpan file source "the index catalog has no `packages`")
    Just entry -> asList file source "`packages`" (Av.entryValue entry)
  entries <- forM values $ \item -> do
    itemFields <- asMap file source "a catalog entry" item
    noDuplicateKeys file source itemFields
    knownKeys file source catalogEntryKeys itemFields
    name <- required "name" itemFields
    versionText <- required "version" itemFields
    version <- case parseVersion versionText of
      Left problem -> Left (morkoErrorAt file source
        (Av.valueSpan item) ("`version` is " <> problem))
      Right parsed -> Right parsed
    marrText <- required "marr" itemFields
    marr <- case parseRange marrText of
      Left problem -> Left (morkoErrorAt file source
        (Av.valueSpan item) ("`marr` is " <> problem))
      Right parsed -> Right parsed
    description <- required "description" itemFields
    pure (CatalogEntry name version marr description)
  let names = map catalogName entries
  unless (length (nub names) == length names) $
    Left (morkoErrorAt file source packagesSpan "a package is written twice")
  unless (entries == sortOn catalogName entries) $
    Left (morkoErrorAt file source packagesSpan "`packages` is sorted by name")
  pure entries
  where
    required key itemFields = case findEntry key itemFields of
      Nothing -> Left (morkoErrorNoSpan file source
        ("a catalog entry has no `" <> key <> "`"))
      Just entry -> case Av.valueNode (Av.entryValue entry) of
        Av.VString fieldText -> Right fieldText
        _ -> Left (morkoErrorAt file source
          (Av.valueSpan (Av.entryValue entry)) ("`" <> key <> "` is a string"))

catalogKeys :: [Text]
catalogKeys = ["packages"]

catalogEntryKeys :: [Text]
catalogEntryKeys = ["name", "version", "marr", "description"]

-- | The canonical text the index generator writes.
renderPage :: PackagePage -> Text
renderPage page =
  renderDocument
    ( obj
        [ ("name", text (pageName page))
        , ("versions", list (map entryAsValue (sortOn entryVersion (pageVersions page))))
        ]
    )

-- | The catalog is sorted by name, so a new package is one inserted line and a
--   release is one changed version.
renderCatalog :: [CatalogEntry] -> Text
renderCatalog entries =
  renderDocument
    ( obj
        [ ("packages", list (map catalogValue (sortOn catalogName entries)))
        ]
    )
  where
    catalogValue entry =
      obj
        [ ("name", text (catalogName entry))
        , ("version", text (renderVersion (catalogVersion entry)))
        , ("marr", text (renderRange (catalogMarr entry)))
        , ("description", text (catalogDescription entry))
        ]
