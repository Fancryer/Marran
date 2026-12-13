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
  renderPage,
  renderCatalog
) where

import Control.Monad (forM, forM_, unless, when)
import Data.List (sortOn)
import Data.Text (Text)

import qualified Av
import Ilyn (list, obj, renderDocument, text)
import Morko.Av (asList, asMap, findEntry, knownKeys, noDuplicateKeys)
import Morko.Error (MorkoError, morkoErrorAt, morkoErrorNoSpan)
import Morko.Index (IndexEntry(..), entryAsValue, parseEntryValue)
import Version (Version, renderVersion)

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
      Av.VString value -> Right value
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

-- | One line of the index catalog: the name, its newest version and what the
--   package says it is.  The catalog is for the site's front page and a future
--   search; a resolution never reads it.
data CatalogEntry = CatalogEntry
  { catalogName :: Text
  , catalogVersion :: Version
  , catalogDescription :: Text
  } deriving (Eq, Show)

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
        , ("description", text (catalogDescription entry))
        ]
