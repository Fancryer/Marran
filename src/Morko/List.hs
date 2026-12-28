{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @morko list@: what a project depends on, what the registry holds, and
--   which versions of one package exist (design @morko-list.md@).
--
--   The command reads.  It never resolves, fetches, updates or writes, so the
--   project's answer is the lock's rows and the registry's answer is the page
--   the registry published.  A table is for a person at a prompt; @--format
--   av@ prints a document whose field names come from the lock, so the same
--   reader handles the lock and the list.
module Morko.List (
  PackageState(..),
  ListRow(..),
  projectRows,
  renderProjectTable,
  renderProjectDocument,
  renderCatalogTable,
  renderVersionsTable
) where

import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T

import Av (Value)
import Ilyn (int, list, obj, renderDocument, text)
import Morko.Index (IndexEntry(..))
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..))
import Morko.Page (CatalogEntry(..))
import Morko.Project (missingTrees)
import Version (renderRange, renderVersion)

-- | Whether the project holds the package's tree.
data PackageState
  = StatePresent
  | StateMissing
  | -- | A path dependency is read where it lives; there is nothing to copy.
    StateInPlace
  | -- | The compiler carries the package, so no tree is written by design.
    StateCarried
  deriving (Eq, Show)

data ListRow = ListRow
  { rowPackage :: LockPackage
  , rowState   :: PackageState
  } deriving (Eq, Show)

-- | The lock's packages, in the lock's order, each with the answer to "is this
--   on disk".  'missingTrees' is the same question @morko check@ asks.
projectRows :: FilePath -> Lock -> IO [ListRow]
projectRows root lock = do
  missing <- missingTrees root lock
  let stateOf package = case lockSource package of
        PathLock _ -> StateInPlace
        -- A builtin at another version is not carried by this compiler: the
        -- lock makes the project read it from its tree, so it can be missing.
        BuiltinLock
          | lockName package `notElem` missing -> StateCarried
        _ | lockName package `elem` missing -> StateMissing
          | otherwise -> StatePresent
  pure
    [ ListRow package (stateOf package)
    | package <- lockPackages lock
    ]

renderProjectTable :: [ListRow] -> Text
renderProjectTable rows = renderTable ["NAME", "VERSION", "SOURCE", "STATE"]
  [ [ lockName package
    , renderVersion (lockVersion package)
    , sourceColumn (lockSource package)
    , stateWord (rowState row)
    ]
  | row <- rows
  , let package = rowPackage row
  ]

-- | The machine form of the project's list.  The lock has every field except
--   the state, which is the one question the lock does not answer.
renderProjectDocument :: [ListRow] -> Text
renderProjectDocument rows =
  renderDocument $
    obj
      [ ("format", text "morko-list")
      , ("formatVersion", int 1)
      , ("packages", list (map rowValue rows))
      ]
  where
    rowValue row =
      let package = rowPackage row
      in obj
        [ ("name", text (lockName package))
        , ("version", text (renderVersion (lockVersion package)))
        , ("source", sourceValue (lockSource package))
        , ("state", text (stateDocument (rowState row)))
        ]

renderCatalogTable :: [CatalogEntry] -> Text
renderCatalogTable entries = renderTable ["NAME", "VERSION", "MARR", "DESCRIPTION"]
  [ [ catalogName entry
    , renderVersion (catalogVersion entry)
    , renderRange (catalogMarr entry)
    , catalogDescription entry
    ]
  | entry <- sortOn catalogName entries
  ]

-- | Every version of one package, newest first: "does this version work with
--   my compiler" and "why is that one not chosen" are the questions here.
renderVersionsTable :: [IndexEntry] -> Text
renderVersionsTable entries = renderTable ["VERSION", "MARR", "YANKED"]
  [ [ renderVersion (entryVersion entry)
    , renderRange (entryMarr entry)
    , if entryYanked entry then "yes" else "no"
    ]
  | entry <- reverse (sortOn entryVersion entries)
  ]

sourceColumn :: LockSource -> Text
sourceColumn = \case
  BuiltinLock -> "builtin"
  RegistryLock _ _ -> "registry"
  GitLock _ _ commit -> "git " <> T.take 7 commit
  PathLock directory -> "path " <> T.pack directory

stateWord :: PackageState -> Text
stateWord = \case
  StatePresent -> "present"
  StateMissing -> "missing"
  StateInPlace -> "in place"
  StateCarried -> "—"

stateDocument :: PackageState -> Text
stateDocument = \case
  StatePresent -> "present"
  StateMissing -> "missing"
  StateInPlace -> "in-place"
  StateCarried -> "builtin"

sourceValue :: LockSource -> Value
sourceValue = \case
  RegistryLock url digest ->
    obj [("kind", text "registry"), ("url", text url), ("sha256", text digest)]
  GitLock url rev commit ->
    obj [("kind", text "git"), ("url", text url), ("rev", text rev), ("commit", text commit)]
  PathLock directory -> obj [("kind", text "path"), ("path", text (T.pack directory))]
  BuiltinLock -> obj [("kind", text "builtin")]

-- | A left-aligned table, two spaces between columns, no trailing blanks.
renderTable :: [Text] -> [[Text]] -> Text
renderTable headers rows =
  T.unlines
    (map (T.stripEnd . T.intercalate "  ")
      (zipWith pad widths headers : map (zipWith pad widths) rows))
  where
    widths =
      [ maximum (T.length header : [ T.length (cells !! i) | cells <- rows ])
      | (i, header) <- zip [0 ..] headers
      ]
    pad width cell = cell <> T.replicate (width - T.length cell) " "
