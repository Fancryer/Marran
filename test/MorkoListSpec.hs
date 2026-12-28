{-# LANGUAGE OverloadedStrings #-}

-- | @morko list@: the table and the document, and the state each row gets.
--
--   The state is the only field the lock does not carry, so it is the one
--   worth a test of its own.
module MorkoListSpec (morkoListSpec) where

import Control.Exception (finally)
import qualified Data.Text as T
import System.Directory
  ( createDirectoryIfMissing
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

import Morko.Index (IndexEntry(..))
import Morko.List
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..))
import Morko.Page (CatalogEntry(..))
import qualified StdlibSources
import Version (Version, mkVersion, mkVersion4, parseRange, parseVersion)

morkoListSpec :: Spec
morkoListSpec = describe "morko list" $ do
  describe "the project's table" $ do
    it "prints one row per state, in the lock's order" $
      renderProjectTable
        [ row "std.core" (mkVersion4 0 2 9 5 []) BuiltinLock StateCarried
        , row "range" (mkVersion 0 1 0 []) (RegistryLock "u" "sha256:x") StatePresent
        , row "shared" (mkVersion 1 2 0 []) (GitLock "u" "v1.2" "9a3c1f2abc") StateMissing
        , row "local" (mkVersion 0 0 0 []) (PathLock "../local") StateInPlace
        ]
        `shouldBe` T.unlines
          [ "NAME      VERSION  SOURCE         STATE"
          , "std.core  0.2.9.5  builtin        —"
          , "range     0.1.0    registry       present"
          , "shared    1.2.0    git 9a3c1f2    missing"
          , "local     0.0.0    path ../local  in place"
          ]

  describe "the project's document" $ do
    it "carries the lock's fields and the state the lock lacks" $
      renderProjectDocument [row "range" (mkVersion 0 1 0 []) (RegistryLock "u" "sha256:x") StatePresent]
        `shouldBe` T.unlines
          [ "{"
          , "  format: \"morko-list\""
          , "  formatVersion: 1"
          , "  packages: ["
          , "    {"
          , "      name: \"range\""
          , "      version: \"0.1.0\""
          , "      source: {"
          , "        kind: \"registry\""
          , "        url: \"u\""
          , "        sha256: \"sha256:x\""
          , "      }"
          , "      state: \"present\""
          , "    }"
          , "  ]"
          , "}"
          ]

  describe "the project's rows" $ do
    it "marks a tree that is on disk present and one that is not missing" $
      withTempDir $ \root -> do
        createDirectoryIfMissing True (root </> ".marran" </> "packages" </> "range")
        rows <- projectRows root (Lock
          [ package "range" (RegistryLock "u" "sha256:x")
          , package "gone" (RegistryLock "u" "sha256:y")
          , package "here" (PathLock "../here")
          , package "std.core" BuiltinLock `atVersion` carried
          ])
        map rowState rows `shouldBe`
          [StatePresent, StateMissing, StateInPlace, StateCarried]

    it "counts a builtin the compiler does not carry as a tree to fetch" $
      withTempDir $ \root -> do
        rows <- projectRows root (Lock
          [package "std.core" BuiltinLock `atVersion` mkVersion 0 0 0 []])
        map rowState rows `shouldBe` [StateMissing]

  describe "the registry's tables" $ do
    it "prints the catalog sorted by name" $
      renderCatalogTable
        [ CatalogEntry "std.text" (mkVersion4 0 2 9 5 []) (range ">=0.2.9.5 <0.3.0") "Text."
        , CatalogEntry "range" (mkVersion 0 1 0 []) (range ">=0.2.9 <0.3.0") "Intervals."
        ]
        `shouldBe` T.unlines
          [ "NAME      VERSION  MARR              DESCRIPTION"
          , "range     0.1.0    >=0.2.9 <0.3.0    Intervals."
          , "std.text  0.2.9.5  >=0.2.9.5 <0.3.0  Text."
          ]

    it "prints the versions newest first, with the range and the yank" $
      renderVersionsTable
        [ entry (mkVersion4 0 2 8 0 []) "^0.2.8" False
        , entry (mkVersion4 0 2 9 5 []) "^0.2.9" False
        , entry (mkVersion 0 1 0 []) "^0.2.6" True
        ]
        `shouldBe` T.unlines
          [ "VERSION  MARR            YANKED"
          , "0.2.9.5  >=0.2.9 <0.3.0  no"
          , "0.2.8.0  >=0.2.8 <0.3.0  no"
          , "0.1.0    >=0.2.6 <0.3.0  yes"
          ]
  where
    row name version source state =
      ListRow (package name source `withVersion` version) state

    withVersion package' version = package' {lockVersion = version}

    -- The compiler carries the builtins at its own version.
    carried = either (error . T.unpack) id (parseVersion StdlibSources.version)

    atVersion package' version = package' {lockVersion = version}

    range text = either (error . T.unpack) id (parseRange text)

package :: T.Text -> LockSource -> LockPackage
package name source =
  LockPackage
    { lockName = name
    , lockVersion = mkVersion 0 0 0 []
    , lockSource = source
    , lockModules = "."
    , lockDeps = []
    }

entry :: Version -> T.Text -> Bool -> IndexEntry
entry version marr yanked =
  IndexEntry
    { entryName = "range"
    , entryVersion = version
    , entryMarr = either (error . T.unpack) id (parseRange marr)
    , entryUrl = "https://example.test/range.tar.gz"
    , entrySha256 = "sha256:x"
    , entryDescription = "Intervals."
    , entryLicense = "MIT"
    , entryRepository = "https://example.test"
    , entryModules = "."
    , entryDeps = []
    , entryYanked = yanked
    }

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "morko-list-"
  hClose handle
  removeFile path
  createDirectoryIfMissing True path
  action path `finally` removePathForcibly path
