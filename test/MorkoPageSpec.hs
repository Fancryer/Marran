{-# LANGUAGE OverloadedStrings #-}

-- | A generated page: what it says, and what it refuses to say.
module MorkoPageSpec (morkoPageSpec) where

import Data.Either (isLeft)
import qualified Data.Text as T
import Test.Hspec

import Morko.Error (MorkoError(..))
import Morko.Index (IndexEntry(..), renderEntry)
import Morko.Page
import Version (PreId(..), Range, Version, mkVersion, parseRange)

morkoPageSpec :: Spec
morkoPageSpec = describe "index page" $ do
  it "writes the name and every entry, oldest first" $
    renderPage (PackagePage "tui" [newer, older]) `shouldBe` golden

  it "round-trips its own output" $
    parsePage "index/tui.av" (renderPage (PackagePage "tui" [older, newer]))
      `shouldBe` Right (PackagePage "tui" [older, newer])

  it "keeps an entry readable as its own file" $
    parsePage "index/tui.av" (renderPage (PackagePage "tui" [older]))
      `shouldBe` Right (PackagePage "tui" [older])

  it "writes a catalog sorted by name" $ do
    let catalog =
          renderCatalog
            [ CatalogEntry "tui" (mkVersion 0 2 0 []) (range ">=0.2.9 <0.3.0") "Widgets"
            , CatalogEntry "map" (mkVersion 1 0 0 []) (range ">=0.2.9 <0.3.0") "Maps"
            ]
    catalog `shouldSatisfy` T.isInfixOf "packages: ["
    catalog `shouldSatisfy` T.isInfixOf "name: \"map\""
    catalog `shouldSatisfy` T.isInfixOf "marr: \">=0.2.9 <0.3.0\""
    let (_, afterMap) = T.breakOn "name: \"map\"" catalog
    afterMap `shouldSatisfy` T.isInfixOf "name: \"tui\""

  it "reads a catalog back and requires the compiler range" $ do
    let entries =
          [ CatalogEntry "tui" (mkVersion 0 2 0 []) (range ">=0.2.9 <0.3.0") "Widgets"
          ]
    parseCatalog "index.av" (renderCatalog entries) `shouldBe` Right entries
    catalogMessageOf
      (T.unlines
        [ "{"
        , "  packages: ["
        , "    { name: \"tui\" version: \"0.2.0\" description: \"Widgets\" }"
        , "  ]"
        , "}"
        ])
      `shouldSatisfy` T.isInfixOf "no `marr`"

  it "rejects an entry of another package" $
    messageOf (pageWith [entry "core" (mkVersion 0 1 0 [])])
      `shouldSatisfy` T.isInfixOf "`core` is an entry of `tui`"

  it "rejects an empty page" $
    parsePage "index/tui.av" (T.unlines ["{", "  name: \"tui\"", "  versions: []", "}"])
      `shouldSatisfy` (not . isRight)

  it "rejects versions that are newest first" $
    messageOf (pageWith [newer, older]) `shouldSatisfy` T.isInfixOf "oldest first"

  it "reads a tenth minor version after the ninth" $
    let page = PackagePage "tui" [ninth, tenth]
     in parsePage "index/tui.av" (renderPage page) `shouldBe` Right page

  it "rejects a tenth minor version written before the ninth" $
    messageOf (pageWith [tenth, ninth]) `shouldSatisfy` T.isInfixOf "oldest first"

  it "reads a prerelease before the release it leads to" $
    let page = PackagePage "tui" [prerelease, released]
     in parsePage "index/tui.av" (renderPage page) `shouldBe` Right page

  it "rejects a prerelease written after its release" $
    messageOf (pageWith [released, prerelease]) `shouldSatisfy` T.isInfixOf "oldest first"

  it "rejects one version twice" $
    messageOf (pageWith [older, older]) `shouldSatisfy` T.isInfixOf "written twice"

  it "rejects an unknown key" $
    messageOf (T.replace "\n}" "\n  stars: 3\n}" (renderPage (PackagePage "tui" [older])))
      `shouldSatisfy` T.isInfixOf "`stars` is not a key here"

  it "rejects a missing name" $
    messageOf (T.unlines ["{", "  versions: [", "  ]", "}"]) `shouldSatisfy` T.isInfixOf "no `name`"

  it "rejects malformed Av" $
    parsePage "index/tui.av" "{ name: \"tui\"" `shouldSatisfy` isLeft

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

older :: IndexEntry
older = entry "tui" (mkVersion 0 1 0 [])

newer :: IndexEntry
newer = entry "tui" (mkVersion 0 2 0 [])

ninth :: IndexEntry
ninth = entry "tui" (mkVersion 0 9 0 [])

tenth :: IndexEntry
tenth = entry "tui" (mkVersion 0 10 0 [])

released :: IndexEntry
released = entry "tui" (mkVersion 0 3 0 [])

prerelease :: IndexEntry
prerelease = entry "tui" (mkVersion 0 3 0 [PreText "rc", PreNum 1])

entry :: T.Text -> Version -> IndexEntry
entry name version =
  IndexEntry
    { entryName = name
    , entryVersion = version
    , entryMarr = range "^0.2.9"
    , entryUrl = "https://example.test/tui/x.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "a"
    , entryDescription = "Widgets"
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/tui"
    , entryModules = "."
    , entryDeps = []
    , entryYanked = False
    }

-- | A page written by hand, without the writer's sorting, so the reader can
--   be shown the pages it must refuse.
pageWith :: [IndexEntry] -> T.Text
pageWith entries =
  T.unlines
    ( ["{", "  name: \"tui\"", "  versions: ["]
        <> concatMap indentEntry entries
        <> ["  ]", "}"]
    )
  where
    indentEntry item = ["    " <> line | line <- T.lines (renderEntry item)]

golden :: T.Text
golden = pageWith [older, newer]

isRight :: Either a b -> Bool
isRight = either (const False) (const True)

messageOf :: T.Text -> T.Text
messageOf text = case parsePage "index/tui.av" text of
  Left err -> meMessage err
  Right page -> error ("expected an error, got a page with " <> show (length (pageVersions page)) <> " versions")

catalogMessageOf :: T.Text -> T.Text
catalogMessageOf text = case parseCatalog "index.av" text of
  Left err -> meMessage err
  Right entries -> error ("expected an error, got " <> show (length entries) <> " catalog entries")

range :: T.Text -> Range
range = either (error . T.unpack) id . parseRange
