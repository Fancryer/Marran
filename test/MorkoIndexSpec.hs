{-# LANGUAGE OverloadedStrings #-}

-- | One index entry: the closed schema, the canonical bytes and the checks
--   that keep a published package inside the design (D8).
module MorkoIndexSpec (morkoIndexSpec) where

import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Error (MorkoError(..))
import Morko.Index
import Version (Range, mkVersion, parseRange)

morkoIndexSpec :: Spec
morkoIndexSpec = describe "index entry" $ do
  it "writes one canonical document" $
    renderEntry sample `shouldBe` golden

  it "round-trips its own output" $
    parseEntry "entries/tui/0.1.0.av" (renderEntry sample) `shouldBe` Right sample

  it "sorts a dependency list on write" $ do
    let unsorted = sample {entryDeps = [("tui", range "^0.1"), ("core", range "^1.0")]}
    renderEntry unsorted `shouldBe` renderEntry (sample {entryDeps = [("core", range "^1.0"), ("tui", range "^0.1")]})

  it "rejects a tarball that is not https" $ do
    let text = T.replace "https://example.test/tui-0.1.0.tar.gz" "http://example.test/tui-0.1.0.tar.gz" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`https://`"

  it "rejects a digest that is not a sha256" $ do
    let text = T.replace (entrySha256 sample) "sha256:nope" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "64 lowercase hex"

  it "rejects dependencies that are not sorted" $ do
    let text = T.replace "deps: []" "deps: [ { name: \"tui\", range: \"^0.1\" }, { name: \"core\", range: \"^1.0\" } ]" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`deps` is sorted"

  it "rejects one dependency twice" $ do
    let text = T.replace "deps: []" "deps: [ { name: \"core\", range: \"^1.0\" }, { name: \"core\", range: \"^2.0\" } ]" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "twice"

  it "rejects a dependency with a path instead of a range" $ do
    let text = T.replace "deps: []" "deps: [ { name: \"core\", path: \"../core\" } ]" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`path` is not a key here"

  it "rejects an unknown key" $ do
    let text = T.replace "yanked: false" "yanked: false\n  stars: 12" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`stars` is not a key here"

  it "rejects a missing field" $ do
    let text = T.replace "  description: \"Widgets\"\n" "" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`description`"

  it "rejects a yanked flag that is not a boolean atom" $ do
    let text = T.replace "yanked: false" "yanked: \"false\"" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`yanked` is"

  it "rejects a name that is not a package name" $ do
    let text = T.replace "name: \"tui\"" "name: \"Tui\"" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "lowercase ASCII letter"

  it "rejects a version it cannot read" $ do
    let text = T.replace "version: \"0.1.0\"" "version: \"0.1\"" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`version`"

  it "rejects a compiler range it cannot read" $ do
    let text = T.replace "marr: \">=0.2.9 <0.3.0\"" "marr: \"^^\"" rendered
    messageOf text `shouldSatisfy` T.isInfixOf "`marr`"

  it "reads an entry without `modules` as the package root" $ do
    let text = T.replace "  modules: \"src\"\n" "" rendered
    fmap entryModules (parseEntry "entries/tui/0.1.0.av" text) `shouldBe` Right "."

  it "rejects malformed Av" $
    parseEntry "entries/tui/0.1.0.av" "{ name: \"tui\"" `shouldSatisfy` isLeft

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

sample :: IndexEntry
sample =
  IndexEntry
    { entryName = "tui"
    , entryVersion = mkVersion 0 1 0 []
    , entryMarr = range ">=0.2.9 <0.3"
    , entryUrl = "https://example.test/tui-0.1.0.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "a"
    , entryDescription = "Widgets"
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/tui"
    , entryModules = "src"
    , entryDeps = []
    , entryYanked = False
    }

rendered :: Text
rendered = renderEntry sample

golden :: Text
golden =
  T.unlines
    [ "{"
    , "  name: \"tui\""
    , "  version: \"0.1.0\""
    , "  marr: \">=0.2.9 <0.3.0\""
    , "  url: \"https://example.test/tui-0.1.0.tar.gz\""
    , "  sha256: \"" <> entrySha256 sample <> "\""
    , "  description: \"Widgets\""
    , "  license: \"MIT\""
    , "  repository: \"https://example.test/tui\""
    , "  modules: \"src\""
    , "  deps: []"
    , "  yanked: false"
    , "}"
    ]

range :: Text -> Range
range = either (error . T.unpack) id . parseRange

messageOf :: Text -> Text
messageOf text = case parseEntry "entries/tui/0.1.0.av" text of
  Left err -> meMessage err
  Right entry -> error ("expected an error, got: " <> show entry)
