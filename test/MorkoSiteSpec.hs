{-# LANGUAGE OverloadedStrings #-}

-- | The registry's human-facing site: what a reader sees, and that the bytes
--   are a function of @entries/@ alone.
module MorkoSiteSpec (morkoSiteSpec) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Index (IndexEntry(..))
import Morko.Page (PackagePage(..))
import Morko.Site (renderSite)
import Version (Range, mkVersion, parseRange)

morkoSiteSpec :: Spec
morkoSiteSpec = describe "index site" $ do
  it "writes the catalog and one page per package" $ do
    let files = renderSite [page "tui" [sample, newer], page "map" [sampleOf "map"]]
    map fst files `shouldBe` ["index.html", "map.html", "tui.html"]

  it "lists every package in the catalog, ascending, with its newest version" $ do
    let catalog = siteFile "index.html" [page "tui" [sample, newer], page "map" [sampleOf "map"]]
    catalog `shouldSatisfy` has (T.replicate 1 "<a href=\"map.html\">map</a>")
    catalog `shouldSatisfy` has "<a href=\"tui.html\">tui</a>"
    catalog `shouldSatisfy` has "<td>0.2.0</td>"
    catalog `shouldSatisfy` has "Widgets"
    catalog `shouldSatisfy` inOrder ["map.html", "tui.html"]

  it "says so when the registry is empty" $ do
    let files = renderSite []
    map fst files `shouldBe` ["index.html"]
    siteFile "index.html" [] `shouldSatisfy` has "No package has been published yet."

  it "puts the newest version first on a package page" $ do
    let pageSource = siteFile "tui.html" [page "tui" [sample, newer]]
    pageSource `shouldSatisfy` inOrder ["<h3>0.2.0</h3>", "<h3>0.1.0</h3>"]

  it "gives every version an anchor equal to its version" $ do
    let pageSource = siteFile "tui.html" [page "tui" [sample, newer]]
    pageSource `shouldSatisfy` has "<section class=\"version\" id=\"0.2.0\">"
    pageSource `shouldSatisfy` has "<section class=\"version\" id=\"0.1.0\">"

  it "names the compiler range, the digest and the tarball of every version" $ do
    let pageSource = siteFile "tui.html" [page "tui" [sample, newer]]
    pageSource `shouldSatisfy` has "<code>&gt;=0.2.9 &lt;0.3.0</code>"
    pageSource `shouldSatisfy` has "https://example.test/tui-0.1.0.tar.gz"
    pageSource `shouldSatisfy` has ">tui-0.1.0.tar.gz</a>"
    pageSource `shouldSatisfy` has (T.replicate 64 "a")

  it "shows a yanked version and keeps it on the page" $ do
    let yanked = sample {entryVersion = mkVersion 0 3 0 [], entryYanked = True}
        pageSource = siteFile "tui.html" [page "tui" [sample, yanked]]
    pageSource `shouldSatisfy` has "<h3>0.3.0 <span class=\"yanked\">yanked</span></h3>"

  it "lists dependencies by name and the canonical range" $ do
    let dependent = sample {entryDeps = [("map", range "^1.2.0")]}
    siteFile "tui.html" [page "tui" [dependent]]
      `shouldSatisfy` has "map <code>&gt;=1.2.0 &lt;2.0.0</code>"

  it "says a package has no dependencies" $ do
    siteFile "tui.html" [page "tui" [sample]]
      `shouldSatisfy` has "<dt>Dependencies</dt><dd>none</dd>"

  it "escapes the text an author wrote" $ do
    let hostile =
          sample
            { entryDescription = "<script>alert('x')</script>"
            , entryLicense = "MIT & <b>"
            , entryRepository = "https://example.test/?a=1&b=2"
            }
        pageSource = siteFile "tui.html" [page "tui" [hostile]]
    pageSource `shouldSatisfy` not . has "<script>"
    pageSource `shouldSatisfy` has "&lt;script&gt;alert(&#39;x&#39;)&lt;/script&gt;"
    pageSource `shouldSatisfy` has "MIT &amp; &lt;b&gt;"
    pageSource `shouldSatisfy` has "?a=1&amp;b=2"

  it "is a function of the entries alone" $ do
    let once = renderSite [page "tui" [sample, newer]]
        twice = renderSite [page "tui" [newer, sample]]
    once `shouldBe` twice

  it "uses the northern palette and follows the system colour scheme" $ do
    let catalog = siteFile "index.html" [page "tui" [sample]]
    catalog `shouldSatisfy` has "--north-night: #0f2a3a"
    catalog `shouldSatisfy` has "--north-fjord: #2f7596"
    catalog `shouldSatisfy` has "color-scheme: light dark"
    catalog `shouldSatisfy` has "prefers-color-scheme: dark"
    catalog `shouldSatisfy` has "prefers-reduced-motion: reduce"

  it "says where the page came from and links back" $ do
    let pageSource = siteFile "tui.html" [page "tui" [sample]]
    pageSource `shouldSatisfy` has "Generated from <code>entries/</code>"
    pageSource `shouldSatisfy` has "<a href=\"index.html\">All packages</a>"

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

page :: Text -> [IndexEntry] -> PackagePage
page name entries = PackagePage name entries

sample :: IndexEntry
sample =
  IndexEntry
    { entryName = "tui"
    , entryVersion = mkVersion 0 1 0 []
    , entryMarr = range ">=0.2.9 <0.3.0"
    , entryUrl = "https://example.test/tui-0.1.0.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "a"
    , entryDescription = "Widgets"
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/tui"
    , entryModules = "."
    , entryDeps = []
    , entryYanked = False
    }

newer :: IndexEntry
newer =
  sample
    { entryVersion = mkVersion 0 2 0 []
    , entryUrl = "https://example.test/tui-0.2.0.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "b"
    }

sampleOf :: Text -> IndexEntry
sampleOf name = sample {entryName = name, entryUrl = "https://example.test/" <> name <> "-0.1.0.tar.gz"}

siteFile :: FilePath -> [PackagePage] -> Text
siteFile name pages = case [body | (file, body) <- renderSite pages, file == name] of
  body : _ -> body
  [] -> error ("no " <> name <> " in the site")

has :: Text -> Text -> Bool
has needle haystack = needle `T.isInfixOf` haystack

-- | The needles appear left to right, which is how an order is asserted on a
--   page without pinning the text between them.
inOrder :: [Text] -> Text -> Bool
inOrder needles haystack = go needles haystack
  where
    go [] _ = True
    go (needle : rest) source =
      let (_, suffix) = T.breakOn needle source
       in not (T.null suffix) && go rest (T.drop (T.length needle) suffix)

range :: Text -> Range
range = either (error . T.unpack) id . parseRange
