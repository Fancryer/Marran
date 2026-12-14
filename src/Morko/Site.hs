{-# LANGUAGE OverloadedStrings #-}

-- | The human-facing site of a registry (design §8.3).
--
--   The registry itself is machine-readable: @index/@<name>@.av@ and
--   @index.av@.  A person who follows the address the README prints should see
--   what the packages are, which versions exist and where the bytes are, and
--   that page is rendered at deploy time from @entries/@ rather than committed:
--   one generator, one source of truth, and no HTML to review in a pull
--   request.
--
--   The output is deterministic.  Names ascend, the newest version comes
--   first on a package page, and nothing carries a timestamp or the version of
--   the tool that wrote it, so two runs over the same tree are the same bytes
--   and a page that changed is a page whose entries changed.
--
--   Every string here comes from an entry, which is an author's text, so it is
--   escaped on the way out; a description that says @\<script\>@ is shown as
--   those characters and not as an element.
module Morko.Site (
  renderSite
) where

import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T

import Morko.Index (IndexEntry(..))
import Morko.Page (PackagePage(..))
import Version (renderRange, renderVersion)

-- | Every file of the site, relative to its root: the catalog first, then one
--   page per package.
renderSite :: [PackagePage] -> [(FilePath, Text)]
renderSite pages =
  ("index.html", renderFrontPage ordered)
    : [ (T.unpack (pageName page) <> ".html", renderPackagePage page)
      | page <- ordered
      ]
  where
    ordered = sortOn pageName pages

-- ---------------------------------------------------------------------------
-- The catalog
-- ---------------------------------------------------------------------------

renderFrontPage :: [PackagePage] -> Text
renderFrontPage pages =
  document
    "Mårran packages"
    ( [ "<h1>Mårran packages</h1>"
      , "<p class=\"lede\">The registry behind <code>morko</code>.  A project installs"
        <> " a package with <code>morko add &lt;name&gt;</code>; the bytes come from"
        <> " the author's release, and the digest is what a build checks.</p>"
      ]
        <> packageTable pages
        <> [ footer ]
    )

packageTable :: [PackagePage] -> [Text]
packageTable pages
  | null pages =
      ["<p class=\"empty\">No package has been published yet.</p>"]
  | otherwise =
      [ "<table>"
      , "  <thead>"
      , "    <tr><th>Package</th><th>Newest</th><th>Description</th></tr>"
      , "  </thead>"
      , "  <tbody>"
      ]
        <> concatMap row pages
        <> [ "  </tbody>", "</table>" ]
  where
    row page = case sortOn entryVersion (pageVersions page) of
      [] -> []
      versions ->
        let newest = last versions
         in [ "    <tr><td><a href=\""
                <> escapeHtml (pageName page)
                <> ".html\">"
                <> escapeHtml (pageName page)
                <> "</a></td><td>"
                <> versionCell newest
                <> "</td><td>"
                <> escapeHtml (entryDescription newest)
                <> "</td></tr>"
            ]

-- ---------------------------------------------------------------------------
-- One package
-- ---------------------------------------------------------------------------

renderPackagePage :: PackagePage -> Text
renderPackagePage page =
  document
    (pageName page)
    ( [ "<h1>" <> escapeHtml (pageName page) <> "</h1>" ]
        <> lede
        <> [ "<p class=\"meta\">Install with <code>morko add "
              <> escapeHtml (pageName page)
              <> "</code>.</p>"
           , "<h2>Versions</h2>"
           ]
        <> map versionBlock (reverse (sortOn entryVersion (pageVersions page)))
        <> [ footer ]
        <> [ "<p class=\"back\"><a href=\"index.html\">All packages</a></p>" ]
    )
  where
    lede = case sortOn entryVersion (pageVersions page) of
      [] -> []
      versions ->
        [ "<p class=\"lede\">"
            <> escapeHtml (entryDescription (last versions))
            <> "</p>"
        ]

-- | One version, newest first.  Everything the entry says about that version
--   is here: a page that showed the newest licence for an older version would
--   state something the entry does not.
versionBlock :: IndexEntry -> Text
versionBlock entry =
  T.unlines
    ( [ "<section class=\"version\">"
      , "<h3>" <> versionCell entry <> "</h3>"
      , "<dl>"
      , "<dt>Compiler</dt><dd><code>" <> escapeHtml (renderRange (entryMarr entry)) <> "</code></dd>"
      , "<dt>Licence</dt><dd>" <> escapeHtml (entryLicense entry) <> "</dd>"
      ]
        <> repository entry
        <> dependencies entry
        <> [ "<dt>Download</dt><dd><a href=\""
               <> escapeHtml (entryUrl entry)
               <> "\">"
               <> escapeHtml (downloadName (entryUrl entry))
               <> "</a> <span class=\"digest\">"
               <> escapeHtml (entrySha256 entry)
               <> "</span></dd>"
           , "<dt>Index</dt><dd><a href=\""
               <> escapeHtml (entryName entry)
               <> ".av\">"
               <> escapeHtml (entryName entry)
               <> ".av</a></dd>"
           , "</dl>"
           , "</section>"
           ]
    )

repository :: IndexEntry -> [Text]
repository entry
  | T.null (entryRepository entry) = ["<dt>Repository</dt><dd>not given</dd>"]
  | otherwise =
      [ "<dt>Repository</dt><dd><a href=\""
          <> escapeHtml (entryRepository entry)
          <> "\">"
          <> escapeHtml (entryRepository entry)
          <> "</a></dd>"
      ]

dependencies :: IndexEntry -> [Text]
dependencies entry
  | null (entryDeps entry) = ["<dt>Dependencies</dt><dd>none</dd>"]
  | otherwise =
      [ "<dt>Dependencies</dt><dd>"
          <> T.intercalate ", " (map dependency (entryDeps entry))
          <> "</dd>"
      ]
  where
    dependency (name, range) =
      escapeHtml name <> " <code>" <> escapeHtml (renderRange range) <> "</code>"

-- | The file name of the tarball, which is what a reader recognises; the URL
--   is in the link.
downloadName :: Text -> Text
downloadName url = T.takeWhileEnd (/= '/') url

-- ---------------------------------------------------------------------------
-- Shared pieces
-- ---------------------------------------------------------------------------

-- | A version and, when the entry says so, the fact that it is yanked.  A
--   yanked version stays on the page: a lock may still pin it.
versionCell :: IndexEntry -> Text
versionCell entry
  | entryYanked entry =
      escapeHtml (renderVersion (entryVersion entry))
        <> " <span class=\"yanked\">yanked</span>"
  | otherwise = escapeHtml (renderVersion (entryVersion entry))

footer :: Text
footer = "<p class=\"foot\">Generated from <code>entries/</code> by <code>morko index site</code>.</p>"

-- | One page around its body.  The style is inline so that the output
--   directory is the whole site: two kinds of file, nothing to fetch.
document :: Text -> [Text] -> Text
document title body =
  T.unlines
    ( [ "<!doctype html>"
      , "<html lang=\"en\">"
      , "<head>"
      , "<meta charset=\"utf-8\">"
      , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
      , "<title>" <> escapeHtml title <> "</title>"
      , "<style>"
      ]
        <> style
        <> [ "</style>"
           , "</head>"
           , "<body>"
           , "<main>"
           ]
        <> body
        <> [ "</main>"
           , "</body>"
           , "</html>"
           ]
    )

style :: [Text]
style =
  [ "body { margin: 0; font: 16px/1.6 system-ui, sans-serif; color: #1c1c1c; background: #fff; }"
  , "main { max-width: 46rem; margin: 0 auto; padding: 2.5rem 1.25rem 4rem; }"
  , "h1 { font-size: 1.9rem; margin: 0 0 .5rem; }"
  , "h2 { font-size: 1.3rem; margin: 2.5rem 0 .75rem; }"
  , "h3 { font-size: 1.05rem; margin: 1.75rem 0 .5rem; }"
  , "h3 .yanked, .yanked { font-size: .8rem; font-weight: normal; color: #a33; border: 1px solid #a33; border-radius: .2rem; padding: 0 .3rem; }"
  , "a { color: #16a; }"
  , "code { font: .9em ui-monospace, monospace; background: #f4f4f4; padding: .05rem .25rem; border-radius: .2rem; }"
  , ".lede { font-size: 1.05rem; color: #333; margin: .5rem 0 1rem; }"
  , ".meta, .foot, .back { color: #666; font-size: .9rem; }"
  , ".foot { margin-top: 3rem; border-top: 1px solid #e5e5e5; padding-top: .75rem; }"
  , "table { width: 100%; border-collapse: collapse; margin: 1.5rem 0; }"
  , "th, td { text-align: left; padding: .45rem .5rem; border-bottom: 1px solid #e5e5e5; vertical-align: top; }"
  , "th { font-size: .85rem; text-transform: uppercase; letter-spacing: .04em; color: #666; }"
  , "dl { display: grid; grid-template-columns: max-content 1fr; gap: .25rem 1rem; margin: 0; }"
  , "dt { color: #666; }"
  , "dd { margin: 0; overflow-wrap: anywhere; }"
  , ".digest { font: .8em ui-monospace, monospace; color: #666; }"
  , ".empty { color: #666; }"
  , "@media (prefers-color-scheme: dark) {"
  , "  body { color: #e6e6e6; background: #16181c; }"
  , "  .lede { color: #c8c8c8; }"
  , "  a { color: #6cf; }"
  , "  code { background: #24262b; }"
  , "  th, td, .foot { border-color: #2c2f36; }"
  , "}"
  ]

-- | Text as text.  A package's description, licence and URL are the author's,
--   so a tag in them is shown, not obeyed.
escapeHtml :: Text -> Text
escapeHtml = T.concatMap escape
  where
    escape c = case c of
      '&' -> "&amp;"
      '<' -> "&lt;"
      '>' -> "&gt;"
      '"' -> "&quot;"
      '\'' -> "&#39;"
      _ -> T.singleton c
