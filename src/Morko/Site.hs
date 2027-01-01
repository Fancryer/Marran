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
  renderSite,
  renderSiteWithDocs
) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T

import Documentation (Hover(..), HoverSource(..), hoverHtml)
import Morko.Docs (DocDecl(..))
import Morko.Index (IndexEntry(..))
import Morko.Page (PackagePage(..))
import Version (Version, renderRange, renderVersion)

-- | Every file of the site, relative to its root: the catalog first, then one
--   page per package.
renderSite :: [PackagePage] -> [(FilePath, Text)]
renderSite = renderSiteWithDocs Map.empty

renderSiteWithDocs :: Map (Text, Version) [DocDecl] -> [PackagePage] -> [(FilePath, Text)]
renderSiteWithDocs docs pages =
  ("index.html", renderFrontPage ordered)
    : [ (T.unpack (pageName page) <> ".html", renderPackagePage docs page)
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

renderPackagePage :: Map (Text, Version) [DocDecl] -> PackagePage -> Text
renderPackagePage docs page =
  document
    (pageName page)
    ( [ "<h1>" <> escapeHtml (pageName page) <> "</h1>" ]
        <> lede
        <> [ "<p class=\"meta\">Install with <code>morko add "
              <> escapeHtml (pageName page)
              <> "</code>.</p>"
           , "<h2>Versions</h2>"
           ]
        <> map versionBlock' (reverse (sortOn entryVersion (pageVersions page)))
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
    versionBlock' entry =
      versionBlock entry
        <> declarationsBlock entry
          (Map.findWithDefault [] (pageName page, entryVersion entry) docs)

declarationsBlock :: IndexEntry -> [DocDecl] -> Text
declarationsBlock _ [] = ""
declarationsBlock entry decls =
  "<div class=\"documentation\"><h4>Documentation</h4>\n"
    <> T.concat (map one (sortOn docName decls))
    <> "</div>\n"
  where
    one decl =
      let hover = docHover decl
          href src = Just
            ( T.dropWhileEnd (== '/') (entryRepository entry)
                <> "/blob/HEAD/"
                <> T.pack (hoverSourceFile src)
                <> "#L" <> T.pack (show (hoverSourceLine src))
            )
      in "<article class=\"declaration\" id=\"decl-" <> escapeHtml (docName decl) <> "\">"
        <> "<h5>" <> escapeHtml (docName decl) <> "</h5>"
        <> hoverHtml href hover
        <> "</article>\n"

-- | One version, newest first.  Everything the entry says about that version
--   is here: a page that showed the newest licence for an older version would
--   state something the entry does not.
versionBlock :: IndexEntry -> Text
versionBlock entry =
  T.unlines
    ( [ "<section class=\"version\" id=\""
          <> escapeHtml (renderVersion (entryVersion entry))
          <> "\">"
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
      , "<meta name=\"color-scheme\" content=\"light dark\">"
      , "<meta name=\"theme-color\" content=\"#173a50\">"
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
  [ ":root {"
  , "  color-scheme: light dark;"
  , "  --north-night: #0f2a3a;"
  , "  --north-deep: #173a50;"
  , "  --north-fjord: #2f7596;"
  , "  --north-slate: #5d7387;"
  , "  --north-ice: #9ed9f5;"
  , "  --north-snow: #e2eef8;"
  , "  --bg: #fbfdff;"
  , "  --fg: #1d3444;"
  , "  --heading: #173a50;"
  , "  --muted: #4d6677;"
  , "  --link: #236988;"
  , "  --code-bg: #edf5fa;"
  , "  --code-fg: #173a50;"
  , "  --border: rgba(47, 117, 150, 0.18);"
  , "  --rule: rgba(47, 117, 150, 0.24);"
  , "  --table-head: #f3f9fd;"
  , "  --glow: rgba(158, 217, 245, 0.16);"
  , "  --warn: #8f3f63;"
  , "}"
  , "@media (prefers-color-scheme: dark) {"
  , "  :root {"
  , "    --bg: #0d1f2d;"
  , "    --fg: #d7e9f5;"
  , "    --heading: #e2eef8;"
  , "    --muted: #9ab3c6;"
  , "    --link: #9ed9f5;"
  , "    --code-bg: #102635;"
  , "    --code-fg: #d7e9f5;"
  , "    --border: rgba(158, 217, 245, 0.16);"
  , "    --rule: rgba(158, 217, 245, 0.2);"
  , "    --table-head: #132a3b;"
  , "    --glow: rgba(47, 117, 150, 0.22);"
  , "    --warn: #f090b8;"
  , "  }"
  , "}"
  , "html { -webkit-text-size-adjust: 100%; }"
  , "body {"
  , "  margin: 0;"
  , "  min-height: 100vh;"
  , "  font: 16px/1.65 system-ui, -apple-system, \"Segoe UI\", sans-serif;"
  , "  color: var(--fg);"
  , "  background-color: var(--bg);"
  , "  background-image: radial-gradient(circle at 85% 0%, var(--glow), transparent 28rem);"
  , "  background-repeat: no-repeat;"
  , "}"
  , "main { max-width: 52rem; margin: 0 auto; padding: 2.5rem 1.25rem 4rem; }"
  , "h1, h2, h3 { color: var(--heading); line-height: 1.25; }"
  , "h1 { font-size: 1.9rem; margin: 0 0 .5rem; }"
  , "h2 { font-size: 1.3rem; margin: 2.5rem 0 .75rem; }"
  , "h3 { font-size: 1.05rem; margin: 1.75rem 0 .5rem; }"
  , "h3 .yanked, .yanked { font-size: .8rem; font-weight: normal; color: var(--warn); border: 1px solid currentColor; border-radius: .2rem; padding: 0 .3rem; }"
  , "a { color: var(--link); text-decoration-thickness: .08em; text-underline-offset: .14em; }"
  , "a:focus-visible { outline: 2px solid var(--north-fjord); outline-offset: 2px; border-radius: .15rem; }"
  , "code { font: .9em ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; color: var(--code-fg); background: var(--code-bg); padding: .05rem .25rem; border-radius: .2rem; }"
  , "::selection { background: rgba(158, 217, 245, 0.55); color: #0f2a3a; }"
  , "@media (prefers-color-scheme: dark) { ::selection { background: rgba(47, 117, 150, 0.65); color: #f3fbff; } }"
  , ".lede { font-size: 1.05rem; color: var(--muted); margin: .5rem 0 1rem; }"
  , ".meta, .foot, .back { color: var(--muted); font-size: .9rem; }"
  , ".foot { margin-top: 3rem; border-top: 1px solid var(--rule); padding-top: .75rem; }"
  , "table { width: 100%; border-collapse: collapse; margin: 1.5rem 0; }"
  , "th, td { text-align: left; padding: .55rem .6rem; border-bottom: 1px solid var(--border); vertical-align: top; }"
  , "th { font-size: .8rem; text-transform: uppercase; letter-spacing: .06em; color: var(--muted); background: var(--table-head); }"
  , "tbody tr:hover { background: var(--table-head); }"
  , "dl { display: grid; grid-template-columns: max-content 1fr; gap: .35rem 1rem; margin: 0; }"
  , "dt { color: var(--muted); }"
  , "dd { margin: 0; overflow-wrap: anywhere; }"
  , "section.version { border-top: 1px solid var(--border); padding-top: 1.1rem; }"
  , "section.version:first-of-type { border-top: 0; padding-top: 0; }"
  , ".digest { font: .8em ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; color: var(--muted); }"
  , ".empty { color: var(--muted); }"
  , "@media screen and (max-width: 40em) {"
  , "  main { padding: 1.75rem 1rem 3rem; }"
  , "  dl { grid-template-columns: 1fr; gap: .15rem; }"
  , "  dt { margin-top: .7rem; }"
  , "  th, td { padding: .45rem .35rem; }"
  , "}"
  , "@media (prefers-reduced-motion: reduce) {"
  , "  * { scroll-behavior: auto !important; }"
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
