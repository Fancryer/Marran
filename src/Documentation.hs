{-# LANGUAGE OverloadedStrings #-}

-- | The structured documentation shown by hover, @morko doc@ and the
--   registry site.  The sections are rendered in one fixed order:
--   signature, @Defined in@, documentation, optional @Examples@ and an
--   optional @Source@ link.
module Documentation
  ( Hover(..)
  , HoverBlock(..)
  , HoverSource(..)
  , plainHover
  , hoverMarkdown
  , hoverHtml
  , escapeMarkdown
  , codeBlock
  , sourceUri
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Lsp.Position (Range)

-- | What to show for a declaration or expression.
data Hover = Hover
  { hoverSignature :: Text
  , hoverDefinedIn :: Maybe Text
  , hoverDoc       :: Maybe Text
  , hoverExamples  :: [HoverBlock]
  , hoverSource    :: Maybe HoverSource
  , hoverRange     :: Maybe Range
  } deriving (Eq, Show)

-- | One block of an @Examples@ section, kept in source order.
data HoverBlock
  = HoverCode Text
  | HoverText Text
  deriving (Eq, Show)

-- | A clickable link to the declaration's source file and location.
data HoverSource = HoverSource
  { hoverSourceFile   :: FilePath
  , hoverSourceLine   :: Int
  , hoverSourceColumn :: Int
  } deriving (Eq, Show)

-- | A real expression/type/binder fallback: signature only, no provenance.
plainHover :: Text -> Hover
plainHover signature = Hover
  { hoverSignature = signature
  , hoverDefinedIn = Nothing
  , hoverDoc = Nothing
  , hoverExamples = []
  , hoverSource = Nothing
  , hoverRange = Nothing
  }

-- | The Markdown an editor shows for a structured hover.  Sections appear in
--   the fixed order: signature, @Defined in@, documentation, examples and the
--   @Source@ link.  Text that came from a package is escaped as plain text.
hoverMarkdown :: Hover -> Text
hoverMarkdown hover = T.intercalate "\n\n" (filter (not . T.null) sections)
  where
    sections =
      [ signatureSection hover
      , maybe "" definedSection (hoverDefinedIn hover)
      , maybe "" (escapeMarkdown . T.strip) (hoverDoc hover)
      , examplesSection (hoverExamples hover)
      , maybe "" sourceSection (hoverSource hover)
      ]

    signatureSection h
      | T.null (hoverSignature h) = ""
      | otherwise = codeBlock (hoverSignature h)

    definedSection target = "Defined in " <> escapeMarkdown target

    examplesSection [] = ""
    examplesSection blocks =
      T.intercalate "\n\n" ("**Examples**" : map blockMarkdown blocks)

    blockMarkdown (HoverCode code) = codeBlock code
    blockMarkdown (HoverText text) = escapeMarkdown text

    sourceSection src = "[Source](" <> sourceUri src <> ")"

-- | The same structure rendered as the HTML used by the registry site.
--   The source link is supplied by the caller so a site can point at the
--   package repository rather than at an editor URI.
hoverHtml :: (HoverSource -> Maybe Text) -> Hover -> Text
hoverHtml sourceHref hover =
  T.concat (map section [signaturePart, definedPart, docPart, examplesPart, sourcePart])
  where
    section "" = ""
    section html = html

    signaturePart
      | T.null (hoverSignature hover) = ""
      | otherwise = "<pre><code>" <> escapeHtml (hoverSignature hover) <> "</code></pre>\n"

    definedPart = case hoverDefinedIn hover of
      Nothing -> ""
      Just target -> "<p class=\"defined-in\">Defined in "
        <> escapeHtml target <> "</p>\n"

    docPart = case hoverDoc hover of
      Nothing -> ""
      Just doc | T.null (T.strip doc) -> ""
      Just doc -> "<p class=\"doc\">" <> escapeHtml (T.strip doc) <> "</p>\n"

    examplesPart = case hoverExamples hover of
      [] -> ""
      blocks -> "<div class=\"examples\"><h4>Examples</h4>\n"
        <> T.concat (map block blocks) <> "</div>\n"
      where
        block (HoverCode code) = "<pre><code>" <> escapeHtml code <> "</code></pre>\n"
        block (HoverText text) = "<p>" <> escapeHtml text <> "</p>\n"

    sourcePart = case hoverSource hover >>= sourceHref of
      Nothing -> ""
      Just uri -> "<p class=\"source\"><a href=\"" <> escapeHtml uri
        <> "\">Source</a></p>\n"

-- | A fenced code block whose fence is longer than any backtick run inside.
codeBlock :: Text -> Text
codeBlock text =
  let longest = maximum (0 : map T.length (T.split (/= '`') text))
      fence = T.replicate (max 3 (longest + 1)) "`"
  in fence <> "\n" <> text <> "\n" <> fence

-- | Escape Markdown punctuation so untrusted documentation stays plain text.
escapeMarkdown :: Text -> Text
escapeMarkdown = T.concatMap escapeChar
  where
    escapeChar c
      | c `elem` ("\\`*_{}[]<>#|" :: String) = T.pack ['\\', c]
      | otherwise = T.singleton c

-- | Escape HTML text and attribute values.
escapeHtml :: Text -> Text
escapeHtml = T.concatMap escapeChar
  where
    escapeChar '&' = "&amp;"
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '"' = "&quot;"
    escapeChar '\'' = "&#39;"
    escapeChar c = T.singleton c

sourceUri :: HoverSource -> Text
sourceUri src =
  "vscode://file/" <> T.pack (hoverSourceFile src)
    <> ":" <> T.pack (show (hoverSourceLine src))
    <> ":" <> T.pack (show (hoverSourceColumn src))
