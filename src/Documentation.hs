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
  , hoverMarkdownWithSignature
  , hoverHtml
  , escapeMarkdown
  , escapeHtml
  , codeBlock
  , sourceUri
  , commandUri
  , jsonString
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (chr, ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Numeric (showHex)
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
hoverMarkdown hover =
  hoverMarkdownWithSignature (codeBlock (hoverSignature hover)) hover

hoverMarkdownWithSignature :: Text -> Hover -> Text
hoverMarkdownWithSignature signature hover =
  T.intercalate "\n\n" (filter (not . T.null) sections)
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
      | otherwise = signature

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

-- | A fenced Mårran code block whose fence is longer than any backtick run
--   inside.  The @marr@ info string lets editors and the documentation site
--   apply the Mårran grammar to the signature and examples.
codeBlock :: Text -> Text
codeBlock text =
  let longest = maximum (0 : map T.length (T.split (/= '`') text))
      fence = T.replicate (max 3 (longest + 1)) "`"
  in fence <> "marr\n" <> text <> "\n" <> fence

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

-- | The clickable @Source@ target.  VS Code strips the @vscode@ scheme from
--   links in hover Markdown, so the LSP link calls the extension command
--   @marr.openSource@ with the file and one-based line and column.  The
--   server resolves the file (including a materialised stdlib source) to an
--   absolute path before rendering.
sourceUri :: HoverSource -> Text
sourceUri src = commandUri "marr.openSource"
  [ jsonString (T.pack (hoverSourceFile src))
  , T.pack (show (hoverSourceLine src))
  , T.pack (show (hoverSourceColumn src))
  ]

-- | A command URI whose arguments are JSON snippets in an array.  Numbers
--   are given as their JSON spelling and strings through 'jsonString'.
commandUri :: Text -> [Text] -> Text
commandUri command arguments =
  "command:" <> command <> "?"
    <> percentEncode ("[" <> T.intercalate "," arguments <> "]")

jsonString :: Text -> Text
jsonString value = "\"" <> T.concatMap escape value <> "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c
      | ord c < 0x20 = "\\u" <> T.pack (pad4 (showHex (ord c) ""))
      | otherwise = T.singleton c
    pad4 hex = replicate (4 - length hex) '0' ++ hex

percentEncode :: Text -> Text
percentEncode = T.concat . map encodeByte . BS.unpack . TE.encodeUtf8
  where
    encodeByte :: Word8 -> Text
    encodeByte byte
      | unreserved byte = T.singleton (chr (fromIntegral byte))
      | otherwise = T.pack ('%' : map toUpperHex (showHex byte ""))
    unreserved byte =
      let c = chr (fromIntegral byte)
      in (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c `elem` ("-._~" :: String)
    toUpperHex c
      | c >= 'a' && c <= 'f' = chr (ord c - 32)
      | otherwise = c
