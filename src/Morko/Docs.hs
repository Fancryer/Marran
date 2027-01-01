{-# LANGUAGE OverloadedStrings #-}

-- | The documentation artifact a registry keeps beside its entries.
--
--   A package version may have @docs/<name>/<version>.av@; the site renders
--   those declarations with the same structured hover model the editor uses.
--   A missing file means no API documentation was recorded for that version,
--   not that the package has no declarations.
module Morko.Docs (
  DocDecl(..),
  parseDocsFile,
  renderDocsFile
) where

import Control.Monad (forM, unless)
import Data.Text (Text)
import qualified Data.Text as T

import Documentation
  ( Hover(..), HoverBlock(..), HoverSource(..) )
import qualified Av
import Ilyn (int, list, obj, renderDocument, text)
import Morko.Av (asList, asMap, entryInt, entryString, findEntry, knownKeys, noDuplicateKeys)
import Morko.Error (MorkoError, morkoErrorAt, morkoErrorNoSpan)


requiredString :: FilePath -> Text -> [Av.Entry] -> Text -> Either MorkoError Text
requiredString file source fields key = case findEntry key fields of
  Nothing -> Left (morkoErrorNoSpan file source ("a declaration has no `" <> key <> "`"))
  Just entry -> entryString file source entry

optionalString :: FilePath -> Text -> [Av.Entry] -> Text -> Either MorkoError (Maybe Text)
optionalString file source fields key = case findEntry key fields of
  Nothing -> Right Nothing
  Just entry -> Just <$> entryString file source entry

requiredInt :: FilePath -> Text -> [Av.Entry] -> Text -> Either MorkoError Integer
requiredInt file source fields key = case findEntry key fields of
  Nothing -> Left (morkoErrorNoSpan file source ("a source location has no `" <> key <> "`"))
  Just entry -> entryInt file source entry

data DocDecl = DocDecl
  { docName :: Text
  , docHover :: Hover
  } deriving (Eq, Show)

docsKeys :: [Text]
docsKeys = ["format", "formatVersion", "declarations"]

declKeys :: [Text]
declKeys = ["name", "signature", "definedIn", "doc", "examples", "source"]

parseDocsFile :: FilePath -> Text -> Either MorkoError [DocDecl]
parseDocsFile file source = do
  value <- case Av.parseDocument Av.InterfaceProfile file source of
    Left err -> Left (morkoErrorAt file source (Av.aeSpan err) (Av.aeMessage err))
    Right parsed -> Right parsed
  fields <- asMap file source "a documentation file" value
  noDuplicateKeys file source fields
  knownKeys file source docsKeys fields
  format <- required "format" fields
  unless (format == "morko-docs") $
    Left (morkoErrorNoSpan file source "the documentation `format` is not `morko-docs`")
  version <- case findEntry "formatVersion" fields of
    Nothing -> Left (morkoErrorNoSpan file source "a documentation file has no `formatVersion`")
    Just entry -> entryInt file source entry
  unless (version == 1) $
    Left (morkoErrorNoSpan file source "the documentation `formatVersion` is not supported")
  values <- case findEntry "declarations" fields of
    Nothing -> Left (morkoErrorNoSpan file source "a documentation file has no `declarations`")
    Just entry -> asList file source "`declarations`" (Av.entryValue entry)
  forM values (parseDecl file source)
  where
    required key fields = case findEntry key fields of
      Nothing -> Left (morkoErrorNoSpan file source ("a documentation file has no `" <> key <> "`"))
      Just entry -> entryString file source entry

parseDecl :: FilePath -> Text -> Av.Value -> Either MorkoError DocDecl
parseDecl file source value = do
  fields <- asMap file source "a declaration" value
  noDuplicateKeys file source fields
  knownKeys file source declKeys fields
  name <- requiredString file source fields "name"
  signature <- requiredString file source fields "signature"
  definedIn <- optionalString file source fields "definedIn"
  doc <- optionalString file source fields "doc"
  examples <- case findEntry "examples" fields of
    Nothing -> Right []
    Just entry -> do
      items <- asList file source "`examples`" (Av.entryValue entry)
      forM items (parseExample file source)
  source' <- case findEntry "source" fields of
    Nothing -> Right Nothing
    Just entry -> Just <$> parseSource file source (Av.entryValue entry)
  pure DocDecl
    { docName = name
    , docHover = Hover
        { hoverSignature = signature
        , hoverDefinedIn = definedIn
        , hoverDoc = doc
        , hoverExamples = examples
        , hoverSource = source'
        , hoverRange = Nothing
        }
    }

parseExample :: FilePath -> Text -> Av.Value -> Either MorkoError HoverBlock
parseExample file source value = do
  fields <- asMap file source "an example block" value
  noDuplicateKeys file source fields
  knownKeys file source ["kind", "text"] fields
  kind <- requiredString file source fields "kind"
  body <- requiredString file source fields "text"
  case kind of
    "code" -> Right (HoverCode body)
    "text" -> Right (HoverText body)
    _ -> Left (morkoErrorAt file source (Av.valueSpan value) "an example `kind` is `code` or `text`")

parseSource :: FilePath -> Text -> Av.Value -> Either MorkoError HoverSource
parseSource file source value = do
  fields <- asMap file source "a source location" value
  noDuplicateKeys file source fields
  knownKeys file source ["module", "line", "column"] fields
  moduleName <- requiredString file source fields "module"
  line <- requiredInt file source fields "line"
  column <- requiredInt file source fields "column"
  pure HoverSource
    { hoverSourceFile = T.unpack moduleName
    , hoverSourceLine = fromIntegral line
    , hoverSourceColumn = fromIntegral column
    }

renderDocsFile :: [DocDecl] -> Text
renderDocsFile decls =
  renderDocument
    ( obj
        [ ("format", text "morko-docs")
        , ("formatVersion", int 1)
        , ("declarations", list (map renderDecl decls))
        ]
    )
  where
    renderDecl decl =
      let hover = docHover decl
          fields =
            [ ("name", text (docName decl))
            , ("signature", text (hoverSignature hover))
            ]
            <> maybe [] (\d -> [("definedIn", text d)]) (hoverDefinedIn hover)
            <> maybe [] (\d -> [("doc", text d)]) (hoverDoc hover)
            <> (if null (hoverExamples hover)
                  then []
                  else [("examples", list (map renderExample (hoverExamples hover)))])
            <> maybe [] (\src -> [("source", renderSource src)]) (hoverSource hover)
      in obj fields
    renderExample (HoverCode body) = obj [("kind", text "code"), ("text", text body)]
    renderExample (HoverText body) = obj [("kind", text "text"), ("text", text body)]
    renderSource src =
      obj
        [ ("module", text (T.pack (hoverSourceFile src)))
        , ("line", int (fromIntegral (hoverSourceLine src)))
        , ("column", int (fromIntegral (hoverSourceColumn src)))
        ]
