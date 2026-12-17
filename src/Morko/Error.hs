{-# LANGUAGE OverloadedStrings #-}

-- | One error from the package tooling, rendered like a compiler diagnostic.
--
--   A manifest, a lockfile and an index page are all read by the same tool, so
--   they report a problem the same way: a file, the text of that file, the
--   region that caused it and a message.  The renderer is the compiler's, so a
--   @morko@ error looks like a @marran@ error.
module Morko.Error (
  MorkoError(..),
  morkoErrorAt,
  morkoErrorNoSpan,
  renderMorkoError,
  renderMorkoErrorWith
) where

import Data.Text (Text)
import qualified Data.Text as T

import ErrorContext
  ( Diagnostic(..)
  , Severity(SevError)
  , Style(..)
  , diagnostic
  , emptySourceMap
  , insertSource
  , primaryLabel
  , renderDiagnosticWith
  )
import Span (Span, isNoSpan)

-- | A file, its text, the region and the message.  The span is optional
--   because a missing key has no region to point at.
data MorkoError = MorkoError
  { meFile :: FilePath
  , meSource :: Text
  , meSpan :: Maybe Span
  , meMessage :: Text
  } deriving (Eq, Show)

morkoErrorAt :: FilePath -> Text -> Span -> Text -> MorkoError
morkoErrorAt file source span_ message = MorkoError file source (Just span_) message

morkoErrorNoSpan :: FilePath -> Text -> Text -> MorkoError
morkoErrorNoSpan file source message = MorkoError file source Nothing message

renderMorkoError :: MorkoError -> Text
renderMorkoError = renderMorkoErrorWith Plain

-- | The same in a style.  The package manager paints its manifest and lock
--   errors with the palette the compiler uses, so one terminal has one scheme.
renderMorkoErrorWith :: Style -> MorkoError -> Text
renderMorkoErrorWith style err =
  let base = diagnostic SevError Nothing (meMessage err)
      labelled = case meSpan err of
        Just span_ | not (isNoSpan span_) -> base {diagLabels = [primaryLabel span_ ""]}
        _ -> base
      sourceMap = insertSource (T.pack (meFile err)) (meSource err) emptySourceMap
  in renderDiagnosticWith style sourceMap labelled
