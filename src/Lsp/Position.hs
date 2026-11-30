{-# LANGUAGE OverloadedStrings #-}

-- | Positions on the wire.
--
--   The compiler counts a column in characters, starting at one, because
--   Megaparsec counts a 'Char'.  LSP counts a column in UTF-16 code units,
--   starting at zero, because a JavaScript client indexes a string that way.
--   The two agree on ASCII and disagree on everything else, so every span the
--   server sends goes through this module and nothing else.
--
--   A line index outside the text, and a column past the end of its line, are
--   clamped rather than rejected: an interface may be stale, and a stale span
--   must not crash the server.
module Lsp.Position
  ( Position(..)
  , Range(..)
  , origin
  , utf16Length
  , columnOfPosition
  , rangeOfSpan
  , containsPosition
  , lineText
  , positionOffset
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Span (Span(..), isNoSpan)

-- | A zero-based line and a zero-based UTF-16 column.
data Position = Position
  { posLine      :: !Int
  , posCharacter :: !Int
  } deriving (Eq, Ord, Show)

-- | A half-open region, as LSP defines it.
data Range = Range
  { rangeStart :: !Position
  , rangeEnd   :: !Position
  } deriving (Eq, Show)

-- | The position before the first character.
origin :: Position
origin = Position 0 0

-- | The length of a string in UTF-16 code units.
utf16Length :: Text -> Int
utf16Length = T.foldl' (\n c -> n + width c) 0
  where
    width c = if fromEnum c >= 0x10000 then 2 else 1

-- | The one-based character column of a position, for a use that scans the
--   line with 'T.index' or compares it with a 'Span'.
--
--   The result is clamped to @1 .. length + 1@, so a position just past the
--   end of a line names the end of that line.
columnOfPosition :: Text -> Position -> Int
columnOfPosition line (Position _ char) =
  go 0 0 chars + 1
  where
    chars = T.unpack line
    -- Stop at the last character whose UTF-16 width still fits.
    go _ n [] = n
    go units n (c : cs)
      | units >= char = n
      | otherwise = go (units + width c) (n + 1) cs
      where width c' = if fromEnum c' >= 0x10000 then 2 else 1

-- | The range a compiler span covers.
--
--   A missing span is the origin, which is what an editor shows for a
--   diagnostic that has no source location.
rangeOfSpan :: Text -> Span -> Range
rangeOfSpan src sp
  | isNoSpan sp = Range origin origin
  | otherwise = Range (at (spanStartLine sp) (spanStartColumn sp))
                      (at (spanEndLine sp) (spanEndColumn sp))
  where
    ls = linesOf src
    lastLine = length ls - 1

    at line column =
      let line' = clamp 0 lastLine (line - 1)
          text = ls !! line'
          column' = utf16Length (T.take (clamp 0 (T.length text) (column - 1)) text)
      in Position line' column'

-- | Does the range contain the position?  The end is included, because a
--   cursor at the end of a token still belongs to it.
containsPosition :: Range -> Position -> Bool
containsPosition (Range start end) p = start <= p && p <= end

-- | The text of a zero-based line, without its newline.  A line outside the
--   text is empty.
lineText :: Text -> Int -> Text
lineText src n
  | n < 0 = T.empty
  | otherwise = case drop n (linesOf src) of
      (l : _) -> l
      [] -> T.empty

-- | The character offset of a position in the whole text.
--
--   Used by tests and by any code that wants to slice the source; the server
--   itself only needs the line and the column.
positionOffset :: Text -> Position -> Int
positionOffset src pos@(Position line _) =
  sum (map T.length before) + length before + columnOfPosition current pos - 1
  where
    ls = linesOf src
    line' = clamp 0 (length ls - 1) line
    before = take line' ls
    current = lineText src line'

linesOf :: Text -> [Text]
linesOf = T.splitOn "\n"

clamp :: Ord a => a -> a -> a -> a
clamp low high = max low . min high
