{-# LANGUAGE OverloadedStrings #-}

-- | The small readers that @morko.av@ and @morko.lock@ share.
--
--   Neither file is a general Av document: both are a fixed schema read by a
--   program, so every reader here names the place it is reading and reports
--   what it expected rather than what it found.  Typing a scalar is kept apart
--   from walking the tree so a caller can say which key it wanted.
module Morko.Av (
  findEntry,
  noDuplicateKeys,
  knownKeys,
  listed,
  asMap,
  asList,
  entryString,
  entryInt
) where

import Control.Monad (forM_, unless)
import Data.Text (Text)
import qualified Data.Text as T

import Av (Entry(..), Value(..), ValueNode(..))
import Morko.Error (MorkoError, morkoErrorAt)

findEntry :: Text -> [Entry] -> Maybe Entry
findEntry key = go
  where
    go [] = Nothing
    go (entry : rest)
      | entryKey entry == key = Just entry
      | otherwise = go rest

-- | A repeated key is ambiguous, and a schema has no reason to allow it.
noDuplicateKeys :: FilePath -> Text -> [Entry] -> Either MorkoError ()
noDuplicateKeys path source entries =
  forM_ [(first, second) | (index, first) <- zip [0 :: Int ..] entries, second <- drop (index + 1) entries] $
    \(first, second) ->
      if entryKey first == entryKey second
        then Left (morkoErrorAt path source (entryKeySpan second) ("`" <> entryKey second <> "` is written twice"))
        else Right ()

-- | A schema is closed: a key that is not in it is a typo, not an extension.
knownKeys :: FilePath -> Text -> [Text] -> [Entry] -> Either MorkoError ()
knownKeys path source allowed entries =
  forM_ entries $ \entry ->
    unless (entryKey entry `elem` allowed) $
      Left
        ( morkoErrorAt path source (entryKeySpan entry)
            ("`" <> entryKey entry <> "` is not a key here; expected " <> listed allowed)
        )

listed :: [Text] -> Text
listed keys = case keys of
  [] -> "nothing"
  [one] -> "`" <> one <> "`"
  many -> T.intercalate ", " (map quoted (init many)) <> " or " <> quoted (last many)
  where
    quoted key = "`" <> key <> "`"

asMap :: FilePath -> Text -> Text -> Value -> Either MorkoError [Entry]
asMap path source what value = case valueNode value of
  VMap entries -> Right entries
  _ -> Left (morkoErrorAt path source (valueSpan value) (what <> " is a map"))

asList :: FilePath -> Text -> Text -> Value -> Either MorkoError [Value]
asList path source what value = case valueNode value of
  VList values -> Right values
  _ -> Left (morkoErrorAt path source (valueSpan value) (what <> " is a list"))

entryString :: FilePath -> Text -> Entry -> Either MorkoError Text
entryString path source entry = case valueNode (entryValue entry) of
  VString text -> Right text
  _ -> Left (morkoErrorAt path source (valueSpan (entryValue entry)) ("`" <> entryKey entry <> "` is a string"))

entryInt :: FilePath -> Text -> Entry -> Either MorkoError Integer
entryInt path source entry = case valueNode (entryValue entry) of
  VInt n -> Right n
  _ -> Left (morkoErrorAt path source (valueSpan (entryValue entry)) ("`" <> entryKey entry <> "` is an integer"))
