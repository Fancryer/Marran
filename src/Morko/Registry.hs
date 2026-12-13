{-# LANGUAGE OverloadedStrings #-}

-- | The registry address (D17).
--
--   One address is built in.  A user may point @MORKO_REGISTRY@ at another
--   one, or name it in the user configuration that @marran@ already reads;
--   the environment wins.  A project cannot redirect the registry — a
--   @morko.av@ or a project @marr.av@ that tried would make the dependency
--   graph a property of the checkout rather than of the lock.
--
--   A page lives at @<base>/<name>.av@.  @https://@ is the supported scheme,
--   and @file://@ exists so an index can be tested from disk before it is
--   published (§12, M1).
module Morko.Registry (
  defaultRegistry,
  defaultIndexRepository,
  registryProblem,
  registryFrom,
  normaliseBase,
  pageUrl
) where

import Control.Applicative ((<|>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | The Pages address of the index repository.
defaultRegistry :: Text
defaultRegistry = "https://fancryer.github.io/marran-index/"

-- | Where @publish@ and @yank@ open their pull request.  It is the git
--   repository behind 'defaultRegistry', not the Pages address: rendering the
--   site is the index workflow's business, and a change is reviewed as a pull
--   request.  A mirror publishes content, not pull requests, so a registry
--   override does not move this address; @--index@ does.
defaultIndexRepository :: Text
defaultIndexRepository = "https://github.com/Fancryer/marran-index"

-- | Why an address cannot be used, or 'Nothing' when it can.
registryProblem :: Text -> Maybe Text
registryProblem raw
  | T.null stripped = Just "the registry address is empty"
  | T.any (`elem` (" \t\r\n" :: String)) stripped =
      Just "the registry address has whitespace in it"
  | not (T.isPrefixOf "https://" stripped || T.isPrefixOf "file://" stripped) =
      Just "the registry address starts with `https://` (or `file://` for a local index)"
  | otherwise = Nothing
  where
    stripped = T.strip raw

-- | The address a run uses: the environment, then the user configuration,
--   then the built-in one.  An empty setting is not an override.
registryFrom :: Maybe Text -> Maybe Text -> Text
registryFrom environment configured =
  normaliseBase (fromMaybe defaultRegistry (nonEmpty environment <|> nonEmpty configured))
  where
    nonEmpty setting = case T.strip <$> setting of
      Just value | not (T.null value) -> Just value
      _ -> Nothing

-- | A base always ends in one slash, so joining never doubles or drops it.
normaliseBase :: Text -> Text
normaliseBase base
  | T.isSuffixOf "/" base = base
  | otherwise = base <> "/"

-- | The page of one package.  The name is already a package name, so it
--   carries no separator and cannot climb out of the base.
pageUrl :: Text -> Text -> Text
pageUrl base name = normaliseBase base <> name <> ".av"
