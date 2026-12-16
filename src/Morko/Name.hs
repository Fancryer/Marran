{-# LANGUAGE OverloadedStrings #-}

-- | What a package may be called.
--
--   The rules are D11: a lowercase ASCII letter, then lowercase letters,
--   digits and single @-@/@_@ separators, one to sixty-four characters, with
--   @std.@ as the only dot and only for the standard library.  Keywords,
--   @native@, @std@ and the tool names are reserved.
--
--   Nothing here reads the registry: whether a name is taken, or whether
--   @std.@ belongs to the caller, is a question for the index.  This module
--   answers only "could this be a package name at all".
module Morko.Name (
  packageNameProblem,
  isPackageName,
  isStdPackageName,
  stdRepository,
  publishesStd
) where

import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

import Lexer (keywordNames)

-- | Why a name cannot be a package name, or 'Nothing' when it can.
packageNameProblem :: Text -> Maybe Text
packageNameProblem name
  | T.null name = Just "a package name is empty"
  | T.any (== '.') name = dottedProblem
  | otherwise = simpleProblem name
  where
    dottedProblem = case T.breakOn "." name of
      (prefix, rest)
        | prefix == "std" && not (T.null rest) && not (T.any (== '.') (T.drop 1 rest)) ->
            simpleProblem (T.drop 1 rest)
        | otherwise ->
            Just ("`" <> name <> "` has a dot: only the standard library uses `std.<name>`")

-- | The rules every segment follows, with or without a @std.@ prefix.
simpleProblem :: Text -> Maybe Text
simpleProblem name
  | T.null name = Just "a package name is empty"
  | T.length name > 64 = Just "a package name is longer than 64 characters"
  | not (isAsciiLower (T.head name)) =
      Just ("`" <> name <> "` does not start with a lowercase ASCII letter")
  | not (T.all allowed name) =
      Just ("`" <> name <> "` uses a character other than a lowercase letter, a digit, `-` or `_`")
  | T.last name == '-' || T.last name == '_' =
      Just ("`" <> name <> "` ends with a separator")
  | any (`T.isInfixOf` name) ["--", "__", "-_", "_-"] =
      Just ("`" <> name <> "` repeats a separator")
  | name `elem` reserved = Just ("`" <> name <> "` is reserved")
  | otherwise = Nothing
  where
    allowed c = isAsciiLower c || isDigit c || c == '-' || c == '_'

-- | Every name the ecosystem keeps for itself: the language's keywords, the
--   native scope, the standard library and the tools.
reserved :: [Text]
reserved = "native" : "std" : "marran" : "morko" : "marr" : keywordNames

isPackageName :: Text -> Bool
isPackageName = isNothing . packageNameProblem

-- | Whether a name belongs to the standard library.  The prefix is the whole
--   rule: a package called @std.core@ is the library's, and no other package
--   may pretend to be it (P14).
isStdPackageName :: Text -> Bool
isStdPackageName name = "std." `T.isPrefixOf` name

-- | The repository the standard library is published from.
stdRepository :: Text
stdRepository = "https://github.com/Fancryer/Marran"

-- | Whether an address is the compiler's own repository.  GitHub treats the
--   owner and the repository name case-insensitively, so a capitalised address
--   must not slip past the check.
publishesStd :: Text -> Bool
publishesStd url = T.toLower (T.strip url) == T.toLower stdRepository
