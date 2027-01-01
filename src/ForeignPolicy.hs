{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The project's foreign-library policy and the static check against it.
--
--   The compiler has one FFI ABI version.  A logical library used by a
--   @foreign@ declaration must be allowed by the project or the command line,
--   must have an entry in the manifest, and that entry must name the ABI this
--   compiler implements.  No C header is involved and no library is loaded
--   during the check.
module ForeignPolicy
  ( ForeignLibrary(..)
  , ForeignPolicy(..)
  , ForeignError(..)
  , ffiAbiVersion
  , emptyForeignPolicy
  , checkForeignProgram
  ) where

import qualified Data.Map as Map
import Data.Map (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T

import Ast (TopLevelStat(..))
import Module (Module(..), Program(..), Unit(..))
import Span (Span)

-- | The compiler's static FFI ABI version, compared with every manifest entry.
ffiAbiVersion :: Int
ffiAbiVersion = 1

-- | One manifest entry: the shared library file and the ABI it implements.
data ForeignLibrary = ForeignLibrary
  { flFile :: FilePath
  , flAbi  :: Int
  } deriving (Eq, Show)

-- | The allowlist and manifest of one project.
data ForeignPolicy = ForeignPolicy
  { fpAllowed   :: Set Text
  , fpLibraries :: Map Text ForeignLibrary
  } deriving (Eq, Show)

emptyForeignPolicy :: ForeignPolicy
emptyForeignPolicy = ForeignPolicy
  { fpAllowed = Set.empty
  , fpLibraries = Map.empty
  }

-- | One static foreign-policy diagnostic.
data ForeignError = ForeignError
  { ferSpan    :: Span
  , ferMessage :: Text
  , ferNotes   :: [Text]
  } deriving (Eq, Show)

-- | Every foreign library the program declares, in source order, with the
--   span of the first declaration that names it.
programForeignLibraries :: Program TopLevelStat -> [(Text, Span)]
programForeignLibraries prog = dedupe [] raw
  where
    raw =
      [ (library, sp)
      | unit <- progUnits prog
      , (_, md) <- unitModules unit
      , decl <- modDecls md
      , (library, sp) <- declLibrary decl
      ]
    declLibrary = \case
      ForeignEffectDef sp lib _ _ _ -> [(lib, sp)]
      ForeignTypeDef sp lib _ _ _ -> [(lib, sp)]
      _ -> []
    dedupe _ [] = []
    dedupe seen ((lib, sp) : rest)
      | lib `elem` seen = dedupe seen rest
      | otherwise = (lib, sp) : dedupe (lib : seen) rest

-- | Check every foreign library of a program against a policy.  An empty
--   program, or one without foreign declarations, always passes.
checkForeignProgram :: ForeignPolicy -> Program TopLevelStat -> [ForeignError]
checkForeignProgram policy prog =
  [ err
  | (lib, sp) <- programForeignLibraries prog
  , Just err <- [checkOne lib sp]
  ]
  where
    checkOne lib sp
      | not (Set.member lib (fpAllowed policy)) =
          Just ForeignError
            { ferSpan = sp
            , ferMessage = "the foreign library `" <> lib <> "` is denied: "
                <> "it is not in `foreign.allow` in marr.av and was not passed "
                <> "with `--allow-foreign=" <> lib <> "`"
            , ferNotes = ["the logical library name is permitted by the project, never a file path"]
            }
      | otherwise = case Map.lookup lib (fpLibraries policy) of
          Nothing -> Just ForeignError
            { ferSpan = sp
            , ferMessage = "the foreign library `" <> lib
                <> "` is missing from the manifest (`foreign.libs` in marr.av)"
            , ferNotes =
                [ "add `" <> lib <> " { file \"...\", abi "
                    <> T.pack (show ffiAbiVersion) <> " }` to `foreign.libs`"
                ]
            }
          Just entry
            | flAbi entry /= ffiAbiVersion -> Just ForeignError
                { ferSpan = sp
                , ferMessage = "the foreign library `" <> lib
                    <> "` declares ABI version " <> T.pack (show (flAbi entry))
                    <> ", but this compiler implements FFI ABI version "
                    <> T.pack (show ffiAbiVersion)
                , ferNotes = ["update the `abi` field of `" <> lib <> "` in `foreign.libs`"]
                }
            | otherwise -> Nothing
