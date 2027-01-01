{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The semantic tokens an editor paints over the TextMate grammar.
--
--   Only names are tokenised.  Structure, keywords, literals and comments are
--   the grammar's business: a partial token set is legal, and a server that
--   tried to describe everything would have to repeat the grammar badly.
--
--   A token that no declaration or import resolves is left out.  The walk in
--   "Lsp.References" is the source of the occurrence tokens; the qualifier of a
--   qualified name and the module of an import have no declaration, so they
--   are collected from the token stream instead.
module Lsp.SemanticTokens (
    TokenKind(..)
  , TokenModifier(..)
  , SemanticToken(..)
  , tokensFor
  , sourceHash
  ) where

import Data.ByteString.Lazy (fromStrict)
import Data.Digest.Pure.SHA (sha256, showDigest)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath (normalise)

import qualified BuiltinNames
import Module (DeclKind(..), Module(..), moduleAt)
import qualified Types
import qualified Lsp.Analysis as A
import qualified Lsp.References as R
import Lsp.Position (Position(..), Range(..), rangeOfSpan, utf16Length)

-- | The subset of the standard LSP legend this server uses.  The names are
--   mapped onto the protocol enumeration by the wire adapter.
data TokenKind
  = TokenNamespace
  | TokenType
  | TokenEnum
  | TokenTypeParameter
  | TokenParameter
  | TokenVariable
  | TokenProperty
  | TokenEnumMember
  | TokenFunction
  deriving (Eq, Ord, Show)

data TokenModifier
  = ModifierDeclaration
  | ModifierReadonly
  | ModifierDefaultLibrary
  deriving (Eq, Ord, Show)

-- | One token with an absolute, zero-based position.  'semanticTokenLength'
--   counts UTF-16 code units, as LSP requires.
data SemanticToken = SemanticToken
  { semanticTokenLine      :: Int
  , semanticTokenStart     :: Int
  , semanticTokenLength    :: Int
  , semanticTokenKind      :: TokenKind
  , semanticTokenModifiers :: [TokenModifier]
  } deriving (Eq, Ord, Show)

-- | Every token the checked file yields, sorted by position.
tokensFor :: A.Analysis -> FilePath -> [SemanticToken]
tokensFor analysis file = case A.sourceFor analysis file of
  Nothing -> []
  Just source ->
    let lexical = moduleTokens source <> qualifierTokens' source
        taken = Set.fromList
          (map R.occurrenceSpan occurrences
            <> map lexicalSpan (moduleNames source <> qualifierNames source))
    in sortOn positionOf
         (occurrenceTokens source <> lexical <> builtinTypeTokens taken source)
  where
    positionOf token = (semanticTokenLine token, semanticTokenStart token)

    occurrences = Map.findWithDefault []
      (normalise file) (A.analysisOccurrences analysis)

    occurrenceTokens source =
      [ tokenOf source occurrence
      | occurrence <- occurrences
      , not (isShorthandVariable occurrence)
      ]

    -- A shorthand field shares its token with the variable; paint the field.
    fieldSpans = Set.fromList
      [ R.occurrenceSpan occurrence
      | occurrence <- occurrences
      , isField occurrence
      ]
    isShorthandVariable occurrence =
      R.occurrenceShorthand occurrence
        && not (isField occurrence)
        && R.occurrenceSpan occurrence `Set.member` fieldSpans

    tokenOf source occurrence =
      let Range start _ = rangeOfSpan source (R.occurrenceSpan occurrence)
      in SemanticToken
          { semanticTokenLine = posLine start
          , semanticTokenStart = posCharacter start
          , semanticTokenLength = utf16Length (R.occurrenceText occurrence)
          , semanticTokenKind = kindOf occurrence
          , semanticTokenModifiers = modifiersOf occurrence
          }

    header = modHeader <$> moduleAt (A.analysisElaborated analysis) file

    moduleNames source = maybe [] (R.importModuleTokens file source) header

    qualifierNames source = R.qualifierTokens file source

    moduleTokens source =
      [ lexicalToken source token TokenNamespace [ModifierDeclaration]
      | token <- moduleNames source ]

    qualifierTokens' source =
      [ lexicalToken source token TokenNamespace []
      | token <- qualifierNames source ]

    builtinTypeTokens taken source =
      [ lexicalToken source token TokenType [ModifierDefaultLibrary]
      | token <- R.nameTokens file source
      , R.nameTokenText token `Set.member` builtinTypeNames
      , R.nameTokenSpan token `Set.notMember` taken
      ]

    lexicalSpan token = R.nameTokenSpan token

    lexicalToken source token kind modifiers =
      let Range start _ = rangeOfSpan source (R.nameTokenSpan token)
      in SemanticToken
          { semanticTokenLine = posLine start
          , semanticTokenStart = posCharacter start
          , semanticTokenLength = utf16Length (R.nameTokenText token)
          , semanticTokenKind = kind
          , semanticTokenModifiers = modifiers
          }

    kindOf occurrence = case R.occurrenceSymbol occurrence of
      R.Native moduleName name
        | name == moduleName -> TokenType
        | otherwise -> TokenFunction
      R.TopLevel _ _ kind -> kindOfDecl kind
      R.Constructor {} -> TokenEnumMember
      R.Field {} -> TokenProperty
      R.EffectOp {} -> TokenFunction
      R.TypeVariable {} -> TokenTypeParameter
      R.Local {} -> case R.occurrenceBinding occurrence of
        Just R.BindingParameter -> TokenParameter
        _ | arrowTyped occurrence -> TokenFunction
          | otherwise -> TokenVariable

    modifiersOf occurrence = nub
      ([ ModifierDeclaration | isDeclaration occurrence ]
        <> [ ModifierDefaultLibrary | isNative occurrence || isBuiltinSpelling occurrence ]
        <> [ ModifierReadonly | isReadonly occurrence ]
        <> [ ModifierDeclaration | isField occurrence ])

    isDeclaration occurrence = R.occurrenceDefinition occurrence
    isNative occurrence = case R.occurrenceSymbol occurrence of
      R.Native {} -> True
      _ -> False
    -- An imported `Bytes` is a declaration in `std.text`, but the elaborator
    -- still reads the spelling as the native byte string.  The colour follows
    -- what the checker made of the name, not which file happened to declare
    -- the alias.  A declaration itself stays a declaration: it is the one
    -- place where a shadowing spelling is introduced.
    isBuiltinSpelling occurrence =
      not (R.occurrenceDefinition occurrence)
        && R.occurrenceText occurrence `Set.member` builtinTypeNames
    isField occurrence = case R.occurrenceSymbol occurrence of
      R.Field {} -> True
      _ -> False

    isReadonly occurrence = case R.occurrenceBinding occurrence of
      Just R.BindingReadonly -> not (arrowTyped occurrence)
      _ -> False

    arrowTyped occurrence = case A.localBinderType analysis occurrence of
      Just (Types.TFunct _) -> True
      _ -> False

-- | The names the language itself provides.  Most resolve to no declaration,
--   so the occurrence walk does not emit them; the grammar's spelling is
--   enough to recognise them.  `Nil` is left out because it is also the list
--   constructor, and a value position must not be painted as a type.
builtinTypeNames :: Set.Set Text
builtinTypeNames = Set.fromList
  (filter (/= "Nil")
    (BuiltinNames.typeNames <> BuiltinNames.effectNames <> BuiltinNames.rowNames))

kindOfDecl :: DeclKind -> TokenKind
kindOfDecl = \case
  KindFunct -> TokenFunction
  KindVal -> TokenVariable
  KindType -> TokenType
  KindEnum -> TokenEnum
  -- The protocol's legend is fixed by the `lsp` package and has no `effect`
  -- and `row` kinds, so an effect is painted as the type it belongs to and a
  -- declared row as the row variable it abstracts.
  KindEffect -> TokenType
  KindRow -> TokenTypeParameter

-- | The hash the server reports as the token stream's @resultId@.  It is the
--   text the last check read, so a client can tell a recomputed stream from
--   the one it already has.
sourceHash :: Text -> Text
sourceHash = T.pack . showDigest . sha256 . fromStrict . TE.encodeUtf8
