{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Finding the declaration a name belongs to, and every place that names it.
--
--   The elaborated and typed programs do not keep a binding identity on an
--   occurrence: a name is a 'Text', and the checker resolves it while it walks
--   a scope.  This module does the same walk over the syntax tree the parser
--   produced, with two additions:
--
--   * It records the span of every name token, so a rename can edit exactly
--     the token and not the expression around it.
--
--   * It keeps the local scopes, because a parameter or a @val@ may shadow a
--     top-level name.  A reference finder that ignored scopes would rename a
--     variable that happens to share a spelling with a function.
--
--   Types are walked with their type and effect parameters in scope, so a
--   parameter that shares a spelling with a top-level type is a local binder
--   and not a use of the top-level type.  Values, which is what rename is
--   mostly used for, are scoped the same way.
module Lsp.References (
    Symbol(..)
  , Binding(..)
  , Occurrence(..)
  , NameToken(..)
  , NameTables(..)
  , collectSource
  , nameTokens
  , importModuleTokens
  , qualifierTokens
  , nameTokenAt
  , nameTokenInRange
  , occurrenceAt
  , symbolAt
  , occurrencesOf
  , validName
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM, forM_)
import Control.Monad.State.Strict
import Data.Char (isAlpha, isAlphaNum)
import Data.List (find, nub)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (normalise, takeBaseName)
import Text.Megaparsec (SourcePos(..), unPos)

import qualified Ast
import Lexer (LToken(..), Token(..))
import Module (
    DeclKind(..), ExportDecl(..), ExportItem(..), ImportDecl(..), ImportNames(..),
    ImportScope(..), ImportUnit(..), Imported(..), ImportOrigin(..),
    ModuleHeader(..), QualifiedAlias(..), namespaceOf
  )
import Parser (chunk, parseTokNamed, parseTokensNamed)
import Span (Span(..), isNoSpan)
import Utils (Pretty(..), splitQualified)

import Lsp.Position (Position, Range(..), containsPosition, rangeOfSpan)

-- | What a name resolves to.
--
--   A top-level name is identified by the file that declares it, the name it is
--   declared under and its namespace.  A local name needs the binder of the
--   scope it belongs to, not just its spelling: two functions may both bind a
--   parameter called @x@ and they are not the same variable.
data Symbol
  = TopLevel FilePath Text DeclKind
  | Local FilePath Int Text
  | Native Text Text
  | Constructor FilePath Text
  | Field FilePath Text Text
  | EffectOp FilePath Text Text
    -- | A type, effect or row variable bound by a signature.  It is not a
    --   value, so it lives in its own scope and is never looked up by a value
    --   use; the number is drawn from the same counter and its variant keeps
    --   the two apart.
  | TypeVariable FilePath Int Text
  deriving (Eq, Ord, Show)

-- | How a local name was bound, which is what a token needs to know: an
--   argument is a parameter, a block or pattern binder is a variable, and a
--   @val@ or @imm@ is a variable that cannot be assigned.
data Binding = BindingParameter | BindingVariable | BindingReadonly
  deriving (Eq, Ord, Show)

-- | One name token and what it means.
data Occurrence = Occurrence
  { occurrenceSpan       :: Span
  , occurrenceText       :: Text
  , occurrenceSymbol     :: Symbol
  , occurrenceDefinition :: Bool
    -- | The binding of a local name, shared by its binder and its uses.
  , occurrenceBinding    :: Maybe Binding
    -- | A shorthand record field @#{foo}@ names both the field and the
    --   variable in one token.
  , occurrenceShorthand  :: Bool
  } deriving (Eq, Ord, Show)

-- | What the occurrence walk needs to know beyond one file's syntax.
--
--   Constructors are declared by an enum and imported as values, so their
--   identity needs the enum's file.  A record is structural, so a field is
--   identified by the shape it belongs to; the walk cannot compute that from
--   the syntax alone, and the typed program supplies it.
data NameTables = NameTables
  { tableConstructors :: Map FilePath (Set Text)
  , tableFields       :: Map (Span, Text) Text
    -- | The exported names of every module, so an entry of a qualified export
    --   group can resolve to the declaration it re-exports.
  , tablePublished    :: Map FilePath (Map Text [DeclKind])
  } deriving (Eq, Show)

-- | A token the lexer called a name.  The span is the name itself, so the
--   backticks of an infix use are not part of what a rename replaces.
data NameToken = NameToken
  { nameTokenSpan :: Span
  , nameTokenText :: Text
  , nameTokenInfix :: Bool
  } deriving (Eq, Ord, Show)

-- | Every occurrence in one source file.
--
--   The parse here is the same parse the front end did.  It is deliberately
--   repeated rather than threaded through the compiler: the loader rewrites
--   qualified names, and a reference finder wants the spelling the reader
--   wrote.  A source that no longer parses cannot happen after a successful
--   front end; if it does, the file simply has no occurrences.
collectSource
  :: FilePath -> ModuleHeader -> [(Text, DeclKind)] -> NameTables -> Text
  -> [Occurrence]
collectSource file header decls names source =
  case parseTokensNamed file source of
    Left _ -> []
    Right toks -> case parseTokNamed file chunk toks of
      Left _ -> []
      Right c ->
        let collector = Collector
              { colFile = file
              , colHeader = header
              , colDecls = decls
              , colTokens = nameTokensOf file toks
              , colClaimed = Set.empty
              , colScopes = []
              , colVariables = Set.empty
              , colNext = 0
              , colLocalKinds = Map.empty
              , colConstructors =
                  Map.findWithDefault Set.empty (normalise file) (tableConstructors names)
              , colConstructorTables = tableConstructors names
              , colFields = tableFields names
              , colNameTables = names
              , colTypeScopes = []
              , colOccurrences = []
              }
        in reverse (colOccurrences (execState (collectChunk c) collector))

-- ---------------------------------------------------------------------------
-- Tokens

nameTokens :: FilePath -> Text -> [NameToken]
nameTokens file source =
  case parseTokensNamed file source of
    Left _ -> []
    Right ts -> nameTokensOf file ts

-- | The name tokens of a lexed file.  The parser and the token index share one
--   lex: a source is tokenised once, not twice.
nameTokensOf :: FilePath -> [LToken] -> [NameToken]
nameTokensOf file = concatMap add
  where
    add (LToken pos tok) = case tok of
      TInfixName n
        | Just (qualifier, local) <- splitQualified n ->
            qualifiedInfixTokens file pos qualifier local
      _ -> maybe [] pure (nameTokenFrom file pos tok)

nameTokenFrom :: FilePath -> SourcePos -> Token -> Maybe NameToken
nameTokenFrom file pos = \case
  TName n -> Just (NameToken (tokenSpan pos (T.length n) 0) n False)
  TInfixName n -> case splitQualified n of
    Just (qualifier, local) ->
      Just (NameToken (tokenSpanAt file pos (T.length local) (1 + T.length qualifier + 2)) local True)
    Nothing -> Just (NameToken (tokenSpan pos (T.length n) 1) n True)
  -- A backticked type, effect or row variable: the lexer keeps the backtick
  -- in the token, the name starts after it.
  TTVar n -> Just (NameToken (tokenSpan pos (T.length n) 1) n False)
  _ -> Nothing
  where
    tokenSpan = tokenSpanAt file

-- | The names an import introduces into the namespace table: a package scope
--   name and its alias, and every module name and module alias in the units.
--   The tokens are found in source order, so two modules of one name in one
--   import still get their own token.
importModuleTokens :: FilePath -> Text -> ModuleHeader -> [NameToken]
importModuleTokens file source header =
  case parseTokensNamed file source of
    Left _ -> []
    Right toks ->
      let names = nameTokensOf file toks
      in concatMap (importTokens names) (mhImports header)
  where
    importTokens names import' =
      let region = idSpan import'
          start = (spanStartLine region, spanStartColumn region)
          (cursor0, tokens0) = case idScope import' of
            Just (ImportPackage pkg) ->
              let (cursor, pkgTokens) = takeName names start region pkg
                  (cursor', aliasTokens) = case idScopeAlias import' of
                    Nothing -> (cursor, [])
                    Just alias -> takeAlias names cursor region alias
              in (cursor', pkgTokens <> aliasTokens)
            _ -> (start, [])
          (_, tokens1) = case idUnit import' of
            Nothing -> (cursor0, [])
            Just unit -> unitTokens names cursor0 region unit
      in tokens0 <> tokens1

    takeAlias names cursor region alias = takeName names cursor region alias

    takeName names cursor region name =
      case findAfter names cursor region name of
        Just token ->
          ((spanEndLine (nameTokenSpan token), spanEndColumn (nameTokenSpan token))
          , [token])
        Nothing -> (cursor, [])

    unitTokens names cursor region = \case
      ImportModule name alias _names ->
        let (cursor', nameTokens') = takeName names cursor region name
            (cursor'', aliasTokens) = case alias of
              Nothing -> (cursor', [])
              Just a -> takeAlias names cursor' region a
        in (cursor'', nameTokens' <> aliasTokens)
      ImportDir _ units -> foldl step (cursor, []) units
        where
          step (cursor', acc) unit =
            let (next, tokens) = unitTokens names cursor' region unit
            in (next, acc <> tokens)

    findAfter names cursor region name = listToMaybe
      [ token
      | token <- names
      , nameTokenText token == name
      , (spanStartLine (nameTokenSpan token), spanStartColumn (nameTokenSpan token))
          >= cursor
      , within region (nameTokenSpan token)
      ]

-- | The qualifier of a qualified name: a name token immediately followed by
--   @::@.  It has no declaration of its own, so it is a lexical token rather
--   than an occurrence.
qualifierTokens :: FilePath -> Text -> [NameToken]
qualifierTokens file source =
  case parseTokensNamed file source of
    Left _ -> []
    Right toks ->
      [ token
      | (LToken pos tok, LToken _ next) <- zip toks (drop 1 toks)
      , TColonColon <- [next]
      , Just token <- [nameTokenFrom file pos tok]
      ]
      <> concat
         [ filter (not . nameTokenInfix) (qualifiedInfixTokens file pos qualifier local)
         | LToken pos (TInfixName n) <- toks
         , Just (qualifier, local) <- [splitQualified n]
         ]

-- | The name token at a position, used by a quick fix that has a diagnostic
--   range but no resolved occurrence to work from.
nameTokenAt :: FilePath -> Text -> Position -> Maybe NameToken
nameTokenAt file source position =
  listToMaybe
    [ token
    | token <- nameTokens file source
    , containsPosition (rangeOfSpan source (nameTokenSpan token)) position
    ]

-- | The first name token of this spelling inside a range.
nameTokenInRange :: FilePath -> Text -> Text -> Range -> Maybe NameToken
nameTokenInRange file source text (Range start end) =
  listToMaybe
    [ token
    | token <- nameTokens file source
    , nameTokenText token == text
    , let range = rangeOfSpan source (nameTokenSpan token)
    , rangeStart range >= start
    , rangeEnd range <= end
    ]

-- ---------------------------------------------------------------------------
-- State

data Collector = Collector
  { colFile        :: FilePath
  , colHeader      :: ModuleHeader
  , colDecls       :: [(Text, DeclKind)]
  , colTokens      :: [NameToken]
  , colClaimed     :: Set (Int, Int)
  , colScopes      :: [Map Text Symbol]
  , colVariables   :: Set Text
  , colNext        :: Int
  , colLocalKinds  :: Map Int Binding
  , colConstructors :: Set Text
  , colConstructorTables :: Map FilePath (Set Text)
  , colFields      :: Map (Span, Text) Text
  , colNameTables  :: NameTables
  , colTypeScopes  :: [Map Text Symbol]
  , colOccurrences :: [Occurrence]
  }

type Collect = State Collector

withScope :: Collect a -> Collect a
withScope action = do
  saved <- gets colScopes
  modify' $ \c -> c {colScopes = Map.empty : saved}
  result <- action
  modify' $ \c -> c {colScopes = saved}
  pure result

withVariables :: Span -> [Text] -> Collect a -> Collect a
withVariables sp names action = do
  saved <- gets colVariables
  modify' $ \c -> c {colVariables = saved <> Set.fromList names}
  symbols <- forM names (bindTypeVariable sp)
  modify' $ \c -> c {colTypeScopes = Map.fromList (zip names symbols) : colTypeScopes c}
  result <- action
  modify' $ \c -> c
    { colVariables = saved
    , colTypeScopes = drop 1 (colTypeScopes c)
    }
  pure result

variableNames :: Ast.TypeParams -> Ast.EffParams -> [Text]
variableNames (Ast.TypeParams ts) (Ast.EffParams es rs) = ts <> es <> rs

bindingOf :: Maybe Ast.ConstantQualifier -> Binding
bindingOf = \case
  Just Ast.Var -> BindingVariable
  Just Ast.Val -> BindingReadonly
  Just Ast.Imm -> BindingReadonly
  Nothing -> BindingReadonly

emit :: Span -> Text -> Symbol -> Bool -> Collect ()
emit = emitWith False

emitShorthand :: Span -> Text -> Symbol -> Bool -> Collect ()
emitShorthand = emitWith True

emitWith :: Bool -> Span -> Text -> Symbol -> Bool -> Collect ()
emitWith shorthand sp text symbol definition = do
  binding <- case symbol of
    Local _ number _ -> gets (Map.lookup number . colLocalKinds)
    _ -> pure Nothing
  modify' $ \c -> c
    { colOccurrences = Occurrence sp text symbol definition binding shorthand : colOccurrences c }

-- | The first unclaimed name token of this spelling inside a region.
takeToken :: Span -> Text -> Maybe Bool -> Collect (Maybe NameToken)
takeToken region text infix' = do
  c <- get
  case find (matches c) (colTokens c) of
    Nothing -> pure Nothing
    Just token -> do
      let key = (spanStartLine (nameTokenSpan token), spanStartColumn (nameTokenSpan token))
      modify' $ \c' -> c' {colClaimed = Set.insert key (colClaimed c')}
      pure (Just token)
  where
    matches c token =
      nameTokenText token == text
        && maybe True (== nameTokenInfix token) infix'
        && within region (nameTokenSpan token)
        && let key = (spanStartLine (nameTokenSpan token), spanStartColumn (nameTokenSpan token))
           in key `Set.notMember` colClaimed c

-- | A qualified infix name @`p::M::op`@: one token per qualifier segment and
--   one for the operator itself, each with its own span.
qualifiedInfixTokens :: FilePath -> SourcePos -> Text -> Text -> [NameToken]
qualifiedInfixTokens file pos qualifier local =
  segmentTokens 1 (T.splitOn "::" qualifier)
    <> [ NameToken (tokenSpanAt file pos (T.length local) localPad) local True ]
  where
    localPad = 1 + T.length qualifier + 2
    segmentTokens _ [] = []
    segmentTokens pad (segment : rest) =
      NameToken (tokenSpanAt file pos (T.length segment) pad) segment False
        : segmentTokens (pad + T.length segment + 2) rest

tokenSpanAt :: FilePath -> SourcePos -> Int -> Int -> Span
tokenSpanAt file (SourcePos _ line column) width padding = Span
  { spanFile = T.pack file
  , spanStartLine = unPos line
  , spanStartColumn = unPos column + padding
  , spanEndLine = unPos line
  , spanEndColumn = unPos column + padding + width
  }

within :: Span -> Span -> Bool
within outer inner =
  not (isNoSpan inner)
    && (spanStartLine inner, spanStartColumn inner)
         >= (spanStartLine outer, spanStartColumn outer)
    && (spanEndLine inner, spanEndColumn inner)
         <= (spanEndLine outer, spanEndColumn outer)

-- | The next unclaimed token of this spelling at or after the start of a span.
--   Used for the @as@ binder of a pattern, whose span is the pattern it
--   aliases rather than the alias itself.
takeTokenAfter :: Span -> Text -> Collect (Maybe NameToken)
takeTokenAfter region text = do
  c <- get
  case find (matches c) (colTokens c) of
    Nothing -> pure Nothing
    Just token -> do
      let key = (spanStartLine (nameTokenSpan token), spanStartColumn (nameTokenSpan token))
      modify' $ \c' -> c' {colClaimed = Set.insert key (colClaimed c')}
      pure (Just token)
  where
    matches c token =
      nameTokenText token == text
        && (spanStartLine (nameTokenSpan token), spanStartColumn (nameTokenSpan token))
             >= (spanStartLine region, spanStartColumn region)
        && let key = (spanStartLine (nameTokenSpan token), spanStartColumn (nameTokenSpan token))
           in key `Set.notMember` colClaimed c

-- ---------------------------------------------------------------------------
-- Resolution

bindLocal :: Binding -> Text -> Span -> Collect Symbol
bindLocal binding name region = do
  number <- gets colNext
  modify' $ \c -> c
    { colNext = number + 1
    , colLocalKinds = Map.insert number binding (colLocalKinds c)
    }
  file <- gets colFile
  let symbol = Local file number name
  token <- takeToken region name Nothing
  forM_ token $ \t -> emit (nameTokenSpan t) name symbol True
  modify' $ \c -> c {colScopes = case colScopes c of
    scope : rest -> Map.insert name symbol scope : rest
    [] -> [Map.singleton name symbol]
    }
  pure symbol

bindAfter :: Binding -> Text -> Span -> Collect Symbol
bindAfter binding name region = do
  number <- gets colNext
  modify' $ \c -> c
    { colNext = number + 1
    , colLocalKinds = Map.insert number binding (colLocalKinds c)
    }
  file <- gets colFile
  let symbol = Local file number name
  token <- takeTokenAfter region name
  forM_ token $ \t -> emit (nameTokenSpan t) name symbol True
  modify' $ \c -> c {colScopes = case colScopes c of
    scope : rest -> Map.insert name symbol scope : rest
    [] -> [Map.singleton name symbol]
    }
  pure symbol

-- | A type, effect or row variable: a scoped name of its own, bound where a
--   signature lists it.  The token carries the declaration, and a type use
--   resolves to the same symbol.
bindTypeVariable :: Span -> Text -> Collect Symbol
bindTypeVariable region name = do
  number <- gets colNext
  modify' $ \c -> c {colNext = number + 1}
  file <- gets colFile
  let symbol = TypeVariable file number name
  token <- takeToken region name Nothing
  forM_ token $ \t -> emit (nameTokenSpan t) name symbol True
  pure symbol

declareTop :: Text -> DeclKind -> Span -> Collect ()
declareTop name kind region = do
  file <- gets colFile
  token <- takeToken region name Nothing
  forM_ token $ \t ->
    emit (nameTokenSpan t) name (TopLevel file name kind) True

-- | A constructor is a value, but not a top-level function: it belongs to the
--   enum that declares it.  The case has no span of its own, so its name token
--   is the first unclaimed token of that spelling inside the enum.
declareConstructor :: Text -> Span -> Collect ()
declareConstructor name region = do
  file <- gets colFile
  token <- takeToken region name Nothing
  forM_ token $ \t ->
    emit (nameTokenSpan t) name (Constructor file name) True

-- | An effect operation name belongs to the effect that declares it.
declareEffectOp :: Text -> Text -> Span -> Collect ()
declareEffectOp effectName opName region = do
  file <- gets colFile
  token <- takeToken region opName Nothing
  forM_ token $ \t ->
    emit (nameTokenSpan t) opName (EffectOp file effectName opName) True

-- | Emit a record field, with the shape that tells two records apart.
emitField :: Span -> Text -> Text -> Bool -> Collect ()
emitField region shape name definition = do
  file <- gets colFile
  token <- takeToken region name Nothing
  forM_ token $ \t ->
    emit (nameTokenSpan t) name (Field file shape name) definition

-- | Emit a field whose shape the typed program supplies for this projection or
--   literal.  The key is the expression the field is read from; the walk and
--   the typed program agree on its span.
emitTypedField :: Span -> Span -> Text -> Bool -> Collect ()
emitTypedField region base name definition = do
  shape <- gets (Map.lookup (base, name) . colFields)
  forM_ shape $ \found -> emitField region found name definition

lookupLocal :: Text -> Collector -> Maybe Symbol
lookupLocal name c = listToMaybe
  [ symbol
  | scope <- colScopes c
  , Just symbol <- [Map.lookup name scope]
  ]

-- | A type, effect or row variable in scope.  Its scopes are separate from
--   value scopes: a value of the same spelling never shadows it in a type.
lookupTypeVariable :: Text -> Collector -> Maybe Symbol
lookupTypeVariable name c = listToMaybe
  [ symbol
  | scope <- colTypeScopes c
  , Just symbol <- [Map.lookup name scope]
  ]

kindMatches :: UseKind -> DeclKind -> Bool
kindMatches use kind = case use of
  UseValue -> namespaceOf kind == "value"
  UseCtor -> namespaceOf kind == "value"
  UseType -> kind == KindType || kind == KindEnum
  UseEffect -> kind == KindEffect
  UseRow -> kind == KindRow
  UseOp -> kind == KindEffect

resolveQualified :: UseKind -> Text -> Collector -> Maybe Symbol
resolveQualified use spelling c = do
  aliases <- Map.lookup spelling (mhQualified (colHeader c))
  alias <- find (kindMatches use . qaKind) aliases
  pure $ case qaOrigin alias of
    FromNative moduleName -> Native moduleName (qaName alias)
    FromModule path -> case qaEnum alias of
      Just _ -> Constructor path (qaName alias)
      Nothing -> TopLevel path (qaName alias) (qaKind alias)

resolveUnqualified :: UseKind -> Text -> Collector -> Maybe Symbol
resolveUnqualified use name c
  | use == UseValue || use == UseCtor =
      case if use == UseValue then lookupLocal name c else Nothing of
        Just symbol -> Just symbol
        Nothing -> fromDecl <|> fromImport
  | Set.member name (colVariables c) = lookupTypeVariable name c
  | otherwise = fromDecl <|> fromImport
  where
    fromDecl = do
      (_, kind) <- find (\(n, k) -> n == name && kindMatches use k) (colDecls c)
      pure $ if kind == KindFunct && name `Set.member` colConstructors c
        then Constructor (colFile c) name
        else TopLevel (colFile c) name kind
    fromImport = do
      imported <- find (kindMatches use . imKind)
        (Map.findWithDefault [] name (mhResolved (colHeader c)))
      pure $ case imOrigin imported of
        FromNative moduleName -> Native moduleName (imName imported)
        FromModule path
          | imKind imported == KindFunct
          , imName imported
              `Set.member` Map.findWithDefault Set.empty (normalise path)
                             (colConstructorTables c)
              -> Constructor path (imName imported)
          | otherwise -> TopLevel path (imName imported) (imKind imported)

-- | A name use: emit it when it resolves to something a reference finder can
--   name.  An unresolved name is left out rather than given a made-up symbol.
collectNameUse :: Span -> UseKind -> Text -> Collect ()
collectNameUse region use = collectNameUse' region use Nothing

collectInfixUse :: Span -> Text -> Collect ()
collectInfixUse region = collectNameUse' region UseValue (Just True)

collectNameUse' :: Span -> UseKind -> Maybe Bool -> Text -> Collect ()
collectNameUse' region use infix' spelling = do
  c <- get
  let (qualifier, name) = case splitQualified spelling of
        Just pair -> (Just (fst pair), snd pair)
        Nothing -> (Nothing, spelling)
      symbol = case qualifier of
        Just _ -> resolveQualified use spelling c
        Nothing -> resolveUnqualified use name c
  token <- takeToken region name infix'
  forM_ symbol $ \s ->
    forM_ token $ \t -> emit (nameTokenSpan t) name s False

-- ---------------------------------------------------------------------------
-- Use kinds

-- | The namespace a position puts a name in.  It mirrors
--   'Qualified.UseKind', but this module does not need the syntax walker that
--   defines it: it has the namespace at the point where it resolves the name.
data UseKind = UseValue | UseCtor | UseType | UseEffect | UseRow | UseOp
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- The syntax walk

-- | Walk the parsed file.  The header the loader resolved is the one that
--   knows what each import names; the parsed header only has the spellings.
collectChunk :: Ast.Chunk -> Collect ()
collectChunk (Ast.Module _ decls) = do
  header <- gets colHeader
  collectImports header
  collectExports header
  mapM_ collectDecl decls

-- | The entries of the module's export list.  A normal entry names a local or
--   unqualified import; a qualified group names declarations of an imported
--   module, and the loader records the resolved source in the item.
collectExports :: ModuleHeader -> Collect ()
collectExports header =
  forM_ (maybe [] id (mhExports header)) $ \case
    ExportName _ -> pure ()
    ExportModuleItem _ _ _ entries origin -> case origin of
      Nothing -> pure ()
      Just (FromNative m) ->
        forM_ entries $ \ed -> do
          token <- takeToken (edSpan ed) (edName ed) Nothing
          forM_ token $ \t -> emit (nameTokenSpan t) (edName ed) (Native m (edName ed)) False
      Just (FromModule p) ->
        forM_ entries $ \ed -> do
          c <- get
          let kinds =
                filter (kindMatchesExport ed)
                  (Map.findWithDefault [] (edName ed)
                    (Map.findWithDefault Map.empty (normalise p) (tablePublished (colNameTables c))))
          case nub [ localSymbol c p (edName ed) k | k <- kinds ] of
            [symbol] -> do
              token <- takeToken (edSpan ed) (edName ed) Nothing
              forM_ token $ \t -> emit (nameTokenSpan t) (edName ed) symbol False
            _ -> pure ()
  where
    kindMatchesExport ed kind = case edKind ed of
      Nothing -> True
      Just k -> namespaceOf k == namespaceOf kind
    localSymbol c file name kind
      | kind == KindFunct
      , name `Set.member` Map.findWithDefault Set.empty (normalise file) (colConstructorTables c)
      = Constructor file name
      | otherwise = TopLevel file name kind

-- | The names an import list writes.  A declaration renamed in its own module
--   must be renamed in the import list that names it, or the import stops
--   resolving; an @as@ alias is the local spelling and is not the name being
--   renamed, so the token before @as@ is the one collected.
--
--   An import that brings several declarations under one spelling is left
--   alone: one token cannot be two occurrences, and changing it for one of
--   them would break the other.
collectImports :: ModuleHeader -> Collect ()
collectImports header = do
  c <- get
  forM_ (mhImports header) $ \decl ->
    forM_ (importModuleEntries decl) $ \(moduleName, entries) ->
      forM_ entries $ \entry -> do
        let local = fromMaybe (edName entry) (edAlias entry)
            kindMatches kind = maybe True (== kind) (edKind entry)
            direct = case edKind entry of
              Nothing -> Map.findWithDefault [] local (mhResolved header)
              Just kind -> filter ((== kind) . imKind)
                (Map.findWithDefault [] local (mhResolved header))
            -- An import whose local spelling a declaration shadows lives in
            -- the resolved table under an internal name, not under the
            -- spelling the import list writes.  Recover it by matching the
            -- hidden entry's origin and exported name with the import unit.
            hidden =
              [ imported
              | (key, imports) <- Map.toList (mhResolved header)
              , "$" `T.isPrefixOf` key
              , imported <- imports
              , key == hiddenKey imported
              , imName imported == edName entry
              , kindMatches (imKind imported)
              , moduleMatches moduleName imported
              ]
            candidates = if null direct then hidden else direct
            symbols = nub
              [ case imOrigin imported of
                  FromModule path
                    | imKind imported == KindFunct
                    , imName imported
                        `Set.member` Map.findWithDefault Set.empty (normalise path)
                                       (colConstructorTables c)
                        -> Constructor path (imName imported)
                    | otherwise -> TopLevel path (imName imported) (imKind imported)
                  FromNative nativeModule -> Native nativeModule (imName imported)
              | imported <- candidates
              ]
        case symbols of
          [symbol] -> do
            token <- takeToken (edSpan entry) (edName entry) Nothing
            forM_ token $ \t ->
              emit (nameTokenSpan t) (edName entry) symbol False
          _ -> pure ()
  where
    hiddenKey imported = case imOrigin imported of
      FromModule path -> T.concat ["$", T.pack path, "::", imName imported]
      FromNative nativeModule ->
        T.concat ["$@", nativeModule, "::", imName imported]

    moduleMatches moduleName imported = case imOrigin imported of
      FromNative nativeModule -> nativeModule == moduleName
      FromModule path -> T.pack (takeBaseName path) == moduleName

-- | The explicit entries of one import declaration, grouped under the module
--   spelling each entry belongs to.  The spelling is the unit's module name,
--   not a directory prefix, because the hidden spelling a shadowed import
--   gets names the module file itself.
importModuleEntries :: ImportDecl -> [(Text, [ExportDecl])]
importModuleEntries decl = case idUnit decl of
  Nothing -> []
  Just unit -> go unit
  where
    go = \case
      ImportModule moduleName _ (Just (ImportSelect entries)) ->
        [(moduleName, entries)]
      ImportModule _ _ _ -> []
      ImportDir _ units -> concatMap go units

collectDecl :: Ast.TopLevelStat -> Collect ()
collectDecl = \case
  Ast.TypeDef sp name tps typ _ -> do
    declareTop name KindType sp
    withVariables sp (typeParams tps) (collectTyp sp typ)
  Ast.EffectDef sp name tps ops _ -> do
    declareTop name KindEffect sp
    withVariables sp (typeParams tps) $
      forM_ ops $ \(Ast.EffectOp _ opName funct _) -> do
        declareEffectOp name opName sp
        collectFunct sp funct
  Ast.ForeignEffectDef sp _ name ops _ -> do
    declareTop name KindEffect sp
    forM_ ops $ \(Ast.ForeignOperation _ _ opName funct _) -> do
      declareEffectOp name opName sp
      collectFunct sp funct
  Ast.ForeignTypeDef sp _ name _close _ ->
    declareTop name KindType sp
  Ast.OpaqueTypeDef sp name tps typ _ -> do
    declareTop name KindType sp
    withVariables sp (typeParams tps) (collectTyp sp typ)
  Ast.RowDef sp name tps row _ -> do
    declareTop name KindRow sp
    withVariables sp (typeParams tps) (collectRow sp row)
  Ast.EnumDef sp name tps cases _ -> do
    declareTop name KindEnum sp
    withVariables sp (typeParams tps) $
      forM_ cases $ \(Ast.EnumCase _ constructor fields _) -> do
        declareConstructor constructor sp
        forM_ fields $ \(_, _, typ) -> collectTyp sp typ
  Ast.ConstDef sp name typ expr _ -> do
    declareTop name KindVal sp
    collectTyp sp typ
    collectExp expr
  Ast.FunctDef sp name tps eps args row ret body _ -> do
    declareTop name KindFunct sp
    withVariables sp (variableNames tps eps) $ do
      forM_ args $ \case
        Ast.NamedFunctArg _ argType -> collectTyp sp argType
        Ast.NilArg -> pure ()
      collectTyp sp ret
      forM_ row (collectRow sp)
      withScope $ do
        forM_ args $ \case
          Ast.NamedFunctArg argName _ -> () <$ bindLocal BindingParameter argName sp
          Ast.NilArg -> pure ()
        collectBlock body

typeParams :: Ast.TypeParams -> [Text]
typeParams (Ast.TypeParams names) = names

collectFunct :: Span -> Ast.Funct -> Collect ()
collectFunct sp (Ast.Funct input output row) = do
  collectTyp sp input
  collectTyp sp output
  collectRow sp row

collectBlock :: Ast.Block -> Collect ()
collectBlock (Ast.Block stats result) = withScope $ do
  mapM_ collectStat stats
  collectExp result

collectStat :: Ast.BlockStat -> Collect ()
collectStat (Ast.BlockStat sp node) = case node of
  Ast.BExpNode e -> collectExp e
  Ast.BBindDefNode (Ast.BindDef isRec qualifier (Ast.LambdaParam name typ) rhs _) -> do
    forM_ typ (collectTyp sp)
    if isRec
      then do
        () <$ bindLocal (bindingOf qualifier) name sp
        collectExp rhs
      else do
        collectExp rhs
        () <$ bindLocal (bindingOf qualifier) name sp
  Ast.BAssignNode (Ast.Assign name path rhs) -> do
    collectNameUse' sp UseValue Nothing name
    forM_ path $ \field -> emitField sp "" field False
    collectExp rhs

collectExp :: Ast.Exp -> Collect ()
collectExp (Ast.Exp sp node) = case node of
  Ast.NName name -> collectNameUse sp UseValue name
  Ast.NApply f x -> collectExp f >> collectExp x
  Ast.NDollar f x -> collectExp f >> collectExp x
  Ast.NLiteral literal -> collectLiteral sp literal
  Ast.NPair left right -> collectExp left >> collectExp right
  Ast.NLet pattern' value body ->
    case pattern' of
      Ast.LPRec _ ->
        withScope $ do
          collectLetPattern sp pattern'
          collectExp value
          collectExp body
      _ -> collectExp value >> withScope (collectLetPattern sp pattern' >> collectExp body)
  Ast.NUsing name value body -> do
    collectExp value
    withScope $ do
      () <$ bindLocal BindingReadonly name sp
      collectExp body
  Ast.NBacktick op left right -> do
    collectInfixUse sp op
    collectExp left
    collectExp right
  Ast.NPropAccess e field -> do
    collectExp e
    emitTypedField
      (sp {spanStartLine = spanEndLine (Ast.expSpan e)
          ,spanStartColumn = spanEndColumn (Ast.expSpan e)})
      (Ast.expSpan e) field False
  Ast.NIfThenElse condition yes no ->
    collectExp condition >> collectExp yes >> collectExp no
  Ast.NUnder under -> collectUnder sp under
  Ast.NResume e -> collectExp e
  Ast.NParen block -> collectBlock block
  Ast.NWith e typeApps effApps -> do
    collectExp e
    collectTypeApps sp typeApps
    collectEffApps sp effApps
  Ast.NAnnot e typ -> collectExp e >> collectTyp sp typ
  Ast.NMatch subject clauses -> do
    collectExp subject
    forM_ clauses $ \(Ast.MatchClause patterns guard body) ->
      withScope $ do
        mapM_ collectPattern patterns
        forM_ guard collectExp
        collectBlock body

collectLiteral :: Span -> Ast.Literal -> Collect ()
collectLiteral sp = \case
  Ast.LAtom _ -> pure ()
  Ast.LArray ar -> case ar of
    Ast.ArrayLiteral entries ->
      forM_ entries $ \case
        Ast.AEExp e -> collectExp e
        Ast.AESpread e -> collectExp e
    Ast.ArrayRange start step bound -> do
      collectExp start
      collectExp step
      collectExp bound
    Ast.ArrayComprehension element gens -> collectGens gens
      where
        collectGens [] = collectExp element
        collectGens (Ast.ArrayGenerator pat source guard : rest) = do
          collectExp source
          withScope $ do
            collectLetPattern sp pat
            forM_ guard collectExp
            collectGens rest
  Ast.LLambda lambda -> collectLambda sp lambda
  Ast.LRecord (Ast.RecordLiteral base binds) -> do
    forM_ base collectExp
    forM_ binds $ \(Ast.BindDef _ _ (Ast.LambdaParam name typ) e shorthand) -> do
      forM_ typ (collectTyp sp)
      let rhs = Ast.expSpan e
      if shorthand
        then do
          shape <- gets (Map.lookup (rhs, name) . colFields)
          file <- gets colFile
          forM_ shape $ \found ->
            emitShorthand rhs name (Field file found name) True
          collectShorthandName rhs name
        else do
          emitTypedField
            (sp {spanEndLine = spanStartLine rhs, spanEndColumn = spanStartColumn rhs})
            rhs name True
          collectExp e

-- | The variable half of a shorthand record field @#{foo}@.  The token is
--   shared with the field occurrence, so it is claimed here and not twice.
collectShorthandName :: Span -> Text -> Collect ()
collectShorthandName region name = do
  c <- get
  let symbol = resolveUnqualified UseValue name c
  token <- takeToken region name Nothing
  forM_ symbol $ \s ->
    forM_ token $ \t -> emitShorthand (nameTokenSpan t) name s False

collectLambda :: Span -> Ast.LambdaLiteral -> Collect ()
collectLambda sp (Ast.LambdaLiteral mtps meps mhead body) =
  withVariables sp (maybe [] typeParams mtps <> maybe [] effParams meps) $
    case mhead of
      Nothing -> collectBlock body
      Just (Ast.LambdaHead params ret) -> do
        forM_ params $ \(Ast.LambdaParam _ typ) -> forM_ typ (collectTyp sp)
        forM_ ret (collectTyp sp)
        withScope $ do
          forM_ params $ \(Ast.LambdaParam name _) -> () <$ bindLocal BindingParameter name sp
          collectBlock body

effParams :: Ast.EffParams -> [Text]
effParams (Ast.EffParams effects rows) = effects <> rows

collectLetPattern :: Span -> Ast.LetPattern -> Collect ()
collectLetPattern sp = \case
  Ast.LPParam (Ast.LambdaParam name typ) -> do
    forM_ typ (collectTyp sp)
    () <$ bindLocal BindingVariable name sp
  Ast.LPRec (Ast.LambdaParam name typ) -> do
    forM_ typ (collectTyp sp)
    () <$ bindLocal BindingVariable name sp
  Ast.LPATom atom -> collectAtomLetPattern sp atom

collectAtomLetPattern :: Span -> Ast.AtomLetPattern -> Collect ()
collectAtomLetPattern sp = \case
  Ast.ALPNil -> pure ()
  Ast.ALPUnderscore -> pure ()
  Ast.ALPPair left right ->
    collectLetPattern sp left >> collectLetPattern sp right
  Ast.ALPParen pattern' -> collectLetPattern sp pattern'
  Ast.ALPRecord props ->
    forM_ props $ \(Ast.AtomLetPatternRecordProp _ (Ast.LambdaParam name typ) nested) -> do
      forM_ typ (collectTyp sp)
      () <$ bindLocal BindingVariable name sp
      forM_ nested (collectAtomLetPattern sp)

collectPattern :: Ast.Pattern -> Collect ()
collectPattern pattern' = case Ast.patNode pattern' of
  Ast.PInt _ -> pure ()
  Ast.PFloat _ -> pure ()
  Ast.PString _ -> pure ()
  Ast.PNil -> pure ()
  Ast.PBoolean _ -> pure ()
  Ast.PName name -> () <$ bindLocal BindingVariable name sp
  Ast.PVal e _ -> collectExp e
  Ast.PArray patterns tailPattern -> do
    mapM_ collectPattern patterns
    forM_ tailPattern collectPattern
  Ast.PTuple patterns -> mapM_ collectPattern patterns
  Ast.PCon name patterns -> do
    collectNameUse' sp UseCtor Nothing name
    mapM_ collectPattern patterns
  Ast.PAs inner name -> do
    collectPattern inner
    () <$ bindAfter BindingVariable name (Ast.patSpan inner)
  Ast.PCast inner typ -> do
    collectPattern inner
    collectTyp sp typ
  Ast.PWildcard -> pure ()
  Ast.PParen inner -> collectPattern inner
  Ast.PRecord fs _ -> forM_ fs $ \(Ast.PatternField fsp name mp) ->
    case mp of
      Nothing -> () <$ bindLocal BindingVariable name fsp
      Just inner -> do
        emitField fsp "" name False
        collectPattern inner
  Ast.PStarts left right -> collectPattern left >> collectPattern right
  Ast.PEnds left right -> collectPattern left >> collectPattern right
  where
    sp = Ast.patSpan pattern'

collectUnder :: Span -> Ast.Under -> Collect ()
collectUnder sp (Ast.Under effect block clauses thenName thenBlock) = do
  collectEffCons sp (Ast.EffCons effect)
  collectBlock block
  forM_ clauses $ \(Ast.HandlerClause _ args body) ->
    withScope $ do
      forM_ args $ \name -> () <$ bindLocal BindingParameter name sp
      collectBlock body
  withScope $ do
    () <$ bindLocal BindingParameter thenName sp
    collectBlock thenBlock

-- ---------------------------------------------------------------------------
-- Types

collectTyp :: Span -> Ast.Typ -> Collect ()
collectTyp sp = \case
  Ast.TFlat name -> collectNameUse' sp UseType Nothing name
  Ast.TCScalar _ -> pure ()
  Ast.TNil -> pure ()
  Ast.TArray typ -> collectTyp sp typ
  Ast.TParen typ -> collectTyp sp typ
  Ast.TPair left right -> collectTyp sp left >> collectTyp sp right
  Ast.TFunct funct -> collectFunct sp funct
  Ast.TRecord (Ast.RecordTyp props) -> do
    let shape = pretty (Ast.RecordTyp props)
    forM_ props $ \(Ast.RecordTypProp _ _ name typ _) -> do
      emitField sp shape name True
      collectTyp sp typ
  Ast.TPending typ row -> collectTyp sp typ >> collectRow sp row
  Ast.TForall tps eps typ ->
    withVariables sp (typeParams tps <> effParams eps) (collectTyp sp typ)
  Ast.TVar name -> collectNameUse' sp UseType Nothing name
  Ast.TGenericAlias name apps -> do
    collectNameUse' sp UseType Nothing name
    collectTypeApps sp apps

collectTypeApps :: Span -> Ast.TypeApps -> Collect ()
collectTypeApps sp (Ast.TypeApps args) = mapM_ (collectTypeArg sp) args

collectTypeArg :: Span -> Ast.TypeArg -> Collect ()
collectTypeArg sp = \case
  Ast.TAFlat name -> collectNameUse' sp UseType Nothing name
  Ast.TACScalar _ -> pure ()
  Ast.TANil -> pure ()
  Ast.TAArray arg -> collectTypeArg sp arg
  Ast.TAParen arg -> collectTypeArg sp arg
  Ast.TAPair left right -> collectTypeArg sp left >> collectTypeArg sp right
  Ast.TAFunct input output -> collectTypeArg sp input >> collectTypeArg sp output
  Ast.TARecord (Ast.RecordTypeArg props) -> do
    let shape = pretty (Ast.RecordTypeArg props)
    forM_ props $ \(Ast.RecordTypeArgProp _ name arg) -> do
      emitField sp shape name True
      collectTypeArg sp arg
  Ast.TAMeta name -> collectNameUse' sp UseType Nothing name
  Ast.TAGenericAlias name apps -> do
    collectNameUse' sp UseType Nothing name
    collectTypeApps sp apps

collectRow :: Span -> Ast.EffRow -> Collect ()
collectRow sp = \case
  Ast.ERVar name -> collectNameUse' sp UseRow Nothing name
  Ast.ERAlias name apps -> do
    collectNameUse' sp UseRow Nothing name
    forM_ apps (collectTypeApps sp)
  Ast.ERSugar entries _ ->
    forM_ entries $ \case
      Ast.EREEffCons effCons -> collectEffCons sp effCons
      Ast.EREEffRow row -> collectRow sp row

collectEffCons :: Span -> Ast.EffCons -> Collect ()
collectEffCons sp = \case
  Ast.EffCons (Ast.ECons name apps) -> do
    collectNameUse' sp UseEffect Nothing name
    forM_ apps (collectTypeApps sp)
  Ast.EVar name -> collectNameUse' sp UseEffect Nothing name

collectEffApps :: Span -> Ast.EffApps -> Collect ()
collectEffApps sp (Ast.EffApps args rows) = do
  forM_ args $ \case
    Ast.EACons effCons -> collectEffCons sp effCons
    Ast.EARow row -> collectRow sp row
  mapM_ (collectRow sp) rows

-- ---------------------------------------------------------------------------
-- Queries

-- | The occurrence whose token contains this position, if any.
occurrenceAt :: Text -> [Occurrence] -> Position -> Maybe Occurrence
occurrenceAt source occurrences position = listToMaybe
  [ occurrence
  | occurrence <- occurrences
  , containsPosition (rangeOfSpan source (occurrenceSpan occurrence)) position
  ]

symbolAt :: Text -> [Occurrence] -> Position -> Maybe Symbol
symbolAt source occurrences = fmap occurrenceSymbol . occurrenceAt source occurrences

occurrencesOf :: Symbol -> [Occurrence] -> [Occurrence]
occurrencesOf symbol = filter ((== symbol) . occurrenceSymbol)

-- | Is this a name the lexer can read as one identifier?
--
--   The surface is frozen, so the reserved words are a fixed list.  A rename
--   to a keyword would produce a file that no longer parses, and the protocol
--   has an error for exactly that.
validName :: Text -> Bool
validName name
  | T.null name = False
  | name `elem` reserved = False
  | otherwise = case T.unpack name of
      first : rest
        | isAlpha first -> all wordChar rest
        | operatorChar first -> all operatorChar rest
      _ -> False
  where
    wordChar c = isAlphaNum c || c == '_'
    operatorChar c = c `elem` ("+/%|&^~<=>.*!?-" :: String)

reserved :: [Text]
reserved =
  [ "as", "demands", "effect", "else", "end", "ensures", "enum", "false"
  , "forall", "foreign", "funct", "handle", "if", "import", "imm", "in", "let"
  , "match", "module", "opaque", "pattern", "rec", "resume", "row", "then", "to"
  , "true", "type", "under", "unwinds", "using", "val", "var", "with"
  ]
