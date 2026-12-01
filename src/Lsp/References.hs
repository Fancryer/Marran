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
  , Occurrence(..)
  , NameToken(..)
  , collectSource
  , nameTokenAt
  , nameTokenInRange
  , occurrenceAt
  , symbolAt
  , occurrencesOf
  , validName
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM_)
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
import Text.Megaparsec (SourcePos(..), unPos)

import qualified Ast
import Lexer (LToken(..), Token(..))
import Module (
    DeclKind(..), ExportDecl(..), ImportDecl(..), ImportUnit(..), Imported(..),
    ImportOrigin(..), ModuleHeader(..), QualifiedAlias(..), namespaceOf
  )
import Parser (chunk, parseTokNamed, parseTokensNamed)
import Span (Span(..), isNoSpan)
import Utils (splitQualified)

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
  deriving (Eq, Ord, Show)

-- | One name token and what it means.
data Occurrence = Occurrence
  { occurrenceSpan       :: Span
  , occurrenceText       :: Text
  , occurrenceSymbol     :: Symbol
  , occurrenceDefinition :: Bool
  } deriving (Eq, Ord, Show)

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
  :: FilePath -> ModuleHeader -> [(Text, DeclKind)] -> Text -> [Occurrence]
collectSource file header decls source =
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
nameTokensOf file = foldr add []
  where
    add (LToken pos tok) acc = case tokenName pos tok of
      Just t -> t : acc
      Nothing -> acc

    tokenName pos = \case
      TName n -> Just (NameToken (tokenSpan pos (T.length n) 0) n False)
      TInfixName n -> Just (NameToken (tokenSpan pos (T.length n) 1) n True)
      _ -> Nothing

    tokenSpan (SourcePos _ line column) width padding = Span
      { spanFile = T.pack file
      , spanStartLine = line'
      , spanStartColumn = column' + padding
      , spanEndLine = line'
      , spanEndColumn = column' + padding + width
      }
      where
        line' = unPos line
        column' = unPos column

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

withVariables :: [Text] -> Collect a -> Collect a
withVariables names action = do
  saved <- gets colVariables
  modify' $ \c -> c {colVariables = saved <> Set.fromList names}
  result <- action
  modify' $ \c -> c {colVariables = saved}
  pure result

variableNames :: Ast.TypeParams -> Ast.EffParams -> [Text]
variableNames (Ast.TypeParams ts) (Ast.EffParams es rs) = ts <> es <> rs

emit :: Span -> Text -> Symbol -> Bool -> Collect ()
emit sp text symbol definition =
  modify' $ \c -> c
    { colOccurrences = Occurrence sp text symbol definition : colOccurrences c }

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

bindLocal :: Text -> Span -> Collect Symbol
bindLocal name region = do
  number <- gets colNext
  modify' $ \c -> c {colNext = number + 1}
  file <- gets colFile
  let symbol = Local file number name
  token <- takeToken region name Nothing
  forM_ token $ \t -> emit (nameTokenSpan t) name symbol True
  modify' $ \c -> c {colScopes = case colScopes c of
    scope : rest -> Map.insert name symbol scope : rest
    [] -> [Map.singleton name symbol]
    }
  pure symbol

bindAfter :: Text -> Span -> Collect Symbol
bindAfter name region = do
  number <- gets colNext
  modify' $ \c -> c {colNext = number + 1}
  file <- gets colFile
  let symbol = Local file number name
  token <- takeTokenAfter region name
  forM_ token $ \t -> emit (nameTokenSpan t) name symbol True
  modify' $ \c -> c {colScopes = case colScopes c of
    scope : rest -> Map.insert name symbol scope : rest
    [] -> [Map.singleton name symbol]
    }
  pure symbol

declareTop :: Text -> DeclKind -> Span -> Collect ()
declareTop name kind region = do
  file <- gets colFile
  token <- takeToken region name Nothing
  forM_ token $ \t ->
    emit (nameTokenSpan t) name (TopLevel file name kind) True

lookupLocal :: Text -> Collector -> Maybe Symbol
lookupLocal name c = listToMaybe
  [ symbol
  | scope <- colScopes c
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
    FromModule path -> TopLevel path (qaName alias) (qaKind alias)

resolveUnqualified :: UseKind -> Text -> Collector -> Maybe Symbol
resolveUnqualified use name c
  | use == UseValue || use == UseCtor =
      case if use == UseValue then lookupLocal name c else Nothing of
        Just symbol -> Just symbol
        Nothing -> fromDecl <|> fromImport
  | Set.member name (colVariables c) = Nothing
  | otherwise = fromDecl <|> fromImport
  where
    fromDecl = do
      (_, kind) <- find (\(n, k) -> n == name && kindMatches use k) (colDecls c)
      pure $ TopLevel (colFile c) name kind
    fromImport = do
      imported <- find (kindMatches use . imKind)
        (Map.findWithDefault [] name (mhResolved (colHeader c)))
      pure $ case imOrigin imported of
        FromNative moduleName -> Native moduleName (imName imported)
        FromModule path -> TopLevel path (imName imported) (imKind imported)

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
  mapM_ collectDecl decls

-- | The names an import list writes.  A declaration renamed in its own module
--   must be renamed in the import list that names it, or the import stops
--   resolving; an @as@ alias is the local spelling and is not the name being
--   renamed, so the token before @as@ is the one collected.
--
--   An import that brings several declarations under one spelling is left
--   alone: one token cannot be two occurrences, and changing it for one of
--   them would break the other.
collectImports :: ModuleHeader -> Collect ()
collectImports header =
  forM_ (concatMap importEntries (mhImports header)) $ \entry -> do
    let local = fromMaybe (edName entry) (edAlias entry)
        candidates = case edKind entry of
          Nothing -> Map.findWithDefault [] local (mhResolved header)
          Just kind -> filter ((== kind) . imKind)
            (Map.findWithDefault [] local (mhResolved header))
        symbols = nub
          [ case imOrigin imported of
              FromModule path -> TopLevel path (imName imported) (imKind imported)
              FromNative moduleName -> Native moduleName (imName imported)
          | imported <- candidates
          ]
    case symbols of
      [symbol] -> do
        token <- takeToken (edSpan entry) (edName entry) Nothing
        forM_ token $ \t ->
          emit (nameTokenSpan t) (edName entry) symbol False
      _ -> pure ()

-- | The explicit names of an import, not the whole-module form.
importEntries :: ImportDecl -> [ExportDecl]
importEntries declaration = case idUnit declaration of
  Nothing -> []
  Just unit -> unitEntries unit

unitEntries :: ImportUnit -> [ExportDecl]
unitEntries = \case
  ImportModule _ Nothing -> []
  ImportModule _ (Just entries) -> entries
  ImportDir _ units -> concatMap unitEntries units

collectDecl :: Ast.TopLevelStat -> Collect ()
collectDecl = \case
  Ast.TypeDef sp name tps typ -> do
    declareTop name KindType sp
    withVariables (typeParams tps) (collectTyp sp typ)
  Ast.EffectDef sp name tps ops -> do
    declareTop name KindEffect sp
    withVariables (typeParams tps) $
      forM_ ops $ \(Ast.EffectOp _ funct) -> collectFunct sp funct
  Ast.RowDef sp name tps row -> do
    declareTop name KindRow sp
    withVariables (typeParams tps) (collectRow sp row)
  Ast.EnumDef sp name tps cases -> do
    declareTop name KindEnum sp
    withVariables (typeParams tps) $
      forM_ cases $ \(Ast.EnumCase constructor fields) -> do
        declareTop constructor KindFunct sp
        forM_ fields $ \(_, _, typ) -> collectTyp sp typ
  Ast.FunctDef sp name tps eps args row ret body -> do
    declareTop name KindFunct sp
    withVariables (variableNames tps eps) $ do
      forM_ args $ \case
        Ast.NamedFunctArg _ argType -> collectTyp sp argType
        Ast.NilArg -> pure ()
      collectTyp sp ret
      forM_ row (collectRow sp)
      withScope $ do
        forM_ args $ \case
          Ast.NamedFunctArg argName _ -> () <$ bindLocal argName sp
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
  Ast.BBindDefNode (Ast.BindDef _ (Ast.LambdaParam name typ) rhs) -> do
    forM_ typ (collectTyp sp)
    collectExp rhs
    () <$ bindLocal name sp
  Ast.BAssignNode (Ast.Assign name _ rhs) -> do
    collectNameUse' sp UseValue Nothing name
    collectExp rhs

collectExp :: Ast.Exp -> Collect ()
collectExp (Ast.Exp sp node) = case node of
  Ast.NName name -> collectNameUse sp UseValue name
  Ast.NApply f x -> collectExp f >> collectExp x
  Ast.NDollar f x -> collectExp f >> collectExp x
  Ast.NLiteral literal -> collectLiteral sp literal
  Ast.NPair left right -> collectExp left >> collectExp right
  Ast.NLet pattern' value body ->
    collectExp value >> withScope (collectLetPattern sp pattern' >> collectExp body)
  Ast.NBacktick op left right -> do
    collectInfixUse sp op
    collectExp left
    collectExp right
  Ast.NPropAccess e _ -> collectExp e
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
  Ast.LArray (Ast.ArrayLiteral entries) ->
    forM_ entries $ \(Ast.AEExp e) -> collectExp e
  Ast.LLambda lambda -> collectLambda sp lambda
  Ast.LRecord (Ast.RecordLiteral base binds) -> do
    forM_ base collectExp
    forM_ binds $ \(Ast.BindDef _ (Ast.LambdaParam _ typ) e) -> do
      forM_ typ (collectTyp sp)
      collectExp e

collectLambda :: Span -> Ast.LambdaLiteral -> Collect ()
collectLambda sp (Ast.LambdaLiteral mtps meps mhead body) =
  withVariables (maybe [] typeParams mtps <> maybe [] effParams meps) $
    case mhead of
      Nothing -> collectBlock body
      Just (Ast.LambdaHead params ret) -> do
        forM_ params $ \(Ast.LambdaParam _ typ) -> forM_ typ (collectTyp sp)
        forM_ ret (collectTyp sp)
        withScope $ do
          forM_ params $ \(Ast.LambdaParam name _) -> () <$ bindLocal name sp
          collectBlock body

effParams :: Ast.EffParams -> [Text]
effParams (Ast.EffParams effects rows) = effects <> rows

collectLetPattern :: Span -> Ast.LetPattern -> Collect ()
collectLetPattern sp = \case
  Ast.LPParam (Ast.LambdaParam name typ) -> do
    forM_ typ (collectTyp sp)
    () <$ bindLocal name sp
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
      () <$ bindLocal name sp
      forM_ nested (collectAtomLetPattern sp)

collectPattern :: Ast.Pattern -> Collect ()
collectPattern pattern' = case Ast.patNode pattern' of
  Ast.PInt _ -> pure ()
  Ast.PFloat _ -> pure ()
  Ast.PString _ -> pure ()
  Ast.PNil -> pure ()
  Ast.PBoolean _ -> pure ()
  Ast.PName name -> () <$ bindLocal name sp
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
    () <$ bindAfter name (Ast.patSpan inner)
  Ast.PCast inner typ -> do
    collectPattern inner
    collectTyp sp typ
  Ast.PWildcard -> pure ()
  Ast.PParen inner -> collectPattern inner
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
      forM_ args $ \name -> () <$ bindLocal name sp
      collectBlock body
  withScope $ do
    () <$ bindLocal thenName sp
    collectBlock thenBlock

-- ---------------------------------------------------------------------------
-- Types

collectTyp :: Span -> Ast.Typ -> Collect ()
collectTyp sp = \case
  Ast.TFlat name -> collectNameUse' sp UseType Nothing name
  Ast.TNil -> pure ()
  Ast.TArray typ -> collectTyp sp typ
  Ast.TParen typ -> collectTyp sp typ
  Ast.TPair left right -> collectTyp sp left >> collectTyp sp right
  Ast.TFunct funct -> collectFunct sp funct
  Ast.TRecord (Ast.RecordTyp props) ->
    forM_ props $ \(Ast.RecordTypProp _ _ typ) -> collectTyp sp typ
  Ast.TPending typ row -> collectTyp sp typ >> collectRow sp row
  Ast.TForall tps eps typ ->
    withVariables (typeParams tps <> effParams eps) (collectTyp sp typ)
  Ast.TVar _ -> pure ()
  Ast.TGenericAlias name apps -> do
    collectNameUse' sp UseType Nothing name
    collectTypeApps sp apps

collectTypeApps :: Span -> Ast.TypeApps -> Collect ()
collectTypeApps sp (Ast.TypeApps args) = mapM_ (collectTypeArg sp) args

collectTypeArg :: Span -> Ast.TypeArg -> Collect ()
collectTypeArg sp = \case
  Ast.TAFlat name -> collectNameUse' sp UseType Nothing name
  Ast.TANil -> pure ()
  Ast.TAArray arg -> collectTypeArg sp arg
  Ast.TAParen arg -> collectTypeArg sp arg
  Ast.TAPair left right -> collectTypeArg sp left >> collectTypeArg sp right
  Ast.TAFunct input output -> collectTypeArg sp input >> collectTypeArg sp output
  Ast.TARecord (Ast.RecordTypeArg props) ->
    forM_ props $ \(Ast.RecordTypeArgProp _ _ arg) -> collectTypeArg sp arg
  Ast.TAMeta _ -> pure ()
  Ast.TAGenericAlias name apps -> do
    collectNameUse' sp UseType Nothing name
    collectTypeApps sp apps

collectRow :: Span -> Ast.EffRow -> Collect ()
collectRow sp = \case
  Ast.ERVar _ -> pure ()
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
  Ast.EVar _ -> pure ()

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
    wordChar c = isAlphaNum c || c == '_' || c == '\''
    operatorChar c = c `elem` ("+/%|&^~<=>.*!?-" :: String)

reserved :: [Text]
reserved =
  [ "as", "demands", "effect", "else", "end", "ensures", "enum", "false"
  , "forall", "funct", "handle", "if", "import", "imm", "in", "let", "match"
  , "module", "pattern", "resume", "row", "then", "to", "true", "type", "under"
  , "unwinds", "val", "var", "with"
  ]
