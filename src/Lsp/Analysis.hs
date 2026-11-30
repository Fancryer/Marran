{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The questions an editor asks, answered from the elaborated and typed
--   programs.  Nothing here knows about the wire: the server turns these
--   values into LSP records, and the tests can call the same functions.
--
--   The spans are compiler spans; 'rangeOfSpan' is the only place they become
--   UTF-16 ranges.  A lookup that misses returns 'Nothing' rather than raising,
--   because every request is about a position an editor may have moved past
--   the last recheck.
module Lsp.Analysis
  ( Analysis(..)
  , analysisOf
  , sourceFor
  , Hover(..)
  , hoverAt
  , Location(..)
  , definitionAt
  , Completion(..)
  , CompletionKind(..)
  , completionsAt
  , SymbolKind(..)
  , DocumentSymbol(..)
  , documentSymbols
  , diagnosticLocation
  , diagnosticRanges
  , identifierAt
  ) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum)
import Data.List (find, minimumBy, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (normalise)

import qualified Builtins
import ErrorContext (Diagnostic(..), Label(..))
import Infer (Interface(..), declaredInterface)
import Module (
    DeclKind(..), Imported(..), ImportOrigin(..), Module(..), ModuleHeader(..),
    Program(..), QualifiedAlias(..), moduleAt, namespaceOf, tableEntries
  )
import Span (Span(..), isNoSpan)
import qualified Types
import qualified TypedIR
import Utils (Pretty(..))

import Lsp.Position

-- | The two checked programs and the source text of every file in them.
data Analysis = Analysis
  { analysisElaborated :: Program Types.TopLevelStat
  , analysisTyped      :: Program TypedIR.TopLevelStat
  , analysisSources    :: Map FilePath Text
  }

analysisOf :: Program Types.TopLevelStat -> Program TypedIR.TopLevelStat -> Analysis
analysisOf elaborated typed = Analysis
  { analysisElaborated = elaborated
  , analysisTyped = typed
  , analysisSources = Map.fromList
      [ (normalise p, t) | (p, t) <- progSources typed ]
  }

sourceFor :: Analysis -> FilePath -> Maybe Text
sourceFor analysis file = Map.lookup (normalise file) (analysisSources analysis)

-- | What to show above a cursor.
data Hover = Hover
  { hoverText  :: Text
  , hoverRange :: Maybe Range
  } deriving (Eq, Show)

-- | A place another file (or the same one) declares a name.
data Location = Location
  { locationFile  :: FilePath
  , locationRange :: Range
  } deriving (Eq, Show)

-- | The kinds completion distinguishes.  The server maps them onto the LSP
--   enumeration; keeping the names here means an editor is not needed to test
--   the analysis.
data CompletionKind
  = CompletionFunction
  | CompletionConstructor
  | CompletionType
  | CompletionEffect
  | CompletionRow
  | CompletionEnum
  | CompletionBuiltin
  deriving (Eq, Ord, Show)

data Completion = Completion
  { completionLabel  :: Text
  , completionKind   :: CompletionKind
  , completionDetail :: Maybe Text
  } deriving (Eq, Show)

data SymbolKind
  = SymbolFunction
  | SymbolType
  | SymbolEnum
  | SymbolEffect
  | SymbolRow
  | SymbolConstructor
  deriving (Eq, Ord, Show)

data DocumentSymbol = DocumentSymbol
  { symbolName     :: Text
  , symbolDetail   :: Maybe Text
  , symbolKind     :: SymbolKind
  , symbolRange    :: Range
  , symbolChildren :: [DocumentSymbol]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Declarations

data Decl = Decl
  { declName :: Text
  , declKind :: DeclKind
  , declSpan :: Span
  }

declsOf :: Module Types.TopLevelStat -> [Decl]
declsOf (Module _ stats) = concatMap declsOfStat stats

declsOfStat :: Types.TopLevelStat -> [Decl]
declsOfStat = \case
  Types.SFunctDef sp d -> [Decl (Types.fName d) KindFunct sp]
  Types.STypeDef sp n _ _ -> [Decl n KindType sp]
  Types.SEffDef sp d -> [Decl (Types.effName d) KindEffect sp]
  Types.SRowDef sp (Types.RowDef n _ _) -> [Decl n KindRow sp]
  Types.SEnumDef sp d ->
    Decl (Types.enumName d) KindEnum sp
      : [ Decl (Types.enumCaseName c) KindFunct sp
        | c <- Types.enumCases d ]

declFor :: Program Types.TopLevelStat -> FilePath -> Text -> Maybe Decl
declFor program file name = do
  m <- moduleAt program file
  find ((name ==) . declName) (declsOf m)

-- | The interface of one module, which is where a hover or a completion takes
--   a function's type from.
interfaceAt :: Program Types.TopLevelStat -> FilePath -> Maybe Interface
interfaceAt program file = declaredInterface <$> moduleAt program file

schemeText :: Types.TypeScheme -> Text
schemeText (Types.Scheme ts es rs _ _ typ) =
  let vars = map Types.tasteName (ts <> es <> rs)
      quantifier = if null vars then "" else "forall " <> T.unwords vars <> ". "
  in quantifier <> pretty typ

valueSchemeText :: Program Types.TopLevelStat -> FilePath -> Text -> Maybe Text
valueSchemeText program file name = do
  face <- interfaceAt program file
  scheme <- Map.lookup name (inValues face)
  pure (schemeText scheme)

-- ---------------------------------------------------------------------------
-- Identifier at a position

-- | The name under a cursor, with its qualifier when it has one.
--
--   A position at the end of a token still names the token, which is where an
--   editor leaves the cursor after typing it.
identifierAt :: Text -> Position -> Maybe (Maybe Text, Text)
identifierAt src (Position line column)
  | at < 0 || at >= length chars || not (wordChar (chars !! at)) = Nothing
  | otherwise = Just (qualifier, T.pack (take (end - start) (drop start chars)))
  where
    text = lineText src line
    chars = T.unpack text
    raw = columnOfPosition text (Position line column) - 1
    at = if raw >= 0 && raw < length chars && wordChar (chars !! raw)
           then raw
           else raw - 1

    start = walkBack (at - 1)
    end = walkForward (at + 1)
    before = take start chars
    qualifier = case reverse before of
      (':' : ':' : _) ->
        let qEnd = length before - 2
            qStart = walkBackFrom qEnd
        in if qStart < qEnd
             then Just (T.pack (take (qEnd - qStart) (drop qStart chars)))
             else Nothing
      _ -> Nothing

    wordChar c = isAlphaNum c || c == '_' || c == '\''

    walkBack i
      | i >= 0 && i < length chars && wordChar (chars !! i) = walkBack (i - 1)
      | otherwise = i + 1

    walkForward i
      | i < length chars && wordChar (chars !! i) = walkForward (i + 1)
      | otherwise = i

    walkBackFrom i
      | i > 0 && i <= length chars && wordChar (chars !! (i - 1)) = walkBackFrom (i - 1)
      | otherwise = i

-- ---------------------------------------------------------------------------
-- Hover

hoverAt :: Analysis -> FilePath -> Position -> Maybe Hover
hoverAt analysis file position =
  hoverTyped analysis file position <|> hoverName analysis file position

hoverTyped :: Analysis -> FilePath -> Position -> Maybe Hover
hoverTyped analysis file position = do
  src <- sourceFor analysis file
  m <- moduleAt (analysisTyped analysis) file
  (expr, range) <- smallestContaining src position (typedExprs m)
  typ <- either (const Nothing) Just (TypedIR.typeOfTypedExpr expr)
  pure Hover {hoverText = pretty typ, hoverRange = Just range}

smallestContaining :: Text -> Position -> [TypedIR.TypedExpr] -> Maybe (TypedIR.TypedExpr, Range)
smallestContaining src position exprs =
  case hits of
    [] -> Nothing
    _  -> Just (minimumBy (comparing (rangeSize . snd)) hits)
  where
    hits =
      [ (expr, range)
      | expr <- exprs
      , let sp = TypedIR.teSpan expr
      , not (isNoSpan sp)
      , let range = rangeOfSpan src sp
      , containsPosition range position
      ]

rangeSize :: Range -> (Int, Int)
rangeSize (Range (Position l1 c1) (Position l2 c2)) = (l2 - l1, c2 - c1)

typedExprs :: TypedIR.Chunk -> [TypedIR.TypedExpr]
typedExprs (Module _ stats) = concatMap typedStat stats

typedStat :: TypedIR.TopLevelStat -> [TypedIR.TypedExpr]
typedStat = \case
  TypedIR.SFunctDef d -> typedBlock (TypedIR.fBlock d)
  _ -> []

typedBlock :: TypedIR.Block -> [TypedIR.TypedExpr]
typedBlock (stats, result) = concatMap typedStatExpr stats <> typedExpr result

typedStatExpr :: TypedIR.Stat -> [TypedIR.TypedExpr]
typedStatExpr (TypedIR.MkStat _ node) = case node of
  TypedIR.BindNode _ _ expr -> typedExpr expr
  TypedIR.RebindNode _ _ expr -> typedExpr expr
  TypedIR.ExprNode expr -> typedExpr expr

typedExpr :: TypedIR.TypedExpr -> [TypedIR.TypedExpr]
typedExpr expr@(TypedIR.MkTypedExpr _ node) = expr : case node of
  TypedIR.TEArrayNode _ _ es -> concatMap typedExpr es
  TypedIR.TEPairNode _ a b -> typedExpr a <> typedExpr b
  TypedIR.TEXLambdaNode lam -> typedBlock (TypedIR.lBlock lam)
  TypedIR.TENLambdaNode _ -> []
  TypedIR.TEApplyNode f x -> typedExpr f <> typedExpr x
  TypedIR.TERecordNode parent props _ ->
    maybe [] typedExpr parent <> concatMap (typedExpr . TypedIR.terExpr) props
  TypedIR.TEHandleNode (TypedIR.Handler _ block clauses thenLam) _ ->
    typedBlock block
      <> concatMap (\(_, lam, _, _) -> typedBlock (TypedIR.lBlock lam)) clauses
      <> typedBlock (TypedIR.lBlock thenLam)
  TypedIR.TEParenNode block -> typedBlock block
  TypedIR.TEResumeNode x _ -> typedExpr x
  TypedIR.TELetNode _ a b -> typedExpr a <> typedExpr b
  TypedIR.TEPropAccessNode x _ -> typedExpr x
  TypedIR.TEIfElseNode c t f -> typedExpr c <> typedExpr t <> typedExpr f
  TypedIR.TEAnnotNode x _ -> typedExpr x
  TypedIR.TEWithNode x _ _ -> typedExpr x
  TypedIR.TEMatchNode subject _ clauses ->
    typedExpr subject
      <> concatMap (\(TypedIR.TMatchClause _ guard block) ->
            maybe [] typedExpr guard <> typedBlock block) clauses
  _ -> []

hoverName :: Analysis -> FilePath -> Position -> Maybe Hover
hoverName analysis file position = do
  src <- sourceFor analysis file
  (qualifier, name) <- identifierAt src position
  m <- moduleAt (analysisElaborated analysis) file
  let header = modHeader m
  case qualifier of
    Just q -> do
      aliases <- Map.lookup (q <> "::" <> name) (mhQualified header)
      alias <- listToMaybe aliases
      hoverOrigin analysis (qaOrigin alias) (qaName alias)
    Nothing ->
      hoverLocal analysis file name m
        <|> case Map.lookup name (mhResolved header) of
          Just (imported : _) -> hoverOrigin analysis (imOrigin imported) (imName imported)
          _ -> Nothing

hoverLocal :: Analysis -> FilePath -> Text -> Module Types.TopLevelStat -> Maybe Hover
hoverLocal analysis file name m =
  case find ((name ==) . declName) (declsOf m) of
    Just decl -> Just Hover
      { hoverText = textForDecl analysis file decl
      , hoverRange = sourceFor analysis file >>= \src ->
          Just (rangeOfSpan src (declSpan decl))
      }
    Nothing -> Nothing

textForDecl :: Analysis -> FilePath -> Decl -> Text
textForDecl analysis file decl = case declKind decl of
  KindFunct -> maybe (declName decl) id (valueSchemeText (analysisElaborated analysis) file (declName decl))
  KindType -> "type " <> declName decl
  KindEffect -> maybe "effect" id (prettyDecl file)
  KindRow -> maybe "row" id (prettyDecl file)
  KindEnum -> maybe "enum" id (prettyDecl file)
  where
    prettyDecl path = do
      m <- moduleAt (analysisElaborated analysis) path
      stat <- find (declares decl) (modDecls m)
      pure (pretty stat)
    declares d stat = case stat of
      Types.SEffDef _ e -> Types.effName e == declName d
      Types.SRowDef _ (Types.RowDef n _ _) -> n == declName d
      Types.SEnumDef _ e -> Types.enumName e == declName d
      _ -> False

hoverOrigin :: Analysis -> ImportOrigin -> Text -> Maybe Hover
hoverOrigin analysis source name = case source of
  FromNative moduleName -> Just Hover
    { hoverText = "builtin `" <> name <> "` from @native " <> moduleName
    , hoverRange = Nothing
    }
  FromModule path -> do
    m <- moduleAt (analysisElaborated analysis) path
    decl <- find ((name ==) . declName) (declsOf m)
    src <- sourceFor analysis path
    case declKind decl of
      KindFunct ->
        let text = maybe (name <> " : function") id
                     (valueSchemeText (analysisElaborated analysis) path name)
        in Just (Hover text (Just (rangeOfSpan src (declSpan decl))))
      _ -> Just (Hover (textForDecl analysis path decl)
                       (Just (rangeOfSpan src (declSpan decl))))

-- ---------------------------------------------------------------------------
-- Definition

definitionAt :: Analysis -> FilePath -> Position -> Maybe Location
definitionAt analysis file position = do
  src <- sourceFor analysis file
  (qualifier, name) <- identifierAt src position
  m <- moduleAt (analysisElaborated analysis) file
  let header = modHeader m
      local = do
        decl <- declFor (analysisElaborated analysis) file name
        pure Location {locationFile = file, locationRange = rangeOfSpan src (declSpan decl)}
  case qualifier of
    Just q -> do
      aliases <- Map.lookup (q <> "::" <> name) (mhQualified header)
      alias <- listToMaybe aliases
      definitionOfOrigin analysis (qaOrigin alias) (qaKind alias) (qaName alias)
    Nothing ->
      local
        <|> (listToMaybe
              [ loc
              | imported <- Map.findWithDefault [] name (mhResolved header)
              , Just loc <- [definitionOfOrigin analysis (imOrigin imported) (imKind imported) (imName imported)]
              ])

definitionOfOrigin :: Analysis -> ImportOrigin -> DeclKind -> Text -> Maybe Location
definitionOfOrigin analysis source kind name = case source of
  FromNative _ -> Nothing
  FromModule path -> do
    m <- moduleAt (analysisElaborated analysis) path
    let candidates = filter ((name ==) . declName) (declsOf m)
        sameNamespace d = namespaceOf (declKind d) == namespaceOf kind
    decl <- find sameNamespace candidates <|> listToMaybe candidates
    src <- sourceFor analysis path
    pure Location {locationFile = path, locationRange = rangeOfSpan src (declSpan decl)}

-- ---------------------------------------------------------------------------
-- Completion

completionsAt :: Analysis -> FilePath -> Maybe [Completion]
completionsAt analysis file = do
  m <- moduleAt (analysisElaborated analysis) file
  let header = modHeader m
      local =
        [ Completion (declName d) (completionKindOf (declKind d))
            (detailFor d)
        | d <- declsOf m
        ]
      detailFor d
        | declKind d == KindFunct =
            valueSchemeText (analysisElaborated analysis) file (declName d)
        | otherwise = Just (T.pack (show (declKind d)))
      imported =
        [ Completion name (completionKindOf (imKind entry))
            (Just (pretty (imOrigin entry)))
        | (name, entry) <- tableEntries (mhResolved header)
        ]
      qualified =
        [ Completion spelling (completionKindOf (qaKind alias))
            (Just ("qualified " <> pretty (qaOrigin alias)))
        | (spelling, alias) <- allQualified header
        ]
      builtins' =
        [ Completion (Builtins.bName b) CompletionBuiltin
            (Just ("@native " <> Builtins.bModule b))
        | b <- Builtins.builtins
        ]
  pure (dedupe (local <> imported <> qualified <> builtins'))

allQualified :: ModuleHeader -> [(Text, QualifiedAlias)]
allQualified header =
  [ (q, alias) | (q, aliases) <- Map.toList (mhQualified header), alias <- aliases ]

dedupe :: [Completion] -> [Completion]
dedupe = go Set.empty
  where
    go _ [] = []
    go seen (c : cs)
      | completionLabel c `Set.member` seen = go seen cs
      | otherwise = c : go (Set.insert (completionLabel c) seen) cs

completionKindOf :: DeclKind -> CompletionKind
completionKindOf = \case
  KindFunct -> CompletionFunction
  KindType -> CompletionType
  KindEffect -> CompletionEffect
  KindRow -> CompletionRow
  KindEnum -> CompletionEnum

-- ---------------------------------------------------------------------------
-- Document symbols

documentSymbols :: Analysis -> FilePath -> [DocumentSymbol]
documentSymbols analysis file = case moduleAt (analysisElaborated analysis) file of
  Nothing -> []
  Just m -> concatMap (symbolOf analysis file m) (modDecls m)

symbolOf :: Analysis -> FilePath -> Module Types.TopLevelStat -> Types.TopLevelStat -> [DocumentSymbol]
symbolOf analysis file _ stat = case stat of
  Types.SFunctDef sp d ->
    [symbol (Types.fName d) SymbolFunction
        (valueSchemeText (analysisElaborated analysis) file (Types.fName d)) sp []]
  Types.STypeDef sp n _ _ ->
    [symbol n SymbolType Nothing sp []]
  Types.SEffDef sp d ->
    [symbol (Types.effName d) SymbolEffect (Just (pretty d)) sp []]
  Types.SRowDef sp d@(Types.RowDef n _ _) ->
    [symbol n SymbolRow (Just (pretty d)) sp []]
  Types.SEnumDef sp d ->
    [symbol (Types.enumName d) SymbolEnum (Just (pretty d)) sp
       [ symbol (Types.enumCaseName c) SymbolConstructor
           (Just (caseFields c)) sp []
       | c <- Types.enumCases d ]]
  where
    symbol name kind detail sp children = DocumentSymbol
      { symbolName = name
      , symbolDetail = detail
      , symbolKind = kind
      , symbolRange = rangeFor sp
      , symbolChildren = children
      }
    rangeFor sp = maybe (Range origin origin) (`rangeOfSpan` sp)
      (sourceFor analysis file)
    caseFields c = T.intercalate ", "
      [ name <> " : " <> pretty typ
      | (_, name, typ) <- Types.enumCaseFields c
      ]

-- ---------------------------------------------------------------------------
-- Diagnostics

-- | The first label of a diagnostic that names a file in the program.  A
--   diagnostic without a located label belongs to the entry file, which the
--   caller supplies.
diagnosticLocation :: Analysis -> Diagnostic -> Maybe Location
diagnosticLocation analysis diagnostic = do
  label <- find (not . isNoSpan . labelSpan) (diagLabels diagnostic)
  let sp = labelSpan label
      file = T.unpack (spanFile sp)
  src <- sourceFor analysis file <|> Map.lookup (normalise file) (analysisSources analysis)
  pure Location {locationFile = file, locationRange = rangeOfSpan src sp}

-- | The places a diagnostic points at, one range per labelled file.  A
--   diagnostic with no span at all belongs to the file the editor asked about,
--   which is why the fallback is an argument.
diagnosticRanges :: FilePath -> [(FilePath, T.Text)] -> Diagnostic -> [(FilePath, Range)]
diagnosticRanges fallback sources diagnostic =
  case located of
    [] -> [(fallback, Range origin origin)]
    ls -> nub
      [ (file, rangeOfSpan src (labelSpan label))
      | label <- ls
      , let sp = labelSpan label
            file = T.unpack (spanFile sp)
      , Just src <- [Map.lookup (normalise file) sourceMap]
          <|> [Map.lookup (normalise fallback) sourceMap | normalise file == normalise fallback]
      ]
  where
    located = filter (not . isNoSpan . labelSpan) (diagLabels diagnostic)
    sourceMap = Map.fromList [ (normalise p, t) | (p, t) <- sources ]
