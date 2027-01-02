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
  , analysisOfElaborated
  , sourceFor
  , Hover(..)
  , HoverBlock(..)
  , HoverSource(..)
  , hoverAt
  , hoverMarkdown
  , documentationByName
  , allDocumentation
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
  , Reference(..)
  , RenameEdit(..)
  , ImportSuggestion(..)
  , CodeActionIdea(..)
  , withDiskModules
  , symbolAtPosition
  , referencesAt
  , prepareRenameAt
  , renameAt
  , identifierRangeAt
  , identifierRangeIn
  , importSuggestions
  , codeActionsFor
  , localBinderType
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isAlpha, isAlphaNum)
import Data.List (find, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (dropExtension, makeRelative, normalise, splitDirectories, takeDirectory, takeFileName)

import Documentation (Hover(..), HoverBlock(..), HoverSource(..), plainHover, hoverMarkdown)
import qualified Format
import qualified Ast
import qualified Parser as P
import Lexer (LToken(..))
import Span (Span(..), isNoSpan, noSpan, mergeSpans)
import Text.Megaparsec (SourcePos(..), unPos)
import qualified BuiltinNames
import qualified Builtins
import qualified NativeDocs
import qualified StdlibSources
import Unify (TypeCheckState(..), evalTypeCheckM)
import qualified Scope
import ErrorContext (Diagnostic(..), Label(..))
import Infer (Interface(..), declaredInterface)
import Module (
    DeclKind(..), ImportDecl(..), Imported(..), ImportOrigin(..), Module(..),
    ModuleHeader(..), Program(..), QualifiedAlias(..), moduleAt, namespaceOf,
    tableEntries, unitModules
  )
import qualified Types
import qualified TypedIR
import Loader (DiskModule(..))
import Utils (Pretty(..), simpleModuleName)

import qualified Lsp.References as R
import Lsp.Position

-- | The two checked programs, the source text of every file in them, and the
--   names the files write.
--
--   The occurrence table is built once, when a check succeeds, because every
--   reference, hover and rename request wants the same walk.  It is keyed by
--   the normalised path, as the source table is.
data Analysis = Analysis
  { analysisElaborated  :: Program Types.TopLevelStat
  , analysisTyped       :: Maybe (Program TypedIR.TopLevelStat)
  , analysisSources     :: Map FilePath Text
  , analysisOccurrences :: Map FilePath [R.Occurrence]
    -- | The modules the project has on disk that this program did not load.
    --
    --   The editor's add-import fix offers them, because the file a reader is
    --   writing usually names a module nothing imports yet.  They are empty
    --   until a request fills them, and no checker ever reads them.
  , analysisDiskModules :: [DiskModule]
  }

analysisOf :: Program Types.TopLevelStat -> Program TypedIR.TopLevelStat -> Analysis
analysisOf elaborated typed = analysisOfElaborated elaborated (Just typed)

-- | Record the modules the project has on disk, so the add-import fix can
--   offer a module the checked program does not mention.
withDiskModules :: [DiskModule] -> Analysis -> Analysis
withDiskModules modules analysis =
  analysis {analysisDiskModules = modules}

-- | An analysis of a program the checker rejected.  The elaborated program is
--   still there, so references, rename and code actions work; only hover's
--   typed answers are missing.
analysisOfElaborated
  :: Program Types.TopLevelStat
  -> Maybe (Program TypedIR.TopLevelStat)
  -> Analysis
analysisOfElaborated elaborated typed = Analysis
  { analysisElaborated = elaborated
  , analysisTyped = typed
  , analysisSources = sources
  , analysisOccurrences = occurrences
  , analysisDiskModules = []
  }
  where
    sources = Map.fromList
      [ (normalise p, t) | (p, t) <- progSources elaborated ]
    names = nameTablesOf elaborated typed
    occurrences = Map.fromListWith (<>)
      [ (normalise path, R.collectSource path header decls names source)
      | (path, source) <- progSources elaborated
      , Just m <- [moduleAt elaborated path]
      , let header = modHeader m
            decls = [ (declName d, declKind d) | d <- declsOf m ]
      ]

-- | The identities a single file's walk cannot compute on its own: which value
--   names are constructors, and the shape a record field belongs to.
nameTablesOf
  :: Program Types.TopLevelStat
  -> Maybe (Program TypedIR.TopLevelStat)
  -> R.NameTables
nameTablesOf elaborated typed = R.NameTables
  { R.tableConstructors = Map.fromList
      [ (normalise path, Set.fromList
          [ Types.enumCaseName constructor
          | Types.SEnumDef _ declaration _ <- modDecls m
          , constructor <- Types.enumCases declaration
          ])
      | unit <- progUnits elaborated
      , (path, m) <- unitModules unit
      ]
  , R.tableFields = maybe Map.empty fieldShapesOf typed
  , R.tablePublished = Map.fromList
      [ ( normalise path
        , Map.fromListWith (<>)
            [ (local, [imKind imp])
            | (local, imp) <- tableEntries (mhPublished header)
            ]
        )
      | unit <- progUnits elaborated
      , (path, m) <- unitModules unit
      , let header = modHeader m
      ]
  }

-- | The record a field access or a literal field belongs to, keyed by the
--   expression the field is read from or written to.  The printed shape is a
--   closed record without the row, which is how a record type annotation is
--   printed too, so a declaration and its uses agree.
fieldShapesOf :: Program TypedIR.TopLevelStat -> Map (Span, Text) Text
fieldShapesOf program = Map.fromList
  [ entry
  | unit <- progUnits program
  , (_, m) <- unitModules unit
  , expr <- typedExprs m
  , entry <- shapesOf expr
  ]
  where
    shapesOf (TypedIR.MkTypedExpr _ node) = case node of
      TypedIR.TEPropAccessNode base field _ ->
        [ ((TypedIR.teSpan base, field), shape)
        | Just shape <- [recordShape base]
        ]
      TypedIR.TERecordNode _ props _ ->
        let shape = pretty (Types.TRecord
              [ Types.TRecordProp (TypedIR.terMut prop) (TypedIR.terName prop)
                  (TypedIR.terType prop) Nothing noSpan
              | prop <- props
              ] (Types.RClosed []))
        in [ ((TypedIR.teSpan (TypedIR.terExpr prop), TypedIR.terName prop), shape)
           | prop <- props
           ]
      _ -> []

    recordShape base = case TypedIR.typeOfTypedExpr base of
      Right (Types.TRecord props _) ->
        Just (pretty (Types.TRecord props (Types.RClosed [])))
      _ -> Nothing

sourceFor :: Analysis -> FilePath -> Maybe Text
sourceFor analysis file = Map.lookup (normalise file) (analysisSources analysis)

-- | The native signatures, keyed by (module, declared name).  They are
--   independent of the program being checked.
nativeSchemes :: Map (Text, Text) Types.TypeScheme
nativeSchemes = Map.fromList
  [ friendlyNative entry
  | entry <- either (const []) id
      (evalTypeCheckM Scope.allNativeEntries
        (TypeCheckState (0, 0, 0) 0 [] [] Set.empty))
  ]

friendlyNative :: (Text, Text, [Types.Taste], [Types.Taste], Types.Typ)
  -> ((Text, Text), Types.TypeScheme)
friendlyNative (m, n, tvs, rvs, typ) =
  let typeSub = zip tvs [ Types.Bound (T.pack ("T" <> show i)) (-1 - i)
                        | i <- [0 :: Int ..] ]
      rowSub = zip rvs [ Types.Bound (T.pack ("R" <> show i)) (-1000 - i)
                       | i <- [0 :: Int ..] ]
      sub = typeSub <> rowSub
      typ' = renameTypIn sub typ
  in ((m, n), Types.Scheme (map snd typeSub) [] (map snd rowSub)
        Map.empty Map.empty typ')
  where
    renameTaste sub t = maybe t id (lookup t sub)
    renameTypIn sub = \case
      Types.TVar t -> Types.TVar (renameTaste sub t)
      Types.TArray t r -> Types.TArray (renameTypIn sub t) (renameRowIn sub r)
      Types.TPair l r fx ->
        Types.TPair (renameTypIn sub l) (renameTypIn sub r) (renameRowIn sub fx)
      Types.TFunct (Types.Funct i o fx) ->
        Types.TFunct (Types.Funct (renameTypIn sub i) (renameTypIn sub o)
          (renameRowIn sub fx))
      Types.TRecord props r ->
        Types.TRecord [ p {Types.tTyp = renameTypIn sub (Types.tTyp p)} | p <- props ]
          (renameRowIn sub r)
      Types.TEnum name args -> Types.TEnum name (map (renameArgIn sub) args)
      Types.TOpaque m' n' args -> Types.TOpaque m' n' (map (renameArgIn sub) args)
      Types.TForall ts es rs els rls body ->
        Types.TForall (map (renameTaste sub) ts) (map (renameTaste sub) es)
          (map (renameTaste sub) rs) els rls (renameTypIn sub body)
      t -> t
    renameRowIn sub = \case
      Types.RClosed cs -> Types.RClosed (map (renameConsIn sub) cs)
      Types.ROpen cs t -> Types.ROpen (map (renameConsIn sub) cs) (renameTaste sub t)
      Types.RVar t -> Types.RVar (renameTaste sub t)
    renameConsIn sub = \case
      Types.EffCons (Types.ECons name args) ->
        Types.EffCons (Types.ECons name (map (renameArgIn sub) args))
      Types.EVar t -> Types.EVar (renameTaste sub t)
    renameArgIn sub = \case
      Types.TAVar t -> Types.TAVar (renameTaste sub t)
      Types.TAArray t -> Types.TAArray (renameArgIn sub t)
      Types.TAPair l r -> Types.TAPair (renameArgIn sub l) (renameArgIn sub r)
      Types.TAFunct i o -> Types.TAFunct (renameArgIn sub i) (renameArgIn sub o)
      Types.TARecord props ->
        Types.TARecord [ Types.TARecordProp m n (renameArgIn sub t)
                       | Types.TARecordProp m n t <- props ]
      Types.TAEnum name args -> Types.TAEnum name (map (renameArgIn sub) args)
      Types.TAOpaque m' n' args -> Types.TAOpaque m' n' (map (renameArgIn sub) args)
      arg -> arg

nativeExamples :: Text -> [HoverBlock]
nativeExamples name = map one (NativeDocs.examples name)
  where
    one (NativeDocs.NativeCode code) = HoverCode code
    one (NativeDocs.NativeText text) = HoverText text

-- | The package and version a module path belongs to, when it is one of the
--   bundled standard-library modules.
packageInfoPath :: FilePath -> Maybe (Text, Text)
packageInfoPath path = case splitDirectories (normalise path) of
  ("packages" : pkg : _)
    | any (\(n, _, _) -> n == T.pack pkg) StdlibSources.builtin ->
        Just (T.pack pkg, StdlibSources.version)
  _ -> Nothing

definedInFor :: Analysis -> FilePath -> Maybe Text
definedInFor analysis path = do
  m <- moduleAt (analysisElaborated analysis) path
  pure $ case packageInfoPath path of
    Just (pkg, version) ->
      mhName (modHeader m) <> " (" <> pkg <> " " <> version <> ")"
    Nothing -> T.pack path

sourceLink :: Analysis -> FilePath -> Span -> Maybe HoverSource
sourceLink analysis file sp
  | isNoSpan sp = Nothing
  | otherwise = case sourceFor analysis file of
      Nothing -> Nothing
      Just _ -> Just HoverSource
        { hoverSourceFile = sourcePath file
        , hoverSourceLine = spanStartLine sp
        , hoverSourceColumn = spanStartColumn sp
        }
  where
    -- Source links and site URLs use `/` separators everywhere, including
    -- paths that came from a Windows build.
    sourcePath = map (\c -> if c == '\\' then '/' else c)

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
  | CompletionVariable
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
  | SymbolConstant
  | SymbolType
  | SymbolEnum
  | SymbolEffect
  | SymbolRow
  | SymbolConstructor
  deriving (Eq, Ord, Show)

data DocumentSymbol = DocumentSymbol
  { symbolName      :: Text
  , symbolDetail    :: Maybe Text
  , symbolKind      :: SymbolKind
  -- | The whole declaration, which the outline nests its children under.
  , symbolRange     :: Range
  -- | The name token, which the editor selects when the symbol is chosen.
  , symbolSelection :: Range
  , symbolChildren  :: [DocumentSymbol]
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
  Types.SFunctDef sp d _ -> [Decl (Types.fName d) KindFunct sp]
  Types.SConstDef sp d _ -> [Decl (Types.constName d) KindVal sp]
  Types.STypeDef sp n _ _ _ -> [Decl n KindType sp]
  Types.SEffDef sp d _ -> [Decl (Types.effName d) KindEffect sp]
  Types.SForeignEffectDef sp d _ -> [Decl (Types.foreignEffectName d) KindEffect sp]
  Types.SForeignTypeDef sp d _ -> [Decl (Types.foreignName d) KindType sp]
  Types.SOpaqueDef sp d _ -> [Decl (Types.opaqueName d) KindType sp]
  Types.SRowDef sp (Types.RowDef n _ _ _) _ -> [Decl n KindRow sp]
  Types.SEnumDef sp d _ ->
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
schemeText (Types.Scheme ts es rs _ _ typ)
  | null ts && null es && null rs = pretty typ
  | otherwise = pretty (Types.TForall ts es rs Map.empty Map.empty typ)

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

    -- The lexical rule: a name that starts with an operator character is made
    -- only of operator characters, while a name that starts with a letter,
    -- digit or `_` may continue with either.  The maximal run of name
    -- characters is not always one name: in `+x` the `+` and the `x` are two.
    (start, end) = tokenAround at (walkBack (at - 1)) (walkForward (at + 1))
    -- A qualifier may itself be package-qualified: `p::m::d` has the
    -- qualifier `p::m`, and `mhQualified` is keyed by the full spelling.
    qualifier =
      let qStart = qualifierStart start
          qEnd = start - 2
      in if qStart < qEnd
           then Just (T.pack (take (qEnd - qStart) (drop qStart chars)))
           else Nothing

    qualifierStart i
      | i >= 2 && chars !! (i - 2) == ':' && chars !! (i - 1) == ':' =
          let segEnd = i - 2
              segStart = walkBackFrom segEnd
          in if segStart < segEnd then qualifierStart segStart else i
      | otherwise = i

    -- The lexer's name characters: an apostrophe is not part of a Marran name;
    -- it delimits a string.
    wordChar c = isAlphaNum c || c == '_' || operatorChar c

    operatorChar c = c `elem` ("+/%|&^~<=>.*!?-" :: String)

    walkBack i
      | i >= 0 && i < length chars && wordChar (chars !! i) = walkBack (i - 1)
      | otherwise = i + 1

    walkForward i
      | i < length chars && wordChar (chars !! i) = walkForward (i + 1)
      | otherwise = i

    walkBackFrom i
      | i > 0 && i <= length chars && wordChar (chars !! (i - 1)) = walkBackFrom (i - 1)
      | otherwise = i

    tokenAround i lo hi
      | not (operatorChar (chars !! lo)) = (lo, hi)
      | otherwise = segments lo
      where
        segments segStart
          | segStart >= hi = (lo, hi)
          | operatorChar (chars !! segStart) =
              let segEnd = advance operatorChar (segStart + 1)
              in if i < segEnd
                   then (segStart, segEnd)
                   else segments segEnd
          | otherwise = (segStart, hi)

        advance step j
          | j < hi && step (chars !! j) = advance step (j + 1)
          | otherwise = j

-- ---------------------------------------------------------------------------
-- Hover

-- | Hover on syntax positions that are not declarations or names: keywords,
--   clause punctuation and patterns.  The AST supplies the construct's span;
--   the typed program supplies its type.
syntaxHover :: Analysis -> FilePath -> Position -> Maybe Hover
syntaxHover analysis file position = do
  src <- sourceFor analysis file
  token <- tokenAtPosition file src position
  ast <- either (const Nothing) Just (P.parseFromTextNamed file P.chunk src)
  let word = synText token
      exps = astExpressions ast
      plain span' typ = (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src span') }
      typeOfExp e = do
        expr <- typedExprAt analysis file (Ast.expSpan e)
        either (const Nothing) Just (TypedIR.typeOfTypedExpr expr)
      typeOfBlock b = do
        let Ast.Block _ result = b
        typeOfExp result
  case word of
    "if" -> ifHover ast src token exps typeOfExp
    "then" -> thenHover analysis file src token exps typeOfExp typeOfBlock
    "else" -> elseHover src token exps typeOfExp
    "match" -> do
      e <- pickSmallest Ast.expSpan
        [ e | e@(Ast.Exp _ (Ast.NMatch _ _)) <- exps
            , withinPosition src (Ast.expSpan e) position ]
      typ <- typeOfExp e
      pure (plain (Ast.expSpan e) typ)
    "let" -> wholeLetUsing src token exps typeOfExp
    "using" -> wholeLetUsing src token exps typeOfExp
    "in" -> wholeLetUsing src token exps typeOfExp
    "under" -> underHover src token exps typeOfExp
    "handle" -> underHover src token exps typeOfExp
    "to" -> underToHover src token exps typeOfBlock
    "=>" -> arrowHover src token ast typeOfBlock
    _ -> handlerNameHover analysis file src token ast
           <|> patternHover analysis file src token ast

pickSmallest :: (a -> Span) -> [a] -> Maybe a
pickSmallest spanOf = \case
  [] -> Nothing
  (x : xs) -> Just (foldl choose x xs)
  where
    choose a b
      | spanSize (spanOf b) < spanSize (spanOf a) = b
      | otherwise = a

pickEarliest :: (a -> Position) -> [a] -> Maybe a
pickEarliest keyOf = \case
  [] -> Nothing
  (x : xs) -> Just (foldl choose x xs)
  where
    choose a b
      | keyOf b < keyOf a = b
      | otherwise = a

tokensOf :: FilePath -> Text -> Maybe [SynToken]
tokensOf file src = map toSynToken <$> either (const Nothing) Just (P.parseTokensNamed file src)
  where
    toSynToken (LToken pos tok) =
      let start = Position (unPos (sourceLine pos) - 1) (unPos (sourceColumn pos) - 1)
          len = T.length (pretty tok)
          range = Range start (Position (posLine start) (posCharacter start + len))
      in SynToken (pretty tok) range

tokenAtPosition :: FilePath -> Text -> Position -> Maybe SynToken
tokenAtPosition file src position = do
  toks <- tokensOf file src
  tokenInPosition position toks

tokenInPosition :: Position -> [SynToken] -> Maybe SynToken
tokenInPosition position toks =
  let candidates = [ t | t <- toks, containsPosition (synRange t) position ]
      strict t = let Range start end = synRange t
                 in start <= position && position < end
  in find strict candidates <|> listToMaybe candidates

data SynToken = SynToken
  { synText  :: Text
  , synRange :: Range
  }

synPos :: SynToken -> Position
synPos token = rangeStart (synRange token)

synEnd :: SynToken -> Position
synEnd token = rangeEnd (synRange token)

nextTokenAfter :: FilePath -> Text -> Position -> Maybe SynToken
nextTokenAfter file src position = do
  toks <- tokensOf file src
  listToMaybe [ t | t <- toks, synPos t >= position ]

withinPosition :: Text -> Span -> Position -> Bool
withinPosition src sp position =
  not (isNoSpan sp) && containsPosition (rangeOfSpan src sp) position

spanSize :: Span -> (Int, Int)
spanSize sp = (spanEndLine sp - spanStartLine sp, spanEndColumn sp - spanStartColumn sp)

astExpressions :: Ast.Chunk -> [Ast.Exp]
astExpressions (Module _ stats) = concatMap one stats
  where
    one = \case
      Ast.FunctDef _ _ _ _ _ _ _ body _ -> blockExprs body
      Ast.ConstDef _ _ _ e _ -> exprs e
      _ -> []
    blockExprs (Ast.Block stats' result) =
      concatMap statExprs stats' <> exprs result
    statExprs (Ast.BlockStat _ node) = case node of
      Ast.BExpNode e -> exprs e
      Ast.BBindDefNode (Ast.BindDef _ _ _ e _) -> exprs e
      Ast.BAssignNode (Ast.Assign _ _ e) -> exprs e
    exprs e@(Ast.Exp _ node) = e : case node of
      Ast.NApply f x -> exprs f <> exprs x
      Ast.NDollar f x -> exprs f <> exprs x
      Ast.NLiteral literal -> literalExprs literal
      Ast.NPair l r -> exprs l <> exprs r
      Ast.NLet _ w b -> exprs w <> exprs b
      Ast.NUsing _ w b -> exprs w <> exprs b
      Ast.NBacktick _ l r -> exprs l <> exprs r
      Ast.NPropAccess e' _ -> exprs e'
      Ast.NIfThenElse c t f -> exprs c <> exprs t <> exprs f
      Ast.NUnder u -> underExprs u
      Ast.NResume e' -> exprs e'
      Ast.NParen b -> blockExprs b
      Ast.NWith e' _ _ -> exprs e'
      Ast.NAnnot e' _ -> exprs e'
      Ast.NMatch subj clauses -> exprs subj <> concatMap clauseExprs clauses
      Ast.NName _ -> []
      where
        clauseExprs (Ast.MatchClause _ guard' body) =
          maybe [] exprs guard' <> blockExprs body
        underExprs (Ast.Under _ b clauses _ t) =
          blockExprs b
            <> concat [ blockExprs body | Ast.HandlerClause _ _ body <- clauses ]
            <> blockExprs t
    literalExprs = \case
      Ast.LAtom _ -> []
      Ast.LArray (Ast.ArrayLiteral entries) -> concatMap entry entries
      Ast.LArray (Ast.ArrayRange a b c) -> exprs a <> exprs b <> exprs c
      Ast.LArray (Ast.ArrayComprehension element gens) ->
        exprs element <> concatMap gen gens
      Ast.LLambda (Ast.LambdaLiteral _ _ _ body) -> blockExprs body
      Ast.LRecord (Ast.RecordLiteral base binds) ->
        maybe [] exprs base <> concatMap bind binds
      where
        entry (Ast.AEExp e) = exprs e
        entry (Ast.AESpread e) = exprs e
        gen (Ast.ArrayGenerator _ source guard') =
          exprs source <> maybe [] exprs guard'
        bind (Ast.BindDef _ _ _ e _) = exprs e

typedExprAt :: Analysis -> FilePath -> Span -> Maybe TypedIR.TypedExpr
typedExprAt analysis file sp = do
  typed <- analysisTyped analysis
  m <- moduleAt typed file
  find (sameSpan sp . TypedIR.teSpan) (typedExprs m)
  where
    sameSpan a b =
      (spanStartLine a, spanStartColumn a, spanEndLine a, spanEndColumn a)
        == (spanStartLine b, spanStartColumn b, spanEndLine b, spanEndColumn b)

ifHover :: Ast.Chunk -> Text -> SynToken -> [Ast.Exp] -> (Ast.Exp -> Maybe Types.Typ) -> Maybe Hover
ifHover ast src token exps typeOfExp =
  wholeIf <|> guardIf
  where
    wholeIf = do
      e <- pickSmallest Ast.expSpan
        [ e
        | e@(Ast.Exp sp (Ast.NIfThenElse {})) <- exps
        , rangeStart (rangeOfSpan src sp) == synPos token
        ]
      typ <- typeOfExp e
      pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (Ast.expSpan e)) }
    guardIf = do
      guardExp <- pickEarliest (rangeStart . rangeOfSpan src . Ast.expSpan)
        [ g
        | g <- guardExpressions ast
        , guardStart g >= synEnd token
        , posLine (synEnd token) == posLine (guardStart g)
        ]
      typ <- typeOfExp guardExp <|> Just Types.TBoolean
      pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (Ast.expSpan guardExp)) }
    guardStart g = rangeStart (rangeOfSpan src (Ast.expSpan g))

guardExpressions :: Ast.Chunk -> [Ast.Exp]
guardExpressions ast = concatMap guardsOf (astExpressions ast)
  where
    guardsOf (Ast.Exp _ node) = case node of
      Ast.NMatch _ clauses ->
        [ g | Ast.MatchClause _ (Just g) _ <- clauses ]
      Ast.NLiteral (Ast.LArray (Ast.ArrayComprehension _ gens)) ->
        [ g | Ast.ArrayGenerator _ _ (Just g) <- gens ]
      _ -> []

elseHover :: Text -> SynToken -> [Ast.Exp] -> (Ast.Exp -> Maybe Types.Typ) -> Maybe Hover
elseHover src token exps typeOfExp = do
  Ast.Exp _ (Ast.NIfThenElse _ _ el) <- pickSmallest Ast.expSpan
    [ e
    | e@(Ast.Exp _ (Ast.NIfThenElse _ _ el)) <- exps
    , withinPosition src (Ast.expSpan e) (synPos token)
    , synEnd token <= rangeStart (rangeOfSpan src (Ast.expSpan el))
    ]
  typ <- typeOfExp el
  pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (Ast.expSpan el)) }

thenHover :: Analysis -> FilePath -> Text -> SynToken -> [Ast.Exp]
  -> (Ast.Exp -> Maybe Types.Typ) -> (Ast.Block -> Maybe Types.Typ) -> Maybe Hover
thenHover analysis file src token exps typeOfExp typeOfBlock =
  branch <|> handlerThen
  where
    branch = do
      e@(Ast.Exp _ (Ast.NIfThenElse _ th _)) <- pickSmallest Ast.expSpan
        [ e
        | e@(Ast.Exp _ (Ast.NIfThenElse _ th _)) <- exps
        , withinPosition src (Ast.expSpan e) (synPos token)
        , synEnd token <= rangeStart (rangeOfSpan src (Ast.expSpan th))
        ]
      typ <- typeOfExp th
      pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (Ast.expSpan th)) }
    handlerThen = do
      (e, thenBlock) <- pickSmallest (\(exp, _) -> Ast.expSpan exp)
        [ (e, thenBlock)
        | e@(Ast.Exp _ (Ast.NUnder (Ast.Under _ handled clauses thenName thenBlock))) <- exps
        , thenName /= "."
        , withinPosition src (Ast.expSpan e) (synPos token)
        , let previousEnd = maximum
                (rangeEnd (rangeOfSpan src (astBlockSpan handled))
                  : [ rangeEnd (rangeOfSpan src (astBlockSpan body))
                    | Ast.HandlerClause _ _ body <- clauses ])
        , synPos token >= previousEnd
        , synEnd token <= rangeStart (rangeOfSpan src (astBlockSpan thenBlock))
        ]
      typ <- handlerThenType analysis file e <|> typeOfBlock thenBlock
      let endRange = case nextTokenAfter file src (synEnd token) of
            Just binder -> Range (synPos token) (synEnd binder)
            Nothing -> synRange token
      pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just endRange }

handlerThenType :: Analysis -> FilePath -> Ast.Exp -> Maybe Types.Typ
handlerThenType analysis file (Ast.Exp sp (Ast.NUnder _)) = do
  expr <- typedExprAt analysis file sp
  case TypedIR.teNode expr of
    TypedIR.TEHandleNode (TypedIR.Handler _ _ _ thenLam) _ ->
      Just (TypedIR.lArgT thenLam)
    _ -> Nothing
handlerThenType _ _ _ = Nothing

wholeLetUsing :: Text -> SynToken -> [Ast.Exp] -> (Ast.Exp -> Maybe Types.Typ) -> Maybe Hover
wholeLetUsing src token exps typeOfExp = do
  e <- pickSmallest Ast.expSpan
    [ e
    | e@(Ast.Exp _ node) <- exps
    , letUsingMatches token node
    , withinPosition src (Ast.expSpan e) (synPos token)
    ]
  typ <- typeOfExp e
  pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (Ast.expSpan e)) }

letUsingMatches :: SynToken -> Ast.ExpNode -> Bool
letUsingMatches token = \case
  Ast.NLet _ _ _ -> synText token `elem` ["let", "in"]
  Ast.NUsing _ _ _ -> synText token `elem` ["using", "in"]
  _ -> False

underHover :: Text -> SynToken -> [Ast.Exp] -> (Ast.Exp -> Maybe Types.Typ) -> Maybe Hover
underHover src token exps typeOfExp = do
  e <- pickSmallest Ast.expSpan
    [ e
    | e@(Ast.Exp _ (Ast.NUnder _)) <- exps
    , withinPosition src (Ast.expSpan e) (synPos token)
    ]
  typ <- typeOfExp e
  pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (Ast.expSpan e)) }

underToHover :: Text -> SynToken -> [Ast.Exp] -> (Ast.Block -> Maybe Types.Typ) -> Maybe Hover
underToHover src token exps typeOfBlock = do
  block <- pickSmallest (astBlockSpan . snd)
    [ (e, block)
    | e@(Ast.Exp _ (Ast.NUnder (Ast.Under _ block _ _ _))) <- exps
    , withinPosition src (Ast.expSpan e) (synPos token)
    , synEnd token <= rangeStart (rangeOfSpan src (astBlockSpan block))
    ]
  typ <- typeOfBlock (snd block)
  pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src (astBlockSpan (snd block))) }

arrowHover :: Text -> SynToken -> Ast.Chunk -> (Ast.Block -> Maybe Types.Typ) -> Maybe Hover
arrowHover src token ast typeOfBlock =
  matchArrow <|> handlerArrow
  where
    exps = astExpressions ast
    tokEnd = synEnd token
    bodyBlock block = do
      let sp = astBlockSpan block
      typ <- typeOfBlock block
      pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (rangeOfSpan src sp) }
    matchArrow = do
      Ast.Exp _ (Ast.NMatch _ clauses) <- pickSmallest Ast.expSpan
        [ e | e@(Ast.Exp _ (Ast.NMatch _ _)) <- exps
            , withinPosition src (Ast.expSpan e) (synPos token) ]
      block <- listToMaybe
        [ body
        | Ast.MatchClause _ _ body <- clauses
        , let sp = astBlockSpan body
        , tokEnd <= rangeStart (rangeOfSpan src sp)
        ]
      bodyBlock block
    handlerArrow = do
      Ast.Exp _ (Ast.NUnder (Ast.Under _ _ clauses thenName thenBlock)) <-
        pickSmallest Ast.expSpan
          [ e | e@(Ast.Exp _ (Ast.NUnder _)) <- exps
              , withinPosition src (Ast.expSpan e) (synPos token) ]
      let clauseBlock = listToMaybe
            [ body
            | Ast.HandlerClause _ _ body <- clauses
            , let sp = astBlockSpan body
            , tokEnd <= rangeStart (rangeOfSpan src sp)
            ]
          thenCandidates =
            [ thenBlock
            | thenName /= "."
            , let sp = astBlockSpan thenBlock
            , tokEnd <= rangeStart (rangeOfSpan src sp)
            ]
      block <- clauseBlock <|> listToMaybe thenCandidates
      bodyBlock block

astBlockSpan :: Ast.Block -> Span
astBlockSpan (Ast.Block stats result) =
  mergeSpans (map Ast.bsSpan stats <> [Ast.expSpan result])

handlerNameHover :: Analysis -> FilePath -> Text -> SynToken -> Ast.Chunk -> Maybe Hover
handlerNameHover analysis file src token ast = do
  toks <- tokensOf file src
  Ast.Exp underSpan (Ast.NUnder (Ast.Under (Ast.ECons effName _) _ clauses _ _)) <-
    pickSmallest Ast.expSpan
      [ e
      | e@(Ast.Exp sp (Ast.NUnder _)) <- astExpressions ast
      , withinPosition src sp (synPos token)
      ]
  let underRange = rangeOfSpan src underSpan
      blocks = map (\(Ast.HandlerClause _ _ body) -> rangeOfSpan src (astBlockSpan body)) clauses
      starts = rangeStart underRange : map rangeEnd blocks
      regions = zip blocks starts
      inHeader (blockRange, prevEnd) =
        synPos token >= prevEnd && synEnd token <= rangeStart blockRange
  (clause, blockRange, prevEnd) <- listToMaybe
    [ (clause, blockRange, prevEnd)
    | (clause, (blockRange, prevEnd)) <- zip clauses regions
    , inHeader (blockRange, prevEnd)
    ]
  let Ast.HandlerClause opName argNames _ = clause
      headerToks =
        [ t | t <- toks
            , synPos t >= prevEnd
            , synEnd t <= rangeStart blockRange ]
      arrowTok = find (\t -> synText t == "=>") headerToks
      beforeArrow = maybe headerToks
        (\arrow -> [ t | t <- headerToks, synEnd t <= synPos arrow ]) arrowTok
      pipeTok = pickLast (\t -> synText t == "|") beforeArrow
      nameToks = case pipeTok of
        Nothing -> beforeArrow
        Just pipe -> [ t | t <- beforeArrow, synPos t >= synEnd pipe ]
      nameOnly = [ t | t <- nameToks, synText t `notElem` ["|", "=>"] ]
      argCount = length argNames
      opToks = take (max 0 (length nameOnly - argCount)) nameOnly
      argToks = drop (max 0 (length nameOnly - argCount)) nameOnly
      here = synPos token
  if any ((== here) . synPos) opToks
    then do
      funct <- lookupEffectOp analysis effName opName
      pure (plainHover (Format.formatHoverCoreType (Types.TFunct funct))) { hoverRange = Just (synRange token) }
    else do
      index <- listToMaybe [ i | (i, t) <- zip [0 :: Int ..] argToks, synPos t == here ]
      typ <- typedHandlerArgType analysis file underSpan opName index
      pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just (synRange token) }
  where
    pickLast p xs = case filter p xs of
      [] -> Nothing
      ys -> Just (last ys)

lookupEffectOp :: Analysis -> Text -> Text -> Maybe Types.Funct
lookupEffectOp analysis effName opName =
  firstOf
    [ f
    | unit <- progUnits (analysisElaborated analysis)
    , (_, m) <- unitModules unit
    , stat <- modDecls m
    , f <- case stat of
        Types.SEffDef _ (Types.EffDef name _ ops _ _ _) _
          | name == effName ->
              [ f | (n, f) <- ops, n == opName ]
        Types.SForeignEffectDef _ def _ ->
          [ f | (n, _, f) <- Types.foreignEffectOps def
              , n == opName, Types.foreignEffectName def == effName ]
        _ -> []
    ]
  where
    firstOf [] = Nothing
    firstOf (x : _) = Just x

typedHandlerArgType :: Analysis -> FilePath -> Span -> Text -> Int -> Maybe Types.Typ
typedHandlerArgType analysis file underSpan opName index = do
  expr <- typedExprAt analysis file underSpan
  case TypedIR.teNode expr of
    TypedIR.TEHandleNode (TypedIR.Handler _ _ clauses _) _ -> do
      (_, lam, _, _) <- listToMaybe [ c | c@(n, _, _, _) <- clauses, n == opName ]
      Just (handlerArgType index lam)

handlerArgType :: Int -> TypedIR.Lambda -> Types.Typ
handlerArgType index lam
  | index <= 0 = TypedIR.lArgT lam
  | otherwise = case TypedIR.lBlock lam of
      (_, TypedIR.MkTypedExpr _ (TypedIR.TEXLambdaNode next)) ->
        handlerArgType (index - 1) next
      _ -> TypedIR.lArgT lam

patternHover :: Analysis -> FilePath -> Text -> SynToken -> Ast.Chunk -> Maybe Hover
patternHover analysis file src token ast =
  recordPatternFieldHover analysis file src token ast <|> do
  typed <- analysisTyped analysis
  m <- moduleAt typed file
  toks <- tokensOf file src
  let here = synPos token
      typedCandidates =
        [ (rangeOfSpan src sp, typ)
        | expr <- typedExprs m
        , (sp, typ) <- matchPatternsInExpr expr
        , containsPosition (rangeOfSpan src sp) here
        ]
      astCandidates =
        letPatternCandidates analysis file src toks ast here
          <> comprehensionPatternCandidates analysis file src toks m ast here
      allCandidates = typedCandidates <> astCandidates
  (range, typ) <- pickSmallestRange fst allCandidates
  pure (plainHover (Format.formatHoverCoreType typ)) { hoverRange = Just range }
  where
    matchPatternsInExpr expr = case TypedIR.teNode expr of
      TypedIR.TEMatchNode subject _ clauses ->
        let subjectType = either (const Nothing) Just (TypedIR.typeOfTypedExpr subject)
        in concat
          [ concatMap (patternCandidates subjectType) ps
          | TypedIR.TMatchClause ps _ _ <- clauses
          ]
      _ -> []

    patternCandidates expected p =
      let own = case patternType expected p of
            Just typ
              | allowed p -> [(TypedIR.tpSpan p, typ)]
            _ -> []
      in own <> childPatterns expected p

    allowed p = case TypedIR.tpNode p of
      TypedIR.TPCon name _ ->
        synText token /= last (T.splitOn "::" name)
      TypedIR.TPCast {} -> False
      TypedIR.TPValue _ -> False
      _ -> True

    childPatterns expected p = case TypedIR.tpNode p of
      TypedIR.TPArray ps tailP ->
        let elementType = case expected of
              Just (Types.TArray elemT _) -> Just elemT
              _ -> Nothing
        in concatMap (patternCandidates elementType) ps
             <> maybe [] (patternCandidates expected) tailP
      TypedIR.TPTuple ps ->
        let componentTypes = case expected of
              Just (Types.TPair l r _) -> [Just l, Just r]
              _ -> []
            expectedAt i = if i < length componentTypes then componentTypes !! i else Nothing
        in concat [ patternCandidates (expectedAt i) p' | (i, p') <- zip [0 :: Int ..] ps ]
      TypedIR.TPCon _ ps -> concatMap (patternCandidates Nothing) ps
      TypedIR.TPRecord fs _ ->
        concat
          [ patternCandidates fieldT p'
          | (_, name, _, p') <- fs
          , let fieldT = case expected of
                  Just (Types.TRecord props _) ->
                    Types.tTyp <$> find ((== name) . Types.tName) props
                  _ -> Nothing
          ]
      TypedIR.TPAs inner _ t _ -> patternCandidates (Just t) inner
      TypedIR.TPCast inner t -> patternCandidates (Just t) inner
      TypedIR.TPStarts l r ->
        patternCandidates (Just Types.TString) l
          <> patternCandidates (Just Types.TString) r
      TypedIR.TPEnds l r ->
        patternCandidates (Just Types.TString) l
          <> patternCandidates (Just Types.TString) r
      _ -> []

    patternType expected p = case TypedIR.tpNode p of
      TypedIR.TPInt _ -> Just Types.TInt
      TypedIR.TPFloat _ -> Just Types.TFloat
      TypedIR.TPString _ -> Just Types.TString
      TypedIR.TPBoolean _ -> Just Types.TBoolean
      TypedIR.TPNil -> Just Types.TNil
      TypedIR.TPName _ t _ -> Just t
      TypedIR.TPAs _ _ t _ -> Just t
      TypedIR.TPCast _ t -> Just t
      TypedIR.TPWildcard -> expected
      TypedIR.TPArray {} -> expected
      TypedIR.TPTuple {} -> expected
      TypedIR.TPCon {} -> expected
      TypedIR.TPRecord {} -> expected
      TypedIR.TPValue _ -> expected
      TypedIR.TPStarts {} -> Just Types.TString
      TypedIR.TPEnds {} -> Just Types.TString

-- | Hover on a field name inside a record pattern in @match@: the field's
--   declared type and documentation, as a field projection does, instead of
--   only the binder's type.  The pattern's expected type comes from the typed
--   match subject.
recordPatternFieldHover :: Analysis -> FilePath -> Text -> SynToken -> Ast.Chunk -> Maybe Hover
recordPatternFieldHover analysis file src token ast = do
  let here = synPos token
      candidates =
        [ (fsp, prop)
        | Ast.Exp sp (Ast.NMatch subject clauses) <- astExpressions ast
        , withinPosition src sp here
        , Just subjectExpr <- [typedExprAt analysis file (Ast.expSpan subject)]
        , Right subjectType <- [TypedIR.typeOfTypedExpr subjectExpr]
        , Ast.MatchClause patterns' _ _ <- clauses
        , p <- patterns'
        , (fsp, prop) <- recordPatternFields src here subjectType p
        ]
  (fsp, prop) <- listToMaybe candidates
  let path = normalise (T.unpack (spanFile (Types.tSpan prop)))
  pure Hover
    { hoverSignature = sourceFieldSignature analysis path prop
    , hoverDefinedIn = definedInFor analysis path
    , hoverDoc = Types.tDoc prop
    , hoverExamples = []
    , hoverSource = sourceLink analysis path (Types.tSpan prop)
    , hoverRange = Just (rangeOfSpan src fsp)
    }

recordPatternFields :: Text -> Position -> Types.Typ -> Ast.Pattern -> [(Span, Types.TRecordProp)]
recordPatternFields src here expected (Ast.MkPattern _ node) = case node of
  Ast.PRecord fields _ -> case expected of
    Types.TRecord props _ -> concatMap field fields
      where
        field (Ast.PatternField fsp name mp) =
          case find ((== name) . Types.tName) props of
            Nothing -> []
            Just prop ->
              [ (fsp, prop)
              | containsPosition (rangeOfSpan src fsp) here
              ]
                <> maybe [] (recordPatternFields src here (Types.tTyp prop)) mp
    _ -> []
  Ast.PParen inner -> recordPatternFields src here expected inner
  Ast.PAs inner _ -> recordPatternFields src here expected inner
  Ast.PCast inner _ -> recordPatternFields src here expected inner
  Ast.PArray ps tailP -> case expected of
    Types.TArray elemT _ ->
      concatMap (recordPatternFields src here elemT) ps
        <> maybe [] (recordPatternFields src here elemT) tailP
    _ -> []
  Ast.PTuple [l, r] -> case expected of
    Types.TPair leftT rightT _ ->
      recordPatternFields src here leftT l <> recordPatternFields src here rightT r
    _ -> []
  _ -> []

pickSmallestRange :: (a -> Range) -> [a] -> Maybe a
pickSmallestRange rangeOf = \case
  [] -> Nothing
  (x : xs) -> Just (foldl choose x xs)
  where
    choose a b
      | rangeSize (rangeOf b) < rangeSize (rangeOf a) = b
      | otherwise = a

sameSpan :: Span -> Span -> Bool
sameSpan a b =
  (spanStartLine a, spanStartColumn a, spanEndLine a, spanEndColumn a)
    == (spanStartLine b, spanStartColumn b, spanEndLine b, spanEndColumn b)

letPatternCandidates :: Analysis -> FilePath -> Text -> [SynToken] -> Ast.Chunk -> Position -> [(Range, Types.Typ)]
letPatternCandidates analysis file src toks ast here =
  concat
    [ [(synRange cursor, typ)]
    | Ast.Exp sp (Ast.NLet pattern' value _) <- astExpressions ast
    , containsPosition (rangeOfSpan src sp) here
    , Just letTok <- [find (\t -> synText t == "let" && synPos t == rangeStart (rangeOfSpan src sp)) toks]
    , let valueStart = rangeStart (rangeOfSpan src (Ast.expSpan value))
    , let regionToks =
            [ t | t <- toks
                , synPos t >= synEnd letTok
                , synEnd t <= valueStart
                , synText t /= "=" ]
    , let colonPos = case [ synPos t | t <- regionToks, synText t == ":" ] of
            (p : _) -> Just p
            [] -> Nothing
    , let patternToks = case colonPos of
            Just p -> [ t | t <- regionToks, synEnd t <= p ]
            Nothing -> regionToks
    , Just cursor <- [tokenInPosition here patternToks]
    , Just valueType <- [letValueTypeFor analysis file sp]
    , Just typ <- [letPatternHoverTypeAst pattern' (synText cursor) valueType]
    ]

letValueTypeFor :: Analysis -> FilePath -> Span -> Maybe Types.Typ
letValueTypeFor analysis file expSpan = do
  expr <- typedExprAt analysis file expSpan
  case TypedIR.teNode expr of
    TypedIR.TELetNode _ bound _ ->
      either (const Nothing) Just (TypedIR.typeOfTypedExpr bound)
    _ -> Nothing

letPatternHoverTypeAst :: Ast.LetPattern -> Text -> Types.Typ -> Maybe Types.Typ
letPatternHoverTypeAst pattern' tokenText whole =
  case lookupLetPatternNameAst pattern' tokenText whole of
    Just typ -> Just typ
    Nothing
      | tokenText `elem` ["_", "()", "(", ")", ",", "#{", "}", ";"] -> Just whole
      | otherwise -> Nothing

lookupLetPatternNameAst :: Ast.LetPattern -> Text -> Types.Typ -> Maybe Types.Typ
lookupLetPatternNameAst pattern' wanted whole = case pattern' of
  Ast.LPParam (Ast.LambdaParam name _) | name == wanted -> Just whole
  Ast.LPRec (Ast.LambdaParam name _) | name == wanted -> Just whole
  Ast.LPATom atom -> lookupAtomNameAst atom wanted whole
  _ -> Nothing

lookupAtomNameAst :: Ast.AtomLetPattern -> Text -> Types.Typ -> Maybe Types.Typ
lookupAtomNameAst atom wanted whole = case atom of
  Ast.ALPPair l r ->
    let (leftT, rightT) = pairComponentTypes whole
    in lookupLetPatternNameAst l wanted (maybe whole id leftT)
         <|> lookupLetPatternNameAst r wanted (maybe whole id rightT)
  Ast.ALPParen inner -> lookupLetPatternNameAst inner wanted whole
  Ast.ALPRecord props -> firstJust (map prop props)
  _ -> Nothing
  where
    prop (Ast.AtomLetPatternRecordProp _ (Ast.LambdaParam name _) nested) =
      do
        field <- recordFieldTypes whole name
        if name == wanted
          then Just field
          else do
            inner <- nested
            lookupAtomNameAst inner wanted field
    firstJust [] = Nothing
    firstJust (x : xs) = x <|> firstJust xs

pairComponentTypes :: Types.Typ -> (Maybe Types.Typ, Maybe Types.Typ)
pairComponentTypes = \case
  Types.TPair l r _ -> (Just l, Just r)
  _ -> (Nothing, Nothing)

recordFieldTypes :: Types.Typ -> Text -> Maybe Types.Typ
recordFieldTypes typ name = case typ of
  Types.TRecord props _ ->
    Types.tTyp <$> find ((name ==) . Types.tName) props
  _ -> Nothing

comprehensionPatternCandidates :: Analysis -> FilePath -> Text -> [SynToken] -> TypedIR.Chunk -> Ast.Chunk -> Position -> [(Range, Types.Typ)]
comprehensionPatternCandidates _ _ src toks typed ast here =
  concat
    [ [(synRange cursor, typ)]
    | Ast.Exp sp (Ast.NLiteral (Ast.LArray (Ast.ArrayComprehension _ gens))) <- astExpressions ast
    , containsPosition (rangeOfSpan src sp) here
    , Ast.ArrayGenerator pattern' source _ <- gens
    , let expStart = rangeStart (rangeOfSpan src sp)
          sourceStart = rangeStart (rangeOfSpan src (Ast.expSpan source))
    , Just inTok <- [pickLastByStart (\t -> synText t == "in"
                        && synEnd t <= sourceStart && synPos t >= expStart) toks]
    , Just pipeTok <- [pickLastByStart (\t -> synText t == "|"
                        && synPos t >= expStart && synEnd t <= synPos inTok) toks]
    , let patternToks =
            [ t | t <- toks
                , synPos t >= synEnd pipeTok
                , synEnd t <= synPos inTok ]
    , Just cursor <- [tokenInPosition here patternToks]
    , Just sourceType <- [typedComprehensionSourceType typed (Ast.expSpan source)]
    , let elementType = case sourceType of
            Types.TArray element _ -> element
            other -> other
    , Just typ <- [letPatternHoverTypeAst pattern' (synText cursor) elementType]
    ]

pickLastByStart :: (SynToken -> Bool) -> [SynToken] -> Maybe SynToken
pickLastByStart p toks = case filter p toks of
  [] -> Nothing
  matches -> Just (foldl choose (head matches) (tail matches))
  where
    choose a b
      | synPos b >= synPos a = b
      | otherwise = a

typedComprehensionSourceType :: TypedIR.Chunk -> Span -> Maybe Types.Typ
typedComprehensionSourceType typed sourceSpan =
  listToMaybe
    [ typ
    | expr <- typedExprs typed
    , TypedIR.TEComprehensionNode gens _ _ <- [TypedIR.teNode expr]
    , TypedIR.TComprehensionGenerator _ source _ <- gens
    , sameSpan (TypedIR.teSpan source) sourceSpan
    , Right typ <- [TypedIR.typeOfTypedExpr source]
    ]

hoverAt :: Analysis -> FilePath -> Position -> Maybe Hover
hoverAt analysis file position =
  (moduleNameHover analysis file position <|>
    syntaxHover analysis file position <|>
    case occurrenceAtCursor analysis file position of
      Just occurrence ->
        case R.occurrenceSymbol occurrence of
          R.Local {} -> hoverLocalOccurrence analysis file position occurrence
          _ ->
            -- The name of a declaration or an import is best described by its
            -- declared scheme, not by the type the checker instantiated at this
            -- particular use: `id` is `forall T. T -> T` even though the use
            -- here picked `Int`.  A builtin type comes first: `std.text`
            -- re-exports `Bytes` as an alias, but the elaborator reads the
            -- spelling as the native byte string, so its description fits the
            -- use better than "type Bytes" does.
            fmap (\hover -> hover {hoverRange = occurrenceRange occurrence})
              (builtinHover analysis file position
                <|> hoverOccurrence analysis occurrence
                <|> hoverName analysis file position
                <|> hoverTyped analysis file position)
      Nothing -> do
        src <- sourceFor analysis file
        -- A keyword or a delimiter is not an expression.  Without this guard
        -- the fallback below finds the nearest typed expression that contains
        -- the cursor, so hovering over `handle`, `then` or `|` highlighted the
        -- whole handler.  Literal keywords stay hoverable: `true` and `false`
        -- are values.
        guard (not (ignorableAt src position))
        case R.nameTokenAt file src position of
          Just token -> do
            let tokenRange = rangeOfSpan src (R.nameTokenSpan token)
            hover <- hoverName analysis file position
              <|> typedNameAt analysis file position tokenRange
            pure hover {hoverRange = Just tokenRange}
          Nothing -> hoverTyped analysis file position <|> hoverName analysis file position)
    <|> builtinHover analysis file position
  where
    occurrenceRange occurrence = do
      src <- sourceFor analysis (occurrenceFile occurrence)
      pure (rangeOfSpan src (R.occurrenceSpan occurrence))

-- | Hover for a type or effect the language provides.
--
--   A built-in mostly has no declaration and no typed expression of its own:
--   it is a spelling the elaborator understands, which is why the lookups
--   above miss it.  The guide's one-line description is the useful answer
--   here.  A local binder of the same spelling still wins, because it is a
--   value the reader introduced, not the type.
--
--   `Nil` is left out.  It is the list constructor as well as the unit type,
--   and in a value position the constructor's own hover is the right answer.
builtinHover :: Analysis -> FilePath -> Position -> Maybe Hover
builtinHover analysis file position = do
  src <- sourceFor analysis file
  token <- R.nameTokenAt file src position
  let name = R.nameTokenText token
  guard (name /= "Nil")
  text <- BuiltinNames.description name
  pure Hover
    { hoverSignature = name
    , hoverDefinedIn = Just "builtins"
    , hoverDoc = Just text
    , hoverExamples = []
    , hoverSource = Nothing
    , hoverRange = Just (rangeOfSpan src (R.nameTokenSpan token))
    }

-- | Is the cursor on a keyword or on punctuation that is not a value?
--
--   The typed-expression fallback answers for any position inside an
--   expression, which is right for a name or a literal but wrong for the
--   keyword of a form: every position between `handle` and the end of the
--   handler would report the type of the whole handler.  Keywords are not
--   values; `true` and `false` are the exception, because the lexer spells the
--   boolean literals as keywords too.
ignorableAt :: Text -> Position -> Bool
ignorableAt src position =
  case identifierAt src position of
    Nothing -> False
    Just (_, name)
      | name == "true" || name == "false" -> False
      | reservedWord name -> True
      | name `elem` delimiters -> True
      | otherwise -> False
  where
    -- A word-like spelling that the lexer does not accept as a name is a
    -- reserved word.  A digit string is a literal, not a keyword.
    reservedWord name = case T.uncons name of
      Just (c, _) | isAlpha c || c == '_' -> not (R.validName name)
      _ -> False

    delimiters =
      [ "|", "=>", "->", "<-", "|->", "<-|", "==>", "=", ":=", "::", "..." ]

-- | Hover on a module's own name.
--
--   The header is not a declaration, but it writes an ordinary name, so the
--   local lookup used to find a declaration of the same spelling: `module
--   Either` showed the `enum Either`, and go to definition jumped there.  The
--   first name token in the header is the module name; an export list may
--   spell the same word again a line later.
moduleNameHover :: Analysis -> FilePath -> Position -> Maybe Hover
moduleNameHover analysis file position = do
  src <- sourceFor analysis file
  m <- moduleAt (analysisElaborated analysis) file
  let header = modHeader m
      headerRange = rangeOfSpan src (mhSpan header)
      name = mhName header
  token <- R.nameTokenAt file src position
  guard (R.nameTokenText token == name)
  first <- R.nameTokenInRange file src name headerRange
  guard (R.nameTokenSpan first == R.nameTokenSpan token)
  pure Hover
    { hoverSignature = "module " <> name
    , hoverDefinedIn = fmap (\(pkg, version) -> pkg <> " " <> version) (packageInfoPath file)
    , hoverDoc = mhDoc header
    , hoverExamples = []
    , hoverSource = sourceLink analysis file (mhSpan header)
    , hoverRange = Just (rangeOfSpan src (R.nameTokenSpan token))
    }

-- | Hover for a local binder or a use of one.
--
--   A local name shadows whatever the same spelling means at the top level, so
--   the answer must come from the occurrence table rather than from the
--   module's resolved imports.  A use has a typed expression of its own; a
--   binder does not, because the typed IR stores the parameter name without a
--   span.  For a binder, borrow the type from the first use of the same binder
--   in the typed program, and show it on the binder token.
hoverLocalOccurrence :: Analysis -> FilePath -> Position -> R.Occurrence -> Maybe Hover
hoverLocalOccurrence analysis file position occurrence =
  case R.occurrenceSymbol occurrence of
    R.Local {} ->
      let here = rangeAt file (R.occurrenceSpan occurrence)
          typedHere = hoverTyped analysis file position
          fromUse = do
            use <- listToMaybe
              [ other
              | other <- R.occurrencesOf (R.occurrenceSymbol occurrence) (allOccurrences analysis)
              , not (R.occurrenceDefinition other)
              ]
            src <- sourceFor analysis (occurrenceFile use)
            let start = rangeStart (rangeOfSpan src (R.occurrenceSpan use))
            hover <- hoverTyped analysis (occurrenceFile use) start
            pure hover {hoverRange = here}
          -- A binder is described by what binds it, not by the type of a use:
          -- the typed use stores the metavariable the checker started from,
          -- while the declaration settled on a type.
          fromBinding = do
            binder <- find R.occurrenceDefinition
              (R.occurrencesOf (R.occurrenceSymbol occurrence) (allOccurrences analysis))
            typ <- declaredBinderType analysis occurrence
              <|> binderBindType analysis binder
              <|> binderLetType analysis binder
              <|> binderLambdaType analysis binder
            here' <- here
            pure (plainHover (Format.formatHoverCoreType typ)) {hoverRange = Just here'}
      in if R.occurrenceDefinition occurrence
           then fromBinding <|> fromUse <|> typedHere
           else fromBinding <|> typedHere <|> fromUse
    _ -> Nothing
  where
    rangeAt path span' = do
      src <- sourceFor analysis path
      pure (rangeOfSpan src span')

-- | The type a lambda gives its parameter.
--
--   A handler clause is a lambda, and so is every `{x = ...}`.  A binder has no
--   typed expression of its own, so the type comes from the lambda that binds
--   it.  A clause lambda has no span of its own; its body identifies it, and
--   every use of the binder is in that body.
binderLambdaType :: Analysis -> R.Occurrence -> Maybe Types.Typ
binderLambdaType analysis occurrence = do
  typed <- analysisTyped analysis
  m <- moduleAt typed (occurrenceFile occurrence)
  let name = R.occurrenceText occurrence
      binderSpan = R.occurrenceSpan occurrence
      uses =
        [ R.occurrenceSpan use
        | use <- R.occurrencesOf (R.occurrenceSymbol occurrence) (allOccurrences analysis)
        , not (R.occurrenceDefinition use)
        ]
      matches =
        [ typ
        | (lam, region) <- typedLambdaRegions m
        , withinSpan region binderSpan || any (withinSpan region) uses
        , Just typ <- [lambdaParamType name lam]
        ]
  case matches of
    [] -> Nothing
    _ -> Just (last matches)

-- | The type a curried lambda gives one of its parameters.
--
--   `{a b = body}` is two lambdas: the outer binds `a` and its body is the
--   inner one.  A parameter with another spelling belongs to a lambda nested in
--   the body, not to this chain.
lambdaParamType :: Text -> TypedIR.Lambda -> Maybe Types.Typ
lambdaParamType name lam
  | TypedIR.lArg lam == name = Just (TypedIR.lArgT lam)
  | otherwise = case TypedIR.lBlock lam of
      ([], body) -> case TypedIR.teNode body of
        TypedIR.TEXLambdaNode inner -> lambdaParamType name inner
        _ -> Nothing
      _ -> Nothing

-- | Every lambda in a module, with the region a binder can be found in.
--
--   An ordinary lambda is its own typed expression.  A handler clause and its
--   `then` are lambdas the typed IR keeps in the handler, not as expressions;
--   their region is the body, which contains every use of their parameter.
typedLambdaRegions :: TypedIR.Chunk -> [(TypedIR.Lambda, Span)]
typedLambdaRegions m =
  [ (lam, TypedIR.teSpan expr)
  | expr <- typedExprs m
  , TypedIR.TEXLambdaNode lam <- [TypedIR.teNode expr]
  ]
    <> [ (lam, TypedIR.blockSpan (TypedIR.lBlock lam))
       | expr <- typedExprs m
       , TypedIR.TEHandleNode (TypedIR.Handler _ _ clauses _) _ <- [TypedIR.teNode expr]
       , (_, lam, _, _) <- clauses
       ]
    <> [ (thenLam, TypedIR.blockSpan (TypedIR.lBlock thenLam))
       | expr <- typedExprs m
       , TypedIR.TEHandleNode (TypedIR.Handler _ _ _ thenLam) _ <- [TypedIR.teNode expr]
       ]

-- | The declared type of the parameter an occurrence belongs to.
--
--   The occurrence may be the binder itself or any use of it.  The argument
--   list belongs to the binder, so the search starts from the definition
--   occurrence of the same symbol rather than from the use, whose span is in
--   the body and would not look like a parameter.
declaredBinderType :: Analysis -> R.Occurrence -> Maybe Types.Typ
declaredBinderType analysis occurrence = do
  binder <- find R.occurrenceDefinition
    (R.occurrencesOf (R.occurrenceSymbol occurrence) (allOccurrences analysis))
  binderDeclType analysis binder

-- | The settled type of a local binder, from any occurrence of it.  A token
--   layer asks this to tell a name that holds a function from one that holds a
--   value; hover uses the same helpers one at a time.
localBinderType :: Analysis -> R.Occurrence -> Maybe Types.Typ
localBinderType analysis occurrence = do
  binder <- find R.occurrenceDefinition
    (R.occurrencesOf (R.occurrenceSymbol occurrence) (allOccurrences analysis))
  declaredBinderType analysis binder
    <|> binderBindType analysis binder
    <|> binderLetType analysis binder
    <|> binderLambdaType analysis binder

-- | The declared type of a top-level function parameter, when the binder is one.
--
--   This is the fallback for a parameter the body never uses: there is no
--   typed use to borrow the type from, but the elaborated declaration still
--   records the parameter list.  The position has to be outside the body,
--   because a @let@ inside the body may reuse the parameter's spelling.
binderDeclType :: Analysis -> R.Occurrence -> Maybe Types.Typ
binderDeclType analysis occurrence = do
  m <- moduleAt (analysisElaborated analysis) (occurrenceFile occurrence)
  let binderSpan = R.occurrenceSpan occurrence
      binderStart = spanStartOf binderSpan
  firstOf
    [ typ
    | Types.SFunctDef defSpan decl _ <- modDecls m
    , withinSpan defSpan binderSpan
    , binderStart < spanStartOf (Types.blockSpan (Types.fBlock decl))
    , Just typ <- [lookup (R.occurrenceText occurrence) (Types.fArgs decl)]
    ]
  where
    firstOf [] = Nothing
    firstOf (x : _) = Just x

-- | The type a block binding gives its name, from the typed statement.
--
--   A @val@ or @var@ that nothing later uses has no typed use to borrow from,
--   and it is not a function parameter, so both other sources are empty.  The
--   typed statement still records the bound expression, and its type is the
--   binder's type.
binderBindType :: Analysis -> R.Occurrence -> Maybe Types.Typ
binderBindType analysis occurrence = do
  typed <- analysisTyped analysis
  m <- moduleAt typed (occurrenceFile occurrence)
  let binderSpan = R.occurrenceSpan occurrence
  firstOf
    [ typ
    | stat <- typedStats m
    , withinSpan (TypedIR.tStatSpan stat) binderSpan
    , TypedIR.BindNode _ _ name expr <- [TypedIR.tStatNode stat]
    , name == R.occurrenceText occurrence
    , Right typ <- [TypedIR.typeOfTypedExpr expr]
    ]
  where
    firstOf [] = Nothing
    firstOf (x : _) = Just x

-- | The type a @let@ binding gives a simple name, when nothing uses it.
binderLetType :: Analysis -> R.Occurrence -> Maybe Types.Typ
binderLetType analysis occurrence = do
  typed <- analysisTyped analysis
  m <- moduleAt typed (occurrenceFile occurrence)
  let binderSpan = R.occurrenceSpan occurrence
      wanted = R.occurrenceText occurrence
  firstOf
    [ typ
    | expr <- typedExprs m
    , let TypedIR.MkTypedExpr sp node = expr
    , withinSpan sp binderSpan
    , TypedIR.TELetNode pattern' bound _ <- [node]
    , name <- letPatternBoundName pattern'
    , name == wanted
    , Right typ <- [TypedIR.typeOfTypedExpr bound]
    ]
  where
    firstOf [] = Nothing
    firstOf (x : _) = Just x
    letPatternBoundName = \case
      Types.LPParam (Types.LambdaParam name _) -> [name]
      Types.LPRec (Types.LambdaParam name _) -> [name]
      _ -> []

spanStartOf :: Span -> (Int, Int)
spanStartOf sp = (spanStartLine sp, spanStartColumn sp)

withinSpan :: Span -> Span -> Bool
withinSpan outer inner =
  spanStartOf outer <= spanStartOf inner
    && (spanEndLine inner, spanEndColumn inner)
         <= (spanEndLine outer, spanEndColumn outer)

hoverTyped :: Analysis -> FilePath -> Position -> Maybe Hover
hoverTyped analysis file position = do
  typed <- analysisTyped analysis
  src <- sourceFor analysis file
  m <- moduleAt typed file
  (expr, range) <- smallestContaining src position (typedExprs m)
  typ <- either (const Nothing) Just (TypedIR.typeOfTypedExpr expr)
  pure (plainHover (Format.formatHoverCoreType typ)) {hoverRange = Just range}

-- | Hover for a name token nothing resolved, such as a record field or the
--   operation of a handler clause.
--
--   The typed-expression fallback answers for any position inside an
--   expression, so on `ask` in a clause it reported the type of the whole
--   `under` expression.  A name token can borrow a type only from an
--   expression that is the token itself.  A record field is the one exception:
--   `s@a` is one expression whose right edge is the field's token.
typedNameAt :: Analysis -> FilePath -> Position -> Range -> Maybe Hover
typedNameAt analysis file position tokenRange = do
  typed <- analysisTyped analysis
  src <- sourceFor analysis file
  m <- moduleAt typed file
  (expr, range) <- smallestContainingMatching src position (typedExprs m) ownsToken
  typ <- either (const Nothing) Just (TypedIR.typeOfTypedExpr expr)
  pure (plainHover (Format.formatHoverCoreType typ)) {hoverRange = Just range}
  where
    ownsToken expr range =
      rangeStart range == rangeStart tokenRange
        || (isPropAccess expr && rangeEnd range == rangeEnd tokenRange)

    isPropAccess (TypedIR.MkTypedExpr _ node) = case node of
      TypedIR.TEPropAccessNode {} -> True
      _ -> False

-- | 'smallestContaining', restricted to expressions the caller accepts.
smallestContainingMatching
  :: Text -> Position -> [TypedIR.TypedExpr]
  -> (TypedIR.TypedExpr -> Range -> Bool)
  -> Maybe (TypedIR.TypedExpr, Range)
smallestContainingMatching src position exprs accepts =
  case hits of
    [] -> Nothing
    _  -> Just (last (filter ((== smallest) . rangeSize . snd) hits))
  where
    hits =
      [ (expr, range)
      | expr <- exprs
      , let sp = TypedIR.teSpan expr
      , not (isNoSpan sp)
      , let range = rangeOfSpan src sp
      , containsPosition range position
      , accepts expr range
      ]
    smallest = minimum (map (rangeSize . snd) hits)

-- | The innermost typed expression that contains the position.
--
--   When two expressions share the smallest range, the later one wins.  The
--   typed walk is pre-order, so the later expression is the deeper one: an
--   infix application gives its partially applied operator the left operand's
--   span, and the operand itself follows it.
smallestContaining :: Text -> Position -> [TypedIR.TypedExpr] -> Maybe (TypedIR.TypedExpr, Range)
smallestContaining src position exprs =
  case hits of
    [] -> Nothing
    _  -> Just (last (filter ((== smallest) . rangeSize . snd) hits))
  where
    hits =
      [ (expr, range)
      | expr <- exprs
      , let sp = TypedIR.teSpan expr
      , not (isNoSpan sp)
      , let range = rangeOfSpan src sp
      , containsPosition range position
      ]
    smallest = minimum (map (rangeSize . snd) hits)

rangeSize :: Range -> (Int, Int)
rangeSize (Range (Position l1 c1) (Position l2 c2)) = (l2 - l1, c2 - c1)

typedExprs :: TypedIR.Chunk -> [TypedIR.TypedExpr]
typedExprs (Module _ stats) = concatMap typedStat stats

typedStat :: TypedIR.TopLevelStat -> [TypedIR.TypedExpr]
typedStat = \case
  TypedIR.SFunctDef d -> typedBlock (TypedIR.fBlock d)
  TypedIR.SConstDef d -> typedExpr (TypedIR.tcExpr d)
  _ -> []

typedBlock :: TypedIR.Block -> [TypedIR.TypedExpr]
typedBlock (stats, result) = concatMap typedStatExpr stats <> typedExpr result

typedStatExpr :: TypedIR.Stat -> [TypedIR.TypedExpr]
typedStatExpr (TypedIR.MkStat _ node) = case node of
  TypedIR.BindNode _ _ _ expr -> typedExpr expr
  TypedIR.RebindNode _ _ expr -> typedExpr expr
  TypedIR.ExprNode expr -> typedExpr expr

typedExpr :: TypedIR.TypedExpr -> [TypedIR.TypedExpr]
typedExpr expr@(TypedIR.MkTypedExpr _ node) = expr : case node of
  TypedIR.TEArrayNode _ _ es -> concatMap typedExpr es
  TypedIR.TEPairNode _ a b -> typedExpr a <> typedExpr b
  TypedIR.TERangeNode _ s st b -> typedExpr s <> typedExpr st <> typedExpr b
  TypedIR.TEArraySpreadNode _ _ es -> concatMap entryExpr es
    where
      entryExpr (TypedIR.TAEElem e) = typedExpr e
      entryExpr (TypedIR.TAESpread e) = typedExpr e
  TypedIR.TEComprehensionNode gens element _ ->
    concatMap genExpr gens <> typedExpr element
    where
      genExpr (TypedIR.TComprehensionGenerator _ source guard) =
        typedExpr source <> maybe [] typedExpr guard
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
  TypedIR.TEUsingNode _ a b _ -> typedExpr a <> typedExpr b
  TypedIR.TEPropAccessNode x _ _ -> typedExpr x
  TypedIR.TEIfElseNode c t f -> typedExpr c <> typedExpr t <> typedExpr f
  TypedIR.TEAnnotNode x _ -> typedExpr x
  TypedIR.TEWithNode x _ _ -> typedExpr x
  TypedIR.TECoerceNode x _ _ -> typedExpr x
  TypedIR.TEMatchNode subject _ clauses ->
    typedExpr subject
      <> concatMap (\(TypedIR.TMatchClause _ guardExpr block) ->
            maybe [] typedExpr guardExpr <> typedBlock block) clauses
  _ -> []

-- | Every statement in the typed program, including the ones inside a block
--   expression, a lambda, a handler clause or a @match@ arm.
typedStats :: TypedIR.Chunk -> [TypedIR.Stat]
typedStats = concatMap fst . typedBlocks

typedBlocks :: TypedIR.Chunk -> [TypedIR.Block]
typedBlocks (Module _ stats) = concatMap top stats
  where
    top = \case
      TypedIR.SFunctDef d -> blockAndNested (TypedIR.fBlock d)
      TypedIR.SConstDef d -> exprBlocks (TypedIR.tcExpr d)
      _ -> []

    blockAndNested block@(stats', result) =
      block : (concatMap (exprBlocks . statExpr) stats' <> exprBlocks result)

    statExpr (TypedIR.MkStat _ node) = case node of
      TypedIR.BindNode _ _ _ expr -> expr
      TypedIR.RebindNode _ _ expr -> expr
      TypedIR.ExprNode expr -> expr

    exprBlocks (TypedIR.MkTypedExpr _ node) = case node of
      TypedIR.TEArrayNode _ _ es -> concatMap exprBlocks es
      TypedIR.TEPairNode _ a b -> exprBlocks a <> exprBlocks b
      TypedIR.TERangeNode _ s st b -> exprBlocks s <> exprBlocks st <> exprBlocks b
      TypedIR.TEArraySpreadNode _ _ es -> concatMap entryBlocks es
        where
          entryBlocks (TypedIR.TAEElem e) = exprBlocks e
          entryBlocks (TypedIR.TAESpread e) = exprBlocks e
      TypedIR.TEComprehensionNode gens element _ ->
        concatMap genBlocks gens <> exprBlocks element
        where
          genBlocks (TypedIR.TComprehensionGenerator _ source guard) =
            exprBlocks source <> maybe [] exprBlocks guard
      TypedIR.TEXLambdaNode lam -> blockAndNested (TypedIR.lBlock lam)
      TypedIR.TENLambdaNode _ -> []
      TypedIR.TEApplyNode f x -> exprBlocks f <> exprBlocks x
      TypedIR.TERecordNode parent props _ ->
        maybe [] exprBlocks parent <> concatMap (exprBlocks . TypedIR.terExpr) props
      TypedIR.TEHandleNode (TypedIR.Handler _ block clauses thenLam) _ ->
        blockAndNested block
          <> concatMap (\(_, lam, _, _) -> blockAndNested (TypedIR.lBlock lam)) clauses
          <> blockAndNested (TypedIR.lBlock thenLam)
      TypedIR.TEParenNode block -> blockAndNested block
      TypedIR.TEResumeNode x _ -> exprBlocks x
      TypedIR.TELetNode _ a b -> exprBlocks a <> exprBlocks b
      TypedIR.TEUsingNode _ a b _ -> exprBlocks a <> exprBlocks b
      TypedIR.TEPropAccessNode x _ _ -> exprBlocks x
      TypedIR.TEIfElseNode c t f -> exprBlocks c <> exprBlocks t <> exprBlocks f
      TypedIR.TEAnnotNode x _ -> exprBlocks x
      TypedIR.TEWithNode x _ _ -> exprBlocks x
      TypedIR.TECoerceNode x _ _ -> exprBlocks x
      TypedIR.TEMatchNode subject _ clauses ->
        exprBlocks subject
          <> concatMap (\(TypedIR.TMatchClause _ guardExpr block) ->
                maybe [] exprBlocks guardExpr <> blockAndNested block) clauses
      _ -> []

hoverName :: Analysis -> FilePath -> Position -> Maybe Hover
hoverName analysis file position = do
  src <- sourceFor analysis file
  -- Only a lexer name token is a name.  A word inside a comment or a string is
  -- part of that comment or string, even when it spells a function's name.
  _ <- R.nameTokenAt file src position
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

-- | Hover for a resolved top-level name.  The occurrence table knows which
--   declaration a spelling points at, which matters when a module both declares
--   a name and imports another declaration of that name, or writes an import
--   entry for a name it also declares.  Re-resolving the spelling locally would
--   pick the local declaration for both.
hoverOccurrence :: Analysis -> R.Occurrence -> Maybe Hover
hoverOccurrence analysis occurrence = case R.occurrenceSymbol occurrence of
  R.TopLevel path name kind -> hoverTopLevel analysis path name kind
  R.Constructor path name -> hoverConstructor analysis path name
  R.Field path shape name -> hoverField analysis path shape name
  R.EffectOp path effectName opName -> hoverEffectOp analysis path effectName opName
  R.Native moduleName name -> hoverOrigin analysis (FromNative moduleName) name
  _ -> Nothing

hoverTopLevel :: Analysis -> FilePath -> Text -> DeclKind -> Maybe Hover
hoverTopLevel analysis path name kind = do
  m <- moduleAt (analysisElaborated analysis) path
  decl <- find (\d -> declName d == name && declKind d == kind) (declsOf m)
  src <- sourceFor analysis path
  pure Hover
    { hoverSignature = textForDecl analysis path decl
    , hoverDefinedIn = definedInFor analysis path
    , hoverDoc = declDoc analysis path decl
    , hoverExamples = []
    , hoverSource = sourceLink analysis path (declSpan decl)
    , hoverRange = Just (rangeOfSpan src (declSpan decl))
    }

hoverLocal :: Analysis -> FilePath -> Text -> Module Types.TopLevelStat -> Maybe Hover
hoverLocal analysis file name m =
  case find ((name ==) . declName) (declsOf m) of
    Just decl -> Just Hover
      { hoverSignature = textForDecl analysis file decl
      , hoverDefinedIn = definedInFor analysis file
      , hoverDoc = declDoc analysis file decl
      , hoverExamples = []
      , hoverSource = sourceLink analysis file (declSpan decl)
      , hoverRange = sourceFor analysis file >>= \src ->
          Just (rangeOfSpan src (declSpan decl))
      }
    Nothing -> Nothing

textForDecl :: Analysis -> FilePath -> Decl -> Text
textForDecl analysis file decl =
    fromMaybe fallback (sourceSignature analysis file decl)
  where
    fallback = case declKind decl of
      KindFunct -> maybe (declName decl) id (valueHoverSchemeText (analysisElaborated analysis) file (declName decl))
      KindVal -> maybe (declName decl) id (valueHoverSchemeText (analysisElaborated analysis) file (declName decl))
      KindType -> maybe ("type " <> declName decl) id (prettyDecl file)
      KindEffect -> maybe "effect" id (prettyDecl file)
      KindRow -> maybe "row" id (prettyDecl file)
      KindEnum -> maybe "enum" id (prettyDecl file)
    prettyDecl path = do
      m <- moduleAt (analysisElaborated analysis) path
      stat <- find (declaresDecl decl) (modDecls m)
      pure (pretty stat)

valueHoverSchemeText :: Program Types.TopLevelStat -> FilePath -> Text -> Maybe Text
valueHoverSchemeText program file name = do
  face <- interfaceAt program file
  scheme <- Map.lookup name (inValues face)
  pure (hoverSchemeText scheme)

hoverSchemeText :: Types.TypeScheme -> Text
hoverSchemeText (Types.Scheme ts es rs _ _ typ) =
  Format.formatHoverCoreType (Types.TForall ts es rs Map.empty Map.empty typ)

sourceChunkFor :: Analysis -> FilePath -> Maybe Ast.Chunk
sourceChunkFor analysis file = do
  src <- sourceFor analysis file
  either (const Nothing) Just (P.parseFromTextNamed file P.chunk src)

-- | The signature of a declaration in the source spelling, which keeps the
--   local type aliases the elaborator has already expanded.  A function is
--   printed as a type scheme: the quantifier comes from the elaborated scheme
--   (including implicit variables) and the parameter/result types come from
--   the parsed source.  A value keeps its annotated type; every other
--   declaration is its source declaration.
sourceSignature :: Analysis -> FilePath -> Decl -> Maybe Text
sourceSignature analysis file decl = do
  chunk <- sourceChunkFor analysis file
  let Module _ stats = chunk
  stat <- find (\s -> Ast.topLevelName s == declName decl
                    && Ast.declKindOf s == declKind decl) stats
  case stat of
    Ast.FunctDef _ name _ _ args row ret _ _ -> do
      scheme <- Map.lookup name . inValues =<< interfaceAt (analysisElaborated analysis) file
      pure (Format.formatHoverType (sourceSchemeType scheme args row ret))
    Ast.ConstDef _ _ typ _ _ -> Just (Format.formatHoverType typ)
    _ -> Just (Format.formatHoverDeclaration stat)

sourceSchemeType :: Types.TypeScheme -> [Ast.FunctArg] -> Maybe Ast.EffRow -> Ast.Typ -> Ast.Typ
sourceSchemeType (Types.Scheme ts es rs _ _ _) args row ret =
  let body = sourceFunctType args row ret
      tps = Ast.TypeParams (map Types.tasteDisplay ts)
      eps = Ast.EffParams (map Types.tasteDisplay es) (map Types.tasteDisplay rs)
  in if null ts && null es && null rs
       then body
       else Ast.TForall tps eps body

sourceFunctType :: [Ast.FunctArg] -> Maybe Ast.EffRow -> Ast.Typ -> Ast.Typ
sourceFunctType args row ret = go (map argType args)
  where
    argType (Ast.NamedFunctArg _ t) = t
    argType Ast.NilArg = Ast.TNil
    rowEff = fromMaybe (Ast.ERSugar [] Nothing) row
    go [] = ret
    go [t] = Ast.TFunct (Ast.Funct t ret rowEff)
    go (t : ts) = Ast.TFunct (Ast.Funct t (go ts) (Ast.ERSugar [] Nothing))

-- | A constructor's source type: field types keep their aliases, while the
--   result is the enumeration applied to its parameters.
sourceConstructorType :: Types.EnumDef -> [Text] -> Ast.EnumCase -> Ast.Typ
sourceConstructorType def ps (Ast.EnumCase _ _ fields _) =
  go [t | (_, _, t) <- fields] result row
  where
    result = case ps of
      [] -> Ast.TFlat (Types.enumName def)
      _ -> Ast.TGenericAlias (Types.enumName def)
             (Ast.TypeApps (map Ast.TAFlat ps))
    createsCell = any (\(q, _, _) -> q == Just Ast.Var) fields
    row = if createsCell
      then Ast.ERSugar
        [ Ast.EREEffCons (Ast.EffCons (Ast.ECons "Var" Nothing))
        , Ast.EREEffCons (Ast.EffCons (Ast.ECons "Cell" Nothing))
        ] Nothing
      else Ast.ERSugar [] Nothing
    go [] res _ = res
    go [t] res r = Ast.TFunct (Ast.Funct t res r)
    go (t : ts) res r =
      Ast.TFunct (Ast.Funct t (go ts res r) (Ast.ERSugar [] Nothing))

sourceConstructorSignature :: Analysis -> FilePath -> Types.EnumDef -> Types.EnumCase -> Maybe Text
sourceConstructorSignature analysis path def c = do
  chunk <- sourceChunkFor analysis path
  let Module _ stats = chunk
  (ps, cases) <- listToMaybe
    [ (ps, cases)
    | Ast.EnumDef _ n (Ast.TypeParams ps) cases _ <- stats
    , n == Types.enumName def
    ]
  astCase <- listToMaybe
    [ cs | cs@(Ast.EnumCase _ cn _ _) <- cases
         , cn == Types.enumCaseName c ]
  pure (Format.formatHoverType (sourceConstructorType def ps astCase))

astRecordProps :: Ast.Chunk -> [Ast.RecordTypProp]
astRecordProps (Module _ stats) = concatMap statProps stats
  where
    statProps = \case
      Ast.TypeDef _ _ _ t _ -> typProps t
      Ast.OpaqueTypeDef _ _ _ t _ -> typProps t
      Ast.EnumDef _ _ _ cs _ ->
        concat [typProps t | Ast.EnumCase _ _ fs _ <- cs, (_, _, t) <- fs]
      Ast.EffectDef _ _ _ ops _ ->
        concat [functProps f | Ast.EffectOp _ _ f _ <- ops]
      Ast.ForeignEffectDef _ _ _ ops _ ->
        concat [functProps f | Ast.ForeignOperation _ _ _ f _ <- ops]
      Ast.FunctDef _ _ _ _ args row ret _ _ ->
        concat [typProps t | Ast.NamedFunctArg _ t <- args]
          <> maybe [] rowProps row
          <> typProps ret
      Ast.ConstDef _ _ t _ _ -> typProps t
      _ -> []

    functProps (Ast.Funct i o r) = typProps i <> rowProps r <> typProps o

    rowProps = \case
      Ast.ERSugar entries _ -> concat [entryProps e | e <- entries]
      _ -> []

    entryProps = \case
      Ast.EREEffRow r -> rowProps r
      _ -> []

    typProps = \case
      Ast.TArray t -> typProps t
      Ast.TParen t -> typProps t
      Ast.TPair l r -> typProps l <> typProps r
      Ast.TFunct f -> functProps f
      Ast.TRecord (Ast.RecordTyp props) ->
        props <> concat [typProps t | Ast.RecordTypProp _ _ _ t _ <- props]
      Ast.TPending t row -> typProps t <> rowProps row
      Ast.TForall _ _ t -> typProps t
      _ -> []

sourceRecordPropType :: Analysis -> FilePath -> Types.TRecordProp -> Maybe Text
sourceRecordPropType analysis path prop = do
  chunk <- sourceChunkFor analysis path
  let props = astRecordProps chunk
      matches = find matchSpan props
        <|> find (\(Ast.RecordTypProp _ _ n _ _) -> n == Types.tName prop) props
  Ast.RecordTypProp _ _ _ typ _ <- matches
  pure (Format.formatHoverType typ)
  where
    matchSpan (Ast.RecordTypProp sp _ _ _ _) =
      not (isNoSpan (Types.tSpan prop)) && sameSpan sp (Types.tSpan prop)

sourceFieldSignature :: Analysis -> FilePath -> Types.TRecordProp -> Text
sourceFieldSignature analysis path prop =
  fromMaybe (Format.formatHoverCoreType (Types.tTyp prop))
    (sourceRecordPropType analysis path prop)

sourceEffectOpSignature :: Analysis -> FilePath -> Text -> Text -> Maybe Text
sourceEffectOpSignature analysis path effectName opName = do
  chunk <- sourceChunkFor analysis path
  let Module _ stats = chunk
      functs =
        [ f
        | stat <- stats
        , f <- case stat of
            Ast.EffectDef _ n _ ops _ | n == effectName ->
              [ f | Ast.EffectOp _ on f _ <- ops, on == opName ]
            Ast.ForeignEffectDef _ _ n ops _ | n == effectName ->
              [ f | Ast.ForeignOperation _ _ on f _ <- ops, on == opName ]
            _ -> []
        ]
  f <- listToMaybe functs
  pure (Format.formatHoverType (Ast.TFunct f))

effectOpSignature :: Analysis -> FilePath -> Text -> Text -> Types.Funct -> Text
effectOpSignature analysis path effectName opName funct =
  fromMaybe (Format.formatHoverCoreType (Types.TFunct funct))
    (sourceEffectOpSignature analysis path effectName opName)

constructorSignature :: Analysis -> FilePath -> Types.EnumDef -> Types.EnumCase -> Text
constructorSignature analysis path def c =
  fromMaybe (Format.formatHoverCoreType (Types.constructorTyp def c))
    (sourceConstructorSignature analysis path def c)

declDoc :: Analysis -> FilePath -> Decl -> Maybe Text
declDoc analysis file decl = do
  m <- moduleAt (analysisElaborated analysis) file
  stat <- find (declaresDecl decl) (modDecls m)
  Types.topLevelDoc stat

declaresDecl :: Decl -> Types.TopLevelStat -> Bool
declaresDecl d stat = case stat of
  Types.STypeDef _ n _ _ _ -> n == declName d
  Types.SForeignTypeDef _ def _ -> Types.foreignName def == declName d
  Types.SOpaqueDef _ def _ -> Types.opaqueName def == declName d
  Types.SEffDef _ e _ -> Types.effName e == declName d
  Types.SForeignEffectDef _ def _ -> Types.foreignEffectName def == declName d
  Types.SRowDef _ (Types.RowDef n _ _ _) _ -> n == declName d
  Types.SEnumDef _ e _ -> Types.enumName e == declName d
  Types.SFunctDef _ fd _ -> Types.fName fd == declName d
  Types.SConstDef _ cd _ -> Types.constName cd == declName d

withDocText :: Maybe Text -> Text -> Text
withDocText Nothing text = text
withDocText (Just doc) text = text <> "\n\n" <> doc

-- | Hover for an enum constructor: its own scheme and its own doc, not the
--   enclosing enumeration's declaration.
hoverConstructor :: Analysis -> FilePath -> Text -> Maybe Hover
hoverConstructor analysis path name = do
  m <- moduleAt (analysisElaborated analysis) path
  (def, c) <- listToMaybe
    [ (def, c)
    | Types.SEnumDef _ def _ <- modDecls m
    , c <- Types.enumCases def
    , Types.enumCaseName c == name
    ]
  pure Hover
    { hoverSignature = constructorSignature analysis path def c
    , hoverDefinedIn = definedInFor analysis path
    , hoverDoc = Types.enumCaseDoc c
    , hoverExamples = []
    , hoverSource = sourceLink analysis path (Types.enumCaseSpan c)
    , hoverRange = Nothing
    }

-- | Hover for a record field: its type and its own doc.
hoverField :: Analysis -> FilePath -> Text -> Text -> Maybe Hover
hoverField analysis path shape name = do
  m <- moduleAt (analysisElaborated analysis) path
  let groups = concatMap recordGroupsOfStat (modDecls m)
      inShape = find (\ps -> pretty (Types.TRecord ps (Types.RClosed [])) == shape) groups
      chosen = (find ((name ==) . Types.tName) =<< inShape)
        <|> listToMaybe [ p | ps <- groups, p <- ps, Types.tName p == name ]
  p <- chosen
  pure Hover
    { hoverSignature = sourceFieldSignature analysis path p
    , hoverDefinedIn = definedInFor analysis path
    , hoverDoc = Types.tDoc p
    , hoverExamples = []
    , hoverSource = sourceLink analysis path (Types.tSpan p)
    , hoverRange = Nothing
    }

recordGroupsOfStat :: Types.TopLevelStat -> [[Types.TRecordProp]]
recordGroupsOfStat = \case
  Types.STypeDef _ _ _ body _ -> recordGroupsOfTyp body
  Types.SFunctDef _ d _ ->
    concatMap (recordGroupsOfTyp . snd) (Types.fArgs d)
      <> recordGroupsOfTyp (snd (Types.fRet d))
  Types.SConstDef _ d _ -> recordGroupsOfTyp (Types.constType d)
  Types.SEnumDef _ def _ ->
    concat [ recordGroupsOfTyp t
           | c <- Types.enumCases def
           , (_, _, t) <- Types.enumCaseFields c
           ]
  Types.SEffDef _ (Types.EffDef _ _ ops _ _ _) _ ->
    concat [ functType t | (_, t) <- ops ]
  Types.SForeignEffectDef _ def _ ->
    concat [ functType t | (_, _, t) <- Types.foreignEffectOps def ]
  _ -> []
  where
    functType (Types.Funct i o _) = [i, o] >>= recordGroupsOfTyp

recordGroupsOfTyp :: Types.Typ -> [[Types.TRecordProp]]
recordGroupsOfTyp = \case
  Types.TRecord props _ -> props : concatMap (recordGroupsOfTyp . Types.tTyp) props
  Types.TArray t _ -> recordGroupsOfTyp t
  Types.TPair l r _ -> recordGroupsOfTyp l <> recordGroupsOfTyp r
  Types.TFunct (Types.Funct i o _) -> recordGroupsOfTyp i <> recordGroupsOfTyp o
  Types.TForall _ _ _ _ _ body -> recordGroupsOfTyp body
  _ -> []

-- | Hover for an effect operation name: its signature and its own doc.
hoverEffectOp :: Analysis -> FilePath -> Text -> Text -> Maybe Hover
hoverEffectOp analysis path effectName opName = do
  m <- moduleAt (analysisElaborated analysis) path
  let local = do
        def <- listToMaybe
          [ def | Types.SEffDef _ def _ <- modDecls m, Types.effName def == effectName ]
        let Types.EffDef _ _ ops _ docs _ = def
        funct <- lookup opName ops
        pure (funct, Map.findWithDefault Nothing opName docs, Types.effOpSpan def opName)
      foreignOp = do
        def <- listToMaybe
          [ def | Types.SForeignEffectDef _ def _ <- modDecls m
                , Types.foreignEffectName def == effectName ]
        (_, _, funct) <- listToMaybe
          [ op | op@(n, _, _) <- Types.foreignEffectOps def, n == opName ]
        pure ( funct
             , Map.findWithDefault Nothing opName (Types.foreignEffectOpDocs def)
             , Map.lookup opName (Types.foreignEffectOpSpans def) )
  (funct, doc, span') <- local <|> foreignOp
  pure Hover
    { hoverSignature = effectOpSignature analysis path effectName opName funct
    , hoverDefinedIn = definedInFor analysis path
    , hoverDoc = doc
    , hoverExamples = []
    , hoverSource = span' >>= sourceLink analysis path
    , hoverRange = Nothing
    }

hoverOrigin :: Analysis -> ImportOrigin -> Text -> Maybe Hover
hoverOrigin analysis source name = case source of
  FromNative moduleName -> Just Hover
    { hoverSignature = maybe name hoverSchemeText
        (Map.lookup (moduleName, name) nativeSchemes)
    , hoverDefinedIn = Just ("@native " <> moduleName)
    , hoverDoc = NativeDocs.description name
    , hoverExamples = nativeExamples name
    , hoverSource = Nothing
    , hoverRange = Nothing
    }
  FromModule path -> do
    m <- moduleAt (analysisElaborated analysis) path
    decl <- find ((name ==) . declName) (declsOf m)
    src <- sourceFor analysis path
    let signature = textForDecl analysis path decl
    pure Hover
      { hoverSignature = signature
      , hoverDefinedIn = definedInFor analysis path
      , hoverDoc = declDoc analysis path decl
      , hoverExamples = []
      , hoverSource = sourceLink analysis path (declSpan decl)
      , hoverRange = Just (rangeOfSpan src (declSpan decl))
      }

-- | Look up a declaration for @marran doc@.  The name is @name@, @M::name@
--   or @pkg::M::name@; a bare or module-qualified name that matches more than
--   one declaration is an error rather than a silent first pick.
documentationByName :: Analysis -> Text -> Either Text Hover
documentationByName analysis rawName = do
  (pkg, modName, name) <- case T.splitOn "::" rawName of
    [n] -> Right (Nothing, Nothing, n)
    [m, n] -> Right (Nothing, Just m, n)
    [p, m, n] -> Right (Just p, Just m, n)
    _ -> Left ("`" <> rawName <> "` is not a name, `M::name` or `pkg::M::name`")
  let matching =
        [ (path, m)
        | unit <- progUnits (analysisElaborated analysis)
        , (path, m) <- unitModules unit
        , maybe True (\p -> pathPackage path == Just p) pkg
        , maybe True (moduleNamed path (modHeader m)) modName
        ]
      candidates =
        [ (describe path label, hover)
        | (path, m) <- matching
        , (label, hover) <- candidatesInModule analysis path m
        , label == name
        ]
  case candidates of
    [] -> Left ("no declaration named `" <> rawName <> "`")
    [(_, hover)] -> Right hover
    many -> Left ("`" <> rawName <> "` is ambiguous: "
                    <> T.intercalate ", " (map fst many))
  where
    moduleNamed path header wanted =
      mhName header == wanted
        || T.pack (dropExtension (takeFileName path)) == wanted

    describe path label = label <> " (" <> T.pack path <> ")"

    candidatesInModule ana path m =
      concatMap (statCandidates ana path) (modDecls m)
        <> concatMap (enumCandidates ana path) [def | Types.SEnumDef _ def _ <- modDecls m]

    statCandidates ana path stat = case stat of
      Types.SEnumDef sp def _ ->
        [ (Types.enumName def, hoverDecl ana path (Decl (Types.enumName def) KindEnum sp)) ]
      Types.SEffDef sp def _ ->
        (Types.effName def, hoverDecl ana path (Decl (Types.effName def) KindEffect sp))
          : [ (opName, opHover ana path def opName)
            | (opName, _) <- effOpsOf def ]
      Types.SForeignEffectDef sp def _ ->
        (Types.foreignEffectName def, hoverDecl ana path (Decl (Types.foreignEffectName def) KindEffect sp))
          : [ (opName, opHoverForeign ana path def opName)
            | (opName, _, _) <- Types.foreignEffectOps def ]
      _ ->
        [ (declName decl, hoverDecl ana path decl)
        | decl <- declsOfStat stat
        ]
        <> [ (Types.tName prop, fieldHover ana path prop)
           | props <- recordGroupsOfStat stat
           , prop <- props
           ]

    enumCandidates ana path def =
      [ (Types.enumCaseName c, constructorHover ana path def c)
      | c <- Types.enumCases def
      ]

    effOpsOf (Types.EffDef _ _ ops _ _ _) = ops

    opHover ana path def opName =
      let Types.EffDef _ _ ops _ docs _ = def
          funct = maybe (Types.Funct Types.TNil Types.TNil (Types.RClosed [])) id (lookup opName ops)
      in Hover
        { hoverSignature = effectOpSignature ana path (Types.effName def) opName funct
        , hoverDefinedIn = definedInFor ana path
        , hoverDoc = Map.findWithDefault Nothing opName docs
        , hoverExamples = []
        , hoverSource = Types.effOpSpan def opName >>= sourceLink ana path
        , hoverRange = Nothing
        }

    opHoverForeign ana path def opName =
      let funct = maybe (Types.Funct Types.TNil Types.TNil (Types.RClosed [])) (\(_, _, f) -> f)
            (listToMaybe [ op | op@(n, _, _) <- Types.foreignEffectOps def, n == opName ])
      in Hover
        { hoverSignature = effectOpSignature ana path (Types.foreignEffectName def) opName funct
        , hoverDefinedIn = definedInFor ana path
        , hoverDoc = Map.findWithDefault Nothing opName (Types.foreignEffectOpDocs def)
        , hoverExamples = []
        , hoverSource = Map.lookup opName (Types.foreignEffectOpSpans def) >>= sourceLink ana path
        , hoverRange = Nothing
        }

    constructorHover ana path def c = Hover
      { hoverSignature = constructorSignature ana path def c
      , hoverDefinedIn = definedInFor ana path
      , hoverDoc = Types.enumCaseDoc c
      , hoverExamples = []
      , hoverSource = sourceLink ana path (Types.enumCaseSpan c)
      , hoverRange = Nothing
      }

    fieldHover ana path prop = Hover
      { hoverSignature = sourceFieldSignature ana path prop
      , hoverDefinedIn = definedInFor ana path
      , hoverDoc = Types.tDoc prop
      , hoverExamples = []
      , hoverSource = sourceLink ana path (Types.tSpan prop)
      , hoverRange = Nothing
      }

    hoverDecl ana path decl = Hover
      { hoverSignature = textForDecl ana path decl
      , hoverDefinedIn = definedInFor ana path
      , hoverDoc = declDoc ana path decl
      , hoverExamples = []
      , hoverSource = sourceLink ana path (declSpan decl)
      , hoverRange = sourceFor ana path >>= \src ->
          Just (rangeOfSpan src (declSpan decl))
      }

-- | Every declaration and member in a program, for generating a package's
--   documentation artifact.  Names are module-qualified so two modules cannot
--   collide in the file.
allDocumentation :: Analysis -> [(Text, Hover)]
allDocumentation analysis =
  [ (qualifiedName, hover)
  | unit <- progUnits (analysisElaborated analysis)
  , (_, m) <- unitModules unit
  , name <- nub (candidateNames m)
  , let qualifiedName = mhName (modHeader m) <> "::" <> name
  , Right hover <- [documentationByName analysis qualifiedName]
  ]
  where
    candidateNames m =
      [ declName d | d <- declsOf m ]
      <> [ Types.enumCaseName c
         | Types.SEnumDef _ def _ <- modDecls m
         , c <- Types.enumCases def
         ]
      <> [ opName
         | Types.SEffDef _ def _ <- modDecls m
         , (opName, _) <- effOpsOf def
         ]
      <> [ opName
         | Types.SForeignEffectDef _ def _ <- modDecls m
         , (opName, _, _) <- Types.foreignEffectOps def
         ]
      <> [ Types.tName prop
         | stat <- modDecls m
         , props <- recordGroupsOfStat stat
         , prop <- props
         ]
    effOpsOf (Types.EffDef _ _ ops _ _ _) = ops

pathPackage :: FilePath -> Maybe Text
pathPackage path = case splitDirectories (normalise path) of
  ("packages" : pkg : _) -> Just (T.pack pkg)
  (".marran" : "packages" : pkg : _) -> Just (T.pack pkg)
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Definition

definitionAt :: Analysis -> FilePath -> Position -> Maybe Location
definitionAt analysis file position
  | onModuleName = Nothing
  | otherwise = occurrenceDefinition <|> interfaceDefinition
  where
    -- A module's own name is not a declaration, even when the file declares a
    -- type or a function of the same spelling.
    onModuleName = case moduleNameHover analysis file position of
      Just _ -> True
      Nothing -> False
    -- A local binder shadows a top-level name, so the occurrence table is the
    -- only source that knows where a use of it was declared.  A native name
    -- has no declaration in the program at all.
    occurrenceDefinition = do
      occurrence <- occurrenceAtCursor analysis file position
      symbol <- case R.occurrenceSymbol occurrence of
        R.Native {} -> Nothing
        other -> Just other
      definition <- find R.occurrenceDefinition
        (R.occurrencesOf symbol (allOccurrences analysis))
      src <- sourceFor analysis (occurrenceFile definition)
      pure Location {
          locationFile = occurrenceFile definition
        , locationRange = rangeOfSpan src (R.occurrenceSpan definition)
        }

    interfaceDefinition = do
      src <- sourceFor analysis file
      -- The fallback finds a name by its spelling, which is only meaningful on
      -- a real name token; inside a comment or a string the word is text.
      _ <- R.nameTokenAt file src position
      (qualifier, name) <- identifierAt src position
      m <- moduleAt (analysisElaborated analysis) file
      let header = modHeader m
          local = do
            decl <- declFor (analysisElaborated analysis) file name
            declarationLocation analysis file name (declSpan decl)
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

-- | The name token of a declaration, which is what an editor should select
--   after a go-to-definition.  A declaration's span also covers its body;
--   returning that would highlight the whole declaration instead of the name.
declarationLocation :: Analysis -> FilePath -> Text -> Span -> Maybe Location
declarationLocation analysis file name sp = do
  src <- sourceFor analysis file
  let full = rangeOfSpan src sp
      range = case R.nameTokenInRange file src name full of
        Just token -> rangeOfSpan src (R.nameTokenSpan token)
        Nothing -> full
  pure Location {locationFile = file, locationRange = range}

definitionOfOrigin :: Analysis -> ImportOrigin -> DeclKind -> Text -> Maybe Location
definitionOfOrigin analysis source kind name = case source of
  FromNative _ -> Nothing
  FromModule path -> do
    m <- moduleAt (analysisElaborated analysis) path
    let candidates = filter ((name ==) . declName) (declsOf m)
        sameNamespace d = namespaceOf (declKind d) == namespaceOf kind
    decl <- find sameNamespace candidates <|> listToMaybe candidates
    declarationLocation analysis path name (declSpan decl)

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
        | declKind d == KindFunct || declKind d == KindVal =
            valueSchemeText (analysisElaborated analysis) file (declName d)
        | otherwise = Just (pretty (declKind d))
      imported =
        [ Completion name (completionKindOf (imKind entry))
            (Just (pretty (imOrigin entry)))
        | (name, entry) <- tableEntries (mhResolved header)
        , not ("$" `T.isPrefixOf` name)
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
  KindVal -> CompletionVariable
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
  Types.SFunctDef sp d _ ->
    [symbol (Types.fName d) KindFunct SymbolFunction
        (valueSchemeText (analysisElaborated analysis) file (Types.fName d)) sp []]
  Types.SConstDef sp d _ ->
    [symbol (Types.constName d) KindVal SymbolConstant
        (valueSchemeText (analysisElaborated analysis) file (Types.constName d)) sp []]
  Types.STypeDef sp n _ _ _ ->
    [symbol n KindType SymbolType Nothing sp []]
  Types.SEffDef sp d _ ->
    [symbol (Types.effName d) KindEffect SymbolEffect (Just (pretty d)) sp []]
  Types.SForeignEffectDef sp d _ ->
    [symbol (Types.foreignEffectName d) KindEffect SymbolEffect Nothing sp []]
  Types.SForeignTypeDef sp d _ ->
    [symbol (Types.foreignName d) KindType SymbolType Nothing sp []]
  Types.SOpaqueDef sp d _ ->
    [symbol (Types.opaqueName d) KindType SymbolType Nothing sp []]
  Types.SRowDef sp d@(Types.RowDef n _ _ _) _ ->
    [symbol n KindRow SymbolRow (Just (pretty d)) sp []]
  Types.SEnumDef sp d _ ->
    [symbol (Types.enumName d) KindEnum SymbolEnum (Just (pretty d)) sp
       [ symbol (Types.enumCaseName c) KindFunct SymbolConstructor
           (Just (caseFields c)) sp []
       | c <- Types.enumCases d ]]
  where
    symbol name symDeclKind kind detail sp children = DocumentSymbol
      { symbolName = name
      , symbolDetail = detail
      , symbolKind = kind
      , symbolRange = rangeFor sp
      , symbolSelection = selectionFor name symDeclKind sp
      , symbolChildren = children
      }
    rangeFor sp = maybe (Range origin origin) (`rangeOfSpan` sp)
      (sourceFor analysis file)
    -- The declaration occurrence carries the exact name token; the editor
    -- selects that token when the reader picks the symbol from the outline.
    selectionFor name symDeclKind sp =
      case listToMaybe
        [ rangeOfSpan src (R.occurrenceSpan occurrence)
        | Just src <- [sourceFor analysis file]
        , occurrence <- allOccurrences analysis
        , R.occurrenceDefinition occurrence
        , selects occurrence name symDeclKind
        , withinSpan sp (R.occurrenceSpan occurrence)
        ] of
        Just range -> range
        Nothing -> rangeFor sp
    selects occurrence wanted declKind' = case R.occurrenceSymbol occurrence of
      R.TopLevel file' name' kind' ->
        file' == file && name' == wanted && kind' == declKind'
      R.Constructor file' name' ->
        declKind' == KindFunct && file' == file && name' == wanted
      _ -> False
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

-- ---------------------------------------------------------------------------
-- References, rename and code actions

-- | A place a name is declared or used.
data Reference = Reference
  { referenceFile         :: FilePath
  , referenceRange        :: Range
  , referenceIsDefinition :: Bool
  } deriving (Eq, Show)

-- | One replacement of a name token.
data RenameEdit = RenameEdit
  { renameFile    :: FilePath
  , renameRange   :: Range
  , renameNewText :: Text
  } deriving (Eq, Show)

-- | The declaration or binder under a cursor.
symbolAtPosition :: Analysis -> FilePath -> Position -> Maybe R.Symbol
symbolAtPosition analysis file position = do
  source <- sourceFor analysis file
  R.symbolAt source (occurrencesIn analysis file) position

-- | Every occurrence of the symbol under a cursor.  The declaration is
--   included when the caller asks for it, which is what
--   @textDocument/references@ passes from @includeDeclaration@.
referencesAt
  :: Analysis -> FilePath -> Position -> Bool -> Maybe [Reference]
referencesAt analysis file position includeDeclaration = do
  target <- occurrenceAtCursor analysis file position
  let symbol = R.occurrenceSymbol target
      occurrences = R.occurrencesOf symbol (allOccurrences analysis)
      wanted occurrence =
        includeDeclaration || not (R.occurrenceDefinition occurrence)
  pure
    [ Reference
        { referenceFile = occurrenceFile occurrence
        , referenceRange = range
        , referenceIsDefinition = R.occurrenceDefinition occurrence
        }
    | occurrence <- occurrences
    , wanted occurrence
    , Just range <- [rangeOfOccurrenceMaybe analysis occurrence]
    ]

-- | The token an editor may rename, with the current spelling.  A built-in
--   has no editable declaration, so it is not a rename candidate.
prepareRenameAt :: Analysis -> FilePath -> Position -> Maybe (Range, Text)
prepareRenameAt analysis file position = do
  occurrence <- occurrenceAtCursor analysis file position
  case R.occurrenceSymbol occurrence of
    R.Native {} -> Nothing
    symbol
      | not (renameable symbol occurrence) -> Nothing
      | otherwise -> do
          range <- rangeOfOccurrenceMaybe analysis occurrence
          pure (range, R.occurrenceText occurrence)

-- | Rename every direct occurrence of the symbol under the cursor.  In an
--   import that gives the name a different local spelling, the imported
--   spelling is a use and is renamed; the alias is not the spelling being
--   renamed, so it is left alone.
renameAt
  :: Analysis -> FilePath -> Position -> Text -> Either Text [RenameEdit]
renameAt analysis file position newName
  | not (R.validName newName) =
      Left ("`" <> newName <> "` is not a valid name")
  | otherwise = do
      target <- case occurrenceAtCursor analysis file position of
        Nothing -> Left "there is no name to rename here"
        Just occurrence -> Right occurrence
      let symbol = R.occurrenceSymbol target
      case symbol of
        R.Native {} -> Left "a built-in name cannot be renamed"
        _ | not (renameable symbol target) ->
              Left "this name is an alias and cannot be renamed here"
          | otherwise -> do
              let edits =
                    [ RenameEdit
                        { renameFile = occurrenceFile occurrence
                        , renameRange = range
                        , renameNewText = renamedText symbol occurrence newName
                        }
                    | occurrence <- R.occurrencesOf symbol (allOccurrences analysis)
                    , renameable symbol occurrence
                    , Just range <- [rangeOfOccurrenceMaybe analysis occurrence]
                    ]
              if null edits
                then Left "there is no name to rename here"
                else Right edits

-- | The replacement for one occurrence.  Renaming either half of a shorthand
--   record field expands it: a field rename keeps the variable, and a variable
--   rename keeps the field name.
renamedText :: R.Symbol -> R.Occurrence -> Text -> Text
renamedText symbol occurrence newName
  | not (R.occurrenceShorthand occurrence) = newName
  | otherwise = case symbol of
      R.Field {} -> newName <> " = " <> R.occurrenceText occurrence
      _ -> R.occurrenceText occurrence <> " = " <> newName

renameable :: R.Symbol -> R.Occurrence -> Bool
renameable symbol occurrence = case symbol of
  R.TopLevel _ name _ -> R.occurrenceText occurrence == name
  R.Constructor _ name -> R.occurrenceText occurrence == name
  R.Field _ _ name -> R.occurrenceText occurrence == name
  R.EffectOp _ _ name -> R.occurrenceText occurrence == name
  R.TypeVariable _ _ name -> R.occurrenceText occurrence == name
  R.Local {} -> True
  R.Native {} -> False

occurrenceAtCursor :: Analysis -> FilePath -> Position -> Maybe R.Occurrence
occurrenceAtCursor analysis file position = do
  source <- sourceFor analysis file
  R.occurrenceAt source (occurrencesIn analysis file) position

occurrencesIn :: Analysis -> FilePath -> [R.Occurrence]
occurrencesIn analysis file =
  Map.findWithDefault [] (normalise file) (analysisOccurrences analysis)

allOccurrences :: Analysis -> [R.Occurrence]
allOccurrences = concat . Map.elems . analysisOccurrences

occurrenceFile :: R.Occurrence -> FilePath
occurrenceFile occurrence = T.unpack (spanFile (R.occurrenceSpan occurrence))

rangeOfOccurrenceMaybe :: Analysis -> R.Occurrence -> Maybe Range
rangeOfOccurrenceMaybe analysis occurrence = do
  source <- sourceFor analysis (occurrenceFile occurrence)
  pure (rangeOfSpan source (R.occurrenceSpan occurrence))

-- ---------------------------------------------------------------------------
-- Code actions

-- | An import that would bring a missing name into scope.
--
--   The edit is an insertion after the file's header, because imports belong
--   there.  The text names the single name rather than the whole module, so the
--   fix does not quietly import a second declaration the reader did not ask
--   for.  A module under another directory is not offered: its import would
--   need the directory form, and a wrong suggestion is worse than none.
data ImportSuggestion = ImportSuggestion
  { importModuleName :: Text
  , importPosition   :: Position
  , importText       :: Text
  , importKind       :: DeclKind
  } deriving (Eq, Show)

-- | A fix for one diagnostic, before it becomes a protocol record.
data CodeActionIdea
  = RenameQuickFix Text Range Text
  | ImportQuickFix Text ImportSuggestion
  deriving (Eq, Show)

-- | The fixes for an undefined name: the did-you-mean replacement the
--   diagnostic already carries, and an import for every module in the program
--   that declares the name and is not already imported.
codeActionsFor :: Analysis -> FilePath -> Text -> Range -> [CodeActionIdea]
codeActionsFor analysis file message range =
  case missingNameOf message of
    Nothing -> []
    Just name -> case identifierRangeIn analysis file name range of
      Nothing -> []
      Just nameRange -> renames nameRange <> imports name
  where
    renames nameRange = case suggestedNameOf message of
      Nothing -> []
      Just suggestion ->
        [ RenameQuickFix
            ("Change to `" <> suggestion <> "`")
            nameRange
            suggestion
        ]
    imports name =
      [ ImportQuickFix
          ("Import `" <> name <> "` from `" <> importModuleName s <> "`")
          s
      | s <- importSuggestions analysis file name
      ]

-- | The name an @E0007@ message is about, from its first backticked word.
missingNameOf :: Text -> Maybe Text
missingNameOf message
  | not (T.isInfixOf "is not in scope" message) = Nothing
  | otherwise = case T.breakOn "`" message of
      (_, rest)
        | T.null rest -> Nothing
        | otherwise ->
            let name = T.takeWhile (/= '`') (T.drop 1 rest)
            in if T.null name then Nothing else Just name

-- | The replacement a @did you mean@ note names.
suggestedNameOf :: Text -> Maybe Text
suggestedNameOf message =
  case T.breakOn "did you mean `" message of
    (_, rest)
      | T.null rest -> Nothing
      | otherwise ->
          let suggestion = T.takeWhile (/= '`') (T.drop (T.length "did you mean `") rest)
          in if T.null suggestion then Nothing else Just suggestion

-- | Every module that publishes this name as a value and that this file can
--   name with a plain import: the modules of the checked program, and the
--   modules the project has on disk that the program did not load.  The second
--   set is why a file that nothing imports yet can still be offered a module.
importSuggestions :: Analysis -> FilePath -> Text -> [ImportSuggestion]
importSuggestions analysis file name =
  case (moduleAt elaborated file, sourceFor analysis file) of
    (Just current, Just source)
      | isNoSpan (mhSpan header) -> []
      | otherwise -> firstOfEach (loaded <> onDisk)
      where
        header = modHeader current
        insertAt = Position (importInsertLine source header) 0
        ownDirectory = takeDirectory (normalise file)
        loadedPaths = map (normalise . fst) (progSources elaborated)

        valueKinds other =
          [ imKind imported
          | (published, imported) <- tableEntries (mhPublished (modHeader other))
          , published == name
          , namespaceOf (imKind imported) == "value"
          ]

        -- Only an unqualified entry counts: a qualified-only import keeps its
        -- exports in the resolved table under an internal `$` spelling, and
        -- adding a selective import list for one of them is still the fix.
        alreadyImported path =
          any (\(local, imp) ->
                not ("$" `T.isPrefixOf` local)
                  && originPath (imOrigin imp) == normalise path)
            (tableEntries (mhResolved header))
          where
            originPath (FromModule p) = normalise p
            originPath (FromNative _) = ""

        diskByPath =
          Map.fromList
            [ (normalise (dmPath disk), disk)
            | disk <- analysisDiskModules analysis
            ]

        suggestion label target kind = ImportSuggestion
          { importModuleName = label
          , importPosition = insertAt
          , importText = "import " <> target <> " [" <> name <> "]\n"
          , importKind = kind
          }

        -- A module in a package is offered with the package marker and the
        -- module spelling its path needs; a local module keeps its plain name.
        loaded =
          [ suggestion (dmImportTarget disk) (dmImportTarget disk) kind
          | (path, _) <- progSources elaborated
          , normalise path /= normalise file
          , Just other <- [moduleAt elaborated path]
          , kind <- valueKinds other
          , Just disk <- [Map.lookup (normalise path) diskByPath]
          , not (alreadyImported path)
          ] <> [ suggestion moduleName moduleName kind
          | (path, _) <- progSources elaborated
          , normalise path /= normalise file
          , Just other <- [moduleAt elaborated path]
          , kind <- valueKinds other
          , let moduleName = T.pack (dropExtension (makeRelative ownDirectory (normalise path)))
          , simpleModuleName moduleName
          , Map.notMember (normalise path) diskByPath
          , not (alreadyImported path)
          ]

        onDisk =
          [ suggestion (dmImportTarget disk) (dmImportTarget disk) kind
          | disk <- analysisDiskModules analysis
          , let path = normalise (dmPath disk)
          , path /= normalise file
          , path `notElem` loadedPaths
          , not (alreadyImported (dmPath disk))
          , kind <-
              [ k
              | (published, k) <- dmValues disk
              , published == name
              , namespaceOf k == "value"
              ]
          ]

        -- Two directories can hold a module of one name; the reader wants one
        -- line, so the first is offered and the rest are dropped.  Two
        -- packages' modules of one name are different targets and both stay.
        firstOfEach = go []
          where
            go _ [] = []
            go seen (s : rest)
              | importText s `elem` seen = go seen rest
              | otherwise = s : go (importText s : seen) rest
    _ -> []
  where
    elaborated = analysisElaborated analysis

-- | Where a new import goes: after the last import line, or after the module
--   line when there are none.  The header's span ends at the first declaration,
--   so the blank lines before it are skipped from the end rather than counted
--   as part of the imports.
importInsertLine :: Text -> ModuleHeader -> Int
importInsertLine source header =
  case content of
    [] -> start
    _ -> last content
  where
    start = case mhImports header of
      [] -> spanStartLine (mhSpan header)
      imports -> maximum (map (spanStartLine . idSpan) imports)
    end = spanEndLine (mhSpan header)
    window = take (max 0 (end - start)) (drop (start - 1) (T.lines source))
    content =
      [ start + offset
      | (offset, line) <- zip [0 ..] window
      , not (T.null (T.strip line))
      ]

-- | The exact range of a name token at a position.
identifierRangeAt :: Analysis -> FilePath -> Position -> Maybe Range
identifierRangeAt analysis file position = do
  source <- sourceFor analysis file
  token <- R.nameTokenAt file source position
  pure (rangeOfSpan source (R.nameTokenSpan token))

-- | The exact range of the first token of a spelling inside a diagnostic's
--   range.  A quick fix must replace the name and not the expression around it.
identifierRangeIn :: Analysis -> FilePath -> Text -> Range -> Maybe Range
identifierRangeIn analysis file name range = do
  source <- sourceFor analysis file
  token <- R.nameTokenInRange file source name range
  pure (rangeOfSpan source (R.nameTokenSpan token))
