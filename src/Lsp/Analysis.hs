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
  , hoverAt
  , hoverMarkdown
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
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (dropExtension, makeRelative, normalise, takeDirectory)

import qualified BuiltinNames
import qualified Builtins
import ErrorContext (Diagnostic(..), Label(..))
import Infer (Interface(..), declaredInterface)
import Module (
    DeclKind(..), ImportDecl(..), Imported(..), ImportOrigin(..), Module(..),
    ModuleHeader(..), Program(..), QualifiedAlias(..), moduleAt, namespaceOf,
    tableEntries, unitModules
  )
import Span (Span(..), isNoSpan)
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
          | Types.SEnumDef _ declaration <- modDecls m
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
                  (TypedIR.terType prop)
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
  Types.SFunctDef sp d -> [Decl (Types.fName d) KindFunct sp]
  Types.SConstDef sp d -> [Decl (Types.constName d) KindVal sp]
  Types.STypeDef sp n _ _ -> [Decl n KindType sp]
  Types.SEffDef sp d -> [Decl (Types.effName d) KindEffect sp]
  Types.SForeignEffectDef sp d -> [Decl (Types.foreignEffectName d) KindEffect sp]
  Types.SForeignTypeDef sp d -> [Decl (Types.foreignName d) KindType sp]
  Types.SOpaqueDef sp d -> [Decl (Types.opaqueName d) KindType sp]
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

hoverAt :: Analysis -> FilePath -> Position -> Maybe Hover
hoverAt analysis file position =
  (moduleNameHover analysis file position <|>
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
    { hoverText = name <> " — " <> text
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
    { hoverText = "module " <> name
    , hoverRange = Just (rangeOfSpan src (R.nameTokenSpan token))
    }

-- | The wording to put in the editor's hover.
--
--   Mårran writes a type variable with a backtick, which Markdown would read
--   as the start of an inline code span: half the type turns into code, the
--   rest leaks out, and a trailing backtick is left over.  A code span whose
--   delimiter is longer than every run of backticks in the text keeps the
--   spelling literal, so the reader can select the type as it was written.
hoverMarkdown :: Hover -> Text
hoverMarkdown = codeSpan . hoverText

codeSpan :: Text -> Text
codeSpan text =
  let longest = maximum (0 : map T.length (T.split (/= '`') text))
      fence = T.replicate (longest + 1) "`"
  in fence <> " " <> text <> " " <> fence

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
            pure Hover {hoverText = hoverText hover, hoverRange = here}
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
            pure Hover {hoverText = pretty typ, hoverRange = Just here'}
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
    | Types.SFunctDef defSpan decl <- modDecls m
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
  pure Hover {hoverText = pretty typ, hoverRange = Just range}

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
  pure Hover {hoverText = pretty typ, hoverRange = Just range}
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
  R.Constructor path name -> hoverOrigin analysis (FromModule path) name
  R.Native moduleName name -> hoverOrigin analysis (FromNative moduleName) name
  _ -> Nothing

hoverTopLevel :: Analysis -> FilePath -> Text -> DeclKind -> Maybe Hover
hoverTopLevel analysis path name kind = do
  m <- moduleAt (analysisElaborated analysis) path
  decl <- find (\d -> declName d == name && declKind d == kind) (declsOf m)
  src <- sourceFor analysis path
  pure Hover
    { hoverText = textForDecl analysis path decl
    , hoverRange = Just (rangeOfSpan src (declSpan decl))
    }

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
  KindVal -> maybe (declName decl) id (valueSchemeText (analysisElaborated analysis) file (declName decl))
  KindType -> maybe ("type " <> declName decl) id (prettyDecl file)
  KindEffect -> maybe "effect" id (prettyDecl file)
  KindRow -> maybe "row" id (prettyDecl file)
  KindEnum -> maybe "enum" id (prettyDecl file)
  where
    prettyDecl path = do
      m <- moduleAt (analysisElaborated analysis) path
      stat <- find (declares decl) (modDecls m)
      pure (pretty stat)
    declares d stat = case stat of
      Types.STypeDef _ n _ _ -> n == declName d
      Types.SForeignTypeDef _ def -> Types.foreignName def == declName d
      Types.SOpaqueDef _ def -> Types.opaqueName def == declName d
      Types.SEffDef _ e -> Types.effName e == declName d
      Types.SForeignEffectDef _ def -> Types.foreignEffectName def == declName d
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
      KindVal ->
        let text = maybe name id
                     (valueSchemeText (analysisElaborated analysis) path name)
        in Just (Hover text (Just (rangeOfSpan src (declSpan decl))))
      _ -> Just (Hover (textForDecl analysis path decl)
                       (Just (rangeOfSpan src (declSpan decl))))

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
  Types.SFunctDef sp d ->
    [symbol (Types.fName d) KindFunct SymbolFunction
        (valueSchemeText (analysisElaborated analysis) file (Types.fName d)) sp []]
  Types.SConstDef sp d ->
    [symbol (Types.constName d) KindVal SymbolConstant
        (valueSchemeText (analysisElaborated analysis) file (Types.constName d)) sp []]
  Types.STypeDef sp n _ _ ->
    [symbol n KindType SymbolType Nothing sp []]
  Types.SEffDef sp d ->
    [symbol (Types.effName d) KindEffect SymbolEffect (Just (pretty d)) sp []]
  Types.SForeignEffectDef sp d ->
    [symbol (Types.foreignEffectName d) KindEffect SymbolEffect Nothing sp []]
  Types.SForeignTypeDef sp d ->
    [symbol (Types.foreignName d) KindType SymbolType Nothing sp []]
  Types.SOpaqueDef sp d ->
    [symbol (Types.opaqueName d) KindType SymbolType Nothing sp []]
  Types.SRowDef sp d@(Types.RowDef n _ _) ->
    [symbol n KindRow SymbolRow (Just (pretty d)) sp []]
  Types.SEnumDef sp d ->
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
