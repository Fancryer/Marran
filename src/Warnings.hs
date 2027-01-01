{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Opt-in unused-name warnings.
--
--   The compiler proper discards the spellings a source wrote and resolves
--   qualified names into local tables.  Warnings are about the names the reader
--   wrote, so this module re-parses the loaded sources, keeps the token spans,
--   and walks the raw syntax tree together with the resolved module headers.
--   The analysis is conservative: when a name cannot be resolved, no warning is
--   produced.
module Warnings (
    warningDiagnostics
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, when)
import Control.Monad.State.Strict (State, execState, get, modify', gets)
import Data.List (find, nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (dropExtension, normalise, takeDirectory, takeFileName)
import Text.Megaparsec (SourcePos(..), unPos)

import qualified Ast
import Builtins (Builtin(..), BuiltinKind(..), builtins, moduleNames)
import Config (WarningSettings(..))
import ErrorContext (
    Diagnostic(..), Label(..), Severity(SevWarning), primaryLabel
  )
import Lexer (LToken(..), Token(..))
import Module (
    DeclKind(..), ExportDecl(..), ImportDecl(..), ImportNames(..),
    ImportOrigin(..), ImportScope(..), ImportUnit(..), Imported(..),
    ModuleHeader(..), Program(..), QualifiedAlias(..), moduleAt,
    namespaceOf, tableEntries
  )
import Parser (chunk, parseTokNamed, parseTokensNamed)
import Span (Span(..), isNoSpan)
import Utils (splitQualified)

-- ---------------------------------------------------------------------------
-- Names, files and program-wide metadata

data WarningGroup
  = GBindings
  | GParameters
  | GPatterns
  | GDeclarations
  | GEffectOperations
  | GEffects
  | GImports
  | GTypeVariables
  | GConstructors
  | GFields
  deriving (Eq, Ord, Show)

data NameToken = NameToken
  { ntSpan  :: Span
  , ntText  :: Text
  , ntInfix :: Bool
  } deriving (Eq, Ord, Show)

data FileCtx = FileCtx
  { fcPath   :: FilePath
  , fcHeader :: ModuleHeader
  , fcChunk  :: Ast.Chunk
  , fcTokens :: [NameToken]
  , fcSource :: Text
  }

data DeclKey = DeclKey
  { dkName :: Text
  , dkKind :: DeclKind
  } deriving (Eq, Ord, Show)

type CtorKey = (FilePath, Text, Text) -- file, enumeration, constructor

data EffectKey
  = EffectLocal FilePath Text
  | EffectNative Text
  | EffectUnknown Text
  -- | An applied value whose effects the syntax does not determine, such as a
  --   function parameter or a callback.  A body containing it may perform any
  --   declared effect, so the effect check stays quiet for that function.
  | EffectAny
  deriving (Eq, Ord, Show)

data ImportedIdentity = ImportedIdentity
  { iiOrigin :: ImportOrigin
  , iiName   :: Text
  , iiKind   :: DeclKind
  } deriving (Eq, Ord, Show)

data Global = Global
  { gContexts          :: [FileCtx]
  , gContextMap        :: Map FilePath FileCtx
  , gDeclListByFile    :: Map FilePath [(Text, DeclKind)]
  , gDeclsByFile       :: Map FilePath (Set (Text, DeclKind))
  , gEnumCtorsByFile   :: Map FilePath (Map Text [Text])
  , gCtorEnum          :: Map (FilePath, Text) Text
  , gEffectOpsByFile   :: Map FilePath (Map Text [Text])
  , gOpEffectsByFile   :: Map FilePath (Map Text [Text])
  , gRowAliases        :: Map (FilePath, Text) Ast.EffRow
  , gFuncDefs          :: Map (FilePath, Text) Ast.Block
  , gFuncParams        :: Map (FilePath, Text) (Set Text)
  , gModuleOrigins     :: Map Text (Set ImportOrigin)
  , gBuiltinOpEffect   :: Map Text Text
  , gBuiltinEffects    :: Set Text
  , gAllOps            :: Map Text [(FilePath, Text)]
  , gSummaries         :: Map (FilePath, Text) (Set EffectKey)
  }

-- ---------------------------------------------------------------------------
-- Tokens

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
  TTVar n -> Just (NameToken (tokenSpan pos (T.length n) 1) n False)
  _ -> Nothing
  where
    tokenSpan (SourcePos _ line column) width padding = Span
      { spanFile = T.pack file
      , spanStartLine = unPos line
      , spanStartColumn = unPos column + padding
      , spanEndLine = unPos line
      , spanEndColumn = unPos column + padding + width
      }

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

-- | Built-in values whose latent row the type checker knows but that are not
--   declared as operations of a built-in effect.  A call still performs the
--   named effect, so the effect pass has to count it.
nativeValueEffects :: [(Text, Text)]
nativeValueEffects =
  [ ("/", "Error")
  , ("%", "Error")
  , ("at", "Error")
  , ("head", "Error")
  , ("tail", "Error")
  , ("ord", "Error")
  , ("chr", "Error")
  , ("at", "Error")
  , ("of_array", "Error")
  , ("assert", "Error")
  , ("parse", "Error")
  , ("range", "Error")
  , ("range.", "Error")
  ]

-- ---------------------------------------------------------------------------
-- Program metadata

fileEntry :: Program Ast.TopLevelStat -> (FilePath, Text) -> Maybe FileCtx
fileEntry prog (path', source) =
  let path = normalise path'
  in case parseTokensNamed path source of
      Left _ -> Nothing
      Right toks -> case parseTokNamed path chunk toks of
        Left _ -> Nothing
        Right fresh -> do
          loaded <- moduleAt prog path <|> moduleAt prog path'
          pure FileCtx
            { fcPath = path
            , fcHeader = Ast.modHeader loaded
            , fcChunk = fresh
            , fcTokens = nameTokensOf path toks
            , fcSource = source
            }

buildGlobal :: Program Ast.TopLevelStat -> Global
buildGlobal prog =
  let contexts = mapMaybe (fileEntry prog) (progSources prog)
      contextMap = Map.fromList [(fcPath c, c) | c <- contexts]
      declLists = Map.fromList [(fcPath c, declsOf c) | c <- contexts]
      declSets = Map.map Set.fromList declLists
      enumCtors = Map.fromList
        [ (fcPath c, Map.fromList
            [ (enum, map caseName cases)
            | Ast.EnumDef _ enum _ cases _ <- Ast.modDecls (fcChunk c)
            ])
        | c <- contexts
        ]
      ctorEnums = Map.fromList
        [ ((fcPath c, caseName ec), enum)
        | c <- contexts
        , Ast.EnumDef _ enum _ cases _ <- Ast.modDecls (fcChunk c)
        , ec <- cases
        ]
      effectOps = Map.fromList
        [ (fcPath c, Map.fromList
            [ (eff, [op | Ast.EffectOp _ op _ _ <- ops])
            | Ast.EffectDef _ eff _ ops _ <- Ast.modDecls (fcChunk c)
            ])
        | c <- contexts
        ]
      effectOpsForFile c = Map.findWithDefault Map.empty (fcPath c) effectOps
      opEffects = Map.fromList
        [ (fcPath c, Map.fromListWith (<>)
            [ (op, [eff])
            | (eff, ops) <- Map.toList (effectOpsForFile c)
            , op <- ops
            ])
        | c <- contexts
        ]
      rowAliases = Map.fromList
        [ ((fcPath c, name), row)
        | c <- contexts
        , Ast.RowDef _ name _ row _ <- Ast.modDecls (fcChunk c)
        ]
      funcDefs = Map.fromList
        [ ((fcPath c, name), body)
        | c <- contexts
        , Ast.FunctDef _ name _ _ _ _ _ body _ <- Ast.modDecls (fcChunk c)
        ]
      funcParams = Map.fromList
        [ ((fcPath c, name), Set.fromList
            [ argName | Ast.NamedFunctArg argName _ <- args, argName /= "_" ])
        | c <- contexts
        , Ast.FunctDef _ name _ _ args _ _ _ _ <- Ast.modDecls (fcChunk c)
        ]
      builtinOpEffect = Map.union
        (Map.fromList
          [ (bName b, eff)
          | b <- builtins
          , Op eff <- [bKind b]
          ])
        (Map.fromList nativeValueEffects)
      builtinEffects = Set.fromList (Map.elems builtinOpEffect)
      nativeOrigins = Map.fromList
        [ (name, Set.singleton (FromNative name))
        | name <- nub (moduleNames <> Set.toList builtinEffects)
        ]
      moduleOrigins = foldl' addFile nativeOrigins contexts
      addFile m c =
        foldl' (\acc key -> Map.insertWith Set.union key (Set.singleton (FromModule (fcPath c))) acc)
          m
          (originKeys c)
      originKeys c = nub
        [ mhName (fcHeader c)
        , T.pack (dropExtension (takeFileName (fcPath c)))
        , T.pack (dropExtension (fcPath c))
        ]
      allOps = Map.fromListWith (<>)
        [ (op, [(fcPath c, eff)])
        | c <- contexts
        , (eff, ops) <- Map.toList (effectOpsForFile c)
        , op <- ops
        ]
  in Global
      { gContexts = contexts
      , gContextMap = contextMap
      , gDeclListByFile = declLists
      , gDeclsByFile = declSets
      , gEnumCtorsByFile = enumCtors
      , gCtorEnum = ctorEnums
      , gEffectOpsByFile = effectOps
      , gOpEffectsByFile = opEffects
      , gRowAliases = rowAliases
      , gFuncDefs = funcDefs
      , gFuncParams = funcParams
      , gModuleOrigins = moduleOrigins
      , gBuiltinOpEffect = builtinOpEffect
      , gBuiltinEffects = builtinEffects
      , gAllOps = allOps
      , gSummaries = Map.empty
      }
  where
    declsOf c = [ (Ast.topLevelName d, Ast.declKindOf d) | d <- Ast.modDecls (fcChunk c) ]
    caseName (Ast.EnumCase _ n _ _) = n

-- ---------------------------------------------------------------------------
-- Resolution helpers used by the effect pass and by the syntax walk

data UseKind = UseValue | UseCtor | UseType | UseEffect | UseRow | UseOp
  deriving (Eq, Ord, Show)

kindMatchesUse :: UseKind -> DeclKind -> Bool
kindMatchesUse use kind = case use of
  UseValue -> namespaceOf kind == "value"
  UseCtor -> namespaceOf kind == "value"
  UseType -> kind == KindType || kind == KindEnum
  UseEffect -> kind == KindEffect
  UseRow -> kind == KindRow
  UseOp -> kind == KindEffect

isNativeOrigin :: ImportOrigin -> Bool
isNativeOrigin = \case
  FromNative _ -> True
  FromModule _ -> False

identityOfImported :: Imported -> ImportedIdentity
identityOfImported imp = ImportedIdentity (imOrigin imp) (imName imp) (imKind imp)

localEffectNames :: Global -> FilePath -> Set Text
localEffectNames g file =
  Set.fromList (Map.keys (Map.findWithDefault Map.empty file (gEffectOpsByFile g)))

localEffectOps :: Global -> FilePath -> Map Text [Text]
localEffectOps g file =
  Map.findWithDefault Map.empty file (gEffectOpsByFile g)

modulePathsFor :: Global -> Text -> [FilePath]
modulePathsFor g spelling =
  let fromOrigins =
        [ p
        | origin <- Set.toList (Map.findWithDefault Set.empty spelling (gModuleOrigins g))
        , FromModule p <- [origin]
        ]
      suffix = "/" <> T.unpack spelling
      fromSuffix =
        [ fcPath c
        | c <- gContexts g
        , let stem = dropExtension (fcPath c)
        , suffix `isSuffixOfPath` stem || T.unpack spelling == takeFileName stem
        ]
  in nub (fromOrigins <> fromSuffix)
  where
    isSuffixOfPath suffix path = reverse suffix `prefixOf` reverse path
    prefixOf [] _ = True
    prefixOf _ [] = False
    prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys

resolveEffectKey :: Global -> FileCtx -> Text -> Maybe EffectKey
resolveEffectKey g c spelling = case splitQualified spelling of
  Just (m, n) -> resolveQualifiedEffectKey g c m n
  Nothing ->
    let file = fcPath c
        local = localEffectNames g file
        imported =
          [ imp
          | imp <- Map.findWithDefault [] spelling (mhResolved (fcHeader c))
          , imKind imp == KindEffect
          , not (isNativeOrigin (imOrigin imp))
          ]
    in if spelling `Set.member` local
         then Just (EffectLocal file spelling)
         else case imported of
           (imp : _) -> case imOrigin imp of
             FromModule p -> Just (EffectLocal p (imName imp))
             FromNative m -> Just (EffectNative (imName imp))
               where _ = m
           [] -> if spelling `Set.member` gBuiltinEffects g
                   then Just (EffectNative spelling)
                   else Nothing

resolveQualifiedEffectKey :: Global -> FileCtx -> Text -> Text -> Maybe EffectKey
resolveQualifiedEffectKey g c m n =
  let spelling = m <> "::" <> n
      aliases = Map.findWithDefault [] spelling (mhQualified (fcHeader c))
      fromAlias = listToMaybe
        [ case qaOrigin a of
            FromModule p -> EffectLocal p (qaName a)
            FromNative _ -> EffectNative (qaName a)
        | a <- aliases
        , qaKind a == KindEffect
        ]
      fromModules = listToMaybe
        [ EffectLocal p n
        | p <- modulePathsFor g m
        , Map.member n (localEffectOps g p)
        ]
  in fromAlias <|> fromModules <|> if Set.member n (gBuiltinEffects g)
       then Just (EffectNative n)
       else Nothing

-- | The row alias a spelling names in this file, if it is one.
resolveRowTarget :: Global -> FileCtx -> Text -> Maybe (FilePath, Text)
resolveRowTarget g c spelling = case splitQualified spelling of
  Just (m, n) ->
    let aliases = Map.findWithDefault [] spelling (mhQualified (fcHeader c))
        fromAlias = listToMaybe
          [ (p, qaName a)
          | a <- aliases
          , qaKind a == KindRow
          , FromModule p <- [qaOrigin a]
          ]
    in fromAlias <|> listToMaybe
         [ (p, n)
         | p <- modulePathsFor g m
         , Map.member (p, n) (gRowAliases g)
         ]
  Nothing ->
    let file = fcPath c
    in if Map.member (file, spelling) (gRowAliases g)
         then Just (file, spelling)
         else listToMaybe
           [ (p, imName imp)
           | imp <- Map.findWithDefault [] spelling (mhResolved (fcHeader c))
           , imKind imp == KindRow
           , FromModule p <- [imOrigin imp]
           ]

-- | What an operation name denotes in this file.
data OpUse = OpUse
  { ouEffect    :: EffectKey
  , ouLocalDecl :: Maybe (FilePath, Text, Text) -- file, effect, operation
  } deriving (Eq, Show)

resolveOpUse :: Global -> FileCtx -> Text -> Maybe OpUse
resolveOpUse g c spelling = case splitQualified spelling of
  Just (m, op) ->
    let aliases = Map.findWithDefault [] spelling (mhQualified (fcHeader c))
        fromAlias = listToMaybe
          [ case qaOrigin a of
              FromModule p -> OpUse (EffectLocal p (qaName a)) Nothing
              FromNative _ -> OpUse
                (EffectNative (fromMaybe (qaName a)
                  (Map.lookup (qaName a) (gBuiltinOpEffect g))))
                Nothing
          | a <- aliases
          , qaOp a == Just op
            || (qaKind a == KindEffect && isNativeOrigin (qaOrigin a))
          ]
    in fromAlias <|> resolveQualifiedOp g m op
  Nothing ->
    let file = fcPath c
        op = spelling
        localHits =
          [ OpUse (EffectLocal file eff) (Just (file, eff, op))
          | (eff, ops) <- Map.toList (localEffectOps g file)
          , op `elem` ops
          ]
        importedHits =
          [ OpUse (EffectLocal p eff) Nothing
          | (_, imported) <- tableEntries (mhResolved (fcHeader c))
          , imKind imported == KindEffect
          , FromModule p <- [imOrigin imported]
          , let eff = imName imported
          , op `elem` Map.findWithDefault [] eff (localEffectOps g p)
          ]
        builtinHit = do
          eff <- Map.lookup op (gBuiltinOpEffect g)
          pure (OpUse (EffectNative eff) Nothing)
    in listToMaybe localHits
         <|> listToMaybe importedHits
         <|> builtinHit

resolveQualifiedOp :: Global -> Text -> Text -> Maybe OpUse
resolveQualifiedOp g _m op =
  let moduleHits =
        [ OpUse (EffectLocal p eff) Nothing
        | p <- modulePathsFor g _m
        , (eff, ops) <- Map.toList (localEffectOps g p)
        , op `elem` ops
        ]
      builtinHits =
        [ OpUse (EffectNative eff) Nothing
        | Builtin m n _ <- builtins
        , m == _m || n == _m
        , n == op
        , Just eff <- [Map.lookup n (gBuiltinOpEffect g)]
        ]
  in listToMaybe moduleHits <|> listToMaybe builtinHits

-- ---------------------------------------------------------------------------
-- Concrete effect sets of rows and function bodies

eConsEffect :: Global -> FileCtx -> Ast.ECons -> Maybe EffectKey
eConsEffect g c (Ast.ECons name _) = resolveEffectKey g c name

-- | Effects a body performs, with calls to local and module functions resolved
--   through the current fixed-point summary.
bodyEffects :: Global -> FileCtx -> Set Text -> Ast.Block -> Set EffectKey
bodyEffects g c locals = effectsBlock g (gSummaries g) c locals

effectsBlock :: Global -> Map (FilePath, Text) (Set EffectKey)
             -> FileCtx -> Set Text -> Ast.Block -> Set EffectKey
effectsBlock g sums c locals (Ast.Block stats result) =
  let (statEffects, locals') = foldl' step (Set.empty, locals) stats
  in statEffects <> effectsExp g sums c locals' result
  where
    step (acc, scope) st = case Ast.bsNode st of
      Ast.BExpNode e ->
        (acc <> effectsExp g sums c scope e, scope)
      Ast.BBindDefNode (Ast.BindDef isRec _ (Ast.LambdaParam name _) rhs _) ->
        let rhsScope =
              if isRec then
                if name == "_" then scope else Set.insert name scope
              else scope
            acc' = acc <> effectsExp g sums c rhsScope rhs
            scope' = if name == "_" then scope else Set.insert name scope
        in (acc', scope')
      Ast.BAssignNode (Ast.Assign _ _ rhs) ->
        (acc <> effectsExp g sums c scope rhs, scope)

effectsExp :: Global -> Map (FilePath, Text) (Set EffectKey)
           -> FileCtx -> Set Text -> Ast.Exp -> Set EffectKey
effectsExp g sums c locals (Ast.Exp _ node) = case node of
  Ast.NName name -> valueNameEffects g c locals name
  Ast.NApply f x ->
    callOrExpr f <> effectsArgument x
  Ast.NDollar f x ->
    callOrExpr f <> effectsArgument x
  Ast.NLiteral lit -> effectsLiteral g sums c locals lit
  Ast.NPair l r -> effectsExp g sums c locals l <> effectsExp g sums c locals r
  Ast.NLet pat value body ->
    let names = Set.fromList (letPatternNames pat)
        valueScope = if isRecursiveLetPattern pat then locals <> names else locals
    in effectsExp g sums c valueScope value
      <> effectsExp g sums c (locals <> names) body
  Ast.NUsing name value body ->
    effectsExp g sums c locals value
      <> effectsExp g sums c (Set.insert name locals) body
  Ast.NBacktick op l r ->
    (if Set.member op locals then Set.singleton EffectAny else callName op)
      <> effectsExp g sums c locals l <> effectsExp g sums c locals r
  Ast.NPropAccess e _ -> effectsExp g sums c locals e
  Ast.NIfThenElse cond yes no ->
    Set.unions
      [ effectsExp g sums c locals cond
      , effectsExp g sums c locals yes
      , effectsExp g sums c locals no
      ]
  Ast.NUnder (Ast.Under effect body clauses thenName thenBlock) ->
    let bodyEff = effectsBlock g sums c locals body
        handled = eConsEffect g c effect
        body' = maybe bodyEff (`Set.delete` bodyEff) handled
        clausesEff = Set.unions
          [ effectsBlock g sums c
              (locals <> Set.fromList (filter (/= "_") args)) clauseBody
          | Ast.HandlerClause _ args clauseBody <- clauses
          ]
        thenEff = effectsBlock g sums c
          (if thenName == "." then locals else Set.insert thenName locals)
          thenBlock
    in body' <> clausesEff <> thenEff
  Ast.NResume e -> effectsExp g sums c locals e
  Ast.NParen block -> effectsBlock g sums c locals block
  Ast.NWith e _ _ -> effectsExp g sums c locals e
  Ast.NAnnot e _ -> effectsExp g sums c locals e
  Ast.NMatch subject clauses ->
    effectsExp g sums c locals subject <> Set.unions
      [ maybe Set.empty (effectsExp g sums c clauseScope) guard
          <> effectsBlock g sums c clauseScope body
      | Ast.MatchClause patterns guard body <- clauses
      , let clauseScope = locals <> Set.fromList (concatMap patNames patterns)
      ]
  where
    callOrExpr f = case Ast.expNode f of
      Ast.NName name
        | Set.member name locals -> Set.singleton EffectAny
        | name == "." -> Set.empty
        | otherwise -> callName name
      Ast.NLiteral (Ast.LLambda lam) -> lambdaApplyEffects lam
      Ast.NParen (Ast.Block [] e) -> callOrExpr e
      Ast.NAnnot e _ -> callOrExpr e
      _ -> effectsExp g sums c locals f <> Set.singleton EffectAny
    lambdaApplyEffects (Ast.LambdaLiteral _ _ mhead body) = case mhead of
      Nothing -> effectsBlock g sums c locals body
      Just (Ast.LambdaHead [Ast.LambdaParam param _] _) ->
        effectsBlock g sums c
          (if param == "_" then locals else Set.insert param locals) body
      _ -> Set.empty
    -- A lambda handed to a call may run there, as with `map` or `foldl`, so
    -- its body counts as part of the caller's effects.
    effectsArgument x = case Ast.expNode x of
      Ast.NLiteral (Ast.LLambda lam) -> lambdaBodyEffects lam
      Ast.NParen (Ast.Block [] e) -> effectsArgument e
      _ -> effectsExp g sums c locals x
    lambdaBodyEffects (Ast.LambdaLiteral _ _ mhead body) =
      let params = case mhead of
            Nothing -> []
            Just (Ast.LambdaHead ps _) ->
              [ p | Ast.LambdaParam p _ <- ps, p /= "_" ]
      in effectsBlock g sums c (locals <> Set.fromList params) body
    callName name
      | name == "." || Set.member name locals = Set.empty
      | otherwise = callEffects g c sums name

-- | Effects performed by using a name as a value.  A function value is not
--   called, so its latent row is not performed; an operation value performs
--   its effect, as the type checker charges it.
valueNameEffects :: Global -> FileCtx -> Set Text -> Text -> Set EffectKey
valueNameEffects g c locals name
  | name == "." || Set.member name locals = Set.empty
  | otherwise = case splitQualified name of
      Nothing ->
        let file = fcPath c
            localDecls = Map.findWithDefault Set.empty file (gDeclsByFile g)
            localFunc = (name, KindFunct) `Set.member` localDecls
              || (name, KindVal) `Set.member` localDecls
            importedFuncs =
              [ ()
              | imp <- Map.findWithDefault [] name (mhResolved (fcHeader c))
              , imKind imp == KindFunct || imKind imp == KindVal
              , FromModule _ <- [imOrigin imp]
              ]
        in if localFunc || not (null importedFuncs)
             then Set.empty
             else maybe Set.empty (Set.singleton . ouEffect)
               (resolveOpUse g c name)
      Just (m, n) ->
        let aliases = Map.findWithDefault [] name (mhQualified (fcHeader c))
            aliasFuncs =
              [ ()
              | a <- aliases
              , qaKind a == KindFunct || qaKind a == KindVal
              , FromModule _ <- [qaOrigin a]
              ]
            pathFuncs =
              [ ()
              | p <- modulePathsFor g m
              , Map.member (p, n) (gFuncDefs g)
              ]
        in if not (null aliasFuncs) || not (null pathFuncs)
             then Set.empty
             else maybe Set.empty (Set.singleton . ouEffect)
               (resolveOpUse g c name)

effectsLiteral :: Global -> Map (FilePath, Text) (Set EffectKey)
               -> FileCtx -> Set Text -> Ast.Literal -> Set EffectKey
effectsLiteral g sums c locals = \case
  Ast.LAtom _ -> Set.empty
  Ast.LArray ar -> case ar of
    Ast.ArrayLiteral entries -> Set.unions
      [ case entry of
          Ast.AEExp e -> effectsExp g sums c locals e
          Ast.AESpread e -> effectsExp g sums c locals e
      | entry <- entries
      ]
    Ast.ArrayRange start step bound ->
      Set.insert (EffectNative "Error") $ Set.unions
        [ effectsExp g sums c locals start
        , effectsExp g sums c locals step
        , effectsExp g sums c locals bound
        ]
    Ast.ArrayComprehension element gens ->
      let step (scoped, acc) (Ast.ArrayGenerator pat source guard) =
            let names = Set.fromList (letPatternNames pat)
                scoped' = scoped <> names
                acc' = acc
                  <> effectsExp g sums c scoped source
                  <> maybe Set.empty (effectsExp g sums c scoped') guard
            in (scoped', acc')
          (finalScope, genEffects) = foldl step (locals, Set.empty) gens
      in genEffects <> effectsExp g sums c finalScope element
  Ast.LLambda _ -> Set.empty
  Ast.LRecord (Ast.RecordLiteral base binds) ->
    maybe Set.empty (effectsExp g sums c locals) base
      <> Set.unions
        [ effectsExp g sums c locals e
        | Ast.BindDef _ _ _ e _ <- binds
        ]

callEffects :: Global -> FileCtx -> Map (FilePath, Text) (Set EffectKey)
            -> Text -> Set EffectKey
callEffects g c sums spelling
  | spelling == "." = Set.empty
  | otherwise = case splitQualified spelling of
      Nothing ->
        let file = fcPath c
            localDecls = Map.findWithDefault Set.empty file (gDeclsByFile g)
            name = spelling
            localFunc = (name, KindFunct) `Set.member` localDecls
            importedFuncs =
              [ (p, imName imp)
              | imp <- Map.findWithDefault [] name (mhResolved (fcHeader c))
              , imKind imp == KindFunct
              , FromModule p <- [imOrigin imp]
              ]
        in if localFunc
             then Map.findWithDefault Set.empty (file, name) sums
             else case importedFuncs of
               ((p, n) : _) -> Map.findWithDefault Set.empty (p, n) sums
               [] -> case resolveOpUse g c spelling of
                 Just resolved -> Set.singleton (ouEffect resolved)
                 Nothing -> maybe Set.empty (Set.singleton . EffectNative)
                   (Map.lookup name (gBuiltinOpEffect g))
      Just (m, n) ->
        let aliases = Map.findWithDefault [] spelling (mhQualified (fcHeader c))
            aliasTargets =
              [ case qaOrigin a of
                  FromModule p | kindMatchesUse UseValue (qaKind a) ||
                                 qaKind a == KindEffect -> (p, qaName a)
                  _ -> ("", "")
              | a <- aliases
              , qaKind a /= KindEffect
              ]
            aliasFuncs = [ t | t@(p, _) <- aliasTargets, not (null p), Map.member t sums ]
            pathTargets =
              [ (p, n)
              | p <- modulePathsFor g m
              , Map.member (p, n) (gFuncDefs g)
              ]
            opTargets =
              [ ouEffect resolved
              | p <- modulePathsFor g m
              , (eff, ops) <- Map.toList (localEffectOps g p)
              , n `elem` ops
              , let resolved = OpUse (EffectLocal p eff) Nothing
              ]
            builtinTargets =
              [ EffectNative eff
              | Builtin bm bn _ <- builtins
              , bm == m || bn == m
              , bn == n
              , Just eff <- [Map.lookup bn (gBuiltinOpEffect g)]
              ]
        in case aliasFuncs <> pathTargets of
             ((p, name) : _) -> Map.findWithDefault Set.empty (p, name) sums
             [] -> case opTargets <> builtinTargets of
               (key : _) -> Set.singleton key
               [] -> Set.empty

letPatternNames :: Ast.LetPattern -> [Text]
letPatternNames = \case
  Ast.LPParam (Ast.LambdaParam name _) -> [name]
  Ast.LPRec (Ast.LambdaParam name _) -> [name]
  Ast.LPATom atom -> atomNames atom
  where
    atomNames = \case
      Ast.ALPNil -> []
      Ast.ALPUnderscore -> []
      Ast.ALPPair l r -> letPatternNames l <> letPatternNames r
      Ast.ALPParen p -> letPatternNames p
      Ast.ALPRecord props -> concat
        [ case nested of
            Nothing -> [name]
            Just sub -> atomNames sub
        | Ast.AtomLetPatternRecordProp _ (Ast.LambdaParam name _) nested <- props
        ]

isRecursiveLetPattern :: Ast.LetPattern -> Bool
isRecursiveLetPattern = \case
  Ast.LPRec _ -> True
  _ -> False

patNames :: Ast.Pattern -> [Text]
patNames pat = case Ast.patNode pat of
  Ast.PInt _ -> []
  Ast.PFloat _ -> []
  Ast.PString _ -> []
  Ast.PNil -> []
  Ast.PBoolean _ -> []
  Ast.PName name -> [name]
  Ast.PVal _ _ -> []
  Ast.PArray ps tailP -> concatMap patNames ps <> maybe [] patNames tailP
  Ast.PTuple ps -> concatMap patNames ps
  Ast.PCon _ ps -> concatMap patNames ps
  Ast.PAs inner name -> patNames inner <> [name]
  Ast.PCast inner _ -> patNames inner
  Ast.PWildcard -> []
  Ast.PParen inner -> patNames inner
  Ast.PRecord fs _ -> concatMap (maybe [] patNames . Ast.pfPattern) fs
  Ast.PStarts l r -> patNames l <> patNames r
  Ast.PEnds l r -> patNames l <> patNames r

computeSummaries :: Global -> Map (FilePath, Text) (Set EffectKey)
computeSummaries g =
  let funcs =
        [ (key, c, Map.findWithDefault Set.empty key (gFuncParams g), body)
        | c <- gContexts g
        , Ast.FunctDef _ name _ _ _ _ _ body _ <- Ast.modDecls (fcChunk c)
        , let key = (fcPath c, name)
        ]
      limit = length funcs + 2
      loop 0 sums = sums
      loop n sums =
        let sums' = Map.fromList
              [ (key, effectsBlock g sums c params body)
              | (key, c, params, body) <- funcs
              ]
        in if sums' == sums then sums' else loop (n - 1) sums'
  in loop limit Map.empty

-- ---------------------------------------------------------------------------
-- Syntax walk

data Pending = Pending
  { peGroup :: WarningGroup
  , peName  :: Text
  , peSpan  :: Maybe Span
  , peUsed  :: Bool
  }

data WalkState = WalkState
  { wsGlobal            :: Global
  , wsFile              :: FileCtx
  , wsSettings          :: WarningSettings
  , wsPending           :: Map Int Pending
  , wsNextId            :: Int
  , wsValueScopes       :: [Map Text [Int]]
  , wsTypeScopes        :: [Map Text [Int]]
  , wsClaimed           :: Set (Int, Int)
  , wsCurrentDecl       :: Maybe (Text, DeclKind)
  , wsDeclRefs          :: Map (Text, DeclKind) (Set (Text, DeclKind))
  , wsFieldDecls        :: Map Text [Span]
  , wsFieldUses         :: Set Text
  , wsImportUses        :: Set ImportedIdentity
  , wsOriginsUsed       :: Set ImportOrigin
  , wsCtorUsesByDecl    :: Map (Text, DeclKind) (Set CtorKey)
  , wsAllCtorUses       :: Set CtorKey
  , wsOpDeclUses        :: Set (FilePath, Text, Text)
  , wsDeclTokens        :: Map (Text, DeclKind) (Maybe Span)
  , wsCtorTokens        :: Map CtorKey Span
  , wsOpDecls           :: [(Text, Text, Maybe Span)]
  , wsFnDeclaredEffects :: Map Text [(EffectKey, Text, Span)]
  }

type Walk = State WalkState

tokenKey :: NameToken -> (Int, Int)
tokenKey t = (spanStartLine (ntSpan t), spanStartColumn (ntSpan t))

spanStartPos :: Span -> (Int, Int)
spanStartPos sp = (spanStartLine sp, spanStartColumn sp)

spanEndPos :: Span -> (Int, Int)
spanEndPos sp = (spanEndLine sp, spanEndColumn sp)

claimMatching :: (NameToken -> Bool) -> Walk (Maybe NameToken)
claimMatching matches = do
  st <- get
  case find (\t -> matches t && tokenKey t `Set.notMember` wsClaimed st) (fcTokens (wsFile st)) of
    Nothing -> pure Nothing
    Just token -> do
      modify' $ \s -> s {wsClaimed = Set.insert (tokenKey token) (wsClaimed s)}
      pure (Just token)

takeTokenWithinNT :: Span -> Text -> Maybe Bool -> Walk (Maybe NameToken)
takeTokenWithinNT region text infix' = claimMatching matches
  where
    matches token =
      ntText token == text
        && maybe True (== ntInfix token) infix'
        && within region (ntSpan token)

takeTokenAfterNT :: (Int, Int) -> Span -> Text -> Maybe Bool -> Walk (Maybe NameToken)
takeTokenAfterNT cursor region text infix' = claimMatching matches
  where
    matches token =
      ntText token == text
        && maybe True (== ntInfix token) infix'
        && spanStartPos (ntSpan token) >= cursor
        && within region (ntSpan token)

claimQualifierToken :: Span -> Text -> Span -> Walk ()
claimQualifierToken region qualifier nameSpan =
  go (spanStartPos nameSpan) (reverse (T.splitOn "::" qualifier))
  where
    go :: (Int, Int) -> [Text] -> Walk ()
    go _ [] = pure ()
    go bound (segment : rest) = do
      st <- get
      let candidates =
            [ token
            | token <- fcTokens (wsFile st)
            , ntText token == segment
            , tokenKey token `Set.notMember` wsClaimed st
            , within region (ntSpan token)
            , spanEndPos (ntSpan token) <= bound
            ]
          ordered = sortOn (spanStartPos . ntSpan) candidates
      case reverse ordered of
        (token : _) -> do
          modify' $ \s -> s {wsClaimed = Set.insert (tokenKey token) (wsClaimed s)}
          go (spanStartPos (ntSpan token)) rest
        [] -> pure ()

declareBinderToken :: Text -> Span -> Walk (Maybe NameToken)
declareBinderToken name region = takeTokenWithinNT region name Nothing

newPending :: WarningGroup -> Text -> Maybe Span -> Walk Int
newPending group name msp = do
  ident <- gets wsNextId
  modify' $ \s -> s
    { wsNextId = ident + 1
    , wsPending = Map.insert ident (Pending group name msp False) (wsPending s)
    }
  pure ident

markPendingUsed :: Int -> Walk ()
markPendingUsed ident =
  modify' $ \s -> s
    { wsPending = Map.adjust (\p -> p {peUsed = True}) ident (wsPending s)
    }

markPendingUsedAll :: [Int] -> Walk ()
markPendingUsedAll = mapM_ markPendingUsed

declareBinder :: WarningGroup -> Text -> Span -> Walk (Maybe Int)
declareBinder group name region
  | name == "_" || name == "." = pure Nothing
  | otherwise = do
      mt <- declareBinderToken name region
      Just <$> newPending group name (ntSpan <$> mt)

declareBinderWithSpan :: WarningGroup -> Text -> Maybe Span -> Walk (Maybe Int)
declareBinderWithSpan group name msp
  | name == "_" || name == "." = pure Nothing
  | otherwise = Just <$> newPending group name msp

lookupScope :: Text -> [Map Text [Int]] -> Maybe [Int]
lookupScope name scopes = listToMaybe
  [ idents | scope <- scopes, Just idents <- [Map.lookup name scope] ]

withValueScope :: Walk a -> Walk a
withValueScope action = do
  saved <- gets wsValueScopes
  modify' $ \s -> s {wsValueScopes = Map.empty : saved}
  result <- action
  modify' $ \s -> s {wsValueScopes = saved}
  pure result

withValueBindings :: [(Text, Maybe Int)] -> Walk a -> Walk a
withValueBindings binds action = do
  saved <- gets wsValueScopes
  let scope = Map.fromListWith (<>)
        [ (n, [i]) | (n, Just i) <- binds, n /= "_", n /= "." ]
  modify' $ \s -> s {wsValueScopes = scope : saved}
  result <- action
  modify' $ \s -> s {wsValueScopes = saved}
  pure result

bindCurrentValue :: Text -> Maybe Int -> Walk ()
bindCurrentValue _ Nothing = pure ()
bindCurrentValue name (Just ident)
  | name == "_" || name == "." = pure ()
  | otherwise = modify' $ \s -> s
      { wsValueScopes = case wsValueScopes s of
          scope : rest -> Map.insertWith (<>) name [ident] scope : rest
          [] -> [Map.singleton name [ident]]
      }

withTypeBindings :: [(Text, Maybe Int)] -> Walk a -> Walk a
withTypeBindings binds action = do
  saved <- gets wsTypeScopes
  let scope = Map.fromListWith (<>)
        [ (n, [i]) | (n, Just i) <- binds, n /= "_" ]
  modify' $ \s -> s {wsTypeScopes = scope : saved}
  result <- action
  modify' $ \s -> s {wsTypeScopes = saved}
  pure result

declareTypeVars :: Span -> [Text] -> Walk [(Text, Maybe Int)]
declareTypeVars region names = forM names $ \name ->
  if name == "_" then pure (name, Nothing) else do
    mt <- declareBinderToken name region
    ident <- newPending GTypeVariables name (ntSpan <$> mt)
    pure (name, Just ident)

withTypeVars :: Span -> [Text] -> Walk a -> Walk a
withTypeVars region names action = do
  binds <- declareTypeVars region names
  withTypeBindings binds action

typeParamNames :: Ast.TypeParams -> [Text]
typeParamNames (Ast.TypeParams names) = names

effParamNames :: Ast.EffParams -> [Text]
effParamNames (Ast.EffParams effects rows) = effects <> rows

typeVarUse :: Text -> Span -> Walk (Maybe Span)
typeVarUse name region = do
  mt <- takeTokenWithinNT region name Nothing
  scopes <- gets wsTypeScopes
  case lookupScope name scopes of
    Just idents -> markPendingUsedAll idents
    Nothing -> pure ()
  pure (ntSpan <$> mt)

markIdentity :: ImportedIdentity -> Walk ()
markIdentity ident = modify' $ \s -> s
  { wsImportUses = Set.insert ident (wsImportUses s)
  , wsOriginsUsed = Set.insert (iiOrigin ident) (wsOriginsUsed s)
  }

markOrigin :: ImportOrigin -> Walk ()
markOrigin origin = modify' $ \s -> s {wsOriginsUsed = Set.insert origin (wsOriginsUsed s)}

markLocalDecl :: (Text, DeclKind) -> Walk ()
markLocalDecl key = do
  cur <- gets wsCurrentDecl
  case cur of
    Just source ->
      modify' $ \s -> s
        { wsDeclRefs = Map.insertWith Set.union source (Set.singleton key) (wsDeclRefs s)
        }
    Nothing -> pure ()

markCtorUse :: CtorKey -> Walk ()
markCtorUse key@(p, enum, _) = do
  file <- fcPath . wsFile <$> get
  modify' $ \s -> s
    { wsAllCtorUses = Set.insert key (wsAllCtorUses s)
    , wsCtorUsesByDecl = case wsCurrentDecl s of
        Just source -> Map.insertWith Set.union source (Set.singleton key) (wsCtorUsesByDecl s)
        Nothing -> wsCtorUsesByDecl s
    }
  when (p == file) $ markLocalDecl (enum, KindEnum)

markFieldUse :: Text -> Walk ()
markFieldUse name = modify' $ \s -> s {wsFieldUses = Set.insert name (wsFieldUses s)}

declareField :: Text -> Span -> Walk ()
declareField name tokenSpan = modify' $ \s -> s
  { wsFieldDecls = Map.insertWith (<>) name [tokenSpan] (wsFieldDecls s) }

claimFieldUseToken :: Span -> Text -> Walk (Maybe Span)
claimFieldUseToken region name = do
  mt <- takeTokenWithinNT region name Nothing
  markFieldUse name
  pure (ntSpan <$> mt)

nativeKindOf :: Builtin -> DeclKind
nativeKindOf b = case bKind b of
  Op _ -> KindEffect
  Native -> KindFunct
  TypeDirected -> KindFunct
  Constant -> KindVal

resolvedEntries :: FileCtx -> Text -> [Imported]
resolvedEntries c name = Map.findWithDefault [] name (mhResolved (fcHeader c))

localCtorKey :: Global -> FilePath -> Text -> Maybe CtorKey
localCtorKey g file name = do
  enum <- Map.lookup (file, name) (gCtorEnum g)
  pure (file, enum, name)

localDeclExists :: Global -> FilePath -> Text -> DeclKind -> Bool
localDeclExists g file name kind =
  (name, kind) `Set.member` Map.findWithDefault Set.empty file (gDeclsByFile g)

localDeclKind :: Global -> FilePath -> Text -> [DeclKind] -> Maybe DeclKind
localDeclKind g file name kinds = listToMaybe
  [ kind
  | kind <- kinds
  , localDeclExists g file name kind
  ]

claimAndUse :: UseKind -> Text -> Span -> Maybe Bool -> Walk (Maybe Span)
claimAndUse use spelling region infix' = do
  let (qualifier, localName) = case splitQualified spelling of
        Just (m, n) -> (Just m, n)
        Nothing -> (Nothing, spelling)
  mt <- takeTokenWithinNT region localName infix'
  case (mt, qualifier) of
    (Just token, Just m) -> claimQualifierToken region m (ntSpan token)
    _ -> pure ()
  case qualifier of
    Just m -> useQualified use spelling m localName
    Nothing -> useUnqualified use localName
  pure (ntSpan <$> mt)

useQualified :: UseKind -> Text -> Text -> Text -> Walk ()
useQualified use spelling m name = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
      aliases = Map.findWithDefault [] spelling (mhQualified (fcHeader c))
      matching =
        [ a
        | a <- aliases
        , kindMatchesUse use (qaKind a)
            || (use == UseValue && qaKind a == KindEffect)
        ]
  case listToMaybe matching of
    Just a -> do
      markIdentity (ImportedIdentity (qaOrigin a) (qaName a) (qaKind a))
      case qaOrigin a of
        FromModule p -> do
          let enums = [ e | e <- optToList (qaEnum a) ] <> optToList (Map.lookup (p, qaName a) (gCtorEnum g))
          forM_ enums $ \enum -> markCtorUse (p, enum, qaName a)
        FromNative _ -> pure ()
    Nothing
      | use == UseValue || use == UseOp -> do
          case resolveOpUse g c spelling of
            Just resolved -> markOpUse spelling resolved
            Nothing -> fallbackQualifiedUse use m name
      | otherwise -> fallbackQualifiedUse use m name
  where
    optToList = foldr (:) []

fallbackQualifiedUse :: UseKind -> Text -> Text -> Walk ()
fallbackQualifiedUse use m name = do
  st <- get
  let g = wsGlobal st
  forM_ (modulePathsFor g m) $ \p ->
    case Map.lookup p (gContextMap g) of
      Just pc ->
        forM_ (tableEntries (mhPublished (fcHeader pc))) $ \(local, imp) ->
          when (local == name && kindMatchesUse use (imKind imp)) $
            markIdentity (identityOfImported imp)
      Nothing -> pure ()
  case use of
    UseValue -> do
      forM_ [ bModule b | b <- builtins, bName b == name, (bModule b == m || name == m) ] $ \bm ->
        markIdentity (ImportedIdentity (FromNative bm) name (KindEffect))
      markOrigin (FromNative m)
    UseEffect -> markOrigin (FromNative m)
    _ -> pure ()

useUnqualified :: UseKind -> Text -> Walk ()
useUnqualified use name = case use of
  UseValue -> do
    values <- gets wsValueScopes
    case lookupScope name values of
      Just idents -> markPendingUsedAll idents
      Nothing -> useValueGlobal name
  UseCtor -> useCtorGlobal name
  UseType -> useTypeGlobal name
  UseEffect -> useEffectGlobal name
  UseRow -> useRowGlobal name
  UseOp -> recordOpUseName name

useValueGlobal :: Text -> Walk ()
useValueGlobal name = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
      file = fcPath c
  case localCtorKey g file name of
    Just key -> markCtorUse key
    Nothing ->
      case localDeclKind g file name [KindFunct, KindVal] of
        Just kind -> markLocalDecl (name, kind)
        Nothing -> do
          let entries = resolvedEntries c name
              matching =
                [ imp
                | imp <- entries
                , imKind imp == KindFunct || imKind imp == KindVal
                    || (imKind imp == KindEffect && isNativeOrigin (imOrigin imp))
                ]
          case matching of
            [] -> recordOpUseName name
            imps -> forM_ imps (markValueImport g)

markValueImport :: Global -> Imported -> Walk ()
markValueImport g imp = do
  markIdentity (identityOfImported imp)
  case imOrigin imp of
    FromModule p | imKind imp == KindFunct ->
      case Map.lookup (p, imName imp) (gCtorEnum g) of
        Just enum -> do
          markCtorUse (p, enum, imName imp)
          markIdentity (ImportedIdentity (FromModule p) enum KindEnum)
        Nothing -> pure ()
    _ -> pure ()

useCtorGlobal :: Text -> Walk ()
useCtorGlobal name = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
      file = fcPath c
  case localCtorKey g file name of
    Just key -> markCtorUse key
    Nothing -> do
      let matching = [ imp | imp <- resolvedEntries c name, imKind imp == KindFunct ]
      forM_ matching (markValueImport g)

useTypeGlobal :: Text -> Walk ()
useTypeGlobal name = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
      file = fcPath c
  case localDeclKind g file name [KindType, KindEnum] of
    Just kind -> markLocalDecl (name, kind)
    Nothing ->
      forM_ [ imp | imp <- resolvedEntries c name, kindMatchesUse UseType (imKind imp) ] $
        markIdentity . identityOfImported

useRowGlobal :: Text -> Walk ()
useRowGlobal name = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
      file = fcPath c
  case localDeclKind g file name [KindRow] of
    Just kind -> markLocalDecl (name, kind)
    Nothing ->
      forM_ [ imp | imp <- resolvedEntries c name, imKind imp == KindRow ] $
        markIdentity . identityOfImported

useEffectGlobal :: Text -> Walk ()
useEffectGlobal name = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
      file = fcPath c
  case resolveEffectKey g c name of
    Just key -> markEffectKey key
    Nothing -> case localDeclKind g file name [KindEffect] of
      Just kind -> markLocalDecl (name, kind)
      Nothing ->
        forM_ [ imp | imp <- resolvedEntries c name, imKind imp == KindEffect ] $
          markIdentity . identityOfImported

markEffectKey :: EffectKey -> Walk ()
markEffectKey = \case
  EffectAny -> pure ()
  EffectLocal p eff -> do
    file <- fcPath . wsFile <$> get
    if p == file
      then markLocalDecl (eff, KindEffect)
      else do
        markIdentity (ImportedIdentity (FromModule p) eff KindEffect)
        markOrigin (FromModule p)
  EffectNative eff -> markOrigin (FromNative eff)
  EffectUnknown _ -> pure ()

recordOpUseName :: Text -> Walk ()
recordOpUseName spelling = do
  st <- get
  let g = wsGlobal st
      c = wsFile st
  case resolveOpUse g c spelling of
    Just resolved -> markOpUse spelling resolved
    Nothing -> pure ()

markOpUse :: Text -> OpUse -> Walk ()
markOpUse spelling resolved = do
  st <- get
  let g = wsGlobal st
      file = fcPath (wsFile st)
      opName = maybe spelling snd (splitQualified spelling)
  case ouEffect resolved of
    EffectLocal p eff -> do
      when (p == file) $ do
        let ops = Map.findWithDefault [] eff (localEffectOps g file)
        when (opName `elem` ops) $
          modify' $ \s -> s
            { wsOpDeclUses = Set.insert (file, eff, opName) (wsOpDeclUses s) }
        markLocalDecl (eff, KindEffect)
      when (p /= file) $ do
        markIdentity (ImportedIdentity (FromModule p) eff KindEffect)
        markOrigin (FromModule p)
    EffectNative eff -> do
      markOrigin (FromNative eff)
      case [ bModule b | b <- builtins, bName b == opName, Op _ <- [bKind b] ] of
        (bm : _) -> markIdentity (ImportedIdentity (FromNative bm) opName KindEffect)
        [] -> pure ()
    EffectUnknown _ -> pure ()
    EffectAny -> pure ()

claimUseToken :: Text -> Span -> Maybe Bool -> Walk (Maybe NameToken)
claimUseToken spelling region infix' = do
  let (qualifier, localName) = case splitQualified spelling of
        Just (m, n) -> (Just m, n)
        Nothing -> (Nothing, spelling)
  mt <- takeTokenWithinNT region localName infix'
  case (mt, qualifier) of
    (Just token, Just m) -> claimQualifierToken region m (ntSpan token)
    _ -> pure ()
  pure mt

applySpellingUse :: UseKind -> Text -> Walk ()
applySpellingUse use spelling = case splitQualified spelling of
  Just (m, n) -> useQualified use spelling m n
  Nothing -> useUnqualified use spelling

walkChunk :: Ast.Chunk -> Walk ()
walkChunk (Ast.Module _ decls) = mapM_ walkDecl decls

withCurrentDecl :: (Text, DeclKind) -> Walk a -> Walk a
withCurrentDecl key action = do
  saved <- gets wsCurrentDecl
  modify' $ \s -> s {wsCurrentDecl = Just key}
  result <- action
  modify' $ \s -> s {wsCurrentDecl = saved}
  pure result

recordDeclToken :: (Text, DeclKind) -> Span -> Text -> Walk ()
recordDeclToken key region name = do
  mt <- takeTokenWithinNT region name Nothing
  modify' $ \s -> s {wsDeclTokens = Map.insert key (ntSpan <$> mt) (wsDeclTokens s)}

walkDecl :: Ast.TopLevelStat -> Walk ()
walkDecl = \case
  Ast.TypeDef sp name tps typ _ ->
    withCurrentDecl (name, KindType) $ do
      recordDeclToken (name, KindType) sp name
      withTypeVars sp (typeParamNames tps) (walkTyp sp typ)
  Ast.EffectDef sp name tps ops _ ->
    withCurrentDecl (name, KindEffect) $ do
      recordDeclToken (name, KindEffect) sp name
      withTypeVars sp (typeParamNames tps) $
        forM_ ops $ \(Ast.EffectOp _ op funct _) -> do
          mt <- takeTokenWithinNT sp op Nothing
          modify' $ \s -> s {wsOpDecls = (name, op, ntSpan <$> mt) : wsOpDecls s}
          walkFunct sp funct
  Ast.ForeignEffectDef sp name _lib ops _ ->
    withCurrentDecl (name, KindEffect) $ do
      recordDeclToken (name, KindEffect) sp name
      forM_ ops $ \(Ast.ForeignOperation _ _ op funct _) -> do
        mt <- takeTokenWithinNT sp op Nothing
        modify' $ \s -> s {wsOpDecls = (name, op, ntSpan <$> mt) : wsOpDecls s}
        walkFunct sp funct
  Ast.ForeignTypeDef sp _lib name _close _ ->
    withCurrentDecl (name, KindType) $
      recordDeclToken (name, KindType) sp name
  Ast.OpaqueTypeDef sp name tps typ _ ->
    withCurrentDecl (name, KindType) $ do
      recordDeclToken (name, KindType) sp name
      withTypeVars sp (typeParamNames tps) (walkTyp sp typ)
  Ast.RowDef sp name tps row _ ->
    withCurrentDecl (name, KindRow) $ do
      recordDeclToken (name, KindRow) sp name
      withTypeVars sp (typeParamNames tps) $ do
        _ <- walkRow sp row
        pure ()
  Ast.EnumDef sp name tps cases _ ->
    withCurrentDecl (name, KindEnum) $ do
      recordDeclToken (name, KindEnum) sp name
      withTypeVars sp (typeParamNames tps) $ do
        file <- fcPath . wsFile <$> get
        forM_ cases $ \(Ast.EnumCase _ ctor fields _) -> do
          mt <- takeTokenWithinNT sp ctor Nothing
          forM_ (ntSpan <$> mt) $ \tokenSpan ->
            modify' $ \s -> s
              { wsCtorTokens = Map.insert (file, name, ctor) tokenSpan (wsCtorTokens s) }
          forM_ fields $ \(_, fieldName, fieldTyp) -> do
            _ <- takeTokenWithinNT sp fieldName Nothing
            walkTyp sp fieldTyp
  Ast.ConstDef sp name typ expr _ ->
    withCurrentDecl (name, KindVal) $ do
      recordDeclToken (name, KindVal) sp name
      walkTyp sp typ
      walkExp expr
  Ast.FunctDef sp name tps eps args maybeRow ret body _ ->
    withCurrentDecl (name, KindFunct) $ do
      recordDeclToken (name, KindFunct) sp name
      withTypeVars sp (typeParamNames tps <> effParamNames eps) $ do
        paramBinds <- concat <$> forM args (\case
          Ast.NilArg -> pure []
          Ast.NamedFunctArg argName argTyp -> do
            mid <- declareBinder GParameters argName sp
            walkTyp sp argTyp
            pure [(argName, mid)])
        declaredEffects <- case maybeRow of
          Nothing -> pure []
          Just row -> walkRow sp row
        walkTyp sp ret
        modify' $ \s -> s
          { wsFnDeclaredEffects = Map.insert name declaredEffects (wsFnDeclaredEffects s) }
        withValueBindings paramBinds (walkBlock body)

walkFunct :: Span -> Ast.Funct -> Walk ()
walkFunct sp (Ast.Funct input output row) = do
  walkTyp sp input
  _ <- walkRow sp row
  walkTyp sp output

walkTyp :: Span -> Ast.Typ -> Walk ()
walkTyp region = \case
  Ast.TFlat name -> do
    scopes <- gets wsTypeScopes
    case lookupScope name scopes of
      Just idents -> do
        _ <- takeTokenWithinNT region name Nothing
        markPendingUsedAll idents
      Nothing -> do
        _ <- claimAndUse UseType name region Nothing
        pure ()
  Ast.TNil -> pure ()
  Ast.TArray typ -> walkTyp region typ
  Ast.TParen typ -> walkTyp region typ
  Ast.TPair left right -> walkTyp region left >> walkTyp region right
  Ast.TFunct (Ast.Funct input output row) -> do
    walkTyp region input
    _ <- walkRow region row
    walkTyp region output
  Ast.TRecord (Ast.RecordTyp props) ->
    forM_ props $ \(Ast.RecordTypProp _ _ field typ _) -> do
      mt <- takeTokenWithinNT region field Nothing
      forM_ (ntSpan <$> mt) (declareField field)
      walkTyp region typ
  Ast.TPending typ row -> do
    walkTyp region typ
    _ <- walkRow region row
    pure ()
  Ast.TForall tps eps typ ->
    withTypeVars region (typeParamNames tps <> effParamNames eps) (walkTyp region typ)
  Ast.TVar name -> do
    _ <- typeVarUse name region
    pure ()
  Ast.TGenericAlias name apps -> do
    _ <- claimAndUse UseType name region Nothing
    walkTypeApps region apps
  Ast.TCScalar _ -> pure ()

walkTypeApps :: Span -> Ast.TypeApps -> Walk ()
walkTypeApps region (Ast.TypeApps args) = mapM_ (walkTypeArg region) args

walkTypeArg :: Span -> Ast.TypeArg -> Walk ()
walkTypeArg region = \case
  Ast.TAFlat name -> do
    scopes <- gets wsTypeScopes
    case lookupScope name scopes of
      Just idents -> do
        _ <- takeTokenWithinNT region name Nothing
        markPendingUsedAll idents
      Nothing -> do
        _ <- claimAndUse UseType name region Nothing
        pure ()
  Ast.TANil -> pure ()
  Ast.TAArray arg -> walkTypeArg region arg
  Ast.TAParen arg -> walkTypeArg region arg
  Ast.TAPair left right -> walkTypeArg region left >> walkTypeArg region right
  Ast.TAFunct input output -> walkTypeArg region input >> walkTypeArg region output
  Ast.TARecord (Ast.RecordTypeArg props) ->
    forM_ props $ \(Ast.RecordTypeArgProp _ field arg) -> do
      mt <- takeTokenWithinNT region field Nothing
      forM_ (ntSpan <$> mt) (declareField field)
      walkTypeArg region arg
  Ast.TAMeta name -> do
    _ <- typeVarUse name region
    pure ()
  Ast.TAGenericAlias name apps -> do
    _ <- claimAndUse UseType name region Nothing
    walkTypeApps region apps
  Ast.TACScalar _ -> pure ()

-- | Walk an effect row, returning the concrete effect declarations it names
--   together with the token they were written at.
walkRow :: Span -> Ast.EffRow -> Walk [(EffectKey, Text, Span)]
walkRow region = goRow
  where
    goRow = \case
      Ast.ERVar name -> do
        _ <- typeVarUse name region
        pure []
      Ast.ERAlias name apps -> do
        scopes <- gets wsTypeScopes
        case lookupScope name scopes of
          Just idents -> do
            _ <- takeTokenWithinNT region name Nothing
            markPendingUsedAll idents
            walkTypeApps region (fromMaybe (Ast.TypeApps []) apps)
            pure []
          Nothing -> do
            st <- get
            let g = wsGlobal st
                c = wsFile st
                rowTarget = resolveRowTarget g c name
                effectKey = resolveEffectKey g c name
            mt <- claimUseToken name region Nothing
            walkTypeApps region (fromMaybe (Ast.TypeApps []) apps)
            case rowTarget of
              Just _ -> do
                applySpellingUse UseRow name
                pure []
              Nothing -> case effectKey of
                Just key -> do
                  markEffectKey key
                  pure
                    [ (key, name, ntSpan token)
                    | token <- maybeToList mt
                    ]
                Nothing -> do
                  applySpellingUse UseRow name
                  pure []
      Ast.ERSugar entries tailVar -> do
        entryOccs <- concat <$> forM entries (\case
          Ast.EREEffCons effCons -> walkEffCons region effCons
          Ast.EREEffRow row' -> goRow row')
        forM_ tailVar $ \name -> do
          _ <- typeVarUse name region
          pure ()
        pure entryOccs

walkEffCons :: Span -> Ast.EffCons -> Walk [(EffectKey, Text, Span)]
walkEffCons region = \case
  Ast.EVar name -> do
    _ <- typeVarUse name region
    pure []
  Ast.EffCons (Ast.ECons name apps) -> do
    scopes <- gets wsTypeScopes
    case lookupScope name scopes of
      Just idents -> do
        _ <- takeTokenWithinNT region name Nothing
        markPendingUsedAll idents
        forM_ apps (walkTypeApps region)
        pure []
      Nothing -> do
        st <- get
        let g = wsGlobal st
            c = wsFile st
            effectKey = resolveEffectKey g c name
        mt <- claimUseToken name region Nothing
        forM_ apps (walkTypeApps region)
        case effectKey of
          Just key -> do
            markEffectKey key
            pure [ (key, name, ntSpan token) | token <- maybeToList mt ]
          Nothing -> do
            applySpellingUse UseEffect name
            pure []

walkECons :: Span -> Ast.ECons -> Walk (Maybe Span)
walkECons region (Ast.ECons name apps) = do
  scopes <- gets wsTypeScopes
  case lookupScope name scopes of
    Just idents -> do
      _ <- takeTokenWithinNT region name Nothing
      markPendingUsedAll idents
      forM_ apps (walkTypeApps region)
      pure Nothing
    Nothing -> do
      st <- get
      let g = wsGlobal st
          c = wsFile st
      mt <- claimUseToken name region Nothing
      forM_ apps (walkTypeApps region)
      case resolveEffectKey g c name of
        Just key -> markEffectKey key
        Nothing -> applySpellingUse UseEffect name
      pure (ntSpan <$> mt)

walkEffApps :: Span -> Ast.EffApps -> Walk ()
walkEffApps region (Ast.EffApps args rows) = do
  forM_ args $ \case
    Ast.EACons effCons -> do
      _ <- walkEffCons region effCons
      pure ()
    Ast.EARow row -> do
      _ <- walkRow region row
      pure ()
  forM_ rows $ \row -> do
    _ <- walkRow region row
    pure ()

walkExp :: Ast.Exp -> Walk ()
walkExp (Ast.Exp sp node) = case node of
  Ast.NName name -> do
    _ <- claimAndUse UseValue name sp Nothing
    pure ()
  Ast.NApply f x -> walkExp f >> walkExp x
  Ast.NDollar f x -> walkExp f >> walkExp x
  Ast.NLiteral lit -> walkLiteral sp lit
  Ast.NPair left right -> walkExp left >> walkExp right
  Ast.NLet pat value body -> do
    bindings <- walkLetPattern GBindings sp pat
    if isRecursiveLetPattern pat
      then withValueBindings bindings (walkExp value >> walkExp body)
      else do
        walkExp value
        withValueBindings bindings (walkExp body)
  Ast.NUsing name value body -> do
    mid <- declareBinder GBindings name sp
    walkExp value
    withValueBindings [(name, mid)] (walkExp body)
  Ast.NBacktick op left right -> do
    walkExp left
    _ <- claimAndUse UseValue op sp (Just True)
    walkExp right
  Ast.NPropAccess e field -> do
    walkExp e
    _ <- claimFieldUseToken sp field
    pure ()
  Ast.NIfThenElse condition yes no -> do
    walkExp condition
    walkExp yes
    walkExp no
  Ast.NUnder under -> walkUnder sp under
  Ast.NResume e -> walkExp e
  Ast.NParen block -> walkBlock block
  Ast.NWith e typeApps effApps -> do
    walkExp e
    walkTypeApps sp typeApps
    walkEffApps sp effApps
  Ast.NAnnot e typ -> do
    walkExp e
    walkTyp sp typ
  Ast.NMatch subject clauses -> do
    walkExp subject
    forM_ clauses (walkClause sp)

walkLetPattern :: WarningGroup -> Span -> Ast.LetPattern -> Walk [(Text, Maybe Int)]
walkLetPattern group region = \case
  Ast.LPParam (Ast.LambdaParam name typ) -> do
    mid <- declareBinder group name region
    forM_ typ (walkTyp region)
    pure [(name, mid)]
  Ast.LPRec (Ast.LambdaParam name typ) -> do
    mid <- declareBinder group name region
    forM_ typ (walkTyp region)
    pure [(name, mid)]
  Ast.LPATom atom -> walkAtomLetPattern group region atom

walkAtomLetPattern :: WarningGroup -> Span -> Ast.AtomLetPattern -> Walk [(Text, Maybe Int)]
walkAtomLetPattern group region = \case
  Ast.ALPNil -> pure []
  Ast.ALPUnderscore -> pure []
  Ast.ALPPair left right -> do
    leftBindings <- walkLetPattern group region left
    rightBindings <- walkLetPattern group region right
    pure (leftBindings <> rightBindings)
  Ast.ALPParen pat -> walkLetPattern group region pat
  Ast.ALPRecord props -> concat <$> forM props
    (\(Ast.AtomLetPatternRecordProp _ (Ast.LambdaParam field typ) nested) -> do
       mt <- takeTokenWithinNT region field Nothing
       markFieldUse field
       forM_ typ (walkTyp region)
       case nested of
         Nothing -> do
           mid <- declareBinderWithSpan GFields field (ntSpan <$> mt)
           pure [(field, mid)]
         Just sub -> walkAtomLetPattern GFields region sub)

walkLiteral :: Span -> Ast.Literal -> Walk ()
walkLiteral sp = \case
  Ast.LAtom _ -> pure ()
  Ast.LArray ar -> case ar of
    Ast.ArrayLiteral entries ->
      forM_ entries $ \case
        Ast.AEExp e -> walkExp e
        Ast.AESpread e -> walkExp e
    Ast.ArrayRange start step bound -> do
      walkExp start
      walkExp step
      walkExp bound
    Ast.ArrayComprehension element gens -> walkGens gens
      where
        walkGens [] = walkExp element
        walkGens (Ast.ArrayGenerator pat source guard : rest) = do
          walkExp source
          bindings <- walkLetPattern GBindings sp pat
          withValueBindings bindings $ do
            forM_ guard walkExp
            walkGens rest
  Ast.LLambda lambda -> walkLambda sp lambda
  Ast.LRecord (Ast.RecordLiteral base binds) -> do
    forM_ base walkExp
    forM_ binds $ \(Ast.BindDef _ _ (Ast.LambdaParam field typ) rhs _) -> do
      mt <- takeTokenWithinNT sp field Nothing
      case base of
        Nothing -> forM_ (ntSpan <$> mt) (declareField field)
        Just _ -> markFieldUse field
      forM_ typ (walkTyp sp)
      walkExp rhs

walkLambda :: Span -> Ast.LambdaLiteral -> Walk ()
walkLambda sp (Ast.LambdaLiteral mtps meps mhead body) =
  withTypeVars sp
    (maybe [] typeParamNames mtps <> maybe [] effParamNames meps) $ do
    paramBinds <- case mhead of
      Nothing -> pure []
      Just (Ast.LambdaHead params ret) -> do
        binds <- forM params $ \(Ast.LambdaParam name typ) -> do
          mid <- declareBinder GParameters name sp
          forM_ typ (walkTyp sp)
          pure (name, mid)
        forM_ ret (walkTyp sp)
        pure binds
    withValueBindings paramBinds (walkBlock body)

walkBlock :: Ast.Block -> Walk ()
walkBlock (Ast.Block stats result) = withValueScope $ do
  mapM_ walkStat stats
  walkExp result

walkStat :: Ast.BlockStat -> Walk ()
walkStat (Ast.BlockStat sp node) = case node of
  Ast.BExpNode e -> walkExp e
  Ast.BBindDefNode (Ast.BindDef isRec _ (Ast.LambdaParam name typ) rhs _) -> do
    mid <- declareBinder GBindings name sp
    forM_ typ (walkTyp sp)
    if isRec
      then do
        bindCurrentValue name mid
        walkExp rhs
      else do
        walkExp rhs
        bindCurrentValue name mid
  Ast.BAssignNode (Ast.Assign name path rhs) -> do
    _ <- claimAndUse UseValue name sp Nothing
    forM_ path $ \field -> do
      _ <- claimFieldUseToken sp field
      pure ()
    walkExp rhs

clauseOuterAlias :: [Ast.Pattern] -> Maybe (Text, Span)
clauseOuterAlias patterns' =
  case [ (alias, inner) | p <- patterns', Ast.PAs inner alias <- [Ast.patNode p] ] of
    aliases@((firstAlias, _) : _)
      | length aliases == length patterns'
          && all ((== firstAlias) . fst) aliases ->
        Just (firstAlias, Ast.patSpan (snd (last aliases)))
    _ -> Nothing

walkClause :: Span -> Ast.MatchClause -> Walk ()
walkClause bound (Ast.MatchClause patterns' guard body) =
  withValueScope $ do
    case clauseOuterAlias patterns' of
      Just (aliasName, lastInnerSpan) -> do
        forM_ patterns' $ \p -> case Ast.patNode p of
          Ast.PAs inner _ -> walkPattern bound inner
          _ -> walkPattern bound p
        mt <- takeTokenAfterNT (spanEndPos lastInnerSpan) bound aliasName Nothing
        ident <- newPending GPatterns aliasName (ntSpan <$> mt)
        bindCurrentValue aliasName (Just ident)
      Nothing -> forM_ patterns' (walkPattern bound)
    forM_ guard walkExp
    walkBlock body

walkPattern :: Span -> Ast.Pattern -> Walk ()
walkPattern bound (Ast.MkPattern psp pnode) = case pnode of
  Ast.PInt _ -> pure ()
  Ast.PFloat _ -> pure ()
  Ast.PString _ -> pure ()
  Ast.PNil -> pure ()
  Ast.PBoolean _ -> pure ()
  Ast.PName name -> do
    mid <- declareBinder GPatterns name psp
    bindCurrentValue name mid
  Ast.PVal e path -> do
    walkExp e
    forM_ path $ \field -> do
      _ <- claimFieldUseToken psp field
      pure ()
  Ast.PArray ps tailP -> do
    mapM_ (walkPattern bound) ps
    forM_ tailP (walkPattern bound)
  Ast.PTuple ps -> mapM_ (walkPattern bound) ps
  Ast.PCon name ps -> do
    _ <- claimAndUse UseCtor name psp Nothing
    mapM_ (walkPattern bound) ps
  Ast.PAs inner name -> do
    walkPattern bound inner
    mt <- takeTokenAfterNT (spanEndPos (Ast.patSpan inner)) bound name Nothing
    ident <- newPending GPatterns name (ntSpan <$> mt)
    bindCurrentValue name (Just ident)
  Ast.PCast inner typ -> do
    walkPattern bound inner
    walkTyp psp typ
  Ast.PWildcard -> pure ()
  Ast.PParen inner -> walkPattern bound inner
  Ast.PRecord fs _ -> forM_ fs $ \(Ast.PatternField fsp name mp) ->
    case mp of
      Nothing -> do
        mid <- declareBinder GPatterns name fsp
        bindCurrentValue name mid
      Just inner -> do
        _ <- claimFieldUseToken fsp name
        walkPattern bound inner
  Ast.PStarts left right -> walkPattern bound left >> walkPattern bound right
  Ast.PEnds left right -> walkPattern bound left >> walkPattern bound right

walkUnder :: Span -> Ast.Under -> Walk ()
walkUnder sp (Ast.Under effect body clauses thenName thenBlock) = do
  _ <- walkECons sp effect
  walkBlock body
  forM_ clauses $ \(Ast.HandlerClause op args clauseBody) -> do
    _ <- claimAndUse UseOp op sp Nothing
    argBinds <- forM args $ \argName -> do
      mid <- declareBinder GParameters argName sp
      pure (argName, mid)
    withValueBindings argBinds (walkBlock clauseBody)
  if thenName == "."
    then pure ()
    else do
      mid <- declareBinder GParameters thenName sp
      withValueBindings [(thenName, mid)] (walkBlock thenBlock)

-- ---------------------------------------------------------------------------
-- Finalisation: visibility, imports and diagnostics

data Visibility = Visibility
  { visAllUsed       :: Bool
  , visReachable     :: Set (Text, DeclKind)
  , visExportedCtors :: Set CtorKey
  }

exportMatchesDecl :: ExportDecl -> (Text, DeclKind) -> Bool
exportMatchesDecl ed (name, kind) =
  edName ed == name
    && maybe True (\k -> namespaceOf kind == namespaceOf k) (edKind ed)

localDeclKeys :: Global -> FileCtx -> [(Text, DeclKind)]
localDeclKeys g c =
  nub (Map.findWithDefault [] (fcPath c) (gDeclListByFile g))

declRefClosure
  :: Map (Text, DeclKind) (Set (Text, DeclKind))
  -> Set (Text, DeclKind)
  -> Set (Text, DeclKind)
declRefClosure refs roots = go roots roots
  where
    go seen frontier
      | Set.null frontier = seen
      | otherwise =
          let next = Set.unions
                [ Map.findWithDefault Set.empty key refs
                | key <- Set.toList frontier
                ]
              fresh = next `Set.difference` seen
          in go (seen <> fresh) fresh

visibilityFor :: Global -> FileCtx -> WalkState -> Visibility
visibilityFor g c st =
  let keys = localDeclKeys g c
      keySet = Set.fromList keys
      header = fcHeader c
      exports = mhExports header
      isMain = mhName header == "Main"
      allUsed = isNothing exports && not isMain
      ownExports = case exports of
        Nothing -> []
        Just items -> [ ed | Ast.ExportName ed <- items ]
      roots = case exports of
        Just _ -> Set.fromList
          [ key
          | key <- keys
          , ed <- ownExports
          , exportMatchesDecl ed key
          ]
        Nothing
          | isMain -> Set.fromList
              [ key
              | key@(name, kind) <- keys
              , name == "main"
              , kind == KindFunct
              ]
          | otherwise -> Set.empty
      reachable =
        if allUsed
          then keySet
          else declRefClosure (wsDeclRefs st) roots `Set.intersection` keySet
      exportedEnums = case exports of
        Nothing -> Set.empty
        Just _ -> Set.fromList
          [ name
          | key@(name, kind) <- keys
          , kind == KindEnum
          , any (\ed -> exportMatchesDecl ed key) ownExports
          ]
      exportedCtorNames = case exports of
        Nothing -> Set.empty
        Just _ -> Set.fromList
          [ ctor
          | (_, _, ctor) <- Map.keys (wsCtorTokens st)
          , any (\ed -> edName ed == ctor
                         && maybe True (\k -> namespaceOf k == "value") (edKind ed)) ownExports
          ]
      exportedCtors = Set.fromList
        [ key
        | key@(_, enum, ctor) <- Map.keys (wsCtorTokens st)
        , enum `Set.member` exportedEnums || ctor `Set.member` exportedCtorNames
        ]
  in Visibility
      { visAllUsed = allUsed
      , visReachable = reachable
      , visExportedCtors = exportedCtors
      }

-- | Names an export list re-exports from another module.  They are not used
--   by an expression in this file, but the file does offer them, so an import
--   that brings them is not unused.
exportedImportUses :: Global -> FileCtx -> Set ImportedIdentity
exportedImportUses g c = case mhExports (fcHeader c) of
  Nothing -> Set.empty
  Just items -> Set.fromList
    ( [ identityOfImported imp
      | Ast.ExportName ed <- items
      , (local, imp) <- tableEntries (mhResolved (fcHeader c))
      , local == edName ed
      , maybe True (\k -> namespaceOf (imKind imp) == namespaceOf k) (edKind ed)
      , not (shadowed ed local imp)
      ]
      <> concat
        [ [ identityOfImported imp
          | ed <- entries
          , imp <- Map.findWithDefault [] (edName ed) source
          , maybe True (\k -> namespaceOf (imKind imp) == namespaceOf k) (edKind ed)
          ]
        | Ast.ExportModuleItem _ _ _ entries (Just origin) <- items
        , let source = case origin of
                FromNative m -> nativeOffered m
                FromModule p -> maybe Map.empty (mhPublished . fcHeader)
                  (Map.lookup p (gContextMap g))
        ]
    )
  where
    localKeys = localDeclKeys g c
    shadowed ed local imp =
      edName ed == local
        && any
          (\(name, kind) -> name == local
              && namespaceOf kind == namespaceOf (imKind imp))
          localKeys

-- | A module an import names, as written after the directory prefix, with the
--   token that spells it and the unqualified selection it made.
data WrittenImportUnit = WrittenImportUnit {
    wiuFullName  :: Text
  , wiuTokenName :: Text
  , wiuNames     :: Maybe ImportNames
  , wiuNative    :: Bool
  }

flattenImportUnits :: Bool -> ImportUnit -> [WrittenImportUnit]
flattenImportUnits native = go ""
  where
    go prefix = \case
      ImportModule n _alias names ->
        [WrittenImportUnit (joinImportPath prefix n) n names native]
      ImportDir d units ->
        concatMap (go (joinImportPath prefix d)) units

joinImportPath :: Text -> Text -> Text
joinImportPath prefix d
  | T.null prefix = d
  | T.null d = prefix
  | T.last prefix == '/' || T.last prefix == '\\' = T.concat [prefix, d]
  | otherwise = T.concat [prefix, "/", d]

importDeclExportDecls :: ImportDecl -> [ExportDecl]
importDeclExportDecls decl = case idUnit decl of
  Nothing -> []
  Just unit -> unitExports unit
  where
    unitExports = \case
      ImportModule _ _ names -> maybe [] namesOf names
      ImportDir _ units -> concatMap unitExports units
    namesOf ImportWildcard = []
    namesOf (ImportSelect ds) = ds

resolveImportTarget :: Global -> FileCtx -> Text -> Maybe FilePath
resolveImportTarget g c name =
  let existing =
        [ p
        | p <- modulePathsFor g name
        , Map.member p (gContextMap g)
        ]
      sameDir =
        [ p
        | p <- existing
        , takeDirectory p == takeDirectory (fcPath c)
        ]
  in listToMaybe (sameDir <> existing)

nativeOffered :: Text -> Map Text [Imported]
nativeOffered m
  | T.null m =
      Map.fromListWith (<>)
        [ (bName b, [Imported (FromNative (bModule b)) (bName b) (nativeKindOf b)])
        | b <- builtins
        ]
  | otherwise =
      Map.fromListWith (<>)
        [ (bName b, [Imported (FromNative m) (bName b) (nativeKindOf b)])
        | b <- builtins
        , bModule b == m
        ]

importEntryToken :: FileCtx -> ExportDecl -> Maybe NameToken
importEntryToken c ed =
  let local = fromMaybe (edName ed) (edAlias ed)
      tokens =
        [ token
        | token <- fcTokens c
        , within (edSpan ed) (ntSpan token)
        , ntText token == local
        ]
  in case edAlias ed of
       Just _ -> case reverse tokens of
         (token : _) -> Just token
         [] -> listToMaybe tokens
       Nothing -> listToMaybe tokens

enumCtorIdentities
  :: Global -> ExportDecl -> [Text] -> Imported -> [ImportedIdentity]
enumCtorIdentities g ed spelled imp = case (imKind imp, imOrigin imp) of
  (KindEnum, FromModule p) ->
    let local = fromMaybe (edName ed) (edAlias ed)
        ctors = Map.findWithDefault [] (imName imp)
          (Map.findWithDefault Map.empty p (gEnumCtorsByFile g))
    in [ ImportedIdentity (FromModule p) ctor KindFunct
       | ctor <- ctors
       , ctor == local || ctor `notElem` spelled
       ]
  _ -> []

entryBrings
  :: Global -> ExportDecl -> [Text] -> Imported -> [ImportedIdentity]
entryBrings g ed spelled imp =
  identityOfImported imp : enumCtorIdentities g ed spelled imp

entryMatchesImport :: ExportDecl -> Imported -> Bool
entryMatchesImport ed imp =
  maybe True (\k -> namespaceOf (imKind imp) == namespaceOf k) (edKind ed)

-- | Whether an explicit import entry is used, given the set of used imported
--   identities.  @Nothing@ means the source did not offer the name at all,
--   which a loaded program never produces; it is treated as used to stay
--   conservative.
entryUsed
  :: Global -> ExportDecl -> [Text] -> Map Text [Imported]
  -> Set ImportedIdentity -> Bool
entryUsed g ed spelled offered uses =
  case matches of
    [] -> True
    _ -> any (`Set.member` uses)
      [ ident
      | imp <- matches
      , ident <- entryBrings g ed spelled imp
      ]
  where
    matches =
      [ imp
      | imp <- Map.findWithDefault [] (edName ed) offered
      , entryMatchesImport ed imp
      ]

-- | One import declaration's warnings.
importDiagnostics
  :: Global -> FileCtx -> Set ImportedIdentity -> Set ImportOrigin
  -> ImportDecl -> [Diagnostic]
importDiagnostics g c uses origins decl = case idUnit decl of
  Nothing -> [] -- package scope or bare `import @native`
  Just unit ->
    let nativeImport = idScope decl == Just ImportNative
        units = flattenImportUnits nativeImport unit
        allExportSpans = map edSpan (importDeclExportDecls decl)
        moduleTokens =
          [ token
          | token <- fcTokens c
          , within (idSpan decl) (ntSpan token)
          , not (any (\sp -> within sp (ntSpan token)) allExportSpans)
          ]
        pickModuleToken used tokenName =
          find
            (\token -> ntText token == tokenName
                        && tokenKey token `Set.notMember` used)
            moduleTokens
        offeredFor u
          | wiuNative u = Just (nativeOffered (wiuFullName u))
          | otherwise = do
              target <- resolveImportTarget g c (wiuFullName u)
              targetCtx <- Map.lookup target (gContextMap g)
              pure (mhPublished (fcHeader targetCtx))
        go used [] = (used, [])
        go used (u : rest) =
          let (used', diagnostics) = case (offeredFor u, wiuNames u) of
                (Nothing, _) -> (used, [])
                (Just table, Nothing) ->
                  moduleDiagnostic used (wiuTokenName u) table
                (Just table, Just ImportWildcard) ->
                  moduleDiagnostic used (wiuTokenName u) table
                (Just table, Just (ImportSelect decls)) ->
                  let spelled = map edName decls
                      entryDiagnostics =
                        [ case importEntryToken c ed of
                            Nothing -> []
                            Just token -> [warningAt (ntSpan token) GImports
                              (fromMaybe (edName ed) (edAlias ed))]
                        | ed <- decls
                        , not (entryUsed g ed spelled table uses)
                        ]
                  in (used, concat entryDiagnostics)
              (used'', diagnostics') = go used' rest
          in (used'', diagnostics <> diagnostics')
        moduleDiagnostic used tokenName table =
          let identities =
                map (identityOfImported . snd) (tableEntries table)
              isUsed = (not (null identities)
                && any (`Set.member` uses) identities)
                || any (`Set.member` origins)
                     [ imOrigin imp | (_, imp) <- tableEntries table ]
          in if isUsed
               then (used, [])
               else case pickModuleToken used tokenName of
                 Nothing -> (used, [])
                 Just token ->
                   ( Set.insert (tokenKey token) used
                   , [warningAt (ntSpan token) GImports tokenName]
                   )
    in snd (go Set.empty units)

-- | Warnings for imports of one file.
fileImportDiagnostics
  :: Global -> FileCtx -> Set ImportedIdentity -> Set ImportOrigin -> [Diagnostic]
fileImportDiagnostics g c uses origins =
  concatMap (importDiagnostics g c uses origins) (mhImports (fcHeader c))

warningAt :: Span -> WarningGroup -> Text -> Diagnostic
warningAt sp group name = Diagnostic
  { diagSeverity = SevWarning
  , diagCode = Nothing
  , diagMessage = warningMessage group name
  , diagLabels = [primaryLabel sp ""]
  , diagNotes = []
  }

warningMessage :: WarningGroup -> Text -> Text
warningMessage group name = case group of
  GBindings -> "unused binding `" <> name <> "`"
  GParameters -> "unused parameter `" <> name <> "`"
  GPatterns -> "unused pattern `" <> name <> "`"
  GDeclarations -> "unused declaration `" <> name <> "`"
  GEffectOperations -> "unused effect operation `" <> name <> "`"
  GEffects -> "unused effect `" <> name <> "`"
  GImports -> "unused import `" <> name <> "`"
  GTypeVariables -> "unused type variable `" <> name <> "`"
  GConstructors -> "unused constructor `" <> name <> "`"
  GFields -> "unused field `" <> name <> "`"

groupEnabled :: WarningSettings -> WarningGroup -> Bool
groupEnabled settings group = case group of
  GBindings -> warnBindings settings
  GParameters -> warnParameters settings
  GPatterns -> warnPatterns settings
  GDeclarations -> warnDeclarations settings
  GEffectOperations -> warnEffectOperations settings
  GEffects -> warnEffects settings
  GImports -> warnImports settings
  GTypeVariables -> warnTypeVariables settings
  GConstructors -> warnConstructors settings
  GFields -> warnFields settings

diagSortKey :: Diagnostic -> (Text, Int, Int, Text)
diagSortKey d = case diagLabels d of
  (label : _) ->
    let sp = labelSpan label
    in (spanFile sp, spanStartLine sp, spanStartColumn sp, diagMessage d)
  [] -> ("", 0, 0, diagMessage d)

packagePending :: WarningSettings -> WalkState -> [Diagnostic]
packagePending settings st =
  [ warningAt sp (peGroup pending) (peName pending)
  | pending <- Map.elems (wsPending st)
  , not (peUsed pending)
  , groupEnabled settings (peGroup pending)
  , Just sp <- [peSpan pending]
  ]

packageDeclarations
  :: Global -> WarningSettings -> FileCtx -> WalkState -> Visibility -> [Diagnostic]
packageDeclarations g settings c st vis
  | not (warnDeclarations settings) = []
  | visAllUsed vis = []
  | otherwise =
      [ warningAt sp GDeclarations name
      | key@(name, _) <- localDeclKeys g c
      , key `Set.notMember` visReachable vis
      , Just sp <- [Map.lookup key (wsDeclTokens st) >>= id]
      ]

packageConstructors
  :: Global -> WarningSettings -> FileCtx -> WalkState -> Visibility -> [Diagnostic]
packageConstructors _g settings _c st vis
  | not (warnConstructors settings) = []
  | visAllUsed vis = []
  | otherwise =
      let reachableUses = Set.unions
            [ uses
            | (declKey, uses) <- Map.toList (wsCtorUsesByDecl st)
            , declKey `Set.member` visReachable vis
            ]
      in [ warningAt sp GConstructors ctor
         | (key@(_, _enum, ctor), sp) <- Map.toList (wsCtorTokens st)
         , key `Set.notMember` visExportedCtors vis
         , key `Set.notMember` reachableUses
         ]

packageEffectOperations :: WarningSettings -> FilePath -> WalkState -> [Diagnostic]
packageEffectOperations settings file st
  | not (warnEffectOperations settings) = []
  | otherwise =
      [ warningAt sp GEffectOperations op
      | (effect, op, Just sp) <- wsOpDecls st
      , (file, effect, op) `Set.notMember` wsOpDeclUses st
      ]

packageEffects :: Global -> WarningSettings -> FileCtx -> WalkState -> [Diagnostic]
packageEffects g settings c st
  | not (warnEffects settings) = []
  | otherwise = concat
      [ [ warningAt sp GEffects spelling
        | (key, spelling, sp) <- declared
        , key `Set.notMember` performed
        ]
      | (name, declared) <- Map.toList (wsFnDeclaredEffects st)
      , name /= "main"
      , Just body <- [Map.lookup (fcPath c, name) (gFuncDefs g)]
      , let locals = Map.findWithDefault Set.empty (fcPath c, name) (gFuncParams g)
            performed = bodyEffects g c locals body
      , EffectAny `Set.notMember` performed
      ]

packageFields :: WarningSettings -> WalkState -> [Diagnostic]
packageFields settings st
  | not (warnFields settings) = []
  | otherwise =
      [ warningAt sp GFields name
      | (name, spans) <- Map.toList (wsFieldDecls st)
      , name `Set.notMember` wsFieldUses st
      , sp <- spans
      ]

fileWarnings :: WarningSettings -> Global -> FileCtx -> [Diagnostic]
fileWarnings settings g c =
  let initial = WalkState
        { wsGlobal = g
        , wsFile = c
        , wsSettings = settings
        , wsPending = Map.empty
        , wsNextId = 0
        , wsValueScopes = []
        , wsTypeScopes = []
        , wsClaimed = Set.empty
        , wsCurrentDecl = Nothing
        , wsDeclRefs = Map.empty
        , wsFieldDecls = Map.empty
        , wsFieldUses = Set.empty
        , wsImportUses = Set.empty
        , wsOriginsUsed = Set.empty
        , wsCtorUsesByDecl = Map.empty
        , wsAllCtorUses = Set.empty
        , wsOpDeclUses = Set.empty
        , wsDeclTokens = Map.empty
        , wsCtorTokens = Map.empty
        , wsOpDecls = []
        , wsFnDeclaredEffects = Map.empty
        }
      st = execState (walkChunk (fcChunk c)) initial
      vis = visibilityFor g c st
      exported = exportedImportUses g c
      importUses = wsImportUses st <> exported
      importOrigins = wsOriginsUsed st <> Set.map iiOrigin exported
  in packagePending settings st
       <> packageDeclarations g settings c st vis
       <> packageConstructors g settings c st vis
       <> packageEffectOperations settings (fcPath c) st
       <> packageEffects g settings c st
       <> packageFields settings st
       <> if warnImports settings
            then fileImportDiagnostics g c importUses importOrigins
            else []

-- | Opt-in unused-name warnings for a loaded program.  Returns one warning
--   diagnostic per unused name, sorted by file, line and column.
warningDiagnostics
  :: WarningSettings -> Program Ast.TopLevelStat -> [Diagnostic]
warningDiagnostics settings prog =
  let g0 = buildGlobal prog
      g = g0 { gSummaries = computeSummaries g0 }
  in sortOn diagSortKey
       (concatMap (fileWarnings settings g) (gContexts g))
