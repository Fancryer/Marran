{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE RankNTypes #-}
module Infer (
  isTypeMonomorphic,
  countResumeInBlock,
  countResumeInStat,
  countResumeInExpr,
  countResumeInLambda,
  inferExpr,
  inferStat,
  inferBlock,
  inferChunk,
  inferProgram,
  Interface(..),
  declaredInterface,
  freezeMutability,
  touches,
  freeze,
  freezeTyp,
  freezeBlock,
  freezeLambda,
  freezeRowMutIn,
  isFrozenExpr,
  isFrozenBlock,
  instantiateTypeScheme,
  generalize,
  typeOfTypedExprUnsafe,
  InferResult(..)
) where
import Types(
    Typ(..),
    Funct(Funct),
    EffRow(..),
    TypeArg(..),
    Block,
    Stat(..),
    pattern Bind, pattern Assign, pattern Expr,
    statSpan,
    Expr(..),
    blockSpan,
    pattern Int, pattern Float, pattern Boolean, pattern String, pattern Nil,
    pattern XVar, pattern Array, pattern Pair, pattern XLambda, pattern NLambda,
    pattern Apply, pattern Record, pattern With, pattern Handle, pattern Paren,
    pattern Resume, pattern Let, pattern Using, pattern PropAccess, pattern IfElse,
    pattern Annot,
    pattern Match,
    pattern Range,
    pattern ArraySpread,
    pattern Comprehension,
    ArrayExprEntry(..),
    ComprehensionGenerator(..),
    exprSpan,
    Handler(..),
    Lambda,
    Lambda(..),
    Taste(..),
    Mutability(..),
    tasteDisplay,
    tasteName,
    EffCons(..),
    TypeScheme,
    Scheme(..),
    NativeLambdaSign(..),
    handlerCons,

    HandlerSig(HandlerSig),
    ERecordProp(..),
    TRecordProp(..),
    LetPattern(..),
    LetPattern(LPParam),
    LambdaParam(LambdaParam),
    AtomLetPattern(ALPNil, ALPUnderscore, ALPPair, ALPRecord),
    LetPatternRecordProp(LetPatternRecordProp),
    Chunk,
    TopLevelStat(..),
    effName,
    enumName, enumParams, enumCases, enumCaseName, enumCaseFields, constructorTyp,
    FunctDecl(..),
    tfunc, ECons (..), countArgs, monoScheme, EffDef(..),
    TARecordProp(TARecordProp),
    OpaqueDef(..),
    UsingRelease(..),
    typeArgToTyp,
    typToTypeArg
  )
import qualified Data.Map as Map
import qualified Data.Set as Set
import Record (taTypeArg, eExp)
import Resume (ResumeInfo(..))
import Unify (
    TypeCheckM,
    TypeCheckError(..),
    unifyTypes,
    unifyArgType,
    joinTypes,
    subsumesType,
    applyTypeSubst,
    expandLocalOpaque,
    resolveOpaqueType,
    freshMetaTypeM,
    freshMetaTypeArgM,
    freshMetaM,
    freshMetaRowM,
    removeConsFromRow,
    retTypeOf,
    applyEffRowSubst,
    withNewLevel,
    currentLevel, subsumesEffRow, throwTypeCheckError, throwTypeCheckErrorWithNotes, withErrorStack, errorStack, applyEffConsSubst, addEffLacks, addRowLacks, addRowLacksToRow, unifyTypeArgLists,
    freshUnquantifiedRowM,
    ReadObligation(..),
    readObligations,
    conditionalRows,
    withStoredStack,
    bindRowVar
  )
import qualified Eff
import qualified Scope
import qualified Types
import Control.Monad (foldM, when, forM, forM_, unless)
import Scope (enterScope)
import qualified Builtins
import Utils (uniqPreserveOrder, Pretty (pretty))
import qualified Data.Text as T
import Data.List (nub, find, sortOn)
import Text.Printf (printf)
import Data.Maybe (isNothing, fromMaybe, catMaybes, listToMaybe)
import TypedIR (
    Scope(..),
    ValueBinding(..),
    TypedExpr(..),
    Block,
    Lambda(..),
    TERecordProp(..),
    Stat(..),
    Handler(..),
    typeOfTypedExpr,
    typeOfTypedBlock,
    Chunk,
    TopLevelStat(..),
    FunctDecl(..), ConstDecl(..), HandlerClause,
    pattern TEInt, pattern TEFloat, pattern TEBoolean, pattern TEString,
    pattern TENil, pattern TEXVar, pattern TEArray, pattern TEPair,
    pattern TERange, pattern TEArraySpread, pattern TEComprehension,
    TArrayEntry(..), TComprehensionGenerator(..),
    pattern TEXLambda, pattern TENLambda, pattern TEApply, pattern TERecord,
    pattern TEHandle, pattern TEParen, pattern TEResume, pattern TELet,
    pattern TEUsing,
    pattern TEPropAccess, pattern TEIfElse,
    pattern TEAnnot,
    pattern TEMatch,
    pattern TEWith,
    pattern TECoerce,
    TypeRep(..),
    TypeShape(..),
    TypeRepProp(..),
    typeRepOfTyp,
    Pattern(..),
    PatternNode(..),
    MatchClause(..),
    TPattern(..),
    TPatternNode(..),
    TMatchClause(..),
    EnumDef(..),
    EnumCase(..),
    atTypedSpan,
    pattern Bind, pattern Rebind, pattern Expr,
    atTypedStatSpan
  )
import Data.Text (Text)
import Control.Lens (use, (.=), (%=))
import ErrorContext (IrFrame (IrFrame), ErrorFrame (..))
import Suggest (privateNote, qualifiedNote, qualifiedOnlyNote, suggestionNote)
import Module (Module(..), ModuleHeader(..), Imported(..), ImportOrigin(..), DeclKind(..), Unit(..), Program(..), tableEntries, QualifiedAlias(..), qualifiedAliases, importUnits)
import System.FilePath (takeFileName, dropExtension)
import Span (Span, noSpan)
import Data.Set (Set)

data InferResult a = InferResult {
    irResult :: a,
    irRow :: EffRow,
    irScope :: Scope
  } deriving Show

type InferM a = TypeCheckM (InferResult a)

isTypeMonomorphic :: Scope -> Typ -> Bool
isTypeMonomorphic scope = \case
  TForall{} -> False
  TEnum _ args -> all (isTypeArgMonomorphic scope) args
  TOpaque _ _ args -> all (isTypeArgMonomorphic scope) args
  TForeign _ _ -> True
  TCScalar _ -> True
  TVar v -> maybe False (isTypeMonomorphic scope) $ Map.lookup v $ typeSubst scope
  TArray t r -> isTypeMonomorphic scope t && isEffRowMonomorphic scope r
  TPair l r fx ->
    isTypeMonomorphic scope l && isTypeMonomorphic scope r && isEffRowMonomorphic scope fx
  TFunct (Funct i o fxs) -> all (isTypeMonomorphic scope) [i, o] && isEffRowMonomorphic scope fxs
  TRecord props r ->
    all (isTypeMonomorphic scope . tTyp) props && isEffRowMonomorphic scope r
  _ -> True

isTypeArgMonomorphic :: Scope -> TypeArg -> Bool
isTypeArgMonomorphic scope = \case
  TAVar v -> maybe False (isTypeArgMonomorphic scope) $ Map.lookup v $ typeArgSubst scope
  TAArray t -> isTypeArgMonomorphic scope t
  TAPair l r -> isTypeArgMonomorphic scope l && isTypeArgMonomorphic scope r
  TAFunct i o -> isTypeArgMonomorphic scope i && isTypeArgMonomorphic scope o
  TARecord props -> all (isTypeArgMonomorphic scope . taTypeArg) props
  TAEnum _ args -> all (isTypeArgMonomorphic scope) args
  TAOpaque _ _ args -> all (isTypeArgMonomorphic scope) args
  TAForeign _ _ -> True
  TACScalar _ -> True
  _ -> True

isEffConsMonomorphic :: Scope -> EffCons -> Bool
isEffConsMonomorphic scope = \case
  EVar e -> maybe False (isEffConsMonomorphic scope) $ Map.lookup e $ effSubst scope
  EffCons (ECons _ ts) -> isTypeArgMonomorphic scope `all` ts

isEffRowMonomorphic :: Scope -> EffRow -> Bool
isEffRowMonomorphic scope = \case
  RClosed cons -> isEffConsMonomorphic scope `all` cons
  ROpen cons t -> isEffConsMonomorphic scope `all` cons && isEffRowMonomorphic scope (RVar t)
  RVar _ -> True

-- | Apply the substitution to a typed expression, keeping its span.
--
--   The patterns rebuild a node with a span of their own, and most of them
--   have none, so the original span has to be restored around the rebuilt
--   tree.  The language server uses those spans to find the expression under
--   the cursor.
substituteTypedExpr :: Scope -> TypedExpr -> TypeCheckM TypedExpr
substituteTypedExpr scope expr =
  atTypedSpan (teSpan expr) <$> substituteNode scope expr

substituteNode :: Scope -> TypedExpr -> TypeCheckM TypedExpr
substituteNode scope = \case
  TEInt i -> pure $ TEInt i
  TEFloat f -> pure $ TEFloat f
  TEBoolean b -> pure $ TEBoolean b
  TEString s -> pure $ TEString s
  TENil -> pure TENil
  TEXVar v t -> TEXVar v <$> applyTypeSubst scope t
  TEArray t r es -> do
    t' <- applyTypeSubst scope t
    r' <- applyEffRowSubst scope r
    es' <- mapM (substituteTypedExpr scope) es
    pure $ TEArray t' r' es'
  TERange t s st b -> do
    t' <- applyTypeSubst scope t
    s' <- substituteTypedExpr scope s
    st' <- substituteTypedExpr scope st
    b' <- substituteTypedExpr scope b
    pure $ TERange t' s' st' b'
  TEArraySpread t r entries -> do
    t' <- applyTypeSubst scope t
    r' <- applyEffRowSubst scope r
    entries' <- mapM (subEntry scope) entries
    pure $ TEArraySpread t' r' entries'
  TEComprehension gens element t -> do
    gens' <- mapM subGen gens
    element' <- substituteTypedExpr scope element
    t' <- applyTypeSubst scope t
    pure $ TEComprehension gens' element' t'
    where
      subGen (TComprehensionGenerator pat source guard) =
        TComprehensionGenerator pat
          <$> substituteTypedExpr scope source
          <*> mapM (substituteTypedExpr scope) guard
  TEPair r l e -> do
    r' <- applyEffRowSubst scope r
    TEPair r' <$> substituteTypedExpr scope l <*> substituteTypedExpr scope e
  TEXLambda lam -> do
    argT' <- applyTypeSubst scope lam.lArgT
    retT' <- applyTypeSubst scope lam.lRetT
    fxs' <- applyEffRowSubst scope lam.lFxs
    block' <- substituteBlock scope lam.lBlock
    pure $ TEXLambda (lam {TypedIR.lArgT = argT', TypedIR.lRetT = retT', TypedIR.lFxs = fxs', TypedIR.lBlock = block'})
  TEApply f x -> TEApply <$> substituteTypedExpr scope f <*> substituteTypedExpr scope x
  TERecord m props r -> do
    m' <- mapM (substituteTypedExpr scope) m
    props' <- mapM (substituteRecordProp scope) props
    r' <- applyEffRowSubst scope r
    pure $ TERecord m' props' r'
  TEParen block -> TEParen <$> substituteBlock scope block
  TEResume e t -> TEResume <$> substituteTypedExpr scope e <*> applyTypeSubst scope t
  TELet pat bound body -> do
    bound' <- substituteTypedExpr scope bound
    body' <- substituteTypedExpr scope body
    pure $ TELet pat bound' body'
  TEUsing n acquire body rel -> do
    acquire' <- substituteTypedExpr scope acquire
    body' <- substituteTypedExpr scope body
    let Funct i o fxs = usingReleaseCloseType rel
    i' <- applyTypeSubst scope i
    o' <- applyTypeSubst scope o
    fxs' <- applyEffRowSubst scope fxs
    pure $ TEUsing n acquire' body'
      rel { usingReleaseCloseType = Funct i' o' fxs' }
  TEPropAccess e f t -> TEPropAccess <$> substituteTypedExpr scope e <*> pure f <*> pure t
  TEIfElse p t f -> TEIfElse <$> substituteTypedExpr scope p <*> substituteTypedExpr scope t <*> substituteTypedExpr scope f
  TEAnnot e t -> TEAnnot <$> substituteTypedExpr scope e <*> applyTypeSubst scope t
  TEWith e reps passed -> TEWith <$> substituteTypedExpr scope e <*> pure reps <*> pure passed
  TECoerce e t rep -> do
    e' <- substituteTypedExpr scope e
    t' <- applyTypeSubst scope t
    pure (TECoerce e' t' rep)
  TEMatch e t cs -> do
    e' <- substituteTypedExpr scope e
    t' <- applyTypeSubst scope t
    cs' <- mapM (substituteMatchClause scope) cs
    pure $ TEMatch e' t' cs'
  TEHandle handler t -> do
    t' <- applyTypeSubst scope t
    handler' <- substituteHandler scope handler
    pure $ TEHandle handler' t'
  TENLambda (NativeLambdaSign n i o r) ->
    TENLambda <$> (NativeLambdaSign n
      <$> applyTypeSubst scope i
      <*> applyTypeSubst scope o
      <*> applyEffRowSubst scope r)

subEntry :: Scope -> TArrayEntry -> TypeCheckM TArrayEntry
subEntry scope (TAEElem e) = TAEElem <$> substituteTypedExpr scope e
subEntry scope (TAESpread e) = TAESpread <$> substituteTypedExpr scope e

-- | Apply the substitution to the types a checked pattern carries.
substituteTPattern :: Scope -> TPattern -> TypeCheckM TPattern
substituteTPattern scope (MkTPattern sp node) = MkTPattern sp <$> go node
  where
    go = \case
      TPInt i -> pure (TPInt i)
      TPFloat f -> pure (TPFloat f)
      TPString s -> pure (TPString s)
      TPBoolean b -> pure (TPBoolean b)
      TPNil -> pure TPNil
      TPName n t m -> TPName n <$> applyTypeSubst scope t <*> pure m
      TPValue e -> TPValue <$> substituteTypedExpr scope e
      TPArray ps t -> TPArray <$> mapM (substituteTPattern scope) ps <*> mapM (substituteTPattern scope) t
      TPTuple ps -> TPTuple <$> mapM (substituteTPattern scope) ps
      TPCon n ps -> TPCon n <$> mapM (substituteTPattern scope) ps
      TPAs p n t m -> TPAs <$> substituteTPattern scope p <*> pure n <*> applyTypeSubst scope t <*> pure m
      TPCast p t -> TPCast <$> substituteTPattern scope p <*> applyTypeSubst scope t
      TPWildcard -> pure TPWildcard
      TPRecord fs partial -> TPRecord
        <$> mapM (\(i, n, m, p) -> (i, n, m,) <$> substituteTPattern scope p) fs
        <*> pure partial
      TPStarts l r -> TPStarts <$> substituteTPattern scope l <*> substituteTPattern scope r
      TPEnds l r -> TPEnds <$> substituteTPattern scope l <*> substituteTPattern scope r

substituteMatchClause :: Scope -> TMatchClause -> TypeCheckM TMatchClause
substituteMatchClause scope (TMatchClause ps g b) = do
  ps' <- mapM (substituteTPattern scope) ps
  g' <- mapM (substituteTypedExpr scope) g
  b' <- substituteBlock scope b
  pure $ TMatchClause ps' g' b'

substituteRecordProp :: Scope -> TERecordProp -> TypeCheckM TERecordProp
substituteRecordProp scope (TERecordProp mut name t e) = do
  t' <- applyTypeSubst scope t
  e' <- substituteTypedExpr scope e
  pure $ TERecordProp mut name t' e'

substituteBlock :: Scope -> TypedIR.Block -> TypeCheckM TypedIR.Block
substituteBlock scope (stats, expr) = do
  stats' <- mapM (substituteStat scope) stats
  expr' <- substituteTypedExpr scope expr
  pure (stats', expr')

substituteStat :: Scope -> TypedIR.Stat -> TypeCheckM TypedIR.Stat
substituteStat scope stat =
  atTypedStatSpan (TypedIR.tStatSpan stat) <$> substituteNode' stat
  where
    substituteNode' = \case
      TypedIR.Bind rec mut n e -> TypedIR.Bind rec mut n <$> substituteTypedExpr scope e
      TypedIR.Rebind n path e -> TypedIR.Rebind n path <$> substituteTypedExpr scope e
      TypedIR.Expr e -> TypedIR.Expr <$> substituteTypedExpr scope e

substituteHandler :: Scope -> TypedIR.Handler -> TypeCheckM TypedIR.Handler
substituteHandler scope = \case
  TypedIR.Handler eff block clauses mThen -> do
    eff' <- applyEffConsSubst scope (EffCons eff)
    case eff' of
      EVar e -> throwTypeCheckError $
        EffectError $ "Handler cannot handle effect variable `" <> tasteDisplay e <> "`"
      EffCons e@ECons{} -> do
        block' <- substituteBlock scope block
        clauses' <-
          mapM
            (\(name, lam, r, i) ->
              (name, , r, i) <$> substituteLambda scope lam
            )
            clauses
        then' <- substituteLambda scope mThen
        pure $ TypedIR.Handler e block' clauses' then'

substituteLambda :: Scope -> TypedIR.Lambda -> TypeCheckM TypedIR.Lambda
substituteLambda scope lam = do
  argT' <- applyTypeSubst scope lam.lArgT
  retT' <- applyTypeSubst scope lam.lRetT
  fxs' <- applyEffRowSubst scope lam.lFxs
  block' <- substituteBlock scope lam.lBlock
  pure $ lam {TypedIR.lArgT = argT', TypedIR.lRetT = retT', TypedIR.lFxs = fxs', TypedIR.lBlock = block'}

countResumeInBlock :: Types.Block -> ResumeInfo
countResumeInBlock (stats, e) =
  foldl (\acc stat -> acc <> countResumeInStat stat) NoResume (stats <> [Types.Expr e])

countResumeInStat :: Types.Stat -> ResumeInfo
countResumeInStat = \case
  Types.Expr e -> countResumeInExpr e
  Types.Assign _ _ e -> countResumeInExpr e
  Types.Bind _ _ _ _ e -> countResumeInExpr e

countResumeInExpr :: Expr -> ResumeInfo
countResumeInExpr = \case
  Array es -> foldl (<>) NoResume $ map countResumeInExpr es
  Range start step bound ->
    countResumeInExpr start <> countResumeInExpr step <> countResumeInExpr bound
  ArraySpread entries ->
    foldl (<>) NoResume [countResumeEntry e | e <- entries]
    where
      countResumeEntry (AEEExp e) = countResumeInExpr e
      countResumeEntry (AEESpread e) = countResumeInExpr e
  Comprehension gens element ->
    foldl (<>) NoResume
      [ countResumeInExpr source
          <> maybe NoResume countResumeInExpr guard
      | ComprehensionGenerator _ source guard <- gens
      ]
      <> countResumeInExpr element
  Pair l r -> countResumeInExpr l <> countResumeInExpr r
  XLambda l -> countResumeInLambda l
  Apply f x -> countResumeInExpr f <> countResumeInExpr x
  With e _ _ _ -> countResumeInExpr e
  Handle (Types.Handler _ block' cs then_) ->
    countResumeInBlock block'
    <> foldl (<>) NoResume (map (countResumeInBlock . Types.lBlock . snd) cs)
    <> countResumeInLambda then_
  Resume e -> OneResume <> countResumeInExpr e
  Record e props ->
    foldl (<>) (maybe NoResume countResumeInExpr e) $ map (countResumeInExpr . eExp) props
  Paren b -> countResumeInBlock b
  Let _ wht whr -> countResumeInExpr wht <> countResumeInExpr whr
  Using _ acq body -> countResumeInExpr acq <> countResumeInExpr body
  PropAccess e _ -> countResumeInExpr e
  IfElse p t f -> countResumeInExpr p <> countResumeInExpr t <> countResumeInExpr f
  Annot e _ -> countResumeInExpr e
  Match e cs ->
    countResumeInExpr e
      <> foldr (\(MatchClause _ g b) acc ->
                  (maybe NoResume countResumeInExpr g <> countResumeInBlock b) <> acc
               ) NoResume cs
  _ -> NoResume

countResumeInLambda :: Types.Lambda -> ResumeInfo
countResumeInLambda l = countResumeInBlock l.lBlock

-- | The effect declared by this name, with its parameters and operations.
--   'Scope.findEffOps' returns the operations with the effect's own type
--   parameters still in them; a use site such as @Loop[Int]@ must replace
--   those with the arguments it supplies.
effectDeclaration :: Scope -> Text -> Maybe EffDef
effectDeclaration = Scope.findEff True

-- | Replace the type parameters of an effect with the arguments of one use.
--
--   The declaration records the variables themselves, so the substitution is
--   by identity and not by name: two effects that both call a parameter @T@
--   stay apart.  The parameters also occur in the latent rows of the
--   operations (the operation performs its own effect), so rows and effect
--   constructors are rewritten too.
instantiateOps :: [Taste] -> [(Text, Funct)] -> [TypeArg] -> [(Text, Funct)]
instantiateOps params ops args
  | null params && null args = ops
  | length params /= length args = ops
  | otherwise =
      let subst = Map.fromList (zip params args)
          goArg :: TypeArg -> TypeArg
          goArg = \case
            TAVar v -> Map.findWithDefault (TAVar v) v subst
            TAArray t -> TAArray (goArg t)
            TAPair l r -> TAPair (goArg l) (goArg r)
            TAFunct i o -> TAFunct (goArg i) (goArg o)
            TARecord ps -> TARecord [TARecordProp m n (goArg t) | TARecordProp m n t <- ps]
            TAEnum n as -> TAEnum n (map goArg as)
            TAOpaque m n as -> TAOpaque m n (map goArg as)
            a -> a
          goCons :: EffCons -> EffCons
          goCons = \case
            EffCons (ECons n as) -> EffCons (ECons n (map goArg as))
            e@(EVar _) -> e
          goRow :: EffRow -> EffRow
          goRow = \case
            RClosed cs -> RClosed (map goCons cs)
            ROpen cs v -> ROpen (map goCons cs) v
            RVar v -> RVar v
          go :: Typ -> Typ
          go = \case
            TVar v -> maybe (TVar v) typeArgToTyp (Map.lookup v subst)
            TArray t r -> TArray (go t) (goRow r)
            TPair l r fx -> TPair (go l) (go r) (goRow fx)
            TFunct (Funct i o fxs) -> TFunct (Funct (go i) (go o) (goRow fxs))
            TRecord props fx -> TRecord [TRecordProp m n (go t) d sp | TRecordProp m n t d sp <- props] (goRow fx)
            TEnum n as -> TEnum n (map goArg as)
            TOpaque m n as -> TOpaque m n (map goArg as)
            TForall ts es rs els rls t -> TForall ts es rs els rls (go t)
            t -> t
      in [ (n, Funct (go i) (go o) (goRow fxs)) | (n, Funct i o fxs) <- ops ]

substituteType :: Scope -> Taste -> TypeArg -> Scope
substituteType scope taste typ = scope {typeArgSubst = Map.insert taste typ scope.typeArgSubst}

substituteEffRow :: Scope -> Taste -> EffRow -> Scope
substituteEffRow scope taste eff = scope {rowSubst = Map.insert taste eff scope.rowSubst}

substituteEffCons :: Scope -> Taste -> EffCons -> Scope
substituteEffCons scope taste eff = scope {effSubst = Map.insert taste eff scope.effSubst}

buildCurried :: [Typ] -> Maybe EffRow -> Typ -> Typ
buildCurried []     fxs ret = TFunct $ Funct TNil ret $ fromMaybe (RClosed []) fxs
buildCurried [a]    fxs ret = TFunct $ Funct a ret $ fromMaybe (RClosed []) fxs
buildCurried (a:as) fxs ret = tfunc a $ buildCurried as fxs ret

-- | Тип выражения с предварительной подстановкой решений унификации.
--   typeOfTypedExpr чистая и не знает подстановок: без этого вызов функции,
--   результат которой ещё метапеременная (apply + 3 2), даёт "Apply of non-function".
typeOfTypedExprIn :: Scope -> TypedExpr -> TypeCheckM Typ
typeOfTypedExprIn scope e = substituteTypedExpr scope e >>= typeOfTypedExprUnsafe

typeOfTypedBlockIn :: Scope -> TypedIR.Block -> TypeCheckM Typ
typeOfTypedBlockIn scope b = substituteBlock scope b >>= typeOfTypedBlockUnsafe

-- | Does a type contain an opaque or foreign component that needs a runtime
--   tag at this boundary?  Enums are inspected through their declaration with
--   their type arguments substituted, and the visited set stops recursive
--   enums from being expanded forever.
typNeedsCoercion :: Scope -> Set.Set Text -> Typ -> Bool
typNeedsCoercion scope = go
  where
    go seen = \case
      TOpaque {} -> True
      TForeign {} -> True
      TArray t _ -> go seen t
      TPair l r _ -> go seen l || go seen r
      TRecord props _ -> any (\(TRecordProp _ _ t _ _) -> go seen t) props
      TEnum n args
        | Set.member n seen -> any (goArg seen) args
        | otherwise -> case Scope.findEnum True scope n of
            Nothing -> any (goArg seen) args
            Just def ->
              let seen' = Set.insert n seen
                  sub = zip (enumParams def) args
                  fields = [ substTypeArgs sub ft | c <- enumCases def, (_, _, ft) <- enumCaseFields c ]
              in any (goArg seen) args || any (go seen') fields
      TForall _ _ _ _ _ body -> go seen body
      TFunct _ -> False
      _ -> False
    goArg seen = go seen . typeArgToTyp

-- | A type boundary where a runtime wrapper can be sealed or removed.  A
--   variable and a polymorphic type have no shape to normalize against; the
--   empty-array bottom likewise has no value of its own.
concreteCoercionTarget :: Typ -> Bool
concreteCoercionTarget = \case
  TVar _ -> False
  TForall {} -> False
  TNothing -> False
  _ -> True

-- | Insert a coercion at a boundary whose source or target type mentions an
--   opaque or foreign type.  Inside a module that declares an opaque type the
--   representation is transparent, so an `Id` value used as `Int` has to lose
--   its wrapper before it leaves; the source type still mentions the opaque
--   type there, and the target shape strips it.
coerceExprTo :: Scope -> Typ -> TypedExpr -> TypeCheckM TypedExpr
coerceExprTo scope target expr = do
  typ <- applyTypeSubst scope target
  src <- typeOfTypedExprIn scope expr
  let targetMentions = typNeedsCoercion scope Set.empty typ
      sourceMentions = typNeedsCoercion scope Set.empty src
  -- Outside a module that declares an opaque type, equal source and target
  -- types need no boundary: the value still carries the wrapper the declaring
  -- module put on it.  Inside that module the representation is transparent,
  -- so a raw representation can still need sealing at the same type.
  if not (concreteCoercionTarget typ && (targetMentions || sourceMentions))
       || (typ == src && not (Scope.hasLocalOpaque scope))
    then pure expr
    else emit scope typ expr

emit :: Scope -> Typ -> TypedExpr -> TypeCheckM TypedExpr
emit scope typ expr = case expr of
  TECoerce _ t _ | t == typ -> pure expr
  _ -> do
    let rep = typeRepOfTyp (Scope.findEnum True scope) typ
    pure $ atTypedSpan (teSpan expr) (TECoerce expr typ rep)

typeOfTypedExprUnsafe :: TypedExpr -> TypeCheckM Typ
typeOfTypedExprUnsafe e = do
  case typeOfTypedExpr e of
    Left l -> throwTypeCheckError $ TypeError l
    Right r -> pure r

typeOfTypedBlockUnsafe :: TypedIR.Block -> TypeCheckM Typ
typeOfTypedBlockUnsafe b = do
  case typeOfTypedBlock b of
    Left l -> throwTypeCheckError $ TypeError l
    Right r -> pure r

-- | Run a top-level declaration check with a frame naming the declaration, so
--   that an error about the declaration itself (a duplicate, say) points at
--   its line instead of having no location at all.
withDeclFrame :: Text -> Span -> TypeCheckM a -> TypeCheckM a
withDeclFrame name sp = withErrorStack (EFIr $ IrFrame name sp)

-- most important
--
-- | Check one file against the whole native scope.
--
--   This is what a test harness or a tool wants when it hands the checker a
--   chunk and no program around it: every native name is in scope, as it was
--   before native modules became importable.  'inferProgram' is the form a
--   program takes, where a module sees only what it imported.
inferChunk :: [Text] -> Types.Chunk -> TypeCheckM TypedIR.Chunk
inferChunk args chunk = do
  base <- Scope.setCurrentModule "" <$> Scope.globalScope args
  fst <$> inferModule "" base chunk

-- | Check a whole program, one module at a time.
--
--   The units arrive in dependency order, so every interface a module imports
--   is already known.  Within a unit the interfaces are taken from the
--   declarations themselves rather than from the checked modules: a cycle has
--   no first module, and a declared signature is all an importer needs to see.
--
--   Each module is checked against a scope of its own -- the native names of
--   the modules it imported, then the modules it imported, then its own
--   declarations -- so an unexported name of another file is not merely absent
--   from its table, it was never put in scope.
inferProgram :: [Text] -> Program Types.TopLevelStat -> TypeCheckM (Program TypedIR.TopLevelStat)
inferProgram args (Program units sources entry) = do
  (_, units') <- foldM step (Map.empty, []) units
  pure $ Program units' sources entry
  where
    step (known, acc) (Unit paths mods) = do
      -- A cycle is checked as one step, so its members see each other's
      -- declared interfaces; a settled module keeps the interface of its own
      -- declarations, which is the same thing an importer would have computed.
      let declared = Map.fromList [ (p, declaredInterface m) | (p, m) <- mods ]
          tables = Map.union declared known
      checked <- forM mods $ \(p, m) -> do
        base <- moduleScope args tables p (modHeader m)
        (chunk', face) <- inferModule p base m
        pure ((p, chunk'), (p, face))
      pure (Map.union (Map.fromList (map snd checked)) known
           , acc <> [Unit paths (map fst checked)])

-- | What one module offers to the modules that import it.
data Interface = Interface {
    inName    :: Text
  , inValues  :: Map.Map Text TypeScheme
  , inEnums   :: Map.Map Text EnumDef
  , inEffects :: Map.Map Text EffDef
    -- | The functions that need their type arguments at run time.  An
    --   importer has to keep the call rule; the property is a fact about the
    --   body, so it is read off the declarations while a cycle is still
    --   unresolved and off the checked bindings afterwards.
  , inTypeDirected :: Set.Set Text
  , inOpaques :: Map.Map Text Types.OpaqueDef
  , inForeigns :: Map.Map Text Types.ForeignTypeDef
  , inForeignEffects :: Map.Map Text Types.ForeignEffectDef
  }

-- | The type parameters a body feeds to a type-directed call.
--
--   `isValue name` says whether a free name denotes a value in the scope the
--   body is checked in.  A parameterised effect operation takes `with [T]` for
--   its effect parameter, not for a value the operation builds, so it does not
--   make the enclosing body type-directed.  Local names shadow that answer.
--
--   The variables are compared by 'Taste', not by spelling: the elaborator
--   gives every binder a distinct variable, so a nested lambda that declares
--   its own `T` cannot be confused with the enclosing one.
usedRuntimeTypes :: (Text -> Bool) -> Types.Block -> Set.Set Taste
usedRuntimeTypes isValue = goBlock Set.empty
  where
    goBlock bound (stats, result) =
      Set.unions (map (goStat bound) stats) <> goExpr bound result

    goStat bound = \case
      Types.Expr e -> goExpr bound e
      Types.Bind _ _ n _ e -> goExpr (Set.insert n bound) e
      Types.Assign _ _ e -> goExpr bound e

    goExpr bound = \case
      With callee ts _ _ ->
        (if calleeIsValue bound callee then fromArgs ts else Set.empty)
          <> goExpr bound callee
      Array es -> Set.unions (map (goExpr bound) es)
      Range start step bound' ->
        Set.unions [goExpr bound start, goExpr bound step, goExpr bound bound']
      ArraySpread entries -> Set.unions
        [ case e of
            AEEExp x -> goExpr bound x
            AEESpread x -> goExpr bound x
        | e <- entries ]
      Comprehension gens element ->
        let goGens bound' [] = goExpr bound' element
            goGens bound' (ComprehensionGenerator pat source guard : rest) =
              goExpr bound' source
                <> maybe Set.empty (goExpr (bound' <> letPatternNames pat)) guard
                <> goGens (bound' <> letPatternNames pat) rest
        in goGens bound gens
      Pair l r -> goExpr bound l <> goExpr bound r
      XLambda lam -> goLambda bound lam
      Apply f x -> goExpr bound f <> goExpr bound x
      Record anchor props ->
        maybe Set.empty (goExpr bound) anchor
          <> Set.unions [goExpr bound (erExpr p) | p <- props]
      Handle (Types.Handler _ block clauses thenLam) ->
        goBlock bound block
          <> Set.unions [goLambda bound l | (_, l) <- clauses]
          <> goLambda bound thenLam
      Paren block -> goBlock bound block
      Resume e -> goExpr bound e
      Let pat rhs body ->
        let names = letPatternNames pat
            rhsBound = if isRecursiveLet pat then bound <> names else bound
        in goExpr rhsBound rhs <> goExpr (bound <> names) body
      PropAccess e _ -> goExpr bound e
      IfElse p t f -> Set.unions [goExpr bound p, goExpr bound t, goExpr bound f]
      Annot e _ -> goExpr bound e
      Match e clauses ->
        goExpr bound e <> Set.unions
          [ mconcat
              [ maybe Set.empty (goExpr (bound <> names)) guard
              , goBlock (bound <> names) b
              ]
          | Types.MatchClause ps guard b <- clauses
          , let names = Set.unions (map patternNames ps)
          ]
      _ -> Set.empty

    goLambda bound lam =
      goBlock (Set.insert lam.lArg bound) lam.lBlock

    calleeIsValue bound = \case
      XVar n
        | Set.member n bound -> True
        | otherwise -> isValue n
      _ -> True

    fromArgs = Set.unions . map fromArg
    fromArg = \case
      TAVar v -> Set.singleton v
      TAArray t -> fromArg t
      TAPair a b -> fromArg a <> fromArg b
      TAFunct a b -> fromArg a <> fromArg b
      TARecord props -> Set.unions [fromArg t | TARecordProp _ _ t <- props]
      TAEnum _ args -> Set.unions (map fromArg args)
      TAOpaque _ _ args -> Set.unions (map fromArg args)
      _ -> Set.empty

    patternNames (Types.MkPattern _ node) = case node of
      Types.PName n -> Set.singleton n
      Types.PArray ps t ->
        Set.unions (map patternNames ps)
          <> maybe Set.empty patternNames t
      Types.PTuple ps -> Set.unions (map patternNames ps)
      Types.PCon _ ps -> Set.unions (map patternNames ps)
      Types.PRecord fs _ -> Set.unions [patternNames p | Types.PatternField _ _ p <- fs]
      Types.PAs p n -> Set.insert n (patternNames p)
      Types.PCast p _ -> patternNames p
      Types.PStarts l r -> patternNames l <> patternNames r
      Types.PEnds l r -> patternNames l <> patternNames r
      _ -> Set.empty

-- | The type parameters a function declaration quantifies, as the tastes the
--   body writes in `with [T]`.
functTypeParams :: Types.FunctDecl -> Set.Set Taste
functTypeParams d = Set.fromList (_ts (functScheme d))

-- | The interface a module's declarations describe, without checking them.
--
--   A function's signature is mandatory, so the scheme an importer uses is the
--   one written in the file.  The first pass of 'inferModule' builds exactly
--   this scheme, and 'inferModule' reports it back, so the two cannot drift
--   apart.
declaredInterface :: Types.Chunk -> Interface
declaredInterface (Module header stats) =
  Interface
    { inName = mhName header
    , inValues = Map.fromList $
        [ (d.fName, functScheme d) | Types.SFunctDef _ d _ <- stats ]
        <> [ (d.constName, monoScheme d.constType) | Types.SConstDef _ d _ <- stats ]
        <> concatMap constructors [ d | Types.SEnumDef _ d _ <- stats ]
    , inEnums = Map.fromList
        [ (enumName d, d) | Types.SEnumDef _ d _ <- stats ]
    , inEffects = Map.fromList
        [ (effName d, d) | Types.SEffDef _ d _ <- stats ]
    , inTypeDirected = Set.fromList
        [ d.fName
        | Types.SFunctDef _ d _ <- stats
        , not (Set.null (usedRuntimeTypes (const True) d.fBlock))
        ]
    , inOpaques = Map.fromList [ (Types.opaqueName d, d) | Types.SOpaqueDef _ d _ <- stats ]
    , inForeigns = Map.fromList [ (Types.foreignName d, d) | Types.SForeignTypeDef _ d _ <- stats ]
    , inForeignEffects = Map.fromList
        [ (Types.foreignEffectName d, d) | Types.SForeignEffectDef _ d _ <- stats ]
    }

-- | The constructors of an enumeration, as the schemes of ordinary functions.
--
--   A constructor is a value of the module's scope, so an importer gets it the
--   same way it gets a function: by name, with the declaration's parameters
--   quantified.  The declaration's own table lists the constructors as
--   'KindFunct', which is what makes this lookup possible.
constructors :: EnumDef -> [(Text, TypeScheme)]
constructors def =
  [ (enumCaseName c, Scheme (enumParams def) [] [] Map.empty Map.empty (constructorTyp def c))
  | c <- enumCases def
  ]

-- | Reject a @module val@ type that is not monomorphic first-order data.
--   Enumerations are inspected through their declarations so a field of a
--   function or a @var@ cell is refused; recursive enumerations terminate
--   through the visited set.
validateConstantType :: Scope -> Typ -> TypeCheckM ()
validateConstantType scope = go Set.empty
  where
    bad what = throwTypeCheckError $ InferenceError $ T.concat [
        "a `module val` constant must be first-order data, but its type has ", what
      ]
    go :: Set.Set (Text, Text) -> Typ -> TypeCheckM ()
    go seen = \case
      TInt -> pure ()
      TFloat -> pure ()
      TBoolean -> pure ()
      TString -> pure ()
      TBytes -> pure ()
      TNil -> pure ()
      TArray t _ -> go seen t
      TPair a b _ -> go seen a >> go seen b
      TRecord props _ ->
        forM_ props $ \(TRecordProp m _ t _ _) -> do
          when (m == Var) $ bad "a `var` field"
          go seen t
      TEnum name args -> do
        mapM_ (goArg seen) args
        let key = ("enum", name)
        unless (Set.member key seen) $ case Scope.findEnum True scope name of
          Nothing -> pure ()
          Just def -> do
            let sub = zip (enumParams def) args
            forM_ (enumCases def) $ \c ->
              forM_ (enumCaseFields c) $ \(m, _, ft) -> do
                when (m == Var) $ bad "a `var` enum field"
                go (Set.insert key seen) (substTypeArgs sub ft)
      TOpaque m n args -> do
        mapM_ (goArg seen) args
        let key = ("opaque", m <> "::" <> n)
        unless (Set.member key seen) $ case Scope.findOpaque True scope m n of
          Nothing -> bad "an opaque type"
          Just def -> do
            let sub = zip (opaqueParams def) args
            go (Set.insert key seen) (substTypeArgs sub (opaqueRepr def))
      TFunct _ -> bad "a function type"
      TForall {} -> bad "a polymorphic type"
      TVar _ -> bad "a type variable"
      TCScalar _ -> bad "a C scalar"
      TFlat n -> bad ("the unresolved type `" <> n <> "`")
      TNothing -> bad "the bottom type"
      TForeign _ _ -> bad "a foreign handle"
    goArg seen = go seen . typeArgToTyp

-- | The foreign declarations of a module, checked against the module's full
--   scope: the boundary allowlist of every operation and the release operation
--   named by every foreign type.
validateForeignDecls :: Scope -> [Types.TopLevelStat] -> TypeCheckM ()
validateForeignDecls scope stats =
  forM_ stats $ \case
    Types.SForeignEffectDef sp def _ ->
      withDeclFrame ("foreign effect " <> Types.foreignEffectName def) sp $
        forM_ (Types.foreignEffectOps def) $ \(op, _, f) ->
          checkForeignOperation scope
            ("the foreign operation `" <> op <> "` of `"
              <> Types.foreignEffectName def <> "`") f
    Types.SForeignTypeDef sp def _ ->
      withDeclFrame ("foreign type " <> Types.foreignName def) sp $
        validateForeignClose scope def
    _ -> pure ()

-- | Every foreign effect visible from a scope, nearest spelling first.  Imported
--   effects live in the parent chain, so a release operation may be exported
--   by another module.
allForeignEffects :: Scope -> [Types.ForeignEffectDef]
allForeignEffects = go []
  where
    go :: [Text] -> Scope -> [Types.ForeignEffectDef]
    go seen sc =
      let entries = [ (n, d) | (n, d) <- Map.toList sc.foreignEffects, n `notElem` seen ]
      in map snd entries <> maybe [] (go (seen <> map fst entries)) sc.parent

-- | Every foreign type visible from a scope, nearest spelling first.
allForeignTypes :: Scope -> [Types.ForeignTypeDef]
allForeignTypes = go []
  where
    go :: [Text] -> Scope -> [Types.ForeignTypeDef]
    go seen sc =
      let entries = [ (n, d) | (n, d) <- Map.toList sc.foreigns, n `notElem` seen ]
      in map snd entries <> maybe [] (go (seen <> map fst entries)) sc.parent

-- | The release operation of a foreign handle type, with the nominal
--   library, type and effect the evaluator needs to call it directly.
--   The declaration is checked again here so a handle whose release operation
--   is not visible from this scope is rejected where @using@ is written.
findUsingRelease :: Scope -> Text -> Text -> TypeCheckM UsingRelease
findUsingRelease scope lib tname = do
  def <- case listToMaybe [ d | d <- allForeignTypes scope
                             , Types.foreignLibrary d == lib
                             , Types.foreignName d == tname ] of
    Just d -> pure d
    Nothing -> throwTypeCheckError $ TypeError $ T.concat [
        "the foreign type `", tname, "` of library `", lib
      , "` is not in scope, so `using` cannot release its handle"
      ]
  validateForeignClose scope def
  let close = Types.foreignClose def
      matches = matchingReleaseOps scope def
  case matches of
    [(e, sym, f)] -> pure UsingRelease {
        usingReleaseLibrary = lib,
        usingReleaseType = tname,
        usingReleaseEffect = Types.foreignEffectName e,
        usingReleaseOperation = close,
        usingReleaseSymbol = sym,
        usingReleaseCloseType = f
      }
    [] -> throwTypeCheckError $ TypeError $ T.concat [
        "the release operation `", close, "` of foreign type `", tname
      , "` must take exactly one parameter of type `", tname, "`"
      ]
    many -> ambiguousRelease lib tname close (map (\(e, _, _) -> e) many)

validateForeignClose :: Scope -> Types.ForeignTypeDef -> TypeCheckM ()
validateForeignClose scope def = do
  let lib = Types.foreignLibrary def
      name = Types.foreignName def
      close = Types.foreignClose def
      sameLib = [ e | e <- allForeignEffects scope, Types.foreignEffectLibrary e == lib ]
      closeOps = [ f | e <- sameLib, (op, _, f) <- Types.foreignEffectOps e, op == close ]
  when (null sameLib) $
    throwTypeCheckError $ TypeError $ T.concat [
        "the foreign type `", name, "` names `", close
      , "` as its release operation, but no foreign effect of library `", lib
      , "` is in scope"
      ]
  when (null closeOps) $
    throwTypeCheckError $ TypeError $ T.concat [
        "the release operation `", close, "` of foreign type `", name
      , "` is not an operation of a foreign effect of library `", lib, "`"
      ]
  case matchingReleaseOps scope def of
    [] -> throwTypeCheckError $ TypeError $ T.concat [
        "the release operation `", close, "` of foreign type `", name
      , "` must take exactly one parameter of type `", name, "`"
      ]
    [_] -> pure ()
    many -> ambiguousRelease lib name close [ e | (e, _, _) <- many ]

-- | The matching release operations of a foreign type's library in scope.
--   A release operation is identified by its name and its single-parameter
--   signature; callers require exactly one such operation.
matchingReleaseOps :: Scope -> Types.ForeignTypeDef -> [(Types.ForeignEffectDef, Text, Funct)]
matchingReleaseOps scope def =
  [ (e, sym, f)
  | e <- allForeignEffects scope
  , Types.foreignEffectLibrary e == lib
  , (op, sym, f) <- Types.foreignEffectOps e
  , op == close
  , matchesClose lib name f
  ]
  where
    lib = Types.foreignLibrary def
    name = Types.foreignName def
    close = Types.foreignClose def
    matchesClose l n (Funct i _ _) = case i of
      TForeign l' n' -> l' == l && n' == n
      _ -> False

ambiguousRelease :: Text -> Text -> Text -> [Types.ForeignEffectDef] -> TypeCheckM a
ambiguousRelease lib name close matches =
  throwTypeCheckError $ TypeError $ T.concat [
      "ambiguous release operation `", close, "` for foreign type `", name
    , "`: library `", lib, "` has several matching operations in scope ("
    , T.intercalate ", " (nub (map Types.foreignEffectName matches)), ")"
    ]

checkForeignOperation :: Scope -> Text -> Funct -> TypeCheckM ()
checkForeignOperation scope what (Funct i o row) = do
  case row of
    RClosed [] -> pure ()
    _ -> failForeign $ what <> " cannot have an effect row; a foreign call returns a raw value"
  checkBoundaryArg scope (what <> " argument") Set.empty i
  checkBoundaryValue scope (what <> " result") Set.empty o

checkBoundaryArg :: Scope -> Text -> Set (Text, Text) -> Typ -> TypeCheckM ()
checkBoundaryArg scope what seen typ = case typ of
  TPair l r row -> case row of
    RClosed [] -> do
      checkBoundaryArg scope what seen l
      checkBoundaryArg scope what seen r
    _ -> failForeign $ what <> " cannot have a pending row"
  _ -> checkBoundaryValue scope what seen typ

checkBoundaryValue :: Scope -> Text -> Set (Text, Text) -> Typ -> TypeCheckM ()
checkBoundaryValue scope what seen = \case
  TCScalar _ -> pure ()
  TBoolean -> pure ()
  TString -> pure ()
  TBytes -> pure ()
  TForeign _ _ -> pure ()
  TOpaque m n args ->
    case Scope.findOpaque True scope m n of
      Nothing -> failForeign $ what <> " mentions an opaque type `" <> n <> "` that is not in scope"
      Just def
        | Set.member (m, n) seen ->
            failForeign $ what <> " mentions the recursive opaque type `" <> n
              <> "`, which has no boundary representation"
        | otherwise ->
            let repr = instantiateOpaqueRepr (opaqueParams def) args (opaqueRepr def)
            in checkBoundaryValue scope what (Set.insert (m, n) seen) repr
  TFunct (Funct a b row) -> case row of
    RClosed [] -> do
      checkBoundaryArg scope (what <> " callback argument") seen a
      checkBoundaryValue scope (what <> " callback result") seen b
    _ -> failForeign $ what <> " contains a callback whose effect row is not empty; a callback at the foreign boundary must be pure"
  TInt ->
    failForeign $ what <> " is `Int`, which cannot cross the foreign boundary; convert it to a C scalar first (for example with `cint32_of_int`)"
  TFloat ->
    failForeign $ what <> " is `Float`, which cannot cross the foreign boundary; convert it to a C scalar first (for example with `cdouble_of_float`)"
  TRecord {} -> failForeign $ what <> " is a record, which cannot cross the foreign boundary"
  TEnum n _ -> failForeign $ what <> " is the enumeration `" <> n <> "`, which cannot cross the foreign boundary"
  TArray {} -> failForeign $ what <> " is an array, which cannot cross the foreign boundary"
  TPair {} -> failForeign $ what <> " is a pair; a pair is allowed only as the operation's tuple argument"
  TNil -> failForeign $ what <> " is `()`, which cannot cross the foreign boundary"
  TNothing -> failForeign $ what <> " is `Nothing`, which cannot cross the foreign boundary"
  TFlat n -> failForeign $ what <> " names the type `" <> n <> "`, which is not a boundary type"
  TVar v -> failForeign $ what <> " mentions the type variable `" <> tasteDisplay v <> "`, which cannot cross the foreign boundary"
  TForall {} -> failForeign $ what <> " is polymorphic, which cannot cross the foreign boundary"

failForeign :: Text -> TypeCheckM a
failForeign = throwTypeCheckError . TypeError

instantiateOpaqueRepr :: [Taste] -> [TypeArg] -> Typ -> Typ
instantiateOpaqueRepr params args repr
  | length params /= length args = repr
  | otherwise = go repr
  where
    subst = Map.fromList (zip params args)
    goArg = \case
      TAVar v -> Map.findWithDefault (TAVar v) v subst
      TAArray t -> TAArray (goArg t)
      TAPair l r -> TAPair (goArg l) (goArg r)
      TAFunct i o -> TAFunct (goArg i) (goArg o)
      TARecord ps -> TARecord [TARecordProp m n (goArg t) | TARecordProp m n t <- ps]
      TAEnum n as -> TAEnum n (map goArg as)
      TAOpaque m n as -> TAOpaque m n (map goArg as)
      TAForeign l n -> TAForeign l n
      a -> a
    goCons = \case
      EffCons (ECons n as) -> EffCons (ECons n (map goArg as))
      e@(EVar _) -> e
    goRow = \case
      RClosed cs -> RClosed (map goCons cs)
      ROpen cs v -> ROpen (map goCons cs) v
      RVar v -> RVar v
    go = \case
      TVar v -> maybe (TVar v) typeArgToTyp (Map.lookup v subst)
      TArray t r -> TArray (go t) (goRow r)
      TPair l r fx -> TPair (go l) (go r) (goRow fx)
      TFunct (Funct i o fxs) -> TFunct (Funct (go i) (go o) (goRow fxs))
      TRecord props fx -> TRecord [TRecordProp m n (go t) d sp | TRecordProp m n t d sp <- props] (goRow fx)
      TEnum n as -> TEnum n (map goArg as)
      TOpaque m n as -> TOpaque m n (map goArg as)
      TForall ts es rs els rls t -> TForall ts es rs els rls (go t)
      t -> t

-- | The scheme a function declaration states.
functScheme :: Types.FunctDecl -> TypeScheme
functScheme functDecl =
  let (retFxs, retTyp) = functDecl.fRet
      fullTyp = buildCurried (map snd functDecl.fArgs) retFxs retTyp
  in Scheme
       (declaredTastes functDecl.fTvars (collectTvarsFromType [] fullTyp))
       (declaredTastes functDecl.fEvars (collectEvarsFromType [] fullTyp))
       (declaredTastes functDecl.fRvars (collectRvarsFromType [] fullTyp))
       Map.empty
       Map.empty
       fullTyp

-- | Put the variables a declaration names first, in the order it names them.
--
--   'Taste' equality compares the number, so a made-up @Bound name 0@ for each
--   declared name would make all of them the same variable: only the first
--   survived and a scheme read @forall A C B@ in whatever order the body
--   happened to mention them.  The elaborated type already holds one distinct
--   variable per name; this only orders the list as the source wrote it.
declaredTastes :: [Text] -> [Taste] -> [Taste]
declaredTastes names vars =
  uniqueByName $
    [ v | n <- names, v <- vars, tasteName v == n ]
      <> [ v | v <- vars, tasteName v `notElem` names ]
  where
    -- The elaborate pass can mint two variables with the same source spelling
    -- (one for a parameter, one for the result).  They denote the same variable
    -- to the reader, so the scheme names it once, where it first appears.
    uniqueByName = go []
    go _ [] = []
    go seen (v : vs)
      | tasteName v `elem` seen = go seen vs
      | otherwise = v : go (tasteName v : seen) vs

-- | The scope a module starts from: the native names it imported, and the
--   names its imports bring under the local spelling this file writes.
moduleScope ::
     [Text]
  -> Map.Map FilePath Interface
  -> FilePath
  -> ModuleHeader
  -> TypeCheckM Scope
moduleScope args tables path header = do
  let resolved = tableEntries (mhResolved header)
      nativeEntries =
        [ (moduleName, local, imName imp)
        | (local, imp) <- resolved
        , FromNative moduleName <- [imOrigin imp]
        ]
      -- An import may rename a type-level declaration: the enumeration of
      -- `enum Colour as Shade`, or the effect of `effect Write as Save`.  Every
      -- declaration named beside it mentions those names -- a constructor says
      -- `Colour`, an operation says `{Write}` -- so the rename has to reach
      -- inside the schemes, or an importer would receive a name in a spelling
      -- this file does not have.
      renames =
        [ (imName imp, local)
        | (local, imp) <- resolved
        , imKind imp /= KindFunct
        , imKind imp /= KindVal
        , local /= imName imp
        , FromModule _ <- [imOrigin imp]
        ]
  -- The native names are built only under the local spellings this module
  -- imported: an unqualified import has the declared name, a qualified-only or
  -- renamed import has an internal or alias spelling, and the declared name is
  -- not left visible unqualified.
  base0 <- Scope.nativeScope
    [ (moduleName, declared, local)
    | (moduleName, local, declared) <- nativeEntries
    ] args
  let base = Scope.setCurrentModule (T.pack path) base0
  scoped <- foldM (addImport renames base) base resolved
  -- A qualified spelling is a binding of its own, next to the name the import
  -- brought it under.  Copying the binding rather than rebuilding it keeps a
  -- type-directed native recognisable under either spelling.
  withAliases <- foldM addAlias scoped (qualifiedAliases header)
  pure withAliases
    { qualifiedHints = qualifiedHintNames tables header
    , qualifiedOnlyHints = qualifiedOnlyHintNames tables header
    , privateHints = privateHintNames tables header
    }
  where
    addAlias sc (qualified, alias) =
      case Scope.findBindingWithRow False sc (qaLocal alias) of
        Just (ValueBinding scheme expr mut row td const) ->
          Scope.addBindingWithTypeDirected qualified scheme expr mut td row sc
            >>= pure . (if const then Scope.setConstant qualified else id)
        Nothing -> pure sc

    -- The spelling a qualified use would need for a name an `as` renamed.
    -- The module name is the one its header declares, one of the two
    -- spellings the loader accepts.  A name an import list left out is not a
    -- hint: the qualified spelling would not resolve either.
    qualifiedHintNames :: Map.Map FilePath Interface -> ModuleHeader -> [Text]
    qualifiedHintNames faces header' = nub
      [ inName face <> "::" <> imName imp
      | (local, imp) <- tableEntries (mhResolved header')
      , local /= imName imp
      , not ("$" `T.isPrefixOf` local)
      , FromModule modPath <- [imOrigin imp]
      , Just face <- [Map.lookup modPath faces]
      , not (T.null (inName face))
      ]

    -- Names that are reachable only qualified: the loader keeps them under an
    -- internal `$` spelling, and the note tells the reader both the qualified
    -- spelling and how to bring the bare name in.
    qualifiedOnlyHintNames :: Map.Map FilePath Interface -> ModuleHeader -> [(Text, Text)]
    qualifiedOnlyHintNames faceMap hintHeader = nub
      [ (imName imp, qualifier <> "::" <> imName imp)
      | (local, imp) <- tableEntries (mhResolved hintHeader)
      , "$" `T.isPrefixOf` local
      , Just qualifier <- [qualifierOf faceMap hintHeader imp]
      ]
      where
        qualifierOf faceTable modHead imp = case imOrigin imp of
          FromNative moduleName -> Just (writtenAlias modHead moduleName moduleName)
          FromModule modPath -> do
            face <- Map.lookup modPath faceTable
            let headerName = inName face
            if T.null headerName then Nothing else
              Just (writtenAlias modHead (T.pack (dropExtension (takeFileName modPath))) headerName)

        writtenAlias modHead pathName fallback =
          let base = T.pack (dropExtension (takeFileName (T.unpack pathName)))
          in fromMaybe fallback $ listToMaybe
               [ a
               | i <- mhImports modHead
               , (importPath, Just a, _) <- importUnits i
               , T.pack (dropExtension (takeFileName (T.unpack importPath))) == base
               ]

    -- A value an imported module declares and its export list leaves out.
    -- Only values are here, because the name a use is missing is a value.
    privateHintNames :: Map.Map FilePath Interface -> ModuleHeader -> [(Text, Text)]
    privateHintNames faces header' =
      [ (declared, inName face)
      | (_, imp) <- tableEntries (mhResolved header')
      , FromModule modPath <- [imOrigin imp]
      , Just face <- [Map.lookup modPath faces]
      , declared <- Map.keys (inValues face)
      , declared `notElem` Map.keys (mhResolved header')
      ]

    addImport renames _base sc (local, imp) = case imOrigin imp of
      -- Native names were installed under their local spellings when the base
      -- scope was built.
      FromNative _ -> pure sc
      FromModule modPath -> case Map.lookup modPath tables of
        Nothing -> pure sc
        Just face -> addFrom face sc
      where
        addFrom face s = case imKind imp of
          KindFunct -> case Map.lookup (imName imp) (inValues face) of
            Just scheme -> Scope.addBindingWithTypeDirected
              local
              (renameScheme renames scheme)
              (XVar local)
              Val
              (Set.member (imName imp) (inTypeDirected face))
              Eff.empty
              s
            Nothing -> pure s
          KindVal -> case Map.lookup (imName imp) (inValues face) of
            Just scheme -> do
              s' <- Scope.addBindingWithTypeDirected
                local (renameScheme renames scheme) (XVar local)
                Val False Eff.empty s
              pure (Scope.setConstant local s')
            Nothing -> pure s
          KindEnum -> case Map.lookup (imName imp) (inEnums face) of
            Just def -> Scope.addEnum (renameEnum renames local def) s
            Nothing -> pure s
          KindEffect -> case Map.lookup (imName imp) (inEffects face) of
            Just def -> Scope.addEffect (renameEffect renames local def) s
            Nothing -> case Map.lookup (imName imp) (inForeignEffects face) of
              Just def -> Scope.addForeignEffect local (renameForeignEffect renames local def) s
              Nothing -> pure s
          KindType -> case Map.lookup (imName imp) (inOpaques face) of
            Just def -> Scope.addOpaque local def s
            Nothing -> case Map.lookup (imName imp) (inForeigns face) of
              Just def -> Scope.addForeign local def s
              Nothing -> pure s
          -- A type or row alias lives in the elaborator, not in the checker.
          _ -> pure s

    -- An import may rename a declaration.  The declaration's own parameters and
    -- operations are unchanged; only the name a use writes is the local one,
    -- and the enumerations its types mention take their local spelling too.
    renameEnum renames local (EnumDef _ params cases d) =
      EnumDef local params
        [ EnumCase (Types.enumCaseSpan c) (enumCaseName c)
            [ (m, n, renameTypeName renames t) | (m, n, t) <- enumCaseFields c ]
            (Types.enumCaseDoc c)
        | c <- cases
        ] d
    renameEffect renames local (EffDef _ params ops d docs spans) =
      EffDef local params
        [ (n, Funct (renameTypeName renames i) (renameTypeName renames o)
                    (renameEffRow renames fxs))
        | (n, Funct i o fxs) <- ops
        ] d docs spans

    renameForeignEffect renames local def =
      def { Types.foreignEffectName = local
          , Types.foreignEffectOps =
              [ (n, sym, Funct (renameTypeName renames i) (renameTypeName renames o)
                        (renameEffRow renames fxs))
              | (n, sym, Funct i o fxs) <- Types.foreignEffectOps def
              ]
          }

    renameScheme renames (Scheme ts es rs els rls t) =
      Scheme ts es rs els rls (renameTypeName renames t)

-- | Rewrite the enumerated types a set of aliases renames.
--
--   A rename applies in one file only, and it is a name substitution: the
--   declaration's cases, fields and parameters keep their shapes.
renameTypeName :: [(Text, Text)] -> Typ -> Typ
renameTypeName renames = go
  where
    rename n = fromMaybe n (lookup n renames)

    go = \case
      TArray t r -> TArray (go t) (renameEffRow renames r)
      TPair l r fx -> TPair (go l) (go r) (renameEffRow renames fx)
      TFunct (Funct i o fxs) -> TFunct (Funct (go i) (go o) (renameEffRow renames fxs))
      TRecord props r -> TRecord [p {tTyp = go (tTyp p)} | p <- props] (renameEffRow renames r)
      TEnum n args -> TEnum (rename n) (map goArg args)
      TOpaque m n args -> TOpaque m n (map goArg args)
      TForall ts es rs els rls t -> TForall ts es rs els rls (go t)
      t -> t

    goArg = \case
      TAArray t -> TAArray (goArg t)
      TAPair l r -> TAPair (goArg l) (goArg r)
      TAFunct i o -> TAFunct (goArg i) (goArg o)
      TARecord props -> TARecord [TARecordProp m n (goArg t) | TARecordProp m n t <- props]
      TAEnum n args -> TAEnum (rename n) (map goArg args)
      TAOpaque m n args -> TAOpaque m n (map goArg args)
      t -> t

-- | Rewrite the effect names a set of aliases renames, in a row and in the
--   types its parameters carry.
renameEffRow :: [(Text, Text)] -> EffRow -> EffRow
renameEffRow renames = go
  where
    renameEff = \case
      EffCons (ECons n args) -> EffCons (ECons (rename n) (map goArg args))
      v -> v
    rename n = fromMaybe n (lookup n renames)

    go = \case
      RClosed cons -> RClosed (map renameEff cons)
      ROpen cons tailVar -> ROpen (map renameEff cons) tailVar
      r -> r

    goArg = \case
      TAArray t -> TAArray (goArg t)
      TAPair l r -> TAPair (goArg l) (goArg r)
      TAFunct i o -> TAFunct (goArg i) (goArg o)
      TARecord props -> TARecord [TARecordProp m n (goArg t) | TARecordProp m n t <- props]
      TAEnum n args -> TAEnum (rename n) (map goArg args)
      TAOpaque m n args -> TAOpaque m n (map goArg args)
      t -> t

-- | Check one module against the scope it starts from, and report what it
--   offers.
inferModule :: FilePath -> Scope -> Types.Chunk -> TypeCheckM (TypedIR.Chunk, Interface)
inferModule path globalScope (Module header chunk) = do
  -- The builtins live in the outer scope, so a program declaration shadows
  -- one: `funct apply ...` in a program is the program's `apply`, and the
  -- library's is still reachable from a scope that does not rebind it.  It is
  -- also why a user name only has to be added to the program's scope, not
  -- merged with the builtin table.
  let programScope = enterScope (Scope.setCurrentModule (T.pack path) globalScope)
  -- Первый проход: регистрируем только эффекты и функции (с предварительными схемами)
  (scope1, funSigs) <- foldM (\(sc, sigs) stat -> case stat of
      Types.SEnumDef sp enumDef _ -> withDeclFrame ("enum " <> enumName enumDef) sp $ do
        sc' <- Scope.addEnum enumDef sc
        -- The constructors are ordinary functions of the program's scope: a
        -- value is built as `Some 5`, and nothing marks it as an enum at the
        -- use site.  Each one is polymorphic in the declaration's parameters.
        foldM (\sc'' c -> do
            let name = enumCaseName c
            when (Scope.hasBinding False sc'' name) $
              throwTypeCheckError $ DuplicateDefinition $
                "the constructor `" <> name <> "` of `" <> enumName enumDef
                  <> "` collides with another definition"
            let typ = constructorTyp enumDef c
                scheme = Scheme (enumParams enumDef) [] [] Map.empty Map.empty typ
            Scope.addBinding name scheme (XVar name) Val sc''
          ) sc' (enumCases enumDef)
        >>= \sc'' -> pure (sc'', sigs)

      Types.SEffDef sp effDef _ -> withDeclFrame ("effect " <> effName effDef) sp $ do
        when (Scope.hasEff False sc (effName effDef)) $
          throwTypeCheckError $ DuplicateDefinition $ "the effect `" <> effName effDef <> "` is defined twice"
        sc' <- Scope.addEffect effDef sc
        pure (sc', sigs)

      Types.SOpaqueDef sp def _ -> withDeclFrame ("opaque type " <> Types.opaqueName def) sp $ do
        sc' <- Scope.addOpaque (Types.opaqueName def) def sc
        pure (sc', sigs)

      Types.SForeignTypeDef sp def _ -> withDeclFrame ("foreign type " <> Types.foreignName def) sp $ do
        sc' <- Scope.addForeign (Types.foreignName def) def sc
        pure (sc', sigs)

      Types.SForeignEffectDef sp def _ ->
        withDeclFrame ("foreign effect " <> Types.foreignEffectName def) sp $ do
          sc' <- Scope.addForeignEffect (Types.foreignEffectName def) def sc
          pure (sc', sigs)

      Types.SConstDef sp constDecl _ -> withDeclFrame ("module val " <> constDecl.constName) sp $ do
        when (Scope.hasBinding False sc constDecl.constName) $
          throwTypeCheckError $ DuplicateDefinition $
            "the constant `" <> constDecl.constName <> "` is defined twice"
        let scheme = monoScheme constDecl.constType
        sc' <- Scope.addBinding constDecl.constName scheme (XVar constDecl.constName) Val sc
        pure (Scope.setConstant constDecl.constName sc', sigs)

      Types.SFunctDef sp functDecl _ -> withDeclFrame ("funct " <> functDecl.fName) sp $ do
        let (retFxs, retTyp) = functDecl.fRet
            argTypes = map snd functDecl.fArgs
            -- fullTyp = buildCurried argTypes retFxs retTyp
            -- tvars = map (`Bound` 0) functDecl.fTvars
            -- evars = map (`Bound` 0) functDecl.fEvars
            -- rvars = map (`Bound` 0) functDecl.fRvars
            -- scheme = Scheme tvars evars rvars fullTyp
        let fullTyp = buildCurried argTypes retFxs retTyp
            tvars = declaredTastes functDecl.fTvars (collectTvarsFromType [] fullTyp)
            evars = declaredTastes functDecl.fEvars (collectEvarsFromType [] fullTyp)
            rvars = declaredTastes functDecl.fRvars (collectRvarsFromType [] fullTyp)

            scheme =
              Scheme tvars evars rvars Map.empty Map.empty fullTyp

        when (Scope.hasBinding False sc functDecl.fName) $
          throwTypeCheckError $ DuplicateDefinition $ "the function `" <> functDecl.fName <> "` is defined twice"

        sc' <- Scope.addBinding functDecl.fName scheme (XVar functDecl.fName) Val sc
        pure (sc', sigs <> [(functDecl, retFxs, retTyp)])

      _ -> pure (sc, sigs)
    ) (programScope, []) chunk

  -- Foreign declarations depend on the whole module's table: a foreign type's
  -- release operation may belong to a foreign effect declared later or
  -- imported, and an operation may mention an opaque type declared elsewhere.
  validateForeignDecls scope1 chunk

  -- A function is type-directed when its body builds a value from one of its
  -- own type parameters.  The answer has to be known before any body is
  -- checked, or a recursive call would not know that it must pass the
  -- representation; `scope1` has every declaration by now.
  let tdNames = Set.fromList
        [ d.fName
        | (d, _, _) <- funSigs
        , let own = functTypeParams d
              used = usedRuntimeTypes
                (\n -> case Scope.findBindingWithRow True scope1 n of
                    Just _ -> True
                    Nothing -> False)
                d.fBlock
        , not (Set.null (Set.intersection own used))
        ]
      scope1' = foldl (\sc n -> Scope.setTypeDirected n True sc) scope1 (Set.toList tdNames)

  -- Второй проход: типизируем константы и тела функций и обновляем схемы.
  let constDecls = [ d | Types.SConstDef _ d _ <- chunk ]
  (constScope, typedConsts) <- foldM (\(sc, acc) constDecl -> do
      let frame = EFIr $ IrFrame ("module val " <> constDecl.constName)
            (Types.exprSpan (constDecl.constExpr))
      (finalTyp, typedExpr, sc') <- withErrorStack frame $ do
        validateConstantType sc constDecl.constType
        InferResult bodyExpr bodyFxs scBody <-
          inferExpr (enterScope sc) constDecl.constExpr
        bodyTyp <- typeOfTypedExprIn scBody bodyExpr
        scTyped <- subsumesType scBody bodyTyp constDecl.constType
        scFlushed <- flushReadObligations scTyped
        scRows <- subsumesEffRow scFlushed bodyFxs (RClosed [])
        finalTyp <- applyTypeSubst scRows constDecl.constType
        validateConstantType scRows finalTyp
        expr' <- coerceExprTo scRows finalTyp bodyExpr
        pure (finalTyp, expr', scRows)
      let scheme' = monoScheme finalTyp
          binding = ValueBinding scheme' (XVar constDecl.constName) Val Eff.empty False True
      pure (sc { values = Map.insert constDecl.constName binding (values sc) }
           , acc <> [TypedIR.SConstDef (TypedIR.ConstDecl constDecl.constName finalTyp typedExpr)] )
    ) (scope1', []) constDecls

  (finalScope, typedFuns) <- foldM (\(sc, acc) (functDecl, retFxs, retTyp) -> do
      let funScope = enterScope sc
      scopeWithArgs <- foldM (\sc' (argName, argTyp) ->
          Scope.addBinding argName (monoScheme argTyp) (XVar argName) Val sc'
        ) funScope functDecl.fArgs

      -- Errors about the signature as a whole (the body does not have the
      -- declared type, or performs effects the row does not allow) belong to
      -- the function, so they get a frame of their own.
      let bodySpan = blockSpan functDecl.fBlock
          funFrame = EFIr $ IrFrame ("funct " <> functDecl.fName) bodySpan

      (typedBlock, scopeUnified') <-
        withErrorStack funFrame $ do
          InferResult typedBlock blockFxs finalScope <- inferBlock scopeWithArgs functDecl.fBlock
          blockTyp <- typeOfTypedBlockIn finalScope typedBlock

          -- Унифицируем тип результата.  The annotation of an aggregate is an
          -- upper bound, so a value with a smaller pending row fits.
          scopeUnified <- subsumesType finalScope blockTyp retTyp

          -- Conditional `Read` demands can be decided now that the body's
          -- type is the signature's: a variable that became a state type is
          -- solved, while the declared row has not closed the body's row yet.
          scopeFlushed <- flushReadObligations scopeUnified

          -- Унифицируем эффекты
          let actualFxs = blockFxs
              expectedFxs = fromMaybe (RClosed []) retFxs
          scopeUnified' <- subsumesEffRow scopeFlushed actualFxs expectedFxs

          pure (typedBlock, scopeUnified')

      -- Строим окончательный тип функции.
      -- Сначала применяем все подстановки к аргументам и результату.
      finalArgTypes <-
        mapM (applyTypeSubst scopeUnified' . snd) functDecl.fArgs

      finalRetTyp <-
        applyTypeSubst scopeUnified' retTyp

      -- The function body result is a type boundary: inside a module that
      -- defines an opaque type the body may have a transparent representation
      -- where the signature names the opaque type or the other way round.
      let (blockStats, blockResult) = typedBlock
      blockResult' <- coerceExprTo scopeUnified' finalRetTyp blockResult
      let typedBlock' = (blockStats, blockResult')

      finalRetFxs <-
        traverse (applyEffRowSubst scopeUnified') retFxs

      let fullTypFinal =
            buildCurried finalArgTypes finalRetFxs finalRetTyp

      fullTypFinal' <-
        applyTypeSubst scopeUnified' fullTypFinal

      -- Collect the free variables, keeping the order the declaration wrote.
      let tvars = declaredTastes functDecl.fTvars (collectTvarsFromType [] fullTypFinal')
          evars = declaredTastes functDecl.fEvars (collectEvarsFromType [] fullTypFinal')
          rvars = declaredTastes functDecl.fRvars (collectRvarsFromType [] fullTypFinal')

          finalRowLacks = Map.filterWithKey (\k _ -> k `elem` rvars) (rowLacks scopeUnified')
          finalEffLacks = Map.filterWithKey (\k _ -> k `elem` evars) (effLacks scopeUnified')

          finalScheme =
            Scheme tvars evars rvars
              finalRowLacks
              finalEffLacks
              fullTypFinal'

          -- A function name is not a delayed computation: its latent row is
          -- paid at application, not by looking the name up.  Its pending row
          -- is therefore empty.
          updatedValues = Map.insert functDecl.fName
            (ValueBinding finalScheme (XVar functDecl.fName) Val Eff.empty
              (Set.member functDecl.fName tdNames) False)
            (values sc)

          finalArgs = zip (map fst functDecl.fArgs) finalArgTypes

          typedFunctDecl =
            TypedIR.FunctDecl
              functDecl.fName
              functDecl.fTvars
              functDecl.fEvars
              finalArgs
              (finalRetFxs, finalRetTyp)
              typedBlock'
              (if Set.member functDecl.fName tdNames
                then map tasteName tvars
                else [])

      pure (sc {values = updatedValues}, acc <> [TypedIR.SFunctDef typedFunctDecl])
    ) (constScope, []) funSigs

  -- Собираем остальные топ-левел статы
  otherStats <- forM chunk $ \case
    Types.STypeDef _ name params typ _ -> pure $ Just $ TypedIR.STypeDef name params typ
    Types.SEffDef _ effDef _ -> pure $ Just $ TypedIR.SEffDef effDef
    Types.SForeignEffectDef _ d _ -> pure $ Just $ TypedIR.SForeignEffectDef d
    Types.SForeignTypeDef _ d _ -> pure $ Just $ TypedIR.SForeignTypeDef d
    Types.SOpaqueDef _ d _ -> pure $ Just $ TypedIR.SOpaqueDef d
    Types.SRowDef _ rowDef _ -> pure $ Just $ TypedIR.SRowDef rowDef
    Types.SEnumDef _ enumDef _ -> pure $ Just $ TypedIR.SEnumDef enumDef
    Types.SFunctDef _ _ _ -> pure Nothing
    Types.SConstDef _ _ _ -> pure Nothing

  -- What the module offers: the schemes the bodies were given, the enums and
  -- the effects.  A signature is mandatory, so this is the same interface
  -- 'declaredInterface' reads off the declarations, now with the rows the
  -- checker solved.
  let funNames = [ n | TypedIR.SFunctDef (TypedIR.FunctDecl n _ _ _ _ _ _) <- typedFuns ]
      constNames = [ TypedIR.tcName c | TypedIR.SConstDef c <- typedConsts ]
      valueNames = funNames <> constNames
      enumDefs = [ d | Types.SEnumDef _ d _ <- chunk ]
      face = Interface
        { inName = mhName header
        , inValues = Map.fromList $
            [ (name, scheme)
            | name <- valueNames
            , Just (ValueBinding scheme _ _ _ _ _) <- [Map.lookup name (values finalScope)]
            ]
            <> concatMap constructors enumDefs
        , inEnums = Map.fromList [ (enumName d, d) | d <- enumDefs ]
        , inEffects = Map.fromList
            [ (effName d, d) | Types.SEffDef _ d _ <- chunk ]
        , inTypeDirected = Set.intersection tdNames (Set.fromList funNames)
        , inOpaques = Map.fromList [ (Types.opaqueName d, d) | Types.SOpaqueDef _ d _ <- chunk ]
        , inForeigns = Map.fromList [ (Types.foreignName d, d) | Types.SForeignTypeDef _ d _ <- chunk ]
        , inForeignEffects = Map.fromList
            [ (Types.foreignEffectName d, d) | Types.SForeignEffectDef _ d _ <- chunk ]
        }

  pure (Module header $ catMaybes (otherStats <> map Just typedConsts <> map Just typedFuns), face)

wrapTypedExprWithCell :: TypedExpr -> EffRow -> EffRow
wrapTypedExprWithCell e r =
  if createsCell e then Eff.appendEff r $ EffCons $ ECons "Cell" [] else r

wrapInferResultWithCell :: InferResult TypedExpr -> InferM TypedExpr
wrapInferResultWithCell (InferResult res fxs scope) =
  pure $ InferResult res (wrapTypedExprWithCell res fxs) scope

-- | Type-check one expression.  The resulting typed node carries the span of
--   the AST node it came from, and the frame pushed for the duration of the
--   check is the one a diagnostic will point at.
inferExpr :: Scope -> Expr -> InferM TypedExpr
inferExpr scope expr = do
  InferResult res fxs sc <- inferNode scope expr
  pure $ InferResult (atTypedSpan (exprSpan expr) res) fxs sc

-- | The effects the native modules declare.  They are not in 'Scope.effects':
--   a native effect is known by its operations, so a handler that misspells
--   one would otherwise be told nothing.
nativeEffectNames :: [Text]
nativeEffectNames = nub
  [ effect
  | Builtins.Builtin _ _ (Builtins.Op effect) <- Builtins.builtins
  ]

-- | The notes for a value name that is not in scope.  A qualified spelling
--   comes first: the name is imported, only under the spelling an aliased
--   import gives it, so a did-you-mean for some other name would mislead.
valueNotes :: Scope -> [Text] -> Text -> [Text]
valueNotes scope extra name =
  case qualifiedNote (Scope.qualifiedNames scope) name of
    Just note -> [note]
    Nothing -> case qualifiedOnlyNote (Scope.qualifiedOnlyNames scope) name of
      Just note -> [note]
      Nothing -> case privateNote (Scope.privateNames scope) name of
        Just note -> [note]
        Nothing -> maybe [] pure (suggestionNote (names <> extra) name)
  where
    names = Scope.bindingNames scope

inferNode :: Scope -> Expr -> InferM TypedExpr
inferNode scope expr = withErrorStack (EFIr $ IrFrame (pretty expr) (exprSpan expr)) $ case expr of
  Int i -> pure $ InferResult (TEInt i) Eff.empty scope
  Float f -> pure $ InferResult (TEFloat f) Eff.empty scope
  Boolean b -> pure  $ InferResult (TEBoolean b) Eff.empty scope
  String s -> pure  $ InferResult (TEString s) Eff.empty scope
  Nil -> pure  $ InferResult TENil Eff.empty scope
  XVar v
    -- A type-directed builtin has no run-time meaning without its type
    -- argument: `parse` alone would have to guess the type of the value it
    -- builds.  The `with` path below constructs the node directly, so this
    -- branch only sees a bare use.
    | Just binding <- Scope.findBindingWithRow True scope v
    , isTypeDirectedBinding binding ->
        throwTypeCheckError $ ApplicationError $ T.concat [
            "`", v, "` needs a type argument: write `", v, " with [T] ...`"
          ]
  XVar v -> do
    (bindingT, pending, scope', mut) <- case Scope.findBindingWithRow True scope v of
      Nothing -> case Scope.findOperations True scope v of
        -- An operation of a declared effect.  Using it is performing its
        -- effect, so the use charges that effect (just as reading a `var`
        -- charges `Read`); the operation's declared type says nothing about
        -- it, because `effect Doubt ask : Int -> Int` reads as "a call takes
        -- an Int and gives an Int", not as "and does nothing else".  That is
        -- what lets a function declare the effect in its row and what `under`
        -- removes from the body it handles.
        [] -> throwTypeCheckErrorWithNotes (UndefinedVariable v)
          (valueNotes scope (Scope.operationNames scope) v)
        [(eff, params, opTyp)] -> do
          -- A use of an operation performs its effect, and a parameterised
          -- effect is performed with arguments: `ask` of `effect Ask[T]`
          -- performs `Ask[`m]`, and the row its caller declares (`Ask[Int]`)
          -- binds that variable.  The arguments are the same fresh variables
          -- the operation's own type mentions, so the value the operation
          -- produces and the occurrence it charges stay in step.
          args <- mapM (const freshMetaTypeArgM) params
          let opTyp' = case instantiateOps params [(v, opTyp)] args of
                ((_, t') : _) -> t'
                [] -> opTyp
          (t, sc) <- instantiateTypeScheme scope $ monoScheme (TFunct opTyp')
          pure (t, Eff.closedOfFlatWith eff args, sc, Val)
        candidates -> throwTypeCheckError $ InferenceError $ T.concat [
            "the operation `", v, "` is declared by more than one effect ("
          , T.intercalate ", " [ "`" <> n <> "`" | (n, _, _) <- candidates ]
          , "), so a use of it is ambiguous: name its effect in a row, or handle it"
          ]
      Just (ValueBinding scheme _ mut' row _ _) -> do
        -- The pending row belongs to the delayed computation, so it must be
        -- instantiated together with the scheme: a @val@ binding can be
        -- polymorphic in the row of the thunk it stores.
        (t, row', sc) <- instantiateTypeSchemeWithRow scope scheme row
        pure (t, row', sc, mut')
    let finalFxs =
          if mut == Var
            then Eff.unionEffRows pending (Eff.closedOfFlat "Read")
            else pending
    pure  $ InferResult (TEXVar v bindingT) finalFxs scope'
  -- T-Array (the paper gives no separate rule; the annotation is an upper
  -- bound of the component rows, like T-Pair and T-Rec).  The row is a fresh
  -- variable so that the annotation is as permissive as possible: it is only
  -- required to bound the rows of the components and their mentions.
  Array [] -> pure $ InferResult (TEArray TNothing (RClosed []) []) Eff.empty scope
  Array (x:xs) -> do
    -- Типизируем первый элемент
    InferResult hEntry fxs scope1 <- inferExpr scope x
    hType <- typeOfTypedExprUnsafe hEntry

    -- Типизируем остальные элементы и одновременно сводим их типы к общему.
    -- `Nothing` — нижний тип, поэтому сведение, а не унификация: `[[1], []]`
    -- и `[[], [1]]` должны иметь один и тот же тип `[[Int]]`, в каком бы
    -- порядке компоненты ни стояли.
    -- The entries are collected in reverse and flipped once at the end: a
    -- `accEntries <> [entry]` inside the fold copies the prefix for every
    -- element, which made a large literal quadratic in the checker.
    (reversedEntries, finalFxs, elemType, finalScope) <- foldM
      (\(accEntries, accFxs, accT, sc) ae -> do
        InferResult tEntry tFxs sc' <- inferExpr sc ae
        tEntryTyp <- typeOfTypedExprUnsafe tEntry
        (joined, sc'') <- joinTypes sc' accT tEntryTyp
        pure (tEntry : accEntries, Eff.unionEffRows accFxs tFxs, joined, sc''))
      ([hEntry], fxs, hType, scope1)
      xs
    let typedEntries = reverse reversedEntries
    -- Men(Γ,tᵢ): a snapshot of a component reaches whatever its code mentions.
    men <- mentionRow finalScope (Set.unions (map fvTyped typedEntries))
    pending <- freshMetaRowM
    scopeRows <- subsumesEffRow finalScope finalFxs pending
    finalScope' <- subsumesEffRow scopeRows men pending
    typedEntries' <- mapM (coerceExprTo finalScope' elemType) typedEntries
    wrapInferResultWithCell $
      InferResult (TEArray elemType pending typedEntries') finalFxs finalScope'
  Range start step bound' -> do
    InferResult startT startFxs sc1 <- inferExpr scope start
    InferResult stepT stepFxs sc2 <- inferExpr sc1 step
    InferResult boundT boundFxs sc3 <- inferExpr sc2 bound'
    startTyp <- typeOfTypedExprIn sc3 startT
    stepTyp <- typeOfTypedExprIn sc3 stepT
    boundTyp <- typeOfTypedExprIn sc3 boundT
    (t12, sc4) <- joinTypes sc3 startTyp stepTyp
    (t123, sc5) <- joinTypes sc4 t12 boundTyp
    resolved <- applyTypeSubst sc5 t123
    elemT <- case resolved of
      TInt -> pure TInt
      TFloat -> pure TFloat
      _ -> throwTypeCheckError $ TypeError
        "the operands of a range literal must all have the same type, Int or Float"
    startT' <- coerceExprTo sc5 elemT startT
    stepT' <- coerceExprTo sc5 elemT stepT
    boundT' <- coerceExprTo sc5 elemT boundT
    let finalFxs = Eff.unionEffRows startFxs
          (Eff.unionEffRows stepFxs (Eff.unionEffRows boundFxs Eff.fxError))
    wrapInferResultWithCell $ InferResult
      (TERange elemT startT' stepT' boundT') finalFxs sc5
  ArraySpread entries -> do
    (reversedEntries, evalFxs, ordinaryFxs, elemAcc, sc0) <- foldM inferEntry
      ([], Eff.empty, Eff.empty, Nothing, scope) entries
    let entryTypes = reverse reversedEntries
        elemType = fromMaybe TNothing elemAcc
    typedEntries <- mapM (coerceEntry sc0 elemType) entryTypes
    let typedEntries' = map fst typedEntries
        spreadRowsAll = [ r | (_, Just r) <- typedEntries ]
    men <- mentionRow sc0 (Set.unions (map (fvTyped . entryPlan) typedEntries'))
    pending <- freshMetaRowM
    sc1 <- subsumesEffRow sc0 ordinaryFxs pending
    sc2 <- subsumesEffRow sc1 men pending
    sc3 <- foldM (\sc r -> do
      r' <- applyEffRowSubst sc r
      subsumesEffRow sc r' pending) sc2 spreadRowsAll
    wrapInferResultWithCell $ InferResult
      (TEArraySpread elemType pending typedEntries') evalFxs sc3
    where
      entryPlan (TAEElem e) = e
      entryPlan (TAESpread e) = e
      inferEntry (acc, evalFxs, ordinaryFxs, elemAcc, sc) entry = case entry of
        AEEExp e -> do
          InferResult eT eFxs sc' <- inferExpr sc e
          eTyp <- typeOfTypedExprIn sc' eT
          (joined, sc'') <- joinAcc sc' elemAcc eTyp
          pure ((TAEElem eT, Nothing) : acc, Eff.unionEffRows evalFxs eFxs,
                Eff.unionEffRows ordinaryFxs eFxs, Just joined, sc'')
        AEESpread e -> do
          InferResult eT eFxs sc' <- inferExpr sc e
          eTyp <- typeOfTypedExprIn sc' eT
          entryElem <- freshMetaTypeM
          entryRow <- freshMetaRowM
          sc'' <- unifyTypes sc' eTyp (TArray entryElem entryRow)
          entryElem' <- applyTypeSubst sc'' entryElem
          (joined, scA) <- joinAcc sc'' elemAcc entryElem'
          pure ((TAESpread eT, Just entryRow) : acc, Eff.unionEffRows evalFxs eFxs,
                ordinaryFxs, Just joined, scA)
      joinAcc sc Nothing t = pure (t, sc)
      joinAcc sc (Just accT) t = joinTypes sc accT t
      coerceEntry sc elemType (entry, mrow) = case entry of
        TAEElem e -> do
          e' <- coerceExprTo sc elemType e
          pure (TAEElem e', Nothing)
        TAESpread e -> do
          row' <- maybe (pure (RClosed [])) (applyEffRowSubst sc) mrow
          e' <- coerceExprTo sc (TArray elemType row') e
          pure (TAESpread e', Just row')
  Comprehension gens element -> do
    let inferGens sc acc [] = pure ([], sc, acc)
        inferGens sc acc (ComprehensionGenerator pat source guard : rest) = do
          InferResult sourceT sourceFxs sc1 <- inferExpr sc source
          sourceTyp0 <- typeOfTypedExprIn sc1 sourceT
          elemA <- freshMetaTypeM
          srcPending <- freshMetaRowM
          sc2 <- unifyTypes sc1 sourceTyp0 (TArray elemA srcPending)
          elemA' <- applyTypeSubst sc2 elemA
          srcPending' <- applyEffRowSubst sc2 srcPending
          sourceT' <- coerceExprTo sc2 (TArray elemA' srcPending') sourceT
          let inner = enterScope sc2
          (patTyp, patScope) <- inferLetPattern srcPending' inner pat
          sc3 <- unifyTypes patScope patTyp elemA'
          (guardT, guardFxs, guardScope) <- case guard of
            Nothing -> pure (Nothing, Eff.empty, sc3)
            Just g -> do
              InferResult gT gFxs gsc <- inferExpr sc3 g
              gTyp <- typeOfTypedExprIn gsc gT
              gsc' <- unifyTypes gsc TBoolean gTyp
              gT' <- coerceExprTo gsc' TBoolean gT
              pure (Just gT', gFxs, gsc')
          let acc' = Eff.unionEffRows acc
                (Eff.unionEffRows sourceFxs
                  (Eff.unionEffRows srcPending' guardFxs))
          (restGens, finalSc, finalFxs) <- inferGens guardScope acc' rest
          pure (TComprehensionGenerator pat sourceT' guardT : restGens, finalSc, finalFxs)
    (typedGens, finalSc, gensFxs) <- inferGens scope Eff.empty gens
    InferResult elT elFxs elScope <- inferExpr finalSc element
    elTyp <- typeOfTypedExprIn elScope elT
    let resultType = TArray elTyp (RClosed [])
        finalFxs = Eff.unionEffRows gensFxs elFxs
        finalScope = Scope.keepSubst elScope scope
    wrapInferResultWithCell $ InferResult
      (TEComprehension typedGens elT resultType) finalFxs finalScope
  Pair l r -> do
    InferResult l' lRow scope' <- inferExpr scope l
    lTyp <- typeOfTypedExprIn scope' l'
    l'' <- coerceExprTo scope' lTyp l'
    InferResult r' rRow scope'' <- inferExpr scope' r
    rTyp <- typeOfTypedExprIn scope'' r'
    r'' <- coerceExprTo scope'' rTyp r'
    men <- mentionRow scope'' (Set.union (fvTyped l'') (fvTyped r''))
    pending <- applyEffRowSubst scope'' =<< freshMetaRowM
    scopeRows <- subsumesEffRow scope'' (Eff.unionEffRows lRow rRow) pending
    scope''' <- subsumesEffRow scopeRows men pending
    let pair = TEPair pending l'' r''
    pure $
      InferResult
        pair
        (wrapTypedExprWithCell pair $ Eff.unionEffRows lRow rRow)
        scope'''
  XLambda lam -> do
    InferResult lam' fxs scope' <- inferLambda scope lam
    wrapInferResultWithCell $ InferResult (TEXLambda lam') fxs scope'
  Apply callee arg -> inferApply scope callee arg
  NLambda n@(NativeLambdaSign{}) -> wrapInferResultWithCell $
    InferResult
      (TENLambda n)
      Eff.empty
      scope
  With withExpr ts es rs -> do
    -- `with` on a *name* works from the name's scheme, not from the type the
    -- name happens to have: `XVar` instantiates a scheme at once, so the
    -- abstraction over the type variables is already gone by the time the
    -- ordinary inference would see it.  Non-names keep the old `TForall`
    -- path.
    let binding = case withExpr of
          XVar v -> Scope.findBindingWithRow True scope v
          _ -> Nothing
        operations = case withExpr of
          XVar v -> Scope.findOperations True scope v
          _ -> []
    case (withExpr, binding, operations) of
      (XVar v, Just b, _)
        | isTypeDirectedBinding b ->
            inferWithTypeDirected scope v b ts es rs
      (XVar v, Just b, _)
        | not (null ts && null es && null rs) ->
            inferWithBinding scope v b ts es rs
      (XVar v, Nothing, [(eff, params, opTyp)])
        | not (null ts) ->
            inferWithOperation scope v eff params opTyp ts es rs
      _ -> inferWithForall scope withExpr ts es rs
  Handle handler -> inferHandler scope handler
  Record a ps -> inferRecord scope a ps
  Paren b -> do
    InferResult b' fxs scope' <- inferBlock scope b
    wrapInferResultWithCell $ InferResult (TypedIR.TEParen b') fxs scope'
  Resume resumeExpr ->
    case Scope.findBinding True scope "resume" of
      Nothing -> throwTypeCheckError $ EffectError "Resume used outside of a handler clause!"
      Just (resumeTypScheme, _, _) -> do
        (resumeTyp, scope') <- instantiateTypeScheme scope resumeTypScheme
        case resumeTyp of
          TFunct (Funct expectedI expectedO expectedFxs) -> do
            InferResult argExpr argFxs argScope <- inferExpr scope' resumeExpr
            argT <- typeOfTypedExprUnsafe argExpr
            scope'' <- unifyTypes argScope argT expectedI
            expectedI' <- applyTypeSubst scope'' expectedI
            argExpr' <- coerceExprTo scope'' expectedI' argExpr
            wrapInferResultWithCell $
              InferResult
                (TEResume argExpr' expectedO)
                (Eff.unionEffRows argFxs expectedFxs)
                scope''
          _ -> throwTypeCheckError $ EffectError "Invalid resume binding: not a function"
  Let lp wht whr -> do
    -- `let` opens a scope of its own: its names are not visible after `in`,
    -- and an inner `let` may shadow an outer one.  The right-hand side is
    -- checked in the enclosing scope, so `let x = x in ...` still reads the
    -- outer `x`.  Only `let rec` makes the name visible in its own right-hand
    -- side, and only when the name actually occurs free there.
    case lp of
      LPParam (LambdaParam name (Just _))
        | freeOccurs name wht ->
            migrationError "let" name
      _ -> pure ()

    let recursive = case lp of
          LPRec (LambdaParam name _) -> freeOccurs name wht
          _ -> False
        selfNames = if recursive then letPatternNames lp else Set.empty
    recMeta <- if recursive then Just <$> freshMetaTypeM else pure Nothing
    let rhsScope = case (recMeta, lp) of
          (Just t, LPRec (LambdaParam name _)) ->
            Scope.bindLocalWithRow name (monoScheme t) (XVar name) Val Eff.empty scope
          _ -> scope
    -- 1. Типизируем RHS в исходном Scope.
    InferResult whtT whtFxs scope1raw <- inferExpr rhsScope wht
    -- The placeholder is not part of the scope the `let` returns: only the
    -- substitutions the right-hand side produced have to survive.
    let scope1 = case recMeta of
          Just _ -> Scope.keepSubst scope1raw scope
          Nothing -> scope1raw
    -- 2. Получаем тип вычисленного выражения.
    whT' <- typeOfTypedExprIn scope1 whtT
    -- 3. Создаём bindings из паттерна.  Every name of the pattern is an alias
    -- of the value the right-hand side computes — the interpreter hands out
    -- its address — so forcing such a name costs the row of the right-hand
    -- side, exactly like forcing a `val` binding.  Without this a closure over
    -- a `let` name claimed `{}` while forcing it read a `var` through the
    -- alias.
    men <- mentionRow scope1 (Set.difference (fvTyped whtT) selfNames)
    (lpRow, scopeLet) <- combineRows scope1 whtFxs men
    (lpT, scope2) <- inferLetPattern lpRow (Scope.enterScope scopeLet) lp
    -- 4. Проверяем соответствие типа паттерна типу RHS.
    scope3 <- unifyTypes scope2 lpT whT'
    -- A recursive use was checked at the placeholder metavariable, so connect
    -- it with the type the annotation gives the name; otherwise a recursive
    -- call could claim a smaller effect row than the binding declares.
    scope3' <- case recMeta of
      Just placeholder -> unifyTypes scope3 placeholder lpT
      Nothing -> pure scope3
    -- A `let` name that stores a type-directed value carries the same call
    -- rule as the value: `f with [Int]` must feed the representation.
    let tdNames =
          if valueIsTypeDirected scope1 wht
            then letPatternNames lp
            else Set.empty
        scope3'' = foldl (\sc n -> Scope.setTypeDirected n True sc)
          scope3'
          (Set.toList tdNames)
    whtT' <- coerceExprTo scope3'' lpT whtT
    -- 5. Типизируем тело с уже доступными bindings.
    InferResult whrT whrFxs scope4 <- inferExpr scope3'' whr
    wrapInferResultWithCell $
      InferResult
        (TypedIR.TELet lp whtT' whrT)
        (Eff.unionEffRows whtFxs whrFxs)
        (Scope.keepSubst scope4 scope1)
  Using name acquire body -> do
    InferResult acquireT acquireFxs scope1 <- inferExpr scope acquire
    acqTyp <- typeOfTypedExprIn scope1 acquireT
    (lib, tname) <- case acqTyp of
      TForeign l n -> pure (l, n)
      _ -> throwTypeCheckError $ TypeError $ T.concat [
          "the `using` binding `", name,
          "` must acquire a foreign handle, but its value has type ", pretty acqTyp
        ]
    release <- findUsingRelease scope1 lib tname
    let handleTyp = TForeign lib tname
    bodyScope <- Scope.addBindingWithRow name (monoScheme handleTyp) (XVar name)
      Val Eff.empty (enterScope scope1)
    InferResult bodyT bodyFxs scopeBody <- inferExpr bodyScope body
    let closeRow = Eff.closedOfFlat (usingReleaseEffect release)
    (row1, scopeJoin1) <- combineRows scopeBody acquireFxs bodyFxs
    (allFxs, scopeJoin2) <- combineRows scopeJoin1 row1 closeRow
    wrapInferResultWithCell $
      InferResult
        (TypedIR.TEUsing name acquireT bodyT release)
        allFxs
        (Scope.keepSubst scopeJoin2 scope1)
  PropAccess e n -> do
    InferResult t fxs scope' <- inferExpr scope e
    -- T-Prop: the pending row of the record is what forcing a field may do, so
    -- reading a field charges it; a `var` field additionally performs `Read`.
    let readIf m = if m == Var then Eff.closedOfFlat "Read" else Eff.empty
        withPending pending row = Eff.unionEffRows row pending
    case t of
      TERecord _ props pending ->
        case find (\(TERecordProp _ n' _ _) -> n == n') props of
          Just (TERecordProp mutP _ _ e') -> do
            pending' <- applyEffRowSubst scope' pending
            wrapInferResultWithCell $ InferResult e'
              (withPending pending' (Eff.unionEffRows fxs (readIf mutP))) scope'
          Nothing -> throwTypeCheckErrorWithNotes
            (RecordError $ "this record has no field `" <> n <> "`")
            (maybe [] pure (suggestionNote (map (\(TERecordProp _ n' _ _) -> n') props) n))
      _ -> do
        recT0 <- typeOfTypedExprUnsafe t
        recT <- resolveOpaqueType scope' recT0
        case recT of
          TRecord rprops pending -> do
            pending' <- applyEffRowSubst scope' pending
            case find ((n ==) . tName) rprops of
              Just rp ->
                wrapInferResultWithCell $
                  InferResult (TEPropAccess t n (tTyp rp)) (withPending pending' (Eff.unionEffRows fxs (readIf (tMut rp)))) scope'
              Nothing -> throwTypeCheckErrorWithNotes
                (RecordError $ "this record has no field `" <> n <> "`")
                (maybe [] pure (suggestionNote (map tName rprops) n))
          _ ->
            throwTypeCheckError $ RecordError $ T.pack
            $ printf "cannot read the field `%s` of a value of type `%s`; only records have fields" n $ pretty recT0
  IfElse p t f -> do
    InferResult typP pFxs pScope <- inferExpr scope p
    typP' <- typeOfTypedExprIn pScope typP
    scope' <- unifyTypes pScope TBoolean typP'
    InferResult typT tFxs tScope <- inferExpr scope' t
    InferResult typF fFxs fScope <- inferExpr tScope f
    typT' <- typeOfTypedExprIn fScope typT
    typF' <- typeOfTypedExprIn fScope typF
    -- The two branches must have a common type, and `Nothing` (the type of an
    -- empty array) is bottom: `if c then [] else xs` is as well typed as
    -- `if c then xs else []`.
    (joined, iScope) <- joinTypes fScope typT' typF'
    typT'' <- coerceExprTo iScope joined typT
    typF'' <- coerceExprTo iScope joined typF
    wrapInferResultWithCell $ InferResult
      (TEIfElse typP typT'' typF'')
      (Eff.unionEffRows pFxs $ Eff.unionEffRows tFxs fFxs)
      iScope
  Annot e t -> do
    InferResult eT eFxs scope1 <- inferExpr scope e
    actual <- typeOfTypedExprIn scope1 eT
    -- An annotation on an aggregate is an upper bound, as it is for the return
    -- type of a function and for the type of a binding: a value whose pending
    -- row is smaller fits, and `[] : [Int]` refines the empty array.  The
    -- declared type is what the expression has afterwards, so a later use sees
    -- the refinement rather than the type inference would have guessed.
    scope2 <- subsumesType scope1 actual t
    declared <- applyTypeSubst scope2 t
    eT' <- coerceExprTo scope2 declared eT
    pure $ InferResult (TEAnnot eT' declared) eFxs scope2
  Match subject clauses -> do
    InferResult subjectT subjectFxs scope1 <- inferExpr scope subject
    subjectTyp <- typeOfTypedExprIn scope1 subjectT
    -- Every clause opens a scope of its own: the names its patterns bind are
    -- visible to its guard and its block, and a later clause starts from the
    -- subject again.  Substitutions are carried between clauses, because the
    -- first clause may be what pins the subject's type down (`Some x` says a
    -- type variable is an enum).
    (clauses', clauseFxs, resultTyp, scope') <-
      inferClauses scope1 subjectTyp [] Eff.empty Nothing clauses
    -- A value with no clause to take it is a mistake the checker can prove, so
    -- it is reported here rather than as a stuck interpreter later.
    subjectResolved <- resolveOpaqueType scope' subjectTyp
    let rows = [ps | TMatchClause ps g _ <- clauses', isNothing g]
        missing = matchMissing scope' subjectResolved rows
    unless (null missing) $
      throwTypeCheckErrorWithNotes
        (NonExhaustiveMatch $
          "this match does not cover every value of type `" <> pretty subjectResolved <> "`")
        missing
    finalTyp <- applyTypeSubst scope' resultTyp
    pure $ InferResult (TEMatch subjectT finalTyp clauses')
        (Eff.unionEffRows subjectFxs clauseFxs) scope'

-- | Check the clauses of a @match@ one after another.
--
--   The result type starts as `Nothing`: an empty array is the bottom of every
--   aggregate, so `match ... to | 0 => [] | _ => [1]` gets `[Int]` whichever
--   clause comes first.  The row is the union of the rows of the clauses,
--   because any of them may be the one that runs.
inferClauses
  :: Scope
  -> Typ
  -> [TMatchClause]
  -> EffRow
  -> Maybe Typ
  -> [MatchClause]
  -> TypeCheckM ([TMatchClause], EffRow, Typ, Scope)
inferClauses scope _ acc rowAcc typAcc [] = do
  let final = fromMaybe TNothing typAcc
      coerceBody (sts, e) = do
        e' <- coerceExprTo scope final e
        pure (sts, e')
      coerceClause (TMatchClause ps g body) = do
        body' <- coerceBody body
        pure (TMatchClause ps g body')
  clauses' <- mapM coerceClause acc
  pure (clauses', rowAcc, final, scope)
inferClauses scope subject acc rowAcc typAcc (MatchClause ps guard body : rest) = do
  -- A clause opens a scope of its own: the names its patterns bind are visible
  -- to its guard and its block, and they shadow an outer name of the same
  -- name instead of clashing with it.
  let clauseScope = enterScope scope
  (patterns, patternRow, scope1) <- checkClausePatterns clauseScope subject ps
  (guardT, guardFxs, guardScope) <- case guard of
    Nothing -> pure (Nothing, Eff.empty, scope1)
    Just g -> do
      InferResult gT gFxs gScope <- inferExpr scope1 g
      gTyp <- typeOfTypedExprIn gScope gT
      gScope' <- unifyTypes gScope TBoolean gTyp
      pure (Just gT, gFxs, gScope')
  -- The block is checked in the clause's scope, and its bindings do not
  -- escape: `inferBlock` opens a scope of its own and keeps the substitutions.
  InferResult bodyT bodyFxs bodyScope <- inferBlock guardScope body
  bodyTyp <- typeOfTypedBlockIn bodyScope bodyT
  (resultTyp, scope2) <- case typAcc of
    Nothing -> pure (bodyTyp, bodyScope)
    Just accT -> do
      accT' <- applyTypeSubst bodyScope accT
      (joined, sc) <- joinTypes bodyScope accT' bodyTyp
      pure (joined, sc)
  let clauseRow = Eff.unionEffRows patternRow (Eff.unionEffRows guardFxs bodyFxs)
      -- Back to the scope the clause started in, with what it decided.  The
      -- next clause is checked at the same level, not one nesting deeper.
      resumed = Scope.keepSubst scope2 scope
  inferClauses resumed subject
    (acc <> [TMatchClause patterns guardT bodyT])
    (Eff.unionEffRows rowAcc clauseRow)
    (Just resultTyp)
    rest

-- | Check the patterns of one clause and bind the names they introduce.
--
--   Every alternative of a primitive clause must bind the same names at the
--   same types: the clause has one block, so a name that only one alternative
--   bound would be missing in the other.
checkClausePatterns
  :: Scope
  -> Typ
  -> [Pattern]
  -> TypeCheckM ([TPattern], EffRow, Scope)
checkClausePatterns scope subject ps = do
  checked <- mapM (inferPattern scope subject) ps
  let names = [map (\(n, _, _) -> n) bs | (_, bs, _, _) <- checked]
      firstNames = case names of
        (n:_) -> n
        [] -> []
  when (any (/= firstNames) names) $
    throwTypeCheckError $ TypeError
      "the alternatives of one `match` clause must bind the same names"
  -- A name is mutable only when every alternative reaches a `var` field with
  -- it; a clause whose alternatives disagree would make the assignment depend
  -- on which pattern matched.
  let muts = [map (\(_, _, m) -> m) bs | (_, bs, _, _) <- checked]
      firstMuts = case muts of
        (m:_) -> m
        [] -> []
  when (any (/= firstMuts) muts) $
    throwTypeCheckError $ TypeError
      "the alternatives of one `match` clause must bind the same names with the same mutability"
  -- The alternatives are independent readings of the same value, so a name
  -- they share is bound at one type: `| #A x #B x` needs both fields to have
  -- the subject's type.
  scope1 <- case checked of
    [] -> pure scope
    ((_, firstBs, _, _):alternatives) ->
      foldM (\sc (_, bs, _, _) ->
          foldM (\sc' ((_, t, _), (_, t', _)) -> unifyTypes sc' t t')
            sc (zip firstBs bs)
        ) scope alternatives
  let patterns = [p | (p, _, _, _) <- checked]
      bindings = case checked of
        ((_, bs, _, _):_) -> bs
        [] -> []
      boundNames = map (\(n, _, _) -> n) bindings
      rows = foldl Eff.unionEffRows Eff.empty [r | (_, _, r, _) <- checked]
  case [ n | (i, n) <- zip [0 :: Int ..] boundNames
           , n `elem` take i boundNames ] of
    (dup : _) -> throwTypeCheckError $ SameScopeBindingShadowing dup
    [] -> pure ()
  scope2 <- foldM (\sc (n, t, mut) -> do
      t' <- applyTypeSubst sc t
      case mut of
        Var -> do
          -- A mutable pattern binding aliases a field cell; its pending row
          -- starts open so an assignment's right-hand side can read through
          -- the binding, like a `var` declaration.
          rho <- ROpen [] <$> freshMetaM
          pure $ Scope.bindLocalWithRow n (monoScheme t') (XVar n) Var rho sc
        _ -> pure $ Scope.bindLocal n (monoScheme t') (XVar n) Val sc
    ) scope1 bindings
  pure (patterns, rows, scope2)

-- | Check one pattern against the type of the subject it inspects.
--
--   The names the pattern binds are returned rather than inserted: the clause
--   owns the scope its block sees, so it can require every alternative to
--   agree on them first.  The row is what deciding the pattern costs: reading a
--   cell to look inside it, and whatever the expression of a @val@ pattern
--   costs to compute.
inferPattern :: Scope -> Typ -> Pattern -> TypeCheckM (TPattern, [(Text, Typ, Mutability)], EffRow, Scope)
inferPattern = inferPatternAt Val

-- | Check a pattern against a component whose cell is either an ordinary value
--   (@Val@) or the @var@ cell of an enumeration field.  Only binders that
--   alias the component itself inherit that mutability; destructuring a
--   component resets it, because its parts are new bindings.
inferPatternAt :: Mutability -> Scope -> Typ -> Pattern -> TypeCheckM (TPattern, [(Text, Typ, Mutability)], EffRow, Scope)
inferPatternAt cellMut scope subject (MkPattern sp node) = do
  subject' <- resolveOpaqueType scope subject
  go scope subject' node
  where
    finish sc node' bs row = pure (MkTPattern sp node', bs, row, sc)

    -- Check a list of sub-patterns against the types they must have, threading
    -- the substitutions through the list.
    checkAll sc0 pairs = foldM (\(done, bs, row, sc) (t, p) -> do
        (p', bs', row', sc') <- inferPatternAt Val sc t p
        pure (done <> [p'], bs <> bs', Eff.unionEffRows row row', sc')
      ) ([], [], Eff.empty, sc0) pairs

    go :: Scope -> Typ -> PatternNode -> TypeCheckM (TPattern, [(Text, Typ, Mutability)], EffRow, Scope)
    go sc0 t = \case
      PInt i -> do
        sc <- unifyTypes sc0 t TInt
        finish sc (TPInt i) [] Eff.empty
      PFloat f -> do
        sc <- unifyTypes sc0 t TFloat
        finish sc (TPFloat f) [] Eff.empty
      PString s -> do
        sc <- unifyTypes sc0 t TString
        finish sc (TPString s) [] Eff.empty
      PBoolean b -> do
        sc <- unifyTypes sc0 t TBoolean
        finish sc (TPBoolean b) [] Eff.empty
      PNil -> do
        sc <- unifyTypes sc0 t TNil
        finish sc TPNil [] Eff.empty
      PWildcard -> finish sc0 TPWildcard [] Eff.empty
      -- A bare name binds the component it stands for.  The value is not
      -- inspected, so nothing is read; a `var` component reached through the
      -- name is read only when the block reads it.
      PName n -> do
        when (Scope.hasBinding False sc0 n) $
          throwTypeCheckError $ SameScopeBindingShadowing n
        finish sc0 (TPName n t cellMut) [(n, t, cellMut)] Eff.empty
      PVal e path -> do
        -- The path names the value the pattern compares against, so the
        -- comparison is an ordinary field access from a name the program
        -- already has.
        InferResult eT eFxs sc1 <- inferExpr sc0 e
        let buildPath sc cur [] = pure (sc, cur)
            buildPath sc cur (field : rest) = do
              curT <- typeOfTypedExprIn sc cur
              curT' <- resolveOpaqueType sc curT
              case curT' of
                TRecord props _ -> case find ((field ==) . tName) props of
                  Just (TRecordProp _ _ ft _ _) -> do
                    let next = atTypedSpan (teSpan cur) (TEPropAccess cur field ft)
                    buildPath sc next rest
                  Nothing -> throwTypeCheckErrorWithNotes
                    (RecordError $ "this record has no field `" <> field <> "`")
                    (maybe [] pure (suggestionNote (map tName props) field))
                _ -> throwTypeCheckError $ RecordError $ T.pack
                  $ printf "cannot read the field `%s` of a value of type `%s`; only records have fields"
                      field (pretty curT)
        (_, eT') <- buildPath sc1 eT path
        eTyp <- typeOfTypedExprIn sc1 eT'
        sc2 <- unifyTypes sc1 t eTyp
        -- Comparing two values of a type that holds cells reads those cells.
        readsCell <- typeHoldsCell sc2 t
        let row = if readsCell then Eff.unionEffRows eFxs (Eff.closedOfFlat "Read") else eFxs
        finish sc2 (TPValue eT') [] row
      -- @[a b]@ is exactly two elements, @[a; rest]@ is a head and a tail, and
      -- @[a b; rest]@ is at least two; the parser records which of the three
      -- was written, and the shapes agree on inspection.
      PArray ps tailP -> do
        elemT <- freshMetaTypeM
        elemRow <- freshMetaRowM
        sc1 <- unifyTypes sc0 t (TArray elemT elemRow)
        (inspected, bs, rows, sc2) <- checkAll sc1 [(elemT, p) | p <- ps]
        (tailChecked, tailBs, tailRow, sc3) <- case tailP of
          Nothing -> pure (Nothing, [], Eff.empty, sc2)
          Just p -> do
            (p', bs', row', sc') <- inferPatternAt Val sc2 (TArray elemT elemRow) p
            pure (Just p', bs', row', sc')
        finish sc3 (TPArray inspected tailChecked) (bs <> tailBs)
          (Eff.unionEffRows rows tailRow)
      PTuple [l, r] -> do
        lT <- freshMetaTypeM
        rT <- freshMetaTypeM
        pairRow <- freshMetaRowM
        sc1 <- unifyTypes sc0 t (TPair lT rT pairRow)
        (l', lbs, lRow, sc2) <- inferPatternAt Val sc1 lT l
        (r', rbs, rRow, sc3) <- inferPatternAt Val sc2 rT r
        finish sc3 (TPTuple [l', r']) (lbs <> rbs) (Eff.unionEffRows lRow rRow)
      PTuple _ -> throwTypeCheckError $ TypeError
        "a tuple pattern must name exactly two components: pairs have two"
      PRecord fields partial -> do
        subject' <- resolveOpaqueType sc0 t
        case subject' of
          TRecord props _ -> do
            let names = map Types.pfName fields
            case [ n | (i, n) <- zip [0 :: Int ..] names
                     , n `elem` take i names ] of
              (dup : _) -> throwTypeCheckError $ SameScopeBindingShadowing dup
              [] -> pure ()
            let sortedProps = sortOn tName props
                indexOf n = case [ i | (i, p) <- zip [0 :: Int ..] sortedProps, tName p == n ] of
                  (i : _) -> Just i
                  [] -> Nothing
            forM_ fields $ \(Types.PatternField _ n _) ->
              when (indexOf n == Nothing) $
                throwTypeCheckErrorWithNotes
                  (RecordError $ "this record has no field `" <> n <> "`")
                  (maybe [] pure (suggestionNote (map tName props) n))
            unless partial $
              let missing = [ tName p | p <- sortedProps, tName p `notElem` names ]
              in case missing of
                   [] -> pure ()
                   (m : _) -> throwTypeCheckError $ TypeError $ T.concat [
                       "the record pattern omits the field `", m,
                       "`; add `...` to ignore fields not named"
                     ]
            (checked, bs, rows, sc1) <- foldM
              (\(accF, accB, row, sc) (Types.PatternField _ n mp) -> do
                  let Just idx = indexOf n
                      Just prop = find ((== n) . tName) sortedProps
                      mut = tMut prop
                      cellMut = if mut == Var then Var else Val
                  (p', bs', row', sc') <- inferPatternAt cellMut sc (tTyp prop) mp
                  pure (accF <> [(idx, n, mut, p')], accB <> bs',
                        Eff.unionEffRows row row', sc'))
              ([], [], Eff.empty, sc0) fields
            pending' <- applyEffRowSubst sc1 (let TRecord _ r = subject' in r)
            let readRow =
                  if or [ m == Var && touches p | (_, _, m, p) <- checked ]
                    then Eff.closedOfFlat "Read"
                    else Eff.empty
            finish sc1 (TPRecord checked partial) bs
              (Eff.unionEffRows pending' (Eff.unionEffRows rows readRow))
          _ -> throwTypeCheckError $ RecordError $ T.concat [
              "a record pattern requires a record, but the subject has type `",
              pretty subject', "`"
            ]
      PCon n ps -> do
        (def, enumCase) <- case Scope.enumOfConstructor True sc0 n of
          Nothing -> throwTypeCheckErrorWithNotes
            (TypeError $ T.concat [
              "there is no constructor `", n, "` in scope"
            ])
            (maybe [] pure (suggestionNote (Scope.constructorNames sc0) n))
          Just found -> pure found
        -- The expected type may still be a variable: the constructor then
        -- decides it is this enum, and fresh arguments stand for the
        -- declaration's parameters.
        args <- case t of
          TEnum name given | name == enumName def -> pure given
          _ -> do
            freshArgs <- mapM (const freshMetaTypeArgM) (enumParams def)
            _ <- unifyTypes sc0 t (TEnum (enumName def) freshArgs)
            pure freshArgs
        let fieldTypes = [ substTypeArgs (zip (enumParams def) args) ft
                         | (_, _, ft) <- enumCaseFields enumCase]
        when (length ps /= length fieldTypes) $
          throwTypeCheckError $ TypeError $ T.concat [
              "the constructor `", n, "` takes ", T.pack (show (length fieldTypes)),
              " field(s), but the pattern names ", T.pack (show (length ps))
            ]
        let muts = [m | (m, _, _) <- enumCaseFields enumCase]
        (checked, bs, rows, sc1) <- foldM
          (\(done, accBs, row, sc) (m, ft, p) -> do
              (p', bs', row', sc') <- inferPatternAt (if m == Var then Var else Val) sc ft p
              pure (done <> [p'], accBs <> bs', Eff.unionEffRows row row', sc'))
          ([], [], Eff.empty, sc0)
          (zip3 muts fieldTypes ps)
        -- A `var` field of an enum is a cell, and the pattern is the access to
        -- it: taking the field out is what reads it, exactly as `r@a` reads a
        -- `var` field of a record.  A wildcard asks for nothing and costs
        -- nothing; every other sub-pattern reaches the field, even a plain
        -- name, which hands the cell on to the block.
        let readRow =
              if or (zipWith (\m p -> m == Var && touches p) muts checked)
                then Eff.closedOfFlat "Read"
                else Eff.empty
        finish sc1 (TPCon n checked) bs (Eff.unionEffRows rows readRow)
      PAs p n -> do
        (p', bs, row, sc1) <- inferPatternAt cellMut sc0 t p
        when (Scope.hasBinding False sc0 n) $
          throwTypeCheckError $ SameScopeBindingShadowing n
        t' <- applyTypeSubst sc1 t
        finish sc1 (TPAs p' n t' cellMut) (bs <> [(n, t', cellMut)]) row
      PCast p declared -> do
        sc1 <- unifyTypes sc0 t declared
        finish' <- inferPatternAt cellMut sc1 declared p
        let (p', bs, row, sc2) = finish'
        declared' <- applyTypeSubst sc2 declared
        finish sc2 (TPCast p' declared') bs row
      PStarts l r -> do
        sc1 <- unifyTypes sc0 t TString
        (l', lbs, lRow, sc2) <- inferPatternAt Val sc1 TString l
        (r', rbs, rRow, sc3) <- inferPatternAt Val sc2 TString r
        finish sc3 (TPStarts l' r') (lbs <> rbs) (Eff.unionEffRows lRow rRow)
      PEnds l r -> do
        sc1 <- unifyTypes sc0 t TString
        (l', lbs, lRow, sc2) <- inferPatternAt Val sc1 TString l
        (r', rbs, rRow, sc3) <- inferPatternAt Val sc2 TString r
        finish sc3 (TPEnds l' r') (lbs <> rbs) (Eff.unionEffRows lRow rRow)

-- | Does the pattern reach the component at all?
--
--   A `var` field of an enum is a cell, and a pattern that takes the field out
--   reads it: `#Box x` hands the value to the block, which is a read of the
--   cell the same way `r@a` is.  Only `_` declines the component, so only a
--   wildcard costs nothing.
touches :: TPattern -> Bool
touches (MkTPattern _ node) = case node of
  TPWildcard -> False
  TPAs p _ _ _ -> touches p
  TPCast p _ -> touches p
  _ -> True

-- | Substitute type arguments for the parameters of a declaration.
substTypeArgs :: [(Taste, TypeArg)] -> Typ -> Typ
substTypeArgs su = go
  where
    go = \case
      TVar v -> maybe (TVar v) typeArgToTyp (lookup v su)
      TArray t r -> TArray (go t) r
      TPair l r fx -> TPair (go l) (go r) fx
      TFunct (Funct i o fxs) -> TFunct (Funct (go i) (go o) fxs)
      TRecord props r -> TRecord [p {tTyp = go (tTyp p)} | p <- props] r
      TEnum n args -> TEnum n (map goArg args)
      TOpaque m n args -> TOpaque m n (map goArg args)
      TForall ts es rs els rls t -> TForall ts es rs els rls (go t)
      t -> t
    goArg = \case
      TAVar v -> maybe (TAVar v) id (lookup v su)
      TAArray t -> TAArray (goArg t)
      TAPair l r -> TAPair (goArg l) (goArg r)
      TAFunct i o -> TAFunct (goArg i) (goArg o)
      TARecord props -> TARecord [TARecordProp m n (goArg t) | TARecordProp m n t <- props]
      TAEnum n args -> TAEnum n (map goArg args)
      TAOpaque m n args -> TAOpaque m n (map goArg args)
      t -> t

-- | Does the value of this type hold a cell that inspecting it would read?
--
--   An enum is nominal, so its fields come from the declaration.  The visited
--   set stops a recursive enum (`enum Nat | Succ (val n : Nat)`) from asking
--   about itself forever: a cycle without a `var` field holds no cell.
typeHoldsCell :: Scope -> Typ -> TypeCheckM Bool
typeHoldsCell scope = go Set.empty Set.empty
  where
    go seenO seenE = \case
      t@(TOpaque m n _)
        | m == currentModule scope
        , not (Set.member (m, n) seenO)
        , let expanded = expandLocalOpaque scope t
        , expanded /= t ->
            go (Set.insert (m, n) seenO) seenE expanded
        | otherwise -> pure False
      TEnum n args
        | Set.member n seenE -> pure False
        | otherwise -> case Scope.findEnum True scope n of
            Nothing -> pure False
            Just def -> do
              let fieldTypes =
                    [ substTypeArgs (zip (enumParams def) args) ft
                    | c <- enumCases def
                    , (_, _, ft) <- enumCaseFields c
                    ]
                  hasVarField =
                    any (any (\(m, _, _) -> m == Var) . enumCaseFields) (enumCases def)
              if hasVarField
                then pure True
                else or <$> mapM (go seenO (Set.insert n seenE)) fieldTypes
      TRecord props _ -> or <$> mapM (\(TRecordProp m _ t _ _) ->
          if m == Var then pure True else go seenO seenE t) props
      TArray t _ -> go seenO seenE t
      TPair l r _ -> (||) <$> go seenO seenE l <*> go seenO seenE r
      _ -> pure False

-- | The alternatives a @match@ still needs, one note per line.
--
--   An enum is covered when every constructor appears with irrefutable fields,
--   or when one clause accepts anything at all.  A Boolean needs both
--   literals.  Every other type has no literals to enumerate, so only a
--   catch-all clause covers it.  The list is empty exactly when the match is
--   exhaustive.
matchMissing :: Scope -> Typ -> [[TPattern]] -> [Text]
matchMissing scope subject rows
  | any (any irrefutable) rows = []
  | otherwise = case subject of
      TEnum n _ -> case Scope.findEnum True scope n of
        Nothing -> [catchAll]
        Just def ->
          let missing =
                [ constructorHint c
                | c <- enumCases def
                , not (any (any (coversConstructor (enumCaseName c))) rows)
                ]
          in if null missing then [] else ["missing: " <> T.intercalate ", " missing]
      TBoolean ->
        let missing =
              [ "true" | not (any (any (isBoolean True)) rows) ]
                <> [ "false" | not (any (any (isBoolean False)) rows) ]
        in if null missing then [] else ["missing: " <> T.intercalate ", " missing]
      TNil
        | any (any isNil) rows -> []
        | otherwise -> ["missing: ()"]
      TArray _ _
        | coversAllLengths (concat rows) -> []
        | otherwise ->
            [ "add `[]` and a `[first; rest]` clause to cover every length" ]
      _ -> [catchAll]
  where
    catchAll = "add a wildcard `_` clause to cover the remaining values"

    -- A constructor alternative names its arity with wildcards, so a reader
    -- can paste it into the match without looking the declaration up.
    constructorHint c =
      "#" <> enumCaseName c
        <> T.concat (replicate (length (enumCaseFields c)) " _")

    -- An array is covered when some pattern accepts every length from some
    -- point on, and every shorter length has a pattern that accepts it whole:
    -- `[]`, `[a; rest]` together accept every array, and `[a b]` fills the one
    -- length in between.
    coversAllLengths ps =
      let exact = [length xs | MkTPattern _ (TPArray xs Nothing) <- ps, all irrefutable xs]
          fromAt = [length xs | MkTPattern _ (TPArray xs (Just t)) <- ps,
                               all irrefutable xs, irrefutable t]
      in case fromAt of
           [] -> False
           ms -> any (\m -> all (`elem` exact) [0 .. m - 1]) ms

    irrefutable (MkTPattern _ node) = case node of
      TPName {} -> True
      TPWildcard -> True
      TPTuple ps -> all irrefutable ps
      TPRecord fs _ -> all (\(_, _, _, p) -> irrefutable p) fs
      TPAs p _ _ _ -> irrefutable p
      TPCast p _ -> irrefutable p
      _ -> False

    -- A constructor whose every field is a binder accepts every value of that
    -- constructor, but not the other constructors.  An alias and a cast add
    -- names or a type, not a condition, so they are looked through.
    coversConstructor c p = case strip p of
      MkTPattern _ (TPCon n ps) -> n == c && all irrefutable ps
      _ -> False

    isBoolean b (MkTPattern _ node) = case node of
      TPBoolean b' -> b == b'
      _ -> False

    isNil (MkTPattern _ node) = case node of
      TPNil -> True
      _ -> False

    -- An alias (`p as n`) and a cast (`p : T`) add a name or a type to what a
    -- pattern accepts; they do not change which values it takes.
    strip (MkTPattern sp node) = case node of
      TPAs p _ _ _ -> strip p
      TPCast p _ -> strip (MkTPattern sp (nodeOf p))
      _ -> MkTPattern sp node
      where
        nodeOf (MkTPattern _ n) = n

-- | Bind the names of a @let@ pattern at the type they must have.
--
--   The first argument is the pending row of the right-hand side: a @let@ name
--   is an alias of the value the right-hand side computes (the interpreter
--   binds the same address), so forcing it costs that row, just as forcing a
--   @val@ costs the row stored in its binding.
inferLetPattern :: EffRow -> Scope -> LetPattern -> TypeCheckM (Typ, Scope)
inferLetPattern row scope = \case
  LPParam (LambdaParam name t) -> do
    t' <- maybe freshMetaTypeM pure t
    scope' <- Scope.addBindingWithRow name (monoScheme t') (XVar name) Val row scope
    pure (t', scope')
  LPRec (LambdaParam name t) -> do
    t' <- maybe freshMetaTypeM pure t
    scope' <- Scope.addBindingWithRow name (monoScheme t') (XVar name) Val row scope
    pure (t', scope')

  LPATom a ->
    case a of
      ALPNil -> pure (TNil, scope)
      ALPUnderscore -> (, scope) <$> freshMetaTypeM
      ALPPair l r -> do
        (l', scope') <- inferLetPattern row scope l
        (r', scope'') <- inferLetPattern row scope' r
        -- The pattern type is unified with the right-hand side, so its
        -- annotation must not force an empty row: a pair whose components
        -- read a `var` has a non-empty one.
        pending <- freshMetaRowM
        pure (TPair l' r' pending, scope'')
      ALPRecord props -> do
        (recordProps, scope') <- foldM inferProp ([], scope) props
        pending <- freshMetaRowM
        pure (TRecord recordProps pending, scope')
        where
          inferProp :: ([TRecordProp], Scope) -> LetPatternRecordProp -> TypeCheckM ([TRecordProp], Scope)
          inferProp (accProps, scope') (LetPatternRecordProp m (LambdaParam name t) alp) = do
            t' <- maybe freshMetaTypeM pure t
            -- Имя свойства становится доступным в текущем Scope.
            scope'' <- Scope.addBindingWithRow name (monoScheme t') (XVar name) m row scope'
            -- При наличии вложенного паттерна проверяем его
            -- совместимость с типом свойства.
            scope''' <-
              case alp of
                Nothing -> pure scope''
                Just nested -> do
                  (nestedT, nestedScope) <- inferLetPattern row scope'' (LPATom nested)
                  unifyTypes nestedScope t' nestedT

            pure (accProps <> [TRecordProp m name t' Nothing noSpan], scope''')

-- | Is this binding a type-directed native?
--
--   The name it is bound under is not the test: an import may rename the native
--   or reach it through a qualified spelling, and both spellings still denote
--   the same builtin.  The binding's expression keeps the declared name, which
--   is what the builtin table knows.
isTypeDirectedBinding :: ValueBinding -> Bool
isTypeDirectedBinding (ValueBinding _ expr _ _ td _) =
  td || case expr of
    NLambda (NativeLambdaSign n _ _ _) -> Builtins.isTypeDirected n
    _ -> False

-- | Is the binding the builtin `parse`-style native that needs a type argument
--   to know what to build?
isNativeTypeDirectedBinding :: ValueBinding -> Bool
isNativeTypeDirectedBinding (ValueBinding _ expr _ _ _ _) =
  case expr of
    NLambda (NativeLambdaSign n _ _ _) -> Builtins.isTypeDirected n
    _ -> False

-- | Add a lambda's explicit type parameters to the scheme of the binding that
--   stores it.  They are bound tastes rather than inference metas, so
--   'generalize' does not see them even though every use must instantiate
--   them.  A parameter the type does not mention is left out: it could not be
--   supplied meaningfully.
addLambdaTypeParams :: TypedExpr -> TypeScheme -> TypeScheme
addLambdaTypeParams expr scheme =
  case lambdaTvars expr of
    [] -> scheme
    own ->
      let mentioned = collectTvarsFromType [] scheme._a
          keep = [v | v <- own, v `elem` mentioned]
      in scheme {_ts = keep <> [v | v <- scheme._ts, v `notElem` keep]}
  where
    lambdaTvars = \case
      TEXLambda lam -> lam.lTvars
      TEParen ([], inner) -> lambdaTvars inner
      TEAnnot inner _ -> lambdaTvars inner
      TECoerce inner _ _ -> lambdaTvars inner
      _ -> []

-- | The same question about an already-typed expression.
typedValueIsTypeDirected :: Scope -> TypedExpr -> Bool
typedValueIsTypeDirected scope = \case
  TEXLambda lam -> lam.lTypeDirected
  TEXVar v _ -> maybe False isTypeDirectedBinding (Scope.findBindingWithRow True scope v)
  TEParen ([], inner) -> typedValueIsTypeDirected scope inner
  TEAnnot inner _ -> typedValueIsTypeDirected scope inner
  TECoerce inner _ _ -> typedValueIsTypeDirected scope inner
  _ -> False

-- | Does this expression denote a value that consumes type arguments?
--
--   A binding inherits the property from the value it stores: a `val` of a
--   type-directed lambda has to accept `with` at its own uses, even though the
--   name says nothing about it.  An alias of a type-directed name inherits it
--   too.  A value that has already consumed its type arguments (`f with [T]`)
--   is an ordinary function again.
valueIsTypeDirected :: Scope -> Expr -> Bool
valueIsTypeDirected scope = \case
  XLambda lam ->
    let own = Set.fromList lam.lTvars
        isValue n = case Scope.findBindingWithRow True scope n of
          Just _ -> True
          Nothing -> False
    in not (Set.null (Set.intersection own (usedRuntimeTypes isValue lam.lBlock)))
  XVar v -> maybe False isTypeDirectedBinding (Scope.findBindingWithRow True scope v)
  Paren ([], inner) -> valueIsTypeDirected scope inner
  Annot inner _ -> valueIsTypeDirected scope inner
  _ -> False

-- | Resolve the type arguments of a type-directed binding to the types its
--   run-time representation describes.  Inside an opaque type's defining
--   module the representation is visible and is used directly; outside it is
--   hidden, so a type-directed native cannot build a value of it.  A foreign
--   handle has no Mårran representation anywhere and is always rejected.
resolveTypeDirectedTyp :: Scope -> Text -> Typ -> Either Text Typ
resolveTypeDirectedTyp scope who = go Set.empty
  where
    go seen = \case
      TOpaque m n args
        | m /= currentModule scope ->
            Left $ "`" <> who <> "` cannot build a value of the opaque type `" <> n
              <> "` outside the module that defines it"
        | Set.member (m, n) seen ->
            Left $ "`" <> who <> "` cannot build a value of the recursive opaque type `"
              <> n <> "`"
        | otherwise -> case Scope.findOpaque True scope m n of
            Nothing -> Left $ "`" <> who <> "` cannot build a value of the opaque type `"
              <> n <> "`"
            Just def ->
              let repr = substTypeArgs (zip (opaqueParams def) args) (opaqueRepr def)
              in go (Set.insert (m, n) seen) repr
      TForeign _ n ->
        Left $ "`" <> who <> "` cannot build a value of the foreign type `" <> n
          <> "`; a foreign handle has no Mårran representation"
      TArray t r -> TArray <$> go seen t <*> pure r
      TPair l r fx -> TPair <$> go seen l <*> go seen r <*> pure fx
      TRecord props r ->
        TRecord <$> traverse (\p -> do t' <- go seen (tTyp p); pure p {tTyp = t'}) props <*> pure r
      TEnum n args -> TEnum n <$> mapM (goArg seen) args
      TFunct (Funct i o fxs) -> TFunct <$> (Funct <$> go seen i <*> go seen o <*> pure fxs)
      TForall ts es rs els rls body ->
        TForall ts es rs els rls <$> go seen body
      t -> Right t

    goArg seen = \case
      TAVar v -> Right (TAVar v)
      TAInt -> Right TAInt
      TAFloat -> Right TAFloat
      TABoolean -> Right TABoolean
      TAString -> Right TAString
      TABytes -> Right TABytes
      TANil -> Right TANil
      TANothing -> Right TANothing
      TACScalar c -> Right (TACScalar c)
      TAFlat n -> Right (TAFlat n)
      TAArray t -> TAArray <$> goArg seen t
      TAPair l r -> TAPair <$> goArg seen l <*> goArg seen r
      TAFunct i o -> TAFunct <$> goArg seen i <*> goArg seen o
      TARecord props -> TARecord <$> traverse (\(TARecordProp m n t) -> TARecordProp m n <$> goArg seen t) props
      TAEnum n args -> TAEnum n <$> mapM (goArg seen) args
      TAOpaque m n args -> do
        t <- go seen (TOpaque m n args)
        case typToTypeArg t of
          Just ta -> Right ta
          Nothing -> Left $ "`" <> who <> "` cannot build a value of the opaque type `" <> n
            <> "` outside the module that defines it"
      TAForeign _ n ->
        Left $ "`" <> who <> "` cannot build a value of the foreign type `" <> n
          <> "`; a foreign handle has no Mårran representation"

-- | The first part of a type that a type-directed native cannot build.
--   Enums are not expanded: their fields are known per constructor, and a
--   value that never reaches an unsupported field is still buildable.
firstUnsupported :: TypeRep -> Maybe Text
firstUnsupported rep = case trShape rep of
  ShapeUnsupported what -> Just what
  ShapeArray t -> firstUnsupported t
  ShapePair a b -> case firstUnsupported a of
    Just what -> Just what
    Nothing -> firstUnsupported b
  ShapeRecord props ->
    listToMaybe (catMaybes [firstUnsupported (trpTyp p) | p <- props])
  _ -> Nothing

-- | `name with [T]`: a type-directed value.  The representation is passed to
--   the callee at run time, so every type parameter has to be supplied.
--
--   The builtin and the user-written function share the rule; only the native
--   can check that the representation is one it knows how to build.
inferWithTypeDirected
  :: Scope -> Text -> ValueBinding -> [TypeArg] -> [EffCons] -> [EffRow]
  -> InferM TypedExpr
inferWithTypeDirected scope v b@(ValueBinding scheme _ _ _ _ _) ts es rs = do
  unless (null es && null rs) $
    throwTypeCheckError $ ApplicationError $ T.concat [
        "`", v, "` takes no effect or row arguments"
      ]
  case (_ts scheme, ts) of
    (tvars, args) | null tvars && null args ->
      throwTypeCheckError $ ApplicationError $ T.concat [
          "`", v, "` is type-directed but its type has no type parameter to supply"
        ]
    (tvars, args) | length tvars == length args -> do
      let tys = map typeArgToTyp args
      resolved <- mapM (either (throwTypeCheckError . ApplicationError) pure . resolveTypeDirectedTyp scope v) tys
      let reps = map (typeRepOfTyp (Scope.findEnum True scope)) resolved
      when (isNativeTypeDirectedBinding b) $
        case reps of
          [rep] -> case firstUnsupported rep of
            Just what -> throwTypeCheckError $ ApplicationError $ T.concat [
                "`", v, "` cannot build a value of ", what,
                "; it supports Int, Float, Boolean, String, (), arrays, pairs, records and enums"
              ]
            Nothing -> pure ()
          _ -> pure ()
      (t, _, sc) <- instantiateTypeSchemeExplicit scope scheme tys [] [] Eff.empty
      pure $ InferResult (TEWith (TEXVar v t) reps True) Eff.empty sc
    (tvars, args) ->
      throwTypeCheckError $ ApplicationError $ T.concat [
          "`", v, "` needs exactly ", T.pack (show (length tvars)),
          " type argument(s), but `with` supplied ", T.pack (show (length args))
        ]

-- | `name with [T]` for an ordinary polymorphic binding.  The explicit
--   arguments go to the first type variables of the scheme, the rest are
--   instantiated with fresh metas, and the run-time types are erased.
inferWithBinding
  :: Scope -> Text -> ValueBinding -> [TypeArg] -> [EffCons] -> [EffRow]
  -> InferM TypedExpr
inferWithBinding scope v (ValueBinding scheme _ mut row _ _) ts es rs = do
  let tys = map typeArgToTyp ts
  when (length tys > length (_ts scheme)) $
    throwTypeCheckError $ ApplicationError $ T.concat [
        "`with` applied ", T.pack (show (length tys)),
        " type argument(s) to `", v, "`, which abstracts over ",
        T.pack (show (length (_ts scheme)))
      ]
  when (length es > length (_es scheme)) $
    throwTypeCheckError $ ApplicationError $ T.concat [
        "`with` applied ", T.pack (show (length es)),
        " effect argument(s) to `", v, "`, which abstracts over ",
        T.pack (show (length (_es scheme)))
      ]
  when (length rs > length (_rs scheme)) $
    throwTypeCheckError $ ApplicationError $ T.concat [
        "`with` applied ", T.pack (show (length rs)),
        " row argument(s) to `", v, "`, which abstracts over ",
        T.pack (show (length (_rs scheme)))
      ]
  (t, row', sc) <- instantiateTypeSchemeExplicit scope scheme tys es rs row
  let reps = map (typeRepOfTyp (Scope.findEnum True scope) . typeArgToTyp) ts
      finalRow =
        if mut == Var
          then Eff.unionEffRows row' (Eff.closedOfFlat "Read")
          else row'
  pure $ InferResult (TEWith (TEXVar v t) reps False) finalRow sc

-- | `loop with [Int]`: an operation of a parameterised effect.  The
--   arguments substitute the effect's parameters in the operation's type and
--   in the effect its use charges.
inferWithOperation
  :: Scope -> Text -> Text -> [Taste] -> Funct -> [TypeArg] -> [EffCons] -> [EffRow]
  -> InferM TypedExpr
inferWithOperation scope v eff params opTyp ts es rs = do
  unless (null es && null rs) $
    throwTypeCheckError $ ApplicationError $ T.concat [
        "`", v, "` takes no effect or row arguments"
      ]
  when (length ts /= length params) $
    throwTypeCheckError $ ApplicationError $ T.concat [
        "`with` applied ", T.pack (show (length ts)),
        " type argument(s) to `", v, "`, which abstracts over ",
        T.pack (show (length params))
      ]
  let opTyp' = case instantiateOps params [(v, opTyp)] ts of
        ((_, t') : _) -> t'
        [] -> opTyp
  (t, sc) <- instantiateTypeScheme scope (monoScheme (TFunct opTyp'))
  pure $ InferResult (TEXVar v t) (Eff.closedOfFlatWith eff ts) sc

-- | The old path: `with` on an expression whose type is a `TForall`.
inferWithForall
  :: Scope -> Expr -> [TypeArg] -> [EffCons] -> [EffRow]
  -> InferM TypedExpr
inferWithForall scope withExpr ts es rs = do
  InferResult exprExpr exprFxs exprScope <- inferExpr scope withExpr

  typeOfTypedExprUnsafe exprExpr >>= \case
    TForall tvars evars rvars boundEffLacks boundRowLacks _ -> do
      let typesLength = length ts
          tvarsLength = length tvars
          fxsLength = length es
          evarsLength = length evars
          rowsLength = length rs
          rvarsLength = length rvars

      when (typesLength /= tvarsLength) $
        throwTypeCheckError $ ApplicationError $ T.pack $
          printf "`with` applied %d type argument(s) to an expression that abstracts over %d" typesLength tvarsLength

      when (fxsLength /= evarsLength) $
        throwTypeCheckError $ ApplicationError $ T.pack $
          printf "`with` applied %d effect argument(s) to an expression that abstracts over %d" fxsLength evarsLength

      when (rowsLength /= rvarsLength) $
        throwTypeCheckError $ ApplicationError $ T.pack $
          printf "`with` applied %d row argument(s) to an expression that abstracts over %d" rowsLength rvarsLength

      let scope1 = enterScope exprScope

      -- Переносим ограничения на аргументы эффектов.
      scope2 <- foldM
        (\sc (evar, fxArg) ->
          maybe (pure sc)
            (addRowLacksToRow sc (RClosed [fxArg]))
            (Map.lookup evar boundEffLacks))
        scope1
        (zip evars es)

      -- Переносим ограничения на аргументы строк эффектов.
      scope3 <- foldM
        (\sc (rvar, rowArg) ->
          maybe (pure sc)
            (addRowLacksToRow sc rowArg)
            (Map.lookup rvar boundRowLacks))
        scope2
        (zip rvars rs)

      let scope4 = foldl (\sc (tvar, typArg) -> substituteType sc tvar typArg) scope3 (zip tvars ts)
          scope5 = foldl (\sc (evar, fxArg) -> substituteEffCons sc evar fxArg) scope4 (zip evars es)
          scope6 = foldl (\sc (rvar, rowArg) -> substituteEffRow sc rvar rowArg) scope5 (zip rvars rs)

      exprExpr' <- substituteTypedExpr scope6 exprExpr
      row <- applyEffRowSubst scope6 exprFxs

      wrapInferResultWithCell $
        InferResult exprExpr' row scope6

    t -> throwTypeCheckError $ ApplicationError $ T.concat
      ["`with` needs a polymorphic expression, but this one has the type `", pretty t, "`"]

inferRecord :: Scope -> Maybe Expr -> [ERecordProp] -> InferM TypedExpr
inferRecord scope Nothing props = withNewLevel $ do
  (recProps, finalFxs, finalScope) <- foldM
    (\(accProps, accFxs, sc) (ERecordProp mut name typOpt expr) -> do
      InferResult exprT exprFxs sc' <- inferExpr sc expr
      exprT' <- typeOfTypedExprUnsafe exprT
      (propT, exprT'', sc'') <- case typOpt of
        -- A field annotation may be an aggregate with its own pending row,
        -- which is an upper bound like every other annotation of an aggregate.
        Just annot -> do
          scAnn <- subsumesType sc' exprT' annot
          e' <- coerceExprTo scAnn annot exprT
          pure (annot, e', scAnn)
        Nothing -> do
          e' <- coerceExprTo sc' exprT' exprT
          pure (exprT', e', sc')
      pure (accProps <> [TERecordProp mut name propT exprT''], Eff.unionEffRows accFxs exprFxs, sc'')
    ) ([], Eff.empty, scope) props
  -- T-Rec: the annotation bounds the component rows and their mentions; a
  -- `var` field additionally makes the construction create a cell.
  men <- mentionRow finalScope (Set.unions (map (fvTyped . terExpr) recProps))
  pending <- freshMetaRowM
  scopeRows <- subsumesEffRow finalScope finalFxs pending
  finalScope' <- subsumesEffRow scopeRows men pending
  wrapInferResultWithCell $ InferResult (TERecord Nothing recProps pending) finalFxs finalScope'

inferRecord scope (Just anchor) props = withNewLevel $ do
  InferResult anchorExpr anchorFxs scope1 <- inferExpr scope anchor
  anchorTyp0 <- typeOfTypedExprUnsafe anchorExpr
  anchorTyp <- resolveOpaqueType scope1 anchorTyp0
  case anchorTyp of
    TRecord baseProps basePending -> do
      -- Накапливаем TERecordProp в отдельном аккумуляторе
      (recProps, propFxs, finalScope) <- foldM
        (\(accProps, accFxs, sc) (ERecordProp mut name typOpt expr) -> do
          InferResult exprExpr exprFxs sc' <- inferExpr sc expr
          exprTyp <- typeOfTypedExprUnsafe exprExpr
          (propT, exprExpr', sc'') <- case typOpt of
            Just annot -> do
              scAnn <- subsumesType sc' exprTyp annot
              e' <- coerceExprTo scAnn annot exprExpr
              pure (annot, e', scAnn)
            Nothing -> do
              e' <- coerceExprTo sc' exprTyp exprExpr
              pure (exprTyp, e', sc')
          -- Проверяем мутабельность и существование поля в скоупе
          case find ((name ==) . tName) baseProps of
            Just (TRecordProp baseMut _ _ _ _) ->
              if baseMut /= mut then
                throwTypeCheckError $ RecordError $ T.pack
                $ printf "the field `%s` is %s in the record being updated, so it cannot become %s" name baseMut mut
              else do
                -- Удаляем старое TERecordProp с таким же именем, если есть
                let accProps' = filter (\(TERecordProp _ n _ _) -> n /= name) accProps
                pure (
                    accProps' <> [TERecordProp mut name propT exprExpr'],
                    Eff.unionEffRows accFxs exprFxs,
                    sc''
                  )
            Nothing ->
              -- Новое поле
              pure (accProps <> [TERecordProp mut name propT exprExpr'], Eff.unionEffRows accFxs exprFxs, sc'')
        ) ([], anchorFxs, scope1) props
      -- `#{ base | ... }` is an update, not an extension: the result has every
      -- field of the base, and the listed ones replace the base's.  An
      -- inherited field is read through the base (the interpreter shares the
      -- value, since a `val` field never changes), so its typed expression is
      -- the field access on the base.
      let inherited =
            [ TERecordProp m n t (TEPropAccess anchorExpr n t)
            | TRecordProp m n t _ _ <- baseProps
            , not (any (\(ERecordProp _ n' _ _) -> n' == n) props)
            ]
          allProps = inherited <> recProps
      -- T-Rec: the record being built gets its own annotation; the base's
      -- pending row is a bound too, since the new record still shares the
      -- base's fields.
      men <- mentionRow finalScope (Set.unions (map (fvTyped . terExpr) allProps))
      basePending' <- applyEffRowSubst finalScope basePending
      pending <- freshMetaRowM
      scopeProps <- subsumesEffRow finalScope propFxs pending
      scopeBase <- subsumesEffRow scopeProps basePending' pending
      finalScope' <- subsumesEffRow scopeBase men pending
      wrapInferResultWithCell $
        InferResult (TERecord (Just anchorExpr) allProps pending) propFxs finalScope'
    _ -> throwTypeCheckError $ RecordError "a record can only be built from another record, but this base is not one"

inferHandler :: Scope -> Types.Handler -> InferM TypedExpr
inferHandler scope handler = withNewLevel $
  -- 1. Получаем сигнатуру эффекта
  case handlerCons handler of
    EVar v ->
      throwTypeCheckError $
        HandlerError $
          T.concat ["`", tasteDisplay v, "` is an effect variable, not an effect, so it cannot be handled"]
    eff@(EffCons eff'@(ECons n effArgs)) -> do
      -- `Var`, `Read`, `Rebind` and `Cell` are not declarations: the checker
      -- adds them when a mutable binding is created, read or rebound, and no
      -- operation performs them.  A handler works by intercepting a performed
      -- operation, so there is nothing for it to intercept here, and saying so
      -- is better than "there is no effect named `Var`".
      when (n `Set.member` Eff.markerEffects) $
        throwTypeCheckError $ HandlerError $ T.concat [
            "`", n, "` is not an effect a handler can handle"
          , ": it marks a mutable binding, it has no operations to intercept"
          ]
      case Scope.findForeignEffect True scope n of
        Just _ -> throwTypeCheckError $ HandlerError $ T.concat [
            "the foreign effect `", n, "` cannot be handled by a Mårran handler"
          , ": its operations are performed by the runtime's native handler"
          ]
        Nothing -> pure ()
      EffDef _ params declaredOps _ _ _ <- case effectDeclaration scope n of
        Nothing -> throwTypeCheckErrorWithNotes
          (HandlerError $ "there is no effect named `" <> n <> "` in scope")
          (maybe [] pure (suggestionNote
            (Scope.effectNames scope <> nativeEffectNames) n))
        Just d -> pure d
      -- A parameterised effect is applied to as many arguments as it declares.
      -- `instantiateOps` would otherwise leave the parameters rigid, and the
      -- first operation call would report a unification failure against a
      -- variable the reader never wrote.
      when (length params /= length effArgs) $
        throwTypeCheckError $ HandlerError $ T.concat [
            "the effect `", n, "` declares ", T.pack (show (length params))
          , " type argument(s), but this handler supplies "
          , T.pack (show (length effArgs))
          ]
      -- A handler runs the clause of an operation it intercepts, and a
      -- declaration with no operations gives it no clause to run.  An `effect
      -- Empty end` written to mark a computation is therefore not handleable
      -- either, and the declaration is the place to say why.
      when (null declaredOps) $
        throwTypeCheckError $ HandlerError $ T.concat [
            "the effect `", n, "` declares no operations, so a handler has nothing to handle"
          , ": an operation is what a handler intercepts"
          ]
      let ops = instantiateOps params declaredOps effArgs
      let opNames = map fst ops
      -- 2. Создаём подскоуп с операциями
      let blockScope = enterScope scope

      scope' <-
        foldM
          (\sc (name, typ) -> do
            opT <- generalize sc $ TFunct typ
            pure $ Scope.bindLocal name opT (XVar name) Val sc
          )
          blockScope
          ops

      -- 3. Типизируем блок — операции видимы
      (blockStatements, blockExpr, blockFxs, blockScope') <-
        case handler of
          Types.Handler _ block _ _ -> do
            InferResult (stats, expr) fxs sc <- inferBlock scope' block
            pure (stats, expr, fxs, sc)

      blockT' <- typeOfTypedExprUnsafe blockExpr

      -- 4. Проверяем и типизируем handler clauses
      --
      --   The row of the body is removed of the handled effect, but its
      --   occurrences are still inference variables here: a recursive call
      --   instantiates `Loop[`T]` with a fresh argument and only unification
      --   binds it back to the enclosing `T`.  Comparing the unresolved row
      --   with the handled effect would therefore miss the occurrence and leave
      --   the effect in the handler's row.
      blockFxsResolved <- applyEffRowSubst blockScope' blockFxs
      (_handlerScope, handlerRow) <- removeHandledEffect blockScope' eff blockFxsResolved

      case handler of
        Types.Handler _ _ clauses _then -> do

          -- Проверяем дубликаты по именам операций,
          -- а не по полному содержимому HandlerClause.
          let clauseNames = map fst clauses
              missing = filter (`notElem` clauseNames) opNames
              extra = filter (`notElem` opNames) clauseNames

          when (length clauseNames /= length (nub clauseNames)) $
            throwTypeCheckError $ DuplicateDefinition "the same operation is handled twice"

          when (missing /= []) $
            throwTypeCheckError $
              HandlerError $ "this handler does not handle: " <> T.intercalate ", " missing

          when (extra /= []) $
            throwTypeCheckError $
              HandlerError $ "this handler handles operations that the effect does not declare: " <> T.intercalate ", " extra

          -- Обрабатываем операции в порядке их объявления,
          -- но находим соответствующую clause по имени.
          (typedClauses, finalScope) <-
            foldM
              (\(acc, sc) (name, opTyp) ->
                case find ((== name) . fst) clauses of
                  Nothing -> throwTypeCheckError $ HandlerError $ "this handler does not handle `" <> name <> "`"

                  Just (_, lam) -> do

                    -- opTyp = тип операции, например Int -> Int -> Int
                    -- Разворачиваем его до формы TFunct $ Funct args ret fxs
                    let opTyp' = TFunct opTyp

                        replaceRetWithBlockT :: Scope -> Typ -> TypeCheckM (Typ, Scope)
                        replaceRetWithBlockT sc' typ =
                          case typ of
                            TFunct (Funct i o fxs) -> do
                              (o', sc''') <-
                                replaceRetWithBlockT sc' o

                              pure (TFunct $ Funct i o' fxs, sc''')

                            _ ->
                              pure (blockT', sc')

                    (opTypForClause, opScopeForClause) <-
                      replaceRetWithBlockT sc opTyp'

                    case countResumeInLambda lam of

                      MultipleResume m -> throwTypeCheckError $ MultipleResumeError name m

                      OneResume -> do
                        -- Добавляем resume: retT -> blockT
                        let clauseScope = enterScope opScopeForClause
                        sc1 <- Scope.addHandler (HandlerSig eff ops) clauseScope
                        r' <-
                          case retTypeOf opTyp' of
                            Just r -> pure r
                            Nothing -> throwTypeCheckError $ HandlerError "the operation type is not a function, so it has no result to resume with"

                        t <- generalize sc1 $ TFunct $ Funct r' blockT' handlerRow
                        sc2 <- Scope.addBinding "resume" t (XVar "resume") Val sc1
                        -- Типизируем lambda, где resume уже известен
                        InferResult typedLambda _lamFxs sc3 <- inferLambda sc2 lam

                        -- The clause's own row is checked below against the
                        -- row of the whole handler, not against the latent row
                        -- of the operation: a clause of `Loop` may perform
                        -- `Loop` again (a recursive call, or `break` from
                        -- inside `continue`).  A fresh row variable keeps
                        -- 'unifyTypes' from forcing the clause to be pure.
                        freeRow <- freshMetaM
                        let lamFunct = Funct typedLambda.lArgT typedLambda.lRetT (RVar freeRow)
                            lamTyp = TFunct lamFunct

                        -- Проверяем совместимость с типом операции
                        sc4 <- unifyTypes sc3 lamTyp opTypForClause

                        pure (acc <> [(name, typedLambda, OneResume, countArgs lamFunct)], sc4)

                      NoResume -> do
                        -- Типизируем lambda без resume
                        let clauseScope = enterScope opScopeForClause

                        InferResult typedLam _lamFxs sc1 <-
                          inferLambda clauseScope lam

                        freeRow <- freshMetaM
                        let lamFunct = Funct typedLam.lArgT typedLam.lRetT (RVar freeRow)
                            lamTyp = TFunct lamFunct
                        -- Проверяем совместимость с типом операции
                        sc2 <- unifyTypes sc1 lamTyp opTypForClause
                        pure (acc <> [(name, typedLam, NoResume, countArgs lamFunct)], sc2)
              )
              ([], blockScope')
              ops

          -- 5. Типизируем then
          InferResult typedThen _thenFxs thenScope0 <-
            inferLambda finalScope _then

          -- The `then` clause receives the value of the body and produces the
          -- value of the whole handler expression, so both sides must agree
          -- with the body's type.  Without these unifications the clause could
          -- return a value of any type and its parameter could be used at any
          -- type; the handler is statically typed as the body, so the runtime
          -- would then carry a value that its type does not describe.
          thenScope1 <- unifyTypes thenScope0 typedThen.lArgT blockT'
          thenScope2 <- unifyTypes thenScope1 typedThen.lRetT blockT'

          -- A clause runs when its operation is performed, so its effects
          -- belong to the handler expression.  Checking them here against the
          -- *body's* row would reject every clause that does more than the
          -- body; the function's own declared row is the right bound, and it
          -- is checked once, at the end of the body.
          --
          -- `inferLambda` returns the empty evaluation row (T-Lam); the
          -- effects of running the clause are in its latent row.  The row of
          -- `then` was previously taken from the former, so a handler whose
          -- `then` read, rebound or created state reported none of it.
          thenRow <- applyEffRowSubst thenScope2 typedThen.lFxs
          clauseRows <- mapM
            (applyEffRowSubst thenScope2)
            [row | (_, lam, _, _) <- typedClauses, let row = lam.lFxs]
          let finalHandlerRow =
                Eff.unionEffRowsList (handlerRow : thenRow : clauseRows)

              typedHandler =
                TypedIR.Handler
                  eff'
                  (blockStatements, blockExpr)
                  typedClauses
                  typedThen

          wrapInferResultWithCell $
            InferResult
              (TypedIR.TEHandle typedHandler blockT')
              finalHandlerRow
              thenScope2

-- | Remove the effect a handler handles from the row of its body.
--
--   The occurrence in the body is matched by name and then unified with the
--   handled effect, not compared with it: @Loop[`T]@ in the signature and
--   @Loop[`m11]@ in a recursive call are the same effect only after @`m11@ has
--   been bound to @`T@.  A syntactic comparison leaves the effect in the
--   handler's row, so a recursive handler does not terminate its own effect.
removeHandledEffect :: Scope -> EffCons -> EffRow -> TypeCheckM (Scope, EffRow)
removeHandledEffect scope handled row = case handled of
  EVar _ -> pure (scope, Unify.removeConsFromRow handled row)
  EffCons (ECons name args) -> go scope row
    where
      go sc = \case
        RClosed cons -> do
          (sc', kept) <- foldM step (sc, []) cons
          pure (sc', RClosed kept)
        ROpen cons v -> do
          (sc', kept) <- foldM step (sc, []) cons
          pure (sc', ROpen kept v)
        r@(RVar _) -> pure (sc, r)

      step (sc, kept) cons@(EffCons (ECons name' args'))
        | name' == name = do
            sc' <- unifyTypeArgLists sc args' args
            pure (sc', kept)
        | otherwise = pure (sc, kept <> [cons])
      step (sc, kept) cons = pure (sc, kept <> [cons])

-- | Bind the operations of the effects named in a type's latent row.
--
--   A parameter such as @do () -> {Loop[`T]; ...Main} `T@ tells the caller that
--   its argument may perform @Loop@, so @break@ and @continue@ must be visible
--   while that argument is checked.  The effect is declared at the top level,
--   but its operations are only bound inside an `under` block, and the argument
--   is not inside one; the expected type is what licenses the names here.
withRowOperations :: Scope -> Typ -> TypeCheckM Scope
withRowOperations scope typ = do
  t <- applyTypeSubst scope typ
  case t of
    TFunct (Funct _ _ row) -> do
      row' <- applyEffRowSubst scope row
      fst <$> foldM addEffectOps (scope, Map.empty) (rowEffects row')
    _ -> pure scope
 where
  rowEffects = \case
    RClosed cs -> cs
    ROpen cs _ -> cs
    RVar _ -> []

  -- The second component remembers which effect declared each operation bound
  -- for this row.  Two effects of one row may declare the same operation name;
  -- binding the first silently and then running whichever handler is innermost
  -- would check the call against one effect and run it in the other, so the
  -- duplicate is reported here.
  addEffectOps (sc, seen) = \case
    EffCons (ECons name args) -> case effectDeclaration sc name of
      Nothing -> pure (sc, seen)
      Just (EffDef _ params ops _ _ _) ->
        foldM (bindOp name) (sc, seen) (instantiateOps params ops args)
    EVar _ -> pure (sc, seen)

  bindOp opEff (sc, seen) (opName, opTyp)
    | Just other <- Map.lookup opName seen
    , other /= opEff =
        throwTypeCheckError $ InferenceError $ T.concat
          [ "the operation `", opName, "` is provided by both effects `", other
          , "` and `", opEff, "`, so a use of it is ambiguous"
          ]
    | Scope.hasBinding False sc opName = pure (sc, Map.insert opName opEff seen)
    | otherwise = do
        opT <- generalize sc (TFunct opTyp)
        sc' <- Scope.addBinding opName opT (XVar opName) Val sc
        pure (sc', Map.insert opName opEff seen)

-- | Apply a callee to the arguments of one application spine.
--
--   `f a b` is two nested applications, but its arguments are read together:
--   a later argument may be what tells an earlier lambda what its parameter is.
--   `map {i = i@price} items` has no type for `i` until `items` says the
--   element is an `Item`, and a field access on an unknown type is an error.
--   So a bare lambda whose parameter type is still an inference variable waits
--   until the rest of the spine has settled it, and is then checked against
--   the type it must have ('checkExpr').
--
--   The arguments are otherwise checked left to right, exactly as before, and
--   each one is checked against the arrow the callee must have at that step:
--   the shape of the spine is fixed by the callee, the arguments only fill it
--   in.
inferApply :: Scope -> Expr -> Expr -> InferM TypedExpr
inferApply scope callee0 arg0 = do
  let (callee, args) = applicationSpine callee0 [arg0]

  InferResult calleeT calleeFxs calleeScope <- inferExpr scope callee
  calleeT' <- typeOfTypedExprIn calleeScope calleeT

  -- A callee whose type is already known and is not a function is an
  -- application error, not a unification error: reporting it as a failed
  -- unification would leak inference variables (`m6 -> { | `m8} `m7`) into
  -- a message about `n 2` where `n : Int`.
  calleeResolved0 <- applyTypeSubst calleeScope calleeT'
  case calleeResolved0 of
    TFunct _ -> pure ()
    TForall{} -> pure ()
    TVar{} -> pure ()
    other
      | XVar v <- callee
      , Just (ValueBinding _ _ _ _ _ True) <- Scope.findBindingWithRow True calleeScope v ->
          throwTypeCheckError $ ApplicationError $ T.concat [
              "`", v, "` is a constant, not a function; write `", v, "` without `()`"
            ]
      | otherwise -> throwTypeCheckError $ ApplicationError $ T.concat [
          "`", pretty callee, "` has type `", pretty other,
          "`, which is not a function, so it cannot be applied"
        ]

  -- One arrow per argument.  `chain` keeps the callee type of every step:
  -- each step is a call of its own, and the row it charges is the latent row of
  -- the arrow it used.
  (scope1, chain, inputs) <- foldM addStep (calleeScope, [calleeT'], []) args

  (scope2, slots, waiting, argFxs) <-
    foldM checkOne (scope1, [], [], Eff.empty) (zip3 [0 :: Int ..] args inputs)

  -- The lambdas that waited are read now, against the parameter type the other
  -- arguments have settled.
  (scope3, slots', lateFxs) <- foldM checkWaiting (scope2, slots, Eff.empty) waiting

  args' <- case sequence slots' of
    Just ts -> pure ts
    Nothing -> throwTypeCheckError $
      InferenceError "an application left an argument unchecked"

  -- T-App: every step of the spine is a call of its own, and each charges the
  -- latent row of the arrow it used.  The row is read after the arguments have
  -- been checked, because checking one may extend a row variable.  The callee's
  -- own row after unification is what the call charges, not the fresh one the
  -- step introduced: unifying two open rows binds the tail of the expected one
  -- to the difference and would lose the callee's effects.
  rows <- mapM (arrowRow scope3) (init chain)

  -- T-App (paper): @R₂ ∪ Men(Γ,t₂) ⊆ R@.  The row of every argument is
  -- charged right here -- it is part of 'finalFxs' -- so the call site already
  -- pays for it, and the parameter's latent row need not be widened to a bound
  -- of the *variable* an argument reads: for `line unit q`, where `unit` is a
  -- `var`, requiring `ρ_unit ∪ {Read} ⊆ {Read}` would close the variable's
  -- pending row and make the later `unit := ...` illegal.  What the callee must
  -- be able to pay for, though, is an argument it may force later, and that is
  -- exactly what 'unifyArgType' checks: if the argument is itself a delayed
  -- computation, its latent row is included in the parameter's arrow row.
  (finalFxs, scope4) <- foldM
    (\(acc, sc) part -> do
        (row, sc') <- joinCallRows sc acc part
        pure (row, sc'))
    (Eff.empty, scope3)
    (argFxs : lateFxs : calleeFxs : rows)

  -- An opaque alias outside its defining module has no structural equality:
  -- comparing it with `==` or `!=` would inspect the hidden representation.
  -- Inside the module the representation is visible and ordinary equality is
  -- allowed; a foreign handle is compared by identity, so it is not checked.
  case comparisonBuiltin scope calleeT of
    Just op -> do
      resolvedInputs <- mapM (applyTypeSubst scope4) inputs
      case firstHiddenOpaque scope4 resolvedInputs of
        Just name -> throwTypeCheckError $ TypeError $ T.concat [
            "`", op, "` cannot compare a value of the opaque type `", name,
            "` outside the module that defines it; use an equality function ",
            "exported by that module instead"
          ]
        Nothing -> pure ()
    Nothing -> pure ()

  -- A lambda can be read before a later argument fixes its parameter type:
  -- `compose {x = * x 2} {x = + x 1} 2` gives the first lambda an arrow whose
  -- input is still a variable.  Substitute once more with the scope the whole
  -- call settled on, so the stored lambda carries the type its reader can
  -- actually use.
  applied <- substituteTypedExpr scope4 (foldl TEApply calleeT args')

  pure $ InferResult
    applied
    finalFxs
    scope4
  where
    -- A foreign operation's tuple argument is a grouping of C arguments, not a
    -- pair value whose pending row promises how its components are evaluated.
    -- The component expressions may perform effects; they are charged at the
    -- call site like any other argument, so the pending row of the grouping
    -- does not restrict them (and neither does a nested grouping).
    foreignCall = case callee0 of
      XVar v -> case Scope.findOperations True scope v of
        [(effLocal, _, _)] ->
          case Scope.findForeignEffect True scope effLocal of
            Just _ -> True
            Nothing -> False
        _ -> False
      _ -> False

    arrowRow sc ct = do
      t <- applyTypeSubst sc ct
      case t of
        TFunct (Funct _ _ row) -> applyEffRowSubst sc row
        _ -> throwTypeCheckError $
          ApplicationError "the left side of an application is not a function"

    addStep (sc, cts, is) _ = do
      from <- freshMetaTypeM
      to <- freshMetaTypeM
      arrow <- TFunct . Funct from to . ROpen [] <$> freshMetaM
      sc' <- unifyTypes sc (last cts) arrow
      pure (sc', cts <> [to], is <> [from])

    checkOne (sc, slots, waiting, fxs) (i, arg, input) = do
      waits <- bareLambdaWaits sc arg input
      if waits
        then pure (sc, slots <> [Nothing], waiting <> [(i, arg, input)], fxs)
        else do
          -- T-App: the parameter's row names the effects the argument may
          -- perform, so their operations are in scope while it is checked.
          argScope <- withRowOperations sc input
          input' <- if foreignCall then openTupleRows sc input else pure input
          InferResult t afxs sc' <- checkExpr argScope input' arg
          (fxs', sc'') <- joinCallRows sc' fxs afxs
          pure (sc'', slots <> [Just t], waiting, fxs')

    openTupleRows sc t = do
      t' <- applyTypeSubst sc t
      case t' of
        TPair l r _ -> do
          l' <- openTupleRows sc l
          r' <- openTupleRows sc r
          pending <- freshMetaRowM
          pure (TPair l' r' pending)
        other -> pure other

    checkWaiting (sc, slots, fxs) (i, arg, input) = do
      argScope <- withRowOperations sc input
      InferResult t afxs sc' <- checkExpr argScope input arg
      (fxs', sc'') <- joinCallRows sc' fxs afxs
      pure (sc'', setAt i t slots, fxs')

    setAt i x xs = [ if j == i then Just x else y | (j, y) <- zip [0 ..] xs ]

-- | The name of a builtin structural comparison the callee denotes, when it
--   is still the native binding rather than a user declaration that shadows
--   it.
comparisonBuiltin :: Scope -> TypedExpr -> Maybe Text
comparisonBuiltin scope = go
  where
    go = \case
      TEXVar v _ -> case Scope.findBindingWithRow True scope v of
        Just (ValueBinding _ (NLambda (NativeLambdaSign n _ _ _)) _ _ _ _)
          | n == "==" || n == "!=" -> Just n
        _ -> Nothing
      TEParen _ -> Nothing
      TEAnnot inner _ -> go inner
      TECoerce inner _ _ -> go inner
      _ -> Nothing

-- | The first opaque type a value of this type would inspect on comparison,
--   when it is defined in another module.  Nested occurrences count: `==` on
--   an array or record of opaque values still reaches the representation.
firstHiddenOpaque :: Scope -> [Typ] -> Maybe Text
firstHiddenOpaque scope = listToMaybe . concatMap (check Set.empty Set.empty)
  where
    check seenO seenE = \case
      TOpaque m n args
        | m /= currentModule scope -> [n]
        | Set.member (m, n, args) seenO ->
            concatMap (check seenO seenE . typeArgToTyp) args
        | otherwise ->
            let seenO' = Set.insert (m, n, args) seenO
                inner = case Scope.findOpaque True scope m n of
                  Nothing -> []
                  Just def ->
                    let sub = zip (opaqueParams def) args
                        repr = substTypeArgs sub (opaqueRepr def)
                    in check seenO' seenE repr
            in concatMap (check seenO' seenE . typeArgToTyp) args <> inner
      TArray t _ -> check seenO seenE t
      TPair l r _ -> check seenO seenE l <> check seenO seenE r
      TFunct (Funct i o _) -> check seenO seenE i <> check seenO seenE o
      TRecord props _ -> concatMap (check seenO seenE . tTyp) props
      TEnum n args
        | Set.member (n, args) seenE ->
            concatMap (check seenO seenE . typeArgToTyp) args
        | otherwise ->
            let seenE' = Set.insert (n, args) seenE
                fields = case Scope.findEnum True scope n of
                  Nothing -> []
                  Just def ->
                    let sub = zip (enumParams def) args
                    in [ substTypeArgs sub ft
                       | c <- enumCases def, (_, _, ft) <- enumCaseFields c ]
            in concatMap (check seenO seenE' . typeArgToTyp) args
               <> concatMap (check seenO seenE') fields
      TForall _ _ _ _ _ body -> check seenO seenE body
      TForeign _ _ -> []
      _ -> []

-- | `f a b` as the callee and its arguments, in order.
applicationSpine :: Expr -> [Expr] -> (Expr, [Expr])
applicationSpine (Apply f a) acc = applicationSpine f (a : acc)
applicationSpine f acc = (f, acc)

-- | Does this argument have to wait for the ones after it?
--
--   Only a bare lambda can: every type it knows is the one the expectation
--   supplies, and its body cannot be read before the parameter's type is a
--   shape rather than a variable.  An annotated lambda and every other
--   expression carry their own type and are checked at once.
bareLambdaWaits :: Scope -> Expr -> Typ -> TypeCheckM Bool
bareLambdaWaits scope (XLambda lam) input
  | isBareLambda lam = unknownInput scope input
bareLambdaWaits _ _ _ = pure False

-- | A lambda that names no type of its own.
isBareLambda :: Types.Lambda -> Bool
isBareLambda lam = case (lam.lArgT, lam.lRetT, lam.lFxs) of
  (Nothing, Nothing, RClosed []) -> True
  _ -> False

-- | Is the type of the parameter still an inference variable?
--
--   A lambda can be checked against an arrow whose parameter is a metavariable
--   -- `map`'s `a -{r}-> b` is one -- but not against `a` alone: `i@price`
--   needs to know that `i` is a record.  The second case is the one a spine
--   waits on.
unknownInput :: Scope -> Typ -> TypeCheckM Bool
unknownInput scope typ = do
  t <- applyTypeSubst scope typ
  case t of
    TVar Meta{} -> pure True
    TFunct (Funct i _ _) -> do
      i' <- applyTypeSubst scope i
      pure $ case i' of
        TVar Meta{} -> True
        _ -> False
    _ -> pure False

-- | Check an expression against the type it must have.
--
--   Inferring first and unifying afterwards is wrong for a lambda: its body may
--   need the parameter's type to be readable at all.  A bare lambda checked
--   against an arrow is therefore read with the arrow's parameter and result in
--   scope -- the one place where the information flows from the expectation
--   into the expression -- and everything else falls back to inference
--   followed by the inclusion check of 'unifyArgType'.
checkExpr :: Scope -> Typ -> Expr -> InferM TypedExpr
checkExpr scope expected expr = do
  expectedT <- applyTypeSubst scope expected
  case (expr, expectedT) of
    (XLambda lam, TFunct (Funct i o fxs))
      | isBareLambda lam -> checkLambdaAgainst scope lam i o fxs
    _ -> do
      InferResult t fxs sc <- inferExpr scope expr
      t' <- typeOfTypedExprIn sc t
      -- T-App: the argument's row must be included in the parameter's latent
      -- row, not equal to it.
      sc' <- unifyArgType sc t' expected
      expectedResolved <- applyTypeSubst sc' expectedT
      t'' <- coerceExprTo sc' expectedResolved t
      pure (InferResult t'' fxs sc')

-- | A bare lambda read against the arrow it must have.
checkLambdaAgainst :: Scope -> Types.Lambda -> Typ -> Typ -> EffRow -> InferM TypedExpr
checkLambdaAgainst scope lam argT retT fxs =
  withErrorStack (EFIr $ IrFrame (pretty (XLambda lam)) (blockSpan lam.lBlock)) $ do
    -- Only the parameter and the result come from the expectation.  The row
    -- stays the lambda's own fresh variable and is related to the arrow's row
    -- by 'unifyArgType' at the end: binding the arrow's row to the body's
    -- effects here would commit a row two arguments may share before the other
    -- one has been read.
    InferResult lam' lamFxs sc0 <- inferLambda scope lam {
        Types.lArgT = Just argT, Types.lRetT = Just retT
      }
    let typed = TEXLambda lam'
    actual <- typeOfTypedExprIn sc0 typed
    sc' <- unifyArgType sc0 actual (TFunct (Funct argT retT fxs))
    pure (InferResult typed lamFxs sc')

inferLambda :: Scope -> Types.Lambda -> InferM TypedIR.Lambda
inferLambda scope lam = withNewLevel $ do
  let scope1 = enterScope scope
  argT' <- maybe freshMetaTypeM pure lam.lArgT
  retT' <- maybe freshMetaTypeM pure lam.lRetT

  -- T-Lam binds the parameter as (Val, T_1, R): forcing the argument costs
  -- whatever the arrow's latent row licenses, because at a call site the
  -- argument cell is created with exactly that row (W1 in the paper).  A use
  -- of the parameter inside the body therefore pays R, and the body's row must
  -- stay inside R.
  rowFxs <- if lam.lFxs == RClosed [] then ROpen [] <$> freshMetaM else pure lam.lFxs
  scope2 <- Scope.addBindingWithRow lam.lArg (monoScheme argT') (XVar lam.lArg) Val rowFxs scope1

  InferResult blockT blockFxs0 scope3 <- inferBlock scope2 lam.lBlock
  -- модель (T-Lam): упоминание переменной, несущей состояние, попадает в латентный ряд
  men <- mentionRow scope3 (Set.delete lam.lArg (fvTypedBlock blockT))
  blockT' <- typeOfTypedBlockIn scope3 blockT
  -- The annotated result type is a promise; an aggregate body with a smaller
  -- pending row keeps it.
  scope4 <- subsumesType scope3 blockT' retT'

  -- T-Lam: R' ∪ Men ⊆ R.  Inclusion, not equality: an annotated row may be
  -- wider than the body needs, and the parameter's pending row is that same R.
  -- The two are related to R separately: 'unionEffRows' can only name one row
  -- tail, so unioning first would drop the conditional `Read` of a mention
  -- whose type is not solved yet.
  scope5a <- subsumesEffRow scope4 blockFxs0 rowFxs
  scope5 <- subsumesEffRow scope5a men rowFxs
  fxs'' <- applyEffRowSubst scope5 rowFxs

  argT'' <- applyTypeSubst scope5 argT'
  retT'' <- applyTypeSubst scope5 retT'
  let (bodyStats, bodyExpr) = blockT
  bodyExpr' <- coerceExprTo scope5 retT'' bodyExpr

  -- A lambda that builds a value from one of its own type parameters consumes
  -- those parameters before its value argument.  The test is syntactic and
  -- uses the same variable identities the body writes in `with [T]`.
  let own = Set.fromList lam.lTvars
      isValue n = case Scope.findBindingWithRow True scope2 n of
        Just _ -> True
        Nothing -> False
      typeDirected =
        not (Set.null (Set.intersection own (usedRuntimeTypes isValue lam.lBlock)))

  pure $ InferResult
    (TypedIR.Lambda
      lam.lTvars
      lam.lEvars
      lam.lArg
      argT''
      retT''
      fxs''
      (bodyStats, bodyExpr')
      typeDirected)
    Eff.empty
    -- модель: лямбда открывает область, выход из неё сохраняет только подстановки
    (Scope.keepSubst scope5 scope)

instantiateTypeScheme :: Scope -> TypeScheme -> TypeCheckM (Typ, Scope)
instantiateTypeScheme scope scheme =
  (\(typ, _, scope') -> (typ, scope')) <$>
    instantiateTypeSchemeWithRow scope scheme Eff.empty

-- | Instantiate a scheme and, at the same time, a row that belongs to the
--   binding but is not part of its type (the pending row of a @val@ binding).
--   The row shares the scheme's row variables, so it has to be freshened with
--   the same mapping; otherwise a postponed effect would stay attached to the
--   definition-site variable after every use of a polymorphic binding.
instantiateTypeSchemeWithRow :: Scope -> TypeScheme -> EffRow -> TypeCheckM (Typ, EffRow, Scope)
instantiateTypeSchemeWithRow scope scheme extraRow =
  instantiateTypeSchemeExplicit scope scheme [] [] [] extraRow

-- | Instantiate a scheme, giving the first type, effect and row variables the
--   arguments written after `with` and freshening the rest.
--
--   The explicit arguments are not unified with fresh metas: a use such as
--   `id with [Int]` must know that the result is an `Int` before the argument
--   arrives, and `parse with [Int]` passes that very type to the interpreter.
--   A scheme may have more variables than the reader names; those stay
--   inferable, which is what makes `with` optional for an ordinary call.
instantiateTypeSchemeExplicit
  :: Scope -> TypeScheme -> [Typ] -> [EffCons] -> [EffRow] -> EffRow
  -> TypeCheckM (Typ, EffRow, Scope)
instantiateTypeSchemeExplicit scope scheme explicitTypes explicitEffects explicitRows extraRow = do
  let tvars = _ts scheme
      evars = _es scheme
      rvars = _rs scheme
      typ = _a scheme
      (exTvars, restTvars) = splitAt (length explicitTypes) tvars
      (exEvars, restEvars) = splitAt (length explicitEffects) evars
      (exRvars, restRvars) = splitAt (length explicitRows) rvars

  freshTypes <- mapM (const freshMetaM) restTvars
  freshEffects <- mapM (const freshMetaM) restEvars
  freshRows <- mapM (const freshMetaM) restRvars

  let typeMapping = Map.fromList $
        zip exTvars explicitTypes
          ++ [(tv, TVar mv) | (tv, mv) <- zip restTvars freshTypes]
      effMapping = Map.fromList $
        zip exEvars explicitEffects
          ++ [(ev, EVar mv) | (ev, mv) <- zip restEvars freshEffects]
      rowMapping = Map.fromList $
        zip exRvars explicitRows
          ++ [(rv, RVar mv) | (rv, mv) <- zip restRvars freshRows]

      scope' = scope {
        typeSubst = Map.union typeMapping scope.typeSubst,
        effSubst = Map.union effMapping scope.effSubst,
        rowSubst = Map.union rowMapping scope.rowSubst
      }

  -- The lacks constraints of the scheme travel to the argument the reader
  -- supplied, exactly as they travel to a fresh variable.
  scopeR1 <- foldM
    (\sc (old, row) ->
      maybe (pure sc) (addRowLacksToRow sc row) (Map.lookup old (_rowLacks scheme)))
    scope'
    (zip exRvars explicitRows)

  scopeR2 <- foldM
    (\sc (old, new) ->
      case Map.lookup old (_rowLacks scheme) of
        Nothing -> pure sc
        Just forbidden -> addRowLacks sc new forbidden)
    scopeR1
    (zip restRvars freshRows)

  scopeE1 <- foldM
    (\sc (old, fx) ->
      maybe (pure sc) (addRowLacksToRow sc (RClosed [fx])) (Map.lookup old (_effLacks scheme)))
    scopeR2
    (zip exEvars explicitEffects)

  scopeE2 <- foldM
    (\sc (old, new) ->
      case Map.lookup old (_effLacks scheme) of
        Nothing -> pure sc
        Just forbidden -> addEffLacks sc new forbidden)
    scopeE1
    (zip restEvars freshEffects)

  typ' <- applyTypeSubst scopeE2 typ
  row' <- applyEffRowSubst scopeE2 extraRow

  pure (typ', row', scopeE2)

inferBlock :: Scope -> Types.Block -> InferM TypedIR.Block
inferBlock outer (stats, expr) = withNewLevel $ do
  -- модель (E-Block): блок открывает область видимости;
  -- привязки блока не видны снаружи, подстановки сохраняются
  let scope = enterScope outer
  (scopeAfterStats, statFxs, stats') <- foldM (\(sc, accFxs, accStats) stat -> do
      InferResult stat' fxs sc' <- inferStat sc stat
      pure (sc', Eff.unionEffRows accFxs fxs, accStats <> [stat'])
    ) (scope, Eff.empty, []) stats
  InferResult exprT exprFxs scope' <- inferExpr scopeAfterStats expr
  -- модель (T-Block): Cell, если локальный var достижим из результата блока (состояние
  -- уходит наружу, например в замыкании); иначе Var, если var есть; иначе ничего
  exprTyp <- typeOfTypedExprIn scope' exprT
  -- The result's type decides whether the block can carry state out at all.
  -- An enum is nominal, so its fields are not in the type: they are looked up
  -- in the declaration, which is why this question has to be asked inside the
  -- checker rather than by a pure function on `Typ`.
  holdsState <- canHoldStateIn scope' exprTyp
  let varNames = [n | TypedIR.Bind _ Var n _ <- stats']
      escapes = holdsState && any (`Set.member` reachNames stats' exprT) varNames
      phi
        | null varNames = Eff.empty
        | escapes = Eff.closedOfFlat "Cell"
        | otherwise = Eff.closedOfFlat "Var"
  pure $ InferResult
    (stats', exprT)
    (Eff.unionEffRows phi $ Eff.unionEffRows statFxs exprFxs)
    (Scope.keepSubst scope' outer)

inferStat :: Scope -> Types.Stat -> InferM TypedIR.Stat
inferStat scope stat = do
  res <- inferStatNode scope stat
  -- The statement's own span wins over the span of its right-hand side: an
  -- error about the statement should point at the statement.
  let InferResult st' fxs sc' = res
  pure $ InferResult (atTypedStatSpan (statSpan stat) st') fxs sc'

inferStatNode :: Scope -> Types.Stat -> InferM TypedIR.Stat
inferStatNode scope stat =
  withErrorStack (EFIr $ IrFrame (pretty stat) (statSpan stat)) $ case stat of
  Types.Expr e -> do
    InferResult e' fxs scope' <- inferExpr scope e
    pure $ InferResult
      (TypedIR.Expr e')
      fxs
      scope'
  Types.Bind isRec m n typOpt e -> do
    when (Scope.hasBinding False scope n) $
      throwTypeCheckError $ SameScopeBindingShadowing n

    when (isRec && m /= Val) $
      throwTypeCheckError $ InferenceError "`rec` can only be used with `val` or `let`"

    -- The annotation no longer signals recursion.  For one release, an
    -- annotated `val` that mentions itself without `rec` reports how to
    -- migrate instead of silently reading an outer binding or failing as an
    -- undefined name.
    if not isRec
      then case (m, typOpt) of
        (Val, Just _) | freeOccurs n e -> migrationError "val" n
        _ -> pure ()
      else pure ()

    let recursive = isRec && freeOccurs n e
        selfNames = if recursive then Set.singleton n else Set.empty
    recMeta <- if recursive then Just <$> freshMetaTypeM else pure Nothing

    -- 1. Infer expr
    -- A recursive right-hand side sees the name at a fresh metavariable; the
    -- annotation fixes that metavariable's type below.  The placeholder is
    -- removed from the scope before the binding is added, so only the
    -- substitutions the right-hand side produced survive.
    let rhsScope = case recMeta of
          Just t -> Scope.bindLocalWithRow n (monoScheme t) (XVar n) Val Eff.empty scope
          Nothing -> scope
    InferResult inferredTypedExpr inferredFxs scope1raw <- inferExpr rhsScope e
    let scope1 = case recMeta of
          Just _ -> Scope.keepSubst scope1raw scope
          Nothing -> scope1raw
    inferredTyp <- typeOfTypedExprUnsafe inferredTypedExpr

    -- 2. Prepare binding
    (exprForBinding, typForBinding, fxsForBinding, bindingRow, scope2) <-
      case m of
        Imm -> do
          let frozenExpr = freeze inferredTypedExpr

          -- The snapshot copies the current values of the free variables.  A
          -- later assignment may extend their pending rows, so freezing must
          -- not constrain those rows (see 'environmentRowVars'); otherwise
          -- `var x = 5; imm y = ... x ...; x := + x 1` would be rejected.
          excluded <- environmentRowVars scope1

          -- Freeze the inferred type, including latent function effects.
          inferredTyp' <- applyTypeSubst scope1 inferredTyp

          -- Freezing rewrites the `var` bindings of the code it captures into
          -- `val`, so the only storage a frozen function can still create is
          -- the `var` field of a constructor: a constructor is a native and is
          -- not rewritten.  Such a function would allocate on every call while
          -- its frozen row promises nothing.  A value built before the
          -- snapshot is a different matter: 'freezeCell' copies it.
          when (mentionsVarCtor scope1 inferredTypedExpr && isFunctionTyp inferredTyp') $
            throwTypeCheckError $ TypeError $ T.concat [
                "a snapshot cannot hold a function that applies a constructor ",
                "with a `var` field: the constructor allocates storage each ",
                "time it is applied"
              ]

          checkSnapshotEnums scope1 (fvTyped inferredTypedExpr)
          (scope', frozenTyp) <- freezeTypExcept excluded scope1 inferredTyp'

          -- Remove explicit mutation effects and constrain the remaining
          -- effect variables and row tails that belong to the frozen value.
          inferredFxs' <- applyEffRowSubst scope' inferredFxs
          (scope'', frozenFxs) <- freezeRowMutInExcept excluded scope' inferredFxs'

          -- The snapshot itself reads the state of captured variables.  The
          -- frozen binding itself no longer reads anything, so its pending
          -- row is the frozen row, not the row of the snapshot statement.
          men <- mentionRow scope'' (fvTyped inferredTypedExpr)
          (bindingFxs, scopeFrozen) <- combineRows scope'' frozenFxs men
          pure (frozenExpr, frozenTyp, bindingFxs, frozenFxs, scopeFrozen)
        Val -> do
          -- T-ValBind: the binding remembers what forcing its thunk may do.
          -- It is not paid here; every use of the name pays it (T-Var).
          -- A recursive name is a pending row of its own, not an outer one:
          -- the self-occurrence must not charge the shadowed binding.
          men <- mentionRow scope1 (Set.difference (fvTyped inferredTypedExpr) selfNames)
          (bindingFxs, scopeVal) <- combineRows scope1 inferredFxs men
          pure (inferredTypedExpr, inferredTyp, inferredFxs, bindingFxs, scopeVal)
        Var -> do
          -- T-VarBind: the row variable bounds the declaration and every
          -- later assignment.  It starts open so that a rebinding may extend
          -- it; the declaration itself only adds a lower bound.
          men <- mentionRow scope1 (fvTyped inferredTypedExpr)
          rho <- ROpen [] <$> freshMetaM
          scopeVar <- subsumesEffRow scope1 inferredFxs rho
          scope' <- subsumesEffRow scopeVar men rho
          pure (inferredTypedExpr, inferredTyp, inferredFxs, rho, scope')

    -- 3. Handle annotation
    (expectedTyp, schemeForScope, scope3) <-
      case typOpt of
        Just anno -> do
          let scheme = monoScheme anno
          (annoInst, scope') <- instantiateTypeScheme scope2 scheme
          -- An annotation on an aggregate is an upper bound, just as it is in
          -- the return type of a function.
          scope'' <- subsumesType scope' typForBinding annoInst
          (annoInst, , scope'') <$> generalize scope'' anno

        Nothing -> do
          typForBinding' <- applyTypeSubst scope2 typForBinding
          pure (typForBinding', monoScheme typForBinding', scope2)

    -- 4. Unification
    scope4 <-
      if isNothing typOpt
        then unifyTypes scope3 typForBinding expectedTyp
        else pure scope3
    -- The recursive placeholder has to end up as the annotated type, not just
    -- as whatever each recursive use inferred: only then does a recursive call
    -- pay the effect row the binding declares.
    scope4' <- case recMeta of
      Just placeholder -> unifyTypes scope4 placeholder expectedTyp
      Nothing -> pure scope4
    expectedResolved <- applyTypeSubst scope4' expectedTyp
    exprForBinding' <- coerceExprTo scope4' expectedResolved exprForBinding

    -- 5. Generalize (only for val/imm)
    finalScheme0 <-
      if m /= Var
        then generalize scope4' schemeForScope._a
        else pure schemeForScope

    -- A lambda's explicit type parameters are bound tastes, not inference
    -- metas, so `generalize` leaves them out.  They belong to the value the
    -- binding stores: every use has to instantiate them, and `with [T]` on
    -- such a use must find them in the scheme.
    let finalScheme =
          if m /= Var then addLambdaTypeParams exprForBinding' finalScheme0
          else finalScheme0

    -- 6. Add binding to Scope
    scope5 <- Scope.addBindingWithTypeDirected
      n
      finalScheme
      (XVar n)
      m
      (typedValueIsTypeDirected scope4' exprForBinding')
      bindingRow
      scope4'

    -- 7. Final effects
    let finalFxs = fxsForBinding

    pure $
      InferResult
        (TypedIR.Bind isRec m n exprForBinding')
        finalFxs
        scope5
  Types.Assign n path e -> do
    (scheme, mut, pending) <- case Scope.findBindingWithRow True scope n of
      Nothing -> throwTypeCheckErrorWithNotes (UndefinedVariable n)
        (valueNotes scope [] n)
      Just (ValueBinding scheme _ mut' row _ _) -> pure (scheme, mut', row)
    (varT, pending', scope') <- instantiateTypeSchemeWithRow scope scheme pending
    -- A plain `x := e` rebinds `x` without reading it (T-Rebind).  A path
    -- assignment has to reach the record first, so the name and the fields on
    -- the way are read like any other use: their pending row is charged, and a
    -- `var` one costs `Read`.
    (scopeW, fieldT, fieldMut, walkedFxs) <- case path of
      [] -> pure (scope', varT, mut, Eff.empty)
      _ -> walkAssignmentPath scope' varT path
            (Eff.unionEffRows pending' (readIfVar mut))
    when (fieldMut /= Var) $ throwTypeCheckError $
      ImmutableVariableAssignment (prettyPath n path)
    InferResult eT eFxs scope'' <- inferExpr scopeW e
    eT' <- typeOfTypedExprUnsafe eT
    -- T-Rebind: the right-hand side is delayed, so its row and its mention row
    -- must fit into the row that will run it.  For `x := e` that is the pending
    -- row of the variable, which a `var` binding leaves open and grows with
    -- every assignment.  For `r@a := e` it is the row the walk already paid: the
    -- right-hand side runs against the copies the walk made, so reaching the
    -- field -- the owner's pending row, `Read` for the `var` fields on the way
    -- and whatever forcing the record itself costs -- is a cost of the
    -- assignment, not of the delayed value.  That is why `+ r@a 1` needs no
    -- annotation on `r` beyond what reaching the field already required.
    men <- mentionRow scope'' (fvTyped eT)
    let allowed = if null path then pending' else walkedFxs
    scopeE <- subsumesEffRow scope'' eFxs allowed
    scopeRow <- subsumesEffRow scopeE men allowed
    let finalFxs = Eff.unionEffRows
          (Eff.unionEffRows eFxs walkedFxs)
          (Eff.closedOfFlat "Rebind")
    scopeU <- unifyTypes scopeRow fieldT eT'
    fieldT' <- applyTypeSubst scopeU fieldT
    eT'' <- coerceExprTo scopeU fieldT' eT
    pure $ InferResult (TypedIR.Rebind n path eT'') finalFxs scopeU

-- | Walk the fields of a path assignment and return the slot that is written:
--   its type, its mutability and the row the walk costs.
--
--   Every field on the way is read, so each step charges the pending row of the
--   record and, for a `var` field, `Read`.  The assigned field itself is written
--   without being read, just as `x := e` does not read `x`; the row therefore
--   ends with the pending row of the record that owns it, because that is what
--   forces the field the right-hand side is about to replace.
walkAssignmentPath :: Scope -> Typ -> [Text] -> EffRow -> TypeCheckM (Scope, Typ, Mutability, EffRow)
walkAssignmentPath scope typ names fxs = case names of
  [] -> throwTypeCheckError $ InferenceError "internal error: an empty assignment path"
  [field] -> do
    (scope', pending, prop) <- fieldSlot scope typ field
    pure (scope', tTyp prop, tMut prop, Eff.unionEffRows fxs pending)
  (field : rest) -> do
    (scope', pending, prop) <- fieldSlot scope typ field
    walkAssignmentPath scope' (tTyp prop) rest
      (Eff.unionEffRows (Eff.unionEffRows fxs pending) (readIfVar (tMut prop)))

-- | Resolve one field of a record type: the substituted scope, the record's
--   pending row and the field itself.
fieldSlot :: Scope -> Typ -> Text -> TypeCheckM (Scope, EffRow, TRecordProp)
fieldSlot scope typ field = do
  typ' <- resolveOpaqueType scope typ
  case typ' of
    TRecord props pending -> do
      pending' <- applyEffRowSubst scope pending
      case find ((field ==) . tName) props of
        Just prop -> pure (scope, pending', prop)
        Nothing -> throwTypeCheckErrorWithNotes
          (RecordError $ "this record has no field `" <> field <> "`")
          (maybe [] pure (suggestionNote (map tName props) field))
    _ -> throwTypeCheckError $ RecordError $ T.pack
      $ printf "cannot assign to the field `%s` of a value of type `%s`; only records have fields"
          field (pretty typ')

readIfVar :: Mutability -> EffRow
readIfVar m = if m == Var then Eff.closedOfFlat "Read" else Eff.empty

-- | @r@a@b@ for diagnostics: the name and every field, in the spelling the
--   program used.
prettyPath :: Text -> [Text] -> Text
prettyPath n path = T.concat [n, T.concat (map (T.append "@") path)]

generalize :: Scope -> Typ -> TypeCheckM TypeScheme
generalize scope typ = do
  currentLevel' <- use currentLevel

  -- Сначала полностью разрешаем подстановки.
  typ' <- applyTypeSubst scope typ

  let isGeneralizable (Meta _ _ lvl) = lvl > currentLevel' || lvl == -1
      isGeneralizable _ = False

      allTvars = collectTvarsFromType [] typ'
      allEvars = collectEvarsFromType [] typ'
      allRvars = collectRvarsFromType [] typ'

      tvars = filter isGeneralizable allTvars
      evars = filter isGeneralizable allEvars
      rvars = filter isGeneralizable allRvars

      generalizedRows = Map.filterWithKey (\k _ -> k `elem` rvars) scope.rowLacks
      generalizedEffects = Map.filterWithKey (\k _ -> k `elem` evars) scope.effLacks

  pure Scheme {
    _ts = tvars,
    _es = evars,
    _rs = rvars,
    _rowLacks = generalizedRows,
    _effLacks = generalizedEffects,
    _a = typ'
  }

collectTvarsFromType :: [Taste] -> Typ -> [Taste]
collectTvarsFromType except typ =
  uniqPreserveOrder $ case typ of
    TArray t r -> collectTvarsFromType except t <> collectTvarsFromEffRow except r
    TPair l r fx ->
      collectTvarsFromType except l
        <> collectTvarsFromType except r
        <> collectTvarsFromEffRow except fx
    TFunct (Funct i o fxs) ->
      collectTvarsFromType except i
      <> collectTvarsFromType except o
      <> collectTvarsFromEffRow except fxs
    TForall vars _ _ _ _ t -> collectTvarsFromType (uniqPreserveOrder $ vars <> except) t
    TRecord props fx ->
      concatMap (collectTvarsFromType except . tTyp) props
        <> collectTvarsFromEffRow except fx
    TEnum _ args -> concatMap (collectTvarsFromTypeArg except) args
    TOpaque _ _ args -> concatMap (collectTvarsFromTypeArg except) args
    TVar v -> ([v | v `notElem` except])
    _ -> []

collectTvarsFromTypeArg :: [Taste] -> TypeArg -> [Taste]
collectTvarsFromTypeArg except typ =
  uniqPreserveOrder $ case typ of
    TAArray t -> collectTvarsFromTypeArg except t
    TAPair l r -> collectTvarsFromTypeArg except l <> collectTvarsFromTypeArg except r
    TAFunct i o -> collectTvarsFromTypeArg except i <> collectTvarsFromTypeArg except o
    TARecord props -> concatMap (collectTvarsFromTypeArg except . taTypeArg) props
    TAEnum _ args -> concatMap (collectTvarsFromTypeArg except) args
    TAOpaque _ _ args -> concatMap (collectTvarsFromTypeArg except) args
    TAVar v -> ([v | v `notElem` except])
    _ -> []

collectTvarsFromEffRow :: [Taste] -> EffRow -> [Taste]
collectTvarsFromEffRow except fx =
  uniqPreserveOrder $ case fx of
    RVar _ -> []
    RClosed cons -> concatMap (collectTvarsFromEffCons except) cons
    ROpen cons _ -> concatMap (collectTvarsFromEffCons except) cons

collectTvarsFromEffCons :: [Taste] -> EffCons -> [Taste]
collectTvarsFromEffCons except e =
  uniqPreserveOrder $ case e of
    EffCons (ECons _ ts) -> concatMap (collectTvarsFromTypeArg except) ts
    EVar _ -> []

collectEvarsFromType :: [Taste] -> Typ -> [Taste]
collectEvarsFromType except typ =
  uniqPreserveOrder $ case typ of
    TArray t r -> collectEvarsFromType except t <> collectEvarsFromEffRow except r
    TPair l r fx ->
      collectEvarsFromType except l
        <> collectEvarsFromType except r
        <> collectEvarsFromEffRow except fx
    TFunct (Funct i o fxs) -> collectEvarsFromType except i <> collectEvarsFromType except o <> collectEvarsFromEffRow except fxs
    TForall _ fxs _ _ _ t -> collectEvarsFromType (uniqPreserveOrder $ fxs <> except) t
    TRecord props fx ->
      concatMap (collectEvarsFromType except . tTyp) props
        <> collectEvarsFromEffRow except fx
    TEnum _ args -> concatMap (collectEvarsFromTypeArg except) args
    TOpaque _ _ args -> concatMap (collectEvarsFromTypeArg except) args
    _ -> []

collectEvarsFromTypeArg :: [Taste] -> TypeArg -> [Taste]
collectEvarsFromTypeArg except typ =
  uniqPreserveOrder $ case typ of
    TAArray t -> collectEvarsFromTypeArg except t
    TAPair l r -> collectEvarsFromTypeArg except l <> collectEvarsFromTypeArg except r
    TAFunct i o -> collectEvarsFromTypeArg except i <> collectEvarsFromTypeArg except o
    TARecord props -> concatMap (collectEvarsFromTypeArg except . taTypeArg) props
    TAEnum _ args -> concatMap (collectEvarsFromTypeArg except) args
    TAOpaque _ _ args -> concatMap (collectEvarsFromTypeArg except) args
    _ -> []

collectEvarsFromEffRow :: [Taste] -> EffRow -> [Taste]
collectEvarsFromEffRow except fx =
  uniqPreserveOrder $ case fx of
    RVar _ -> []
    RClosed cons -> concatMap (collectEvarsFromEffCons except) cons
    ROpen cons _ -> concatMap (collectEvarsFromEffCons except) cons

collectEvarsFromEffCons :: [Taste] -> EffCons -> [Taste]
collectEvarsFromEffCons except e =
  uniqPreserveOrder $ case e of
    EVar t -> [t | t `notElem` except]
    EffCons _ -> []

collectRvarsFromType :: [Taste] -> Typ -> [Taste]
collectRvarsFromType except typ =
  uniqPreserveOrder $ case typ of
    TArray t r ->
      collectRvarsFromType except t <> collectRvarsFromEffRow except r
    TPair l r fx ->
      collectRvarsFromType except l
        <> collectRvarsFromType except r
        <> collectRvarsFromEffRow except fx
    TFunct (Funct i o fxs) ->
      concatMap (collectRvarsFromType except) [i, o] <>
      collectRvarsFromEffRow except fxs
    TForall _ _ rows _ _ t -> collectRvarsFromType (uniqPreserveOrder $ rows <> except) t
    TRecord props fx ->
      concatMap (collectRvarsFromType except . tTyp) props
        <> collectRvarsFromEffRow except fx
    TEnum _ args -> concatMap (collectRvarsFromTypeArg except) args
    TOpaque _ _ args -> concatMap (collectRvarsFromTypeArg except) args
    _ -> []

collectRvarsFromTypeArg :: [Taste] -> TypeArg -> [Taste]
collectRvarsFromTypeArg except typ =
  uniqPreserveOrder $ case typ of
    TAArray t -> collectRvarsFromTypeArg except t
    TAPair l r -> collectRvarsFromTypeArg except l <> collectRvarsFromTypeArg except r
    TAFunct i o -> collectRvarsFromTypeArg except i <> collectRvarsFromTypeArg except o
    TARecord props -> concatMap (collectRvarsFromTypeArg except . taTypeArg) props
    TAEnum _ args -> concatMap (collectRvarsFromTypeArg except) args
    TAOpaque _ _ args -> concatMap (collectRvarsFromTypeArg except) args
    _ -> []

collectRvarsFromEffRow :: [Taste] -> EffRow -> [Taste]
collectRvarsFromEffRow except fx =
  uniqPreserveOrder $ case fx of
    RVar v -> [v | v `notElem` except]
    ROpen _ v -> [v | v `notElem` except]
    _ -> []

-- | Свободные переменные типизированного выражения (для анализа выхода состояния из блока).
--   Привязки let учитываются консервативно (не вычитаются).
-- | Тип несёт изменяемое состояние (модель: St_T): var-поле записи, латентный ряд стрелки
--   с Read/Rebind, pending row агрегата с Read/Rebind или хвост ряда, не обобщённый схемой
--   (неизвестные эффекты).
--   У стрелки учитывается только её собственный ряд, а не тип результата: функция,
--   которая создаёт состояние (make), само состояние не держит.
bearsState :: Scope -> Typ -> Maybe Bool
bearsState scope = go Set.empty Set.empty
  where
    go seenO seenE = \case
      t@(TOpaque m n _)
        | m == currentModule scope
        , not (Set.member (m, n) seenO)
        , let expanded = expandLocalOpaque scope t
        , expanded /= t ->
            go (Set.insert (m, n) seenO) seenE expanded
        | otherwise -> Just False
      TArray t r -> combine [go seenO seenE t, Just (effRowBearsState r)]
      TPair l r fx -> combine [go seenO seenE l, go seenO seenE r, Just (effRowBearsState fx)]
      TFunct (Funct _ _ row) -> Just (effRowBearsState row)
      TRecord props fx
        | any ((== Var) . tMut) props -> Just True
        | otherwise ->
            combine (map (go seenO seenE . tTyp) props <> [Just (effRowBearsState fx)])
      -- An enumeration's fields come from its declaration with the type
      -- arguments substituted.  A `var` field always carries state, and a
      -- field whose type carries state makes the enumeration carry it too.
      -- Recursion terminates by not expanding an enumeration already seen: a
      -- cycle with no `var` field anywhere holds no cell.
      TEnum n args
        | Set.member n seenE -> Just False
        | otherwise -> case Scope.findEnum True scope n of
            Nothing -> Just True
            Just def ->
              let su = zip (enumParams def) args
                  fields =
                    [ (m, substTypeArgs su ft)
                    | c <- enumCases def
                    , (m, _, ft) <- enumCaseFields c
                    ]
              in if any (\(m, _) -> m == Var) fields
                   then Just True
                   else combine (map (go seenO (Set.insert n seenE) . snd) fields)
      -- An inference variable may still be instantiated with a type that
      -- carries state, so the answer is not known yet.  A rigid variable
      -- (bound by a signature, or a skolem) cannot: nothing can make it a
      -- state type, so it does not make its user perform `Read`.
      TVar Meta{} -> Nothing
      TVar _ -> Just False
      _ -> Just False

    combine :: [Maybe Bool] -> Maybe Bool
    combine xs
      | any (== Just True) xs = Just True
      | any (== Nothing) xs = Nothing
      | otherwise = Just False

-- | The final answer: a variable that is still unresolved when the enclosing
--   declaration is closed is polymorphic or dead, and a type parameter cannot
--   be a state type.  This matches the rule for rigid variables above.
bearsStateFinal :: Scope -> Typ -> Bool
bearsStateFinal scope = fromMaybe False . bearsState scope

-- | Does this row name a read or a rebind?
--
--   Only an explicit effect counts.  An unresolved tail is not evidence: a
--   parameter's pending row *is* the latent row of the arrow being inferred
--   (T-Lam), so reading openness as "may still become Read" would make every
--   parameter of every lambda state-bearing on its own account, and a pure
--   `{(n) = + n 1}` would be forced to declare `Read`.  A row that a later
--   assignment extends belongs to a @var@ binding, which is already
--   state-bearing through its mutability.
effRowBearsState :: EffRow -> Bool
effRowBearsState = \case
  RClosed cs -> any isUse cs
  ROpen cs _ -> any isUse cs
  RVar _ -> False
  where
    isUse = \case
      EffCons (ECons n _) -> n == "Read" || n == "Rebind"
      _ -> False

-- | Выражение не создаёт и не меняет состояние: freeze на нём тождествен
--   (нет var-операторов, присваиваний и var-полей)
isFrozenExpr :: TypedExpr -> Bool
isFrozenExpr = \case
  TEArray _ _ es -> all isFrozenExpr es
  TEPair _ l r -> isFrozenExpr l && isFrozenExpr r
  TERange _ s st b -> all isFrozenExpr [s, st, b]
  TEArraySpread _ _ es -> all entryFrozen es
    where
      entryFrozen (TAEElem e) = isFrozenExpr e
      entryFrozen (TAESpread e) = isFrozenExpr e
  TEComprehension gens element _ ->
    all genFrozen gens && isFrozenExpr element
    where
      genFrozen (TComprehensionGenerator _ source guard) =
        isFrozenExpr source && maybe True isFrozenExpr guard
  TEXLambda lam -> isFrozenBlock lam.lBlock
  TEApply f x -> isFrozenExpr f && isFrozenExpr x
  TERecord me props _ ->
    maybe True isFrozenExpr me
      && all (\(TERecordProp m _ _ e) -> m /= Var && isFrozenExpr e) props
  TEHandle (TypedIR.Handler _ block clauses mlam) _ ->
    isFrozenBlock block && isFrozenBlock mlam.lBlock
      && all (\(_, l, _, _) -> isFrozenBlock l.lBlock) clauses
  TEParen b -> isFrozenBlock b
  TEResume e _ -> isFrozenExpr e
  TELet _ bound body -> isFrozenExpr bound && isFrozenExpr body
  TEUsing _ acquire body _ -> isFrozenExpr acquire && isFrozenExpr body
  TEPropAccess e _ _ -> isFrozenExpr e
  TEIfElse p t f -> isFrozenExpr p && isFrozenExpr t && isFrozenExpr f
  TEAnnot e _ -> isFrozenExpr e
  TECoerce e _ _ -> isFrozenExpr e
  TEWith e _ _ -> isFrozenExpr e
  TEMatch e _ cs ->
    isFrozenExpr e && all clauseFrozen cs
  _ -> True
  where
    clauseFrozen (TMatchClause ps g b) =
      all patternFrozen ps && maybe True isFrozenExpr g && isFrozenBlock b

    patternFrozen (MkTPattern _ node) = case node of
      TPValue e -> isFrozenExpr e
      TPArray ps t -> all patternFrozen ps && maybe True patternFrozen t
      TPTuple ps -> all patternFrozen ps
      TPCon _ ps -> all patternFrozen ps
      TPRecord fs _ -> all (\(_, _, _, p) -> patternFrozen p) fs
      TPAs p _ _ _ -> patternFrozen p
      TPCast p _ -> patternFrozen p
      TPStarts l r -> patternFrozen l && patternFrozen r
      TPEnds l r -> patternFrozen l && patternFrozen r
      _ -> True

isFrozenBlock :: TypedIR.Block -> Bool
isFrozenBlock (stats, expr) = all stat stats && isFrozenExpr expr
  where
    stat = \case
      TypedIR.Bind _ m _ e -> m /= Var && isFrozenExpr e
      TypedIR.Rebind _ _ _ -> False
      TypedIR.Expr e -> isFrozenExpr e

-- | How a mention of a name counts.
data MentionClass
  = MentionState
  | MentionPure
  -- | The binding's type still contains an inference variable: carry the
  --   answer to the end of the declaration.
  | MentionUnknown Mutability Typ EffRow

classifyMention :: Scope -> Text -> TypeCheckM MentionClass
classifyMention scope n =
  case Scope.findBindingWithRow True scope n of
    Nothing -> pure MentionPure
    Just (ValueBinding (Scheme _ _ _ _ _ t) _ mut row _ _)
      | mut == Var -> pure MentionState
      | otherwise -> do
          row' <- applyEffRowSubst scope row
          if effRowBearsState row'
            then pure MentionState
            else do
              t' <- applyTypeSubst scope t
              pure $ case bearsState scope t' of
                Just True -> MentionState
                Just False -> MentionPure
                Nothing -> MentionUnknown mut t row

-- | Упоминание (модель: Men): Read, если среди переменных есть несущая состояние.
--   Снимок такой переменной прочитал бы изменяемое состояние, даже если переменная
--   только упомянута и не используется.
--
--   A binding whose type is not solved yet gets a conditional `Read` instead
--   of a definite one: the row variable is queued in 'readObligations' and
--   decided by 'flushReadObligations' once the declaration is closed.
mentionRow :: Scope -> Set.Set Text -> TypeCheckM EffRow
mentionRow scope names = do
  classes <- mapM (classifyMention scope) (Set.toList names)
  let definite = any (\case MentionState -> True; _ -> False) classes
      unknown = [ (m, t, r) | MentionUnknown m t r <- classes ]
  case unknown of
    [] -> pure $ if definite then Eff.fxRead else Eff.empty
    _ -> do
      conditional <- freshUnquantifiedRowM
      stack <- use errorStack
      readObligations %= (ReadObligation conditional unknown stack :)
      pure $ if definite
        then Eff.unionEffRows Eff.fxRead conditional
        else conditional

-- | Combine two effect rows of one expression into the single row a binding
--   or result needs.
--
--   'Eff.unionEffRows' can name only one row tail, so joining two bare tails
--   silently drops one.  A conditional `Read` must not be dropped: the answer
--   is decided later, and it has to reach the row the mention ends up in.  When
--   the other row carries a tail, the conditional tail is bound to that whole
--   row, so a later `Read` requirement constrains the joined row.  When the
--   other row is closed, the union already keeps the conditional as its tail.
combineRows :: Scope -> EffRow -> EffRow -> TypeCheckM (EffRow, Scope)
combineRows scope r1 r2 = do
  a <- applyEffRowSubst scope r1
  b <- applyEffRowSubst scope r2
  conds <- use conditionalRows
  let isConditional r = maybe False (`Set.member` conds) (rowTailOf r)
  case (isConditional a, isConditional b) of
    (False, False) -> pure (Eff.unionEffRows a b, scope)
    (True, False) -> join scope a b
    (False, True) -> join scope b a
    (True, True) -> join scope a b
  where
    join sc conditional other = do
      sc' <- case rowTailOf other of
        -- The other side's tail is the one the union keeps: make the
        -- conditional denote the same row so its decision is not lost.
        Just _ -> case rowTailOf conditional of
          Just v -> bindRowVar sc v other
          Nothing -> pure sc
        -- A closed row has no tail to keep, so the conditional remains the
        -- tail of the joined row.
        Nothing -> pure sc
      a' <- applyEffRowSubst sc' conditional
      b' <- applyEffRowSubst sc' other
      pure (Eff.unionEffRows a' b', sc')

-- | The tail of a row, if it has one.
rowTailOf :: EffRow -> Maybe Taste
rowTailOf = \case
  RVar v -> Just v
  ROpen _ v -> Just v
  RClosed _ -> Nothing

-- | Join two rows that one call charges into the single row the call reports.
--
--   A union can name only one row tail, so two different tails cannot both
--   survive.  When one is rigid and the other is still an inference variable,
--   the rigid one wins: it is a row the declaration promised, and dropping it
--   would report fewer effects than the call performs.  That is how
--   @map {x = f x} xs@ used to hide @f@'s row behind the fresh row of the
--   lambda's parameter cell while @map f xs@ reported the mismatch.  Eta
--   expansion must not change the verdict, so the promised row is kept, and
--   the parameter cell's row is left for the lambda's own inclusion check to
--   solve.
--
--   A conditional `Read` is different: its row is decided later, so it is tied
--   to the surviving row instead of being dropped, exactly as 'combineRows'
--   does for a binding.  Two flexible tails otherwise keep the union's first
--   choice, and two rigid tails (two declared rows) do too.
joinCallRows :: Scope -> EffRow -> EffRow -> TypeCheckM (EffRow, Scope)
joinCallRows scope acc part = do
  a <- applyEffRowSubst scope acc
  b <- applyEffRowSubst scope part
  conds <- use conditionalRows
  let isConditional r = maybe False (`Set.member` conds) (rowTailOf r)
      flexible r = case rowTailOf r of
        Just Meta{} -> True
        _ -> False
      rigid r = case rowTailOf r of
        Just Bound{} -> True
        Just Skolem{} -> True
        _ -> False
      tie tailRow survivor = \sc -> case rowTailOf tailRow of
        Just v -> bindRowVar sc v survivor
        Nothing -> pure sc
  if rigid b && flexible a
    then do
      -- Keep the promised row.  A conditional decision is not dropped: it is
      -- tied to that row so a later `Read` demand reaches it.
      sc' <- if isConditional a then tie a b scope else pure scope
      a' <- applyEffRowSubst sc' a
      b' <- applyEffRowSubst sc' b
      pure (Eff.unionEffRows b' a', sc')
    else if rigid a && flexible b && isConditional b
      then do
        sc' <- tie b a scope
        a' <- applyEffRowSubst sc' a
        b' <- applyEffRowSubst sc' b
        pure (Eff.unionEffRows a' b', sc')
      else pure (Eff.unionEffRows a b, scope)


-- | Resolve the conditional `Read` demands of the declaration just checked.
--
--   Called after the body has been unified with the declared return type and
--   before its effect row is checked against the declared one, so a variable
--   that became a state type has already been solved, while the declared row
--   has not closed the row yet.
flushReadObligations :: Scope -> TypeCheckM Scope
flushReadObligations scope = do
  obligations <- use readObligations
  readObligations .= []
  -- Oldest first: a later mention may have been tied to an earlier one by
  -- 'combineRows', and the earlier decision has to reach the shared row while
  -- its tail is still open.
  foldM resolve scope (reverse obligations)
  where
    resolve sc (ReadObligation row bindings stack) =
      withStoredStack stack $ do
        needs <- or <$> forM bindings (\(mut, t, bindingRow) -> do
          t' <- applyTypeSubst sc t
          row' <- applyEffRowSubst sc bindingRow
          pure $ mut == Var || effRowBearsState row' || bearsStateFinal sc t')
        applied <- applyEffRowSubst sc row
        if needs
          then requireRead sc applied
          -- The type turned out to be pure, so the conditional Read stays
          -- empty.  Only a tail that is still the one this mention created is
          -- closed here: if 'combineRows' has already tied it to another row,
          -- that row's fate is not this decision's to settle.
          else closeIfStillConditional sc row applied

    requireRead sc applied
      | effRowBearsState applied = pure sc
      | otherwise = case applied of
          RVar Meta{} -> subsumesEffRow sc Eff.fxRead applied
          _ -> case rowTailOf applied of
            Just (Bound _ _) -> rigid
            Just (Skolem _ _ _) -> rigid
            _ -> subsumesEffRow sc Eff.fxRead applied
      where
        rigid = throwTypeCheckError $ EffectRowsUnificationError
          "the declared row does not allow the `Read` this mention needs"
          Eff.fxRead applied

    -- Close the conditional tail to the empty row, keeping any explicit
    -- effects that were joined with it.  A tail that now names another row is
    -- left alone.
    closeIfStillConditional sc original applied =
      case (rowTailOf original, applied) of
        (Just v0, RVar v) | v == v0 -> bindRowVar sc v (RClosed [])
        (Just v0, ROpen _ v) | v == v0 -> bindRowVar sc v (RClosed [])
        _ -> pure sc


-- | Does this expression mention the name as a free variable?
--
--   Recursive bindings ask this question to decide whether the flag actually
--   creates a cyclic binding or leaves an ordinary one, and the one-release
--   migration diagnostic uses it to spot an annotated self-mention without
--   `rec`.  Unlike 'fvTyped' this works on the expression the elaborator
--   produced, before the checker binds anything, so it has to respect the
--   binders the surface can write: lambda arguments, block statements, @let@
--   patterns and @match@ patterns.
freeOccurs :: Text -> Types.Expr -> Bool
freeOccurs target = go Set.empty
  where
    go :: Set.Set Text -> Types.Expr -> Bool
    go bound e = case e of
      Int _ -> False
      Float _ -> False
      Boolean _ -> False
      String _ -> False
      Nil -> False
      XVar n -> n == target && not (Set.member n bound)
      Array es -> any (go bound) es
      Range start step bound' -> go bound start || go bound step || go bound bound'
      ArraySpread entries -> any entryMentions entries
        where
          entryMentions (AEEExp e) = go bound e
          entryMentions (AEESpread e) = go bound e
      Comprehension gens element ->
        let goGens bound' [] = go bound' element
            goGens bound' (ComprehensionGenerator pat source guard : rest) =
              go bound' source
                || maybe False (go (Set.union (letPatternNames pat) bound')) guard
                || goGens (Set.union (letPatternNames pat) bound') rest
        in goGens bound gens
      Pair l r -> go bound l || go bound r
      XLambda l -> goBlock (Set.insert l.lArg bound) l.lBlock
      NLambda _ -> False
      Apply f x -> go bound f || go bound x
      Record me props ->
        maybe False (go bound) me || any (go bound . erExpr) props
      With e' _ _ _ -> go bound e'
      Handle (Types.Handler _ block clauses thenLam) ->
        goBlock bound block
          || any (\(_, l) -> goLambda bound l) clauses
          || goLambda bound thenLam
      Paren block -> goBlock bound block
      Resume e' -> go bound e'
      Let lp rhs body ->
        let names = letPatternNames lp
            rhsBound =
              if isRecursiveLet lp then Set.union names bound else bound
        in go rhsBound rhs || go (Set.union names bound) body
      Using _ acq body -> go bound acq || go bound body
      PropAccess e' _ -> go bound e'
      IfElse p t f -> go bound p || go bound t || go bound f
      Annot e' _ -> go bound e'
      Match e' clauses -> go bound e' || any (goClause bound) clauses

    goLambda :: Set.Set Text -> Types.Lambda -> Bool
    goLambda bound (Types.Lambda _ _ arg _ _ _ block) =
      goBlock (Set.insert arg bound) block

    goClause :: Set.Set Text -> Types.MatchClause -> Bool
    goClause bound (Types.MatchClause ps guard block) =
      let names = Set.unions (map patternNames ps)
      in any (goPattern bound) ps
          || maybe False (go (Set.union names bound)) guard
          || goBlock (Set.union names bound) block

    goPattern :: Set.Set Text -> Types.Pattern -> Bool
    goPattern bound (MkPattern _ node) = case node of
      PVal e _ -> go bound e
      PArray ps t -> any (goPattern bound) ps
        || maybe False (goPattern bound) t
      PTuple ps -> any (goPattern bound) ps
      PCon _ ps -> any (goPattern bound) ps
      PRecord fs _ -> any (goPattern bound . Types.pfPattern) fs
      PAs p _ -> goPattern bound p
      PCast p _ -> goPattern bound p
      PStarts l r -> goPattern bound l || goPattern bound r
      PEnds l r -> goPattern bound l || goPattern bound r
      _ -> False

    goBlock :: Set.Set Text -> Types.Block -> Bool
    goBlock bound (stats, final) = goStats bound stats
      where
        goStats b [] = go b final
        goStats b (stat : rest) = case stat of
          Types.Bind rec _ n _ e ->
            go (if rec then Set.insert n b else b) e
              || goStats (Set.insert n b) rest
          Types.Assign _ _ e -> go b e || goStats b rest
          Types.Expr e -> go b e || goStats b rest

    patternNames :: Types.Pattern -> Set.Set Text
    patternNames (MkPattern _ node) = case node of
      PName n -> Set.singleton n
      PArray ps t ->
        Set.unions (map patternNames ps <> maybe [] (pure . patternNames) t)
      PTuple ps -> Set.unions (map patternNames ps)
      PCon _ ps -> Set.unions (map patternNames ps)
      PRecord fs _ -> Set.unions [patternNames (Types.pfPattern f) | f <- fs]
      PAs p n -> Set.insert n (patternNames p)
      PCast p _ -> patternNames p
      PStarts l r -> Set.union (patternNames l) (patternNames r)
      PEnds l r -> Set.union (patternNames l) (patternNames r)
      _ -> Set.empty

-- | The names a @let@ pattern binds.
letPatternNames :: LetPattern -> Set.Set Text
letPatternNames = \case
  LPParam (LambdaParam n _) -> Set.singleton n
  LPRec (LambdaParam n _) -> Set.singleton n
  LPATom a -> atomNames a
  where
    atomNames = \case
      ALPNil -> Set.empty
      ALPUnderscore -> Set.empty
      ALPPair l r -> Set.union (letPatternNames l) (letPatternNames r)
      ALPRecord props -> Set.unions (map propNames props)
    propNames (LetPatternRecordProp _ (LambdaParam n _) nested) =
      Set.insert n (maybe Set.empty atomNames nested)

-- | A @let@ is recursive exactly when it was written with @rec@.  The engines
--   still require the bound name to occur free in the right-hand side before
--   they build a cyclic cell; this flag only marks the syntax.
isRecursiveLet :: LetPattern -> Bool
isRecursiveLet = \case
  LPRec _ -> True
  _ -> False

-- | The one-release migration diagnostic for the 0.2 rule where a type
--   annotation marked a binding recursive.  The annotation is only a type in
--   0.3.0, so a self-mention in an annotated binding without `rec` names the
--   old spelling and says how to write the new one.
migrationError :: Text -> Text -> TypeCheckM a
migrationError keyword name =
  throwTypeCheckErrorWithNotes
    (InferenceError $ T.concat [
        "`", name, "` mentions itself in an annotated binding, which is no ",
        "longer recursive in 0.3.0; add `rec`"
      ])
    [ T.concat [
        "write `", keyword, " rec ", name, " : T = ...",
        if keyword == "let" then " in ...`" else "`"
      ] ]

fvTyped :: TypedExpr -> Set.Set Text
fvTyped = \case
  TEXVar n _ -> Set.singleton n
  TEArray _ _ es -> Set.unions (map fvTyped es)
  TERange _ s st b -> Set.unions [fvTyped s, fvTyped st, fvTyped b]
  TEArraySpread _ _ es -> Set.unions (map entryVars es)
    where
      entryVars (TAEElem e) = fvTyped e
      entryVars (TAESpread e) = fvTyped e
  TEComprehension gens element _ ->
    fvGens Set.empty gens
      <> Set.difference (fvTyped element) allNames
    where
      allNames = Set.unions
        [ letPatternNames pat | TComprehensionGenerator pat _ _ <- gens ]
      fvGens _ [] = Set.empty
      fvGens bound (TComprehensionGenerator pat source guard : rest) =
        let nextBound = Set.union bound (letPatternNames pat)
        in Set.difference (fvTyped source) bound
          <> maybe Set.empty
               (\g -> Set.difference (fvTyped g) nextBound) guard
          <> fvGens nextBound rest
  TEPair _ l r -> Set.union (fvTyped l) (fvTyped r)
  TEXLambda lam -> Set.delete lam.lArg (fvTypedBlock lam.lBlock)
  TEApply f x -> Set.union (fvTyped f) (fvTyped x)
  TERecord me props _ ->
    Set.unions $ maybe [] (pure . fvTyped) me <> [fvTyped e | TERecordProp _ _ _ e <- props]
  TEHandle (TypedIR.Handler _ block clauses mlam) _ ->
    Set.unions $ [fvTypedBlock block, fvTypedBlock mlam.lBlock]
      <> map (\(_, l, _, _) -> fvTypedBlock l.lBlock) clauses
  TEParen b -> fvTypedBlock b
  TEResume e _ -> fvTyped e
  TELet pat bound body ->
    let names = letPatternNames pat
        boundFV = fvTyped bound
        boundFV' =
          if isRecursiveLet pat
            then Set.difference boundFV names
            else boundFV
    in Set.union boundFV' (Set.difference (fvTyped body) names)
  TEUsing name acquire body _ ->
    Set.union (fvTyped acquire) (Set.delete name (fvTyped body))
  TEPropAccess e _ _ -> fvTyped e
  TEIfElse p t f -> Set.unions [fvTyped p, fvTyped t, fvTyped f]
  TEAnnot e _ -> fvTyped e
  TECoerce e _ _ -> fvTyped e
  TEWith e _ _ -> fvTyped e
  TEMatch e _ cs ->
    Set.unions $ fvTyped e : map clauseVars cs
  _ -> Set.empty
  where
    clauseVars (TMatchClause ps g b) =
      Set.unions $
        map patternVars ps
          <> [fvTyped g' | Just g' <- [g]]
          <> [fvTypedBlock b]

    patternVars (MkTPattern _ node) = case node of
      TPValue e -> fvTyped e
      TPArray ps t -> Set.unions (map patternVars ps <> maybe [] (pure . patternVars) t)
      TPTuple ps -> Set.unions (map patternVars ps)
      TPCon _ ps -> Set.unions (map patternVars ps)
      TPRecord fs _ -> Set.unions [patternVars p | (_, _, _, p) <- fs]
      TPAs p _ _ _ -> patternVars p
      TPCast p _ -> patternVars p
      TPStarts l r -> Set.union (patternVars l) (patternVars r)
      TPEnds l r -> Set.union (patternVars l) (patternVars r)
      _ -> Set.empty

-- | Does the expression mention a constructor whose declaration has a `var`
--   field?  The occurrence may be a direct application, a name stored for a
--   later one, or a use inside a lambda the snapshot would keep.
mentionsVarCtor :: Scope -> TypedExpr -> Bool
mentionsVarCtor scope e = any isVarCtor (Set.toList (fvTyped e))
  where
    isVarCtor n = case Scope.enumOfConstructor True scope n of
      Just (_, c) -> any (\(m, _, _) -> m == Var) (enumCaseFields c)
      Nothing -> False

-- | Is the value of this type a function?  Only such a snapshot can do
--   something when it is used later; a function inside a record or a pair is
--   covered by the run-time check, which sees the constructor in the
--   environment the snapshot copies.
isFunctionTyp :: Typ -> Bool
isFunctionTyp = \case
  TFunct _ -> True
  TForall _ _ _ _ _ t -> isFunctionTyp t
  _ -> False

fvTypedBlock :: TypedIR.Block -> Set.Set Text
fvTypedBlock (stats, expr) = go Set.empty stats
  where
    go bound [] = Set.difference (fvTyped expr) bound
    go bound (s : ss) =
      let (fvS, bound') = stat bound s
      in Set.union fvS (go bound' ss)
    stat bound = \case
      TypedIR.Bind rec _ n e ->
        let rhsBound = if rec then Set.insert n bound else bound
        in (Set.difference (fvTyped e) rhsBound, Set.insert n bound)
      TypedIR.Rebind n _ e -> (Set.difference (Set.insert n (fvTyped e)) bound, bound)
      TypedIR.Expr e -> (Set.difference (fvTyped e) bound, bound)

-- | Может ли значение этого типа держать изменяемое состояние (замыкание, запись,
--   структура с такими компонентами). Значения базовых типов состояния не держат,
--   поэтому из блока с результатом Int или () состояние наружу не уходит.
--
--   This is @St_T@ of the paper: an aggregate holds state when a component does
--   or when its pending row names `Read`/`Rebind`, a record also when it has a
--   `var` field, and an arrow only through its own latent row (a function that
--   *creates* state holds none).  Every type variable counts, because it may be
--   instantiated by a type that does; 'bearsState' can be more generous about a
--   parameter, whose row is the arrow's latent row, but the capture rule of a
--   block result must stay conservative.
canHoldStateIn :: Scope -> Typ -> TypeCheckM Bool
canHoldStateIn scope = go Set.empty Set.empty
  where
    go seenO seenE = \case
      t@(TOpaque m n _)
        | m == currentModule scope
        , not (Set.member (m, n) seenO)
        , let expanded = expandLocalOpaque scope t
        , expanded /= t ->
            go (Set.insert (m, n) seenO) seenE expanded
        | otherwise -> pure True
      TInt -> pure False
      TFloat -> pure False
      TBoolean -> pure False
      TString -> pure False
      TBytes -> pure False
      TCScalar _ -> pure False
      TForeign _ _ -> pure False
      TNil -> pure False
      TNothing -> pure False
      TArray t r -> (|| effRowBearsState r) <$> go seenO seenE t
      TPair l r fx ->
        (\ls rs -> ls || rs || effRowBearsState fx)
          <$> go seenO seenE l <*> go seenO seenE r
      TRecord props r -> do
        fields <- or <$> mapM (go seenO seenE . tTyp) props
        pure $ any (\p -> tMut p == Var) props
          || fields
          || effRowBearsState r
      -- An enum's fields are values a constructor holds, but the type names
      -- only the enum: the fields come from the declaration, with the type
      -- arguments substituted for its parameters.  A `var` field is a cell
      -- the constructor allocated, so such an enum always carries state.
      -- Recursion terminates by not asking about an enum already being
      -- expanded: a cycle that has no `var` field anywhere holds no cell.
      TEnum n args
        | Set.member n seenE -> pure False
        | otherwise -> case Scope.findEnum True scope n of
            Nothing -> pure True
            Just def ->
              let cases' = enumCases def
                  hasVarField =
                    any (any (\(m, _, _) -> m == Var) . enumCaseFields) cases'
                  fieldTypes =
                    [ substTypeArgs (zip (enumParams def) args) ft
                    | c <- cases'
                    , (_, _, ft) <- enumCaseFields c
                    ]
              in
              if hasVarField
                then pure True
                else or <$> mapM (go seenO (Set.insert n seenE)) fieldTypes
      TFunct (Funct _ _ row) -> pure (effRowBearsState row)
      TVar _ -> pure True
      _ -> pure True

-- | Имена, достижимые из результата блока (модель: reach): свободные переменные результата,
--   замкнутые относительно привязок и присваиваний блока.
reachNames :: [TypedIR.Stat] -> TypedExpr -> Set.Set Text
reachNames stats result = grow (fvTyped result)
  where
    grow acc =
      let acc' = foldl step acc stats
      in if acc' == acc then acc else grow acc'
    step acc = \case
      TypedIR.Bind _ m n e | m /= Imm, Set.member n acc -> Set.union acc (fvTyped e)
      TypedIR.Rebind n _ e | Set.member n acc -> Set.union acc (fvTyped e)
      _ -> acc

createsCell :: TypedExpr -> Bool
createsCell = \case
  TEParen _ -> False  -- Var/Cell блока учитывает inferBlock (phi)
  TEArray _ _ es -> any createsCell es
  TERange _ s st b -> any createsCell [s, st, b]
  TEArraySpread _ _ es -> any entryCell es
    where
      entryCell (TAEElem e) = createsCell e
      entryCell (TAESpread e) = createsCell e
  TEComprehension gens element _ ->
    createsCell element || any genCell gens
    where
      genCell (TComprehensionGenerator _ source guard) =
        createsCell source || maybe False createsCell guard
  TEPair _ l r -> createsCell l || createsCell r
  TEXLambda _ -> False  -- латентный ряд тела несёт Var/Cell
  TERecord me props _ ->
    maybe False createsCell me ||
    any (\(TERecordProp m _ _ e) -> m == Var || createsCell e) props
  TEHandle _ _ -> False
  TEResume e _ -> createsCell e
  TELet _ wht whr -> any createsCell [wht, whr]
  TEUsing _ acquire body _ -> createsCell acquire || createsCell body
  TEIfElse p t f -> any createsCell [p, t, f]
  TEPropAccess e _ _ -> createsCell e
  TEAnnot e _ -> createsCell e
  TECoerce e _ _ -> createsCell e
  TEWith e _ _ -> createsCell e
  TEMatch e _ cs ->
    createsCell e || any (\(TMatchClause ps _ b) ->
      any patternCreatesCell ps || blockCreatesCell b) cs
  _ -> False
  where
    patternCreatesCell (MkTPattern _ node) = case node of
      TPValue e -> createsCell e
      TPArray ps t -> any patternCreatesCell ps || maybe False patternCreatesCell t
      TPTuple ps -> any patternCreatesCell ps
      TPCon _ ps -> any patternCreatesCell ps
      TPRecord fs _ -> any (\(_, _, _, p) -> patternCreatesCell p) fs
      TPAs p _ _ _ -> patternCreatesCell p
      TPCast p _ -> patternCreatesCell p
      TPStarts l r -> patternCreatesCell l || patternCreatesCell r
      TPEnds l r -> patternCreatesCell l || patternCreatesCell r
      _ -> False

    blockCreatesCell (stats, e) = any statCreatesCell stats || createsCell e

    statCreatesCell = \case
      TypedIR.Bind _ _ _ e -> createsCell e
      TypedIR.Rebind _ _ e -> createsCell e
      TypedIR.Expr e -> createsCell e

freeze :: TypedExpr -> TypedExpr
freeze = \case
  TEArray t r es -> TEArray t r $ map freeze es
  TERange t s st b -> TERange t (freeze s) (freeze st) (freeze b)
  TEArraySpread t r es -> TEArraySpread t r $ map entryFreeze es
    where
      entryFreeze (TAEElem e) = TAEElem (freeze e)
      entryFreeze (TAESpread e) = TAESpread (freeze e)
  TEComprehension gens element t ->
    TEComprehension
      [ TComprehensionGenerator pat (freeze source) (freeze <$> guard)
      | TComprehensionGenerator pat source guard <- gens
      ]
      (freeze element) t
  TEPair r l e -> TEPair r (freeze l) $ freeze e
  TEXLambda l -> TEXLambda l {TypedIR.lBlock = freezeBlock l.lBlock}
  TEApply c e -> TEApply (freeze c) $ freeze e
  TERecord a ps r ->
    let a' = freeze <$> a
        mapTERecordProp :: TERecordProp -> TERecordProp
        mapTERecordProp p = p {terExpr = freeze p.terExpr, terMut = freezeMutability p.terMut}
        ps' = map mapTERecordProp ps
    in
    TERecord a' ps' r
  TEHandle h t -> TEHandle (freezeHandler h) t
  TEParen b -> TEParen $ freezeBlock b
  TEResume e t -> TEResume (freeze e) t
  TELet lp wht whr -> TELet lp (freeze wht) (freeze whr)
  TEUsing n acquire body rel -> TEUsing n (freeze acquire) (freeze body) rel
  TEPropAccess t x ty -> TEPropAccess (freeze t) x ty
  TEIfElse p t f -> TEIfElse (freeze p) (freeze t) (freeze f)
  -- The annotation is a check at its source site, not part of the value: the
  -- frozen binding records the frozen type its scheme has, and the type stored
  -- in the node would describe the state the snapshot no longer carries.
  TEAnnot e _ -> freeze e
  TECoerce e t rep -> TECoerce (freeze e) t rep
  TEWith e reps passed -> TEWith (freeze e) reps passed
  TEMatch e t cs -> TEMatch (freeze e) t (map freezeClause cs)
  e -> e
  where
    freezeClause (TMatchClause ps g b) =
      TMatchClause (map freezePattern ps) (freeze <$> g) (freezeBlock b)

    freezePattern (MkTPattern sp node) = MkTPattern sp $ case node of
      TPName n t m -> TPName n t (freezeMutability m)
      TPValue e -> TPValue (freeze e)
      TPArray ps t -> TPArray (map freezePattern ps) (freezePattern <$> t)
      TPTuple ps -> TPTuple (map freezePattern ps)
      TPCon n ps -> TPCon n (map freezePattern ps)
      TPRecord fs partial -> TPRecord
        [ (i, n, freezeMutability m, freezePattern p) | (i, n, m, p) <- fs ]
        partial
      TPAs p n t m -> TPAs (freezePattern p) n t (freezeMutability m)
      TPCast p t -> TPCast (freezePattern p) t
      TPStarts l r -> TPStarts (freezePattern l) (freezePattern r)
      TPEnds l r -> TPEnds (freezePattern l) (freezePattern r)
      node' -> node'

-- | Does the content of an enumeration (its fields after substituting the
--   type arguments, or a type argument itself) contain mutable state?
--
--   This is the predicate used while walking inside an enumeration.  A `var`
--   field, a record with a `var` field, a mutation effect in a function type,
--   an unfreezable nested enumeration, and an abstract or unresolved type
--   variable all count as mutable state: the enumeration declaration fixes
--   the field type, so a snapshot cannot rewrite it to a frozen one.
enumContentHasMutableState :: Scope -> Set.Set Text -> Typ -> Bool
enumContentHasMutableState scope initialSeen = go Set.empty initialSeen
  where
    go seenO seenE = \case
      t@(TOpaque m n _)
        | m == currentModule scope
        , not (Set.member (m, n) seenO)
        , let expanded = expandLocalOpaque scope t
        , expanded /= t ->
            go (Set.insert (m, n) seenO) seenE expanded
        | otherwise -> False
      TEnum n args
        | any (typeArgHasMutableState seenO seenE) args -> True
        | Set.member n seenE -> False
        | otherwise -> case Scope.findEnum True scope n of
            Nothing -> False
            Just def ->
              let su = zip (enumParams def) args
                  fields =
                    [ (m, substTypeArgs su ft)
                    | c <- enumCases def
                    , (m, _, ft) <- enumCaseFields c
                    ]
              in any (\(m, t) -> m == Var || go seenO (Set.insert n seenE) t) fields
      TRecord props _ ->
        any (\(TRecordProp m _ t _ _) -> m == Var || go seenO seenE t) props
      TArray t _ -> go seenO seenE t
      TPair l r _ -> go seenO seenE l || go seenO seenE r
      TCScalar _ -> False
      TForeign _ _ -> False
      TFunct (Funct i o fxs) ->
        go seenO seenE i || go seenO seenE o || rowHasMutableState fxs
      TForall _ _ _ _ _ t -> go seenO seenE t
      TVar v -> resolveTypeVar seenO seenE v
      _ -> False

    typeArgHasMutableState seenO seenE = \case
      TAVar v -> resolveTypeVar seenO seenE v
      ta -> go seenO seenE (typeArgToTyp ta)

    resolveTypeVar seenO seenE v = case Map.lookup v (typeSubst scope) of
      Just t -> go seenO seenE t
      Nothing -> case Map.lookup v (typeArgSubst scope) of
        Just (TAVar w) | w /= v -> resolveTypeVar seenO seenE w
        Just (TAVar _) -> unresolvedVar v
        Just ta -> typeArgHasMutableState seenO seenE ta
        Nothing -> unresolvedVar v

    unresolvedVar = \case
      Meta {} -> False
      _ -> True

    rowHasMutableState = \case
      RClosed cs -> any isMutation cs
      ROpen cs _ -> any isMutation cs
      RVar _ -> False
      where
        isMutation = \case
          EffCons (ECons n _) -> n `elem` ["Var", "Read", "Rebind", "Cell"]
          EVar _ -> False

-- | Can this enumeration be frozen by a snapshot?
enumIsUnfreezable :: Scope -> Text -> [TypeArg] -> Bool
enumIsUnfreezable scope n args =
  enumContentHasMutableState scope Set.empty (TEnum n args)

-- | Does a type contain an enumeration that cannot be frozen?  Plain records,
--   arrays and functions are freezable; only an enumeration inside them makes
--   the type unrepresentable after freezing.
typeContainsUnfreezableEnum :: Scope -> Typ -> Bool
typeContainsUnfreezableEnum scope = go Set.empty
  where
    go seenO = \case
      t@(TOpaque m n _)
        | m == currentModule scope
        , not (Set.member (m, n) seenO)
        , let expanded = expandLocalOpaque scope t
        , expanded /= t ->
            go (Set.insert (m, n) seenO) expanded
        | otherwise -> False
      TEnum n args -> enumIsUnfreezable scope n args
      TRecord props _ -> any (go seenO . tTyp) props
      TArray t _ -> go seenO t
      TPair l r _ -> go seenO l || go seenO r
      TFunct (Funct i o _) -> go seenO i || go seenO o
      TForall _ _ _ _ _ t -> go seenO t
      TVar v -> case Map.lookup v (typeSubst scope) of
        Just t -> go seenO t
        Nothing -> case Map.lookup v (typeArgSubst scope) of
          Just (TAVar w) | w /= v -> go seenO (TVar w)
          Just (TAVar _) -> False
          Just ta -> go seenO (typeArgToTyp ta)
          Nothing -> False
      _ -> False

-- | Reject a snapshot whose captured free variable has an enumeration type
--   that cannot be frozen.
checkSnapshotEnums :: Scope -> Set.Set Text -> TypeCheckM ()
checkSnapshotEnums scope = mapM_ check . Set.toList
  where
    check name = case Scope.findBindingWithRow True scope name of
      Just (ValueBinding (Scheme _ _ _ _ _ t) _ _ _ _ _) -> do
        t' <- applyTypeSubst scope t
        when (not (isFunctionTyp t') && typeContainsUnfreezableEnum scope t') $
          throwTypeCheckError $ TypeError $ T.concat [
              "a snapshot cannot freeze `", name,
              "`: its type contains an enumeration whose content contains mutable state"
            ]
      _ -> pure ()

-- | Заморозка типа: var-поля записей становятся val, из рядов стрелок убираются
--   Var, Read, Rebind, Cell (модель: freeze на типах)
freezeTyp :: Scope -> Typ -> TypeCheckM (Scope, Typ)
freezeTyp = freezeTypExcept Set.empty

-- | Freeze a type without constraining the row variables in @excluded@.
--
--   A snapshot copies the current values of its free variables; it does not
--   promise anything about their future assignments.  The pending row of a
--   live @var@ is an upper bound that a later rebinding may extend, so
--   constraining such a variable to lack @Mut@ would make the snapshot reject
--   a program whose later assignment is perfectly legal.  The caller therefore
--   excludes the row and effect variables that the environment controls (see
--   'environmentRowVars'); their rows are kept as upper bounds in the frozen
--   type, which is conservative but sound.  Variables that the frozen value
--   owns (quantified tails, rows created inside the expression) are still
--   constrained.
freezeTypExcept :: Set Taste -> Scope -> Typ -> TypeCheckM (Scope, Typ)
freezeTypExcept excluded scope0 = go Set.empty scope0
  where
    go seenO scope = \case
      TArray t r -> do
        (scope', t') <- go seenO scope t
        (scope'', r') <- freezeRowMutInExcept excluded scope' r
        pure (scope'', TArray t' r')

      TPair l r fx -> do
        (scope', l') <- go seenO scope l
        (scope'', r') <- go seenO scope' r
        (scope''', fx') <- freezeRowMutInExcept excluded scope'' fx
        pure (scope''', TPair l' r' fx')

      TFunct (Funct i o fxs) -> do
        (scope', i') <- go seenO scope i
        (scope'', o') <- go seenO scope' o
        (scope''', fxs') <- freezeRowMutInExcept excluded scope'' fxs
        pure (scope''', TFunct (Funct i' o' fxs'))

      TRecord props r -> do
        (scope', props') <- foldM (freezeProp seenO) (scope, []) props
        (scope'', r') <- freezeRowMutInExcept excluded scope' r
        pure (scope'', TRecord props' r')

      TEnum n args -> do
        when (enumIsUnfreezable scope n args) $
          throwTypeCheckError $ TypeError $ T.concat [
              "a snapshot cannot freeze the enumeration `", n,
              "`: its content contains mutable state"
            ]
        (scope', args') <- foldM (freezeArg seenO) (scope, []) args
        pure (scope', TEnum n args')

      -- Inside the defining module the representation is the same type, so a
      -- snapshot freezes it.  Outside, only the type arguments belong to this
      -- module and can be frozen.
      TOpaque m n args
        | m == currentModule scope
        , not (Set.member (m, n) seenO)
        , let original = TOpaque m n args
        , let expanded = expandLocalOpaque scope original
        , expanded /= original ->
            go (Set.insert (m, n) seenO) scope expanded
        | otherwise -> do
            (scope', args') <- foldM (freezeArg seenO) (scope, []) args
            pure (scope', TOpaque m n args')

      TForall ts es rs els rls t -> do
        let scope' = scope {
          effLacks = foldr Map.delete scope.effLacks es,
          rowLacks = foldr Map.delete scope.rowLacks rs
        }
        (scope'', t') <- go seenO scope' t
        let quantifiedEs = Set.fromList es
            quantifiedRs = Set.fromList rs
            els' = Map.unionWith Set.union els $
              Map.restrictKeys scope''.effLacks quantifiedEs
            rls' = Map.unionWith Set.union rls $
              Map.restrictKeys scope''.rowLacks quantifiedRs
            -- Constraints on variables that this forall does not bind belong to
            -- the surrounding scope.  Dropping them would leave a tail in the
            -- frozen body free to be instantiated with `Read` later, so they are
            -- kept; the constraints on the quantified variables have already
            -- moved into 'els'' and 'rls''.
            scopeOut = scope'' {
              effLacks = Map.withoutKeys scope''.effLacks quantifiedEs,
              rowLacks = Map.withoutKeys scope''.rowLacks quantifiedRs
            }
        pure (scopeOut, TForall ts es rs els' rls' t')

      t -> pure (scope, t)

    freezeProp seenO (sc, acc) p = do
      (sc', typ') <- go seenO sc (tTyp p)
      pure (sc', acc <> [p {tMut = freezeMutability (tMut p), tTyp = typ'}])

    freezeArg seenO (sc, acc) t = do
      (sc', t') <- freezeTypeArgExceptWith seenO excluded sc t
      pure (sc', acc <> [t'])

-- | Freeze a type argument.
--
--   An enum is nominal, so `Wrap[#{ var n : Int }]` carries the field type
--   only through its argument.  Freezing the argument is what makes the
--   snapshot of an enum value immutable: without it the checker would still
--   see a `var` field and let the program assign to it.
freezeTypeArgExceptWith :: Set (Text, Text) -> Set Taste -> Scope -> TypeArg -> TypeCheckM (Scope, TypeArg)
freezeTypeArgExceptWith _seenO _excluded = go
  where
    go scope = \case
      TAArray t -> do
        (scope', t') <- go scope t
        pure (scope', TAArray t')

      TAPair l r -> do
        (scope', l') <- go scope l
        (scope'', r') <- go scope' r
        pure (scope'', TAPair l' r')

      TAFunct i o -> do
        (scope', i') <- go scope i
        (scope'', o') <- go scope' o
        pure (scope'', TAFunct i' o')

      TARecord props -> do
        (scope', props') <- foldM freezeProp (scope, []) props
        pure (scope', TARecord props')

      TAEnum n args -> do
        (scope', args') <- foldM freezeArg (scope, []) args
        pure (scope', TAEnum n args')

      TAOpaque m n args -> do
        (scope', args') <- foldM freezeArg (scope, []) args
        pure (scope', TAOpaque m n args')

      other -> pure (scope, other)

    freezeProp (sc, acc) (TARecordProp m name t) = do
      (sc', t') <- go sc t
      pure (sc', acc <> [TARecordProp (freezeMutability m) name t'])

    freezeArg (sc, acc) t = do
      (sc', t') <- go sc t
      pure (sc', acc <> [t'])

freezeRowMutIn :: Scope -> EffRow -> TypeCheckM (Scope, EffRow)
freezeRowMutIn = freezeRowMutInExcept Set.empty

freezeRowMutInExcept :: Set Taste -> Scope -> EffRow -> TypeCheckM (Scope, EffRow)
freezeRowMutInExcept excluded scope row = do
  let frozenRow = foldl (flip removeConsFromRow) row $ map Eff.label (Set.toList mutationEffects)
  (, frozenRow) <$> addRowLacksToRowExcept excluded scope frozenRow mutationEffects

-- | The row and effect variables whose instantiation the environment controls:
--   they occur in the pending rows or in the types of the bindings currently
--   in scope.  A rebinding may extend those rows after a snapshot, so freezing
--   must treat them as upper bounds rather than as tails it can constrain.
environmentRowVars :: Scope -> TypeCheckM (Set Taste)
environmentRowVars scope = do
  rows <- mapM (applyEffRowSubst scope) (visibleRows scope)
  let typVars = concatMap (rowVarsInTyp . _a . vbScheme) (visibleBindings scope)
  pure $ Set.fromList $ filter isMeta $ concatMap rowVarsInRow rows <> typVars
  where
    isMeta Meta{} = True
    isMeta _ = False

    visibleBindings :: Scope -> [ValueBinding]
    visibleBindings sc =
      Map.elems sc.values <> maybe [] visibleBindings sc.parent

    visibleRows :: Scope -> [EffRow]
    visibleRows sc =
      [vbRow b | b <- visibleBindings sc]

rowVarsInRow :: EffRow -> [Taste]
rowVarsInRow = \case
  RClosed cs -> concatMap rowVarsInCons cs
  ROpen cs v -> v : concatMap rowVarsInCons cs
  RVar v -> [v]

rowVarsInCons :: EffCons -> [Taste]
rowVarsInCons = \case
  EVar v -> [v]
  EffCons (ECons _ _) -> []

rowVarsInTypeArg :: TypeArg -> [Taste]
rowVarsInTypeArg = \case
  TAArray t -> rowVarsInTypeArg t
  TAPair l r -> rowVarsInTypeArg l <> rowVarsInTypeArg r
  TAFunct i o -> rowVarsInTypeArg i <> rowVarsInTypeArg o
  TARecord props -> concatMap (rowVarsInTypeArg . taTypeArg) props
  TAEnum _ args -> concatMap rowVarsInTypeArg args
  TAOpaque _ _ args -> concatMap rowVarsInTypeArg args
  _ -> []

rowVarsInTyp :: Typ -> [Taste]
rowVarsInTyp = \case
  TArray t r -> rowVarsInTyp t <> rowVarsInRow r
  TPair l r fx -> rowVarsInTyp l <> rowVarsInTyp r <> rowVarsInRow fx
  TFunct (Funct i o row) -> rowVarsInTyp i <> rowVarsInTyp o <> rowVarsInRow row
  TRecord props r -> concatMap (rowVarsInTyp . tTyp) props <> rowVarsInRow r
  TEnum _ args -> concatMap rowVarsInTypeArg args
  TOpaque _ _ args -> concatMap rowVarsInTypeArg args
  TForall _ _ _ _ _ t -> rowVarsInTyp t
  _ -> []

addRowLacksToRowExcept :: Set Taste -> Scope -> EffRow -> Set Text -> TypeCheckM Scope
addRowLacksToRowExcept excluded scope row forbidden =
  case row of
    RClosed cons -> foldM addEffectLacks scope cons
    ROpen cons tailVar -> do
      scope' <- foldM addEffectLacks scope cons
      if tailVar `Set.member` excluded
        then pure scope'
        else addRowLacks scope' tailVar forbidden
    RVar variable ->
      if variable `Set.member` excluded
        then pure scope
        else addRowLacks scope variable forbidden
  where
    addEffectLacks sc effect =
      case effect of
        -- Explicit mutation effects have already been removed from the row;
        -- any other label is ordinary and does not need a lacks constraint.
        EffCons (ECons _ _) -> pure sc
        EVar variable
          | variable `Set.member` excluded -> pure sc
          | otherwise -> addEffLacks sc variable forbidden

mutationEffects :: Set Text
mutationEffects = Eff.markerEffects

freezeMutability :: Mutability -> Mutability
freezeMutability = \case Var -> Val; m -> m

freezeBlock :: TypedIR.Block -> TypedIR.Block
freezeBlock (st, e) = (map freezeStat st, freeze e)

freezeStat :: TypedIR.Stat -> TypedIR.Stat
freezeStat = \case
  TypedIR.Bind rec m n t -> TypedIR.Bind rec (freezeMutability m) n $ freeze t
  TypedIR.Rebind _ _ t -> TypedIR.Expr $ freeze t
  TypedIR.Expr t -> TypedIR.Expr $ freeze t

freezeHandler :: TypedIR.Handler -> TypedIR.Handler
freezeHandler = \case
  TypedIR.Handler e b cs l ->
    TypedIR.Handler
      e
      (freezeBlock b)
      (map freezeHandlerClause cs)
      $ freezeLambda l

freezeHandlerClause :: TypedIR.HandlerClause -> TypedIR.HandlerClause
freezeHandlerClause (n, l, r, i) = (n, freezeLambda l, r, i)

freezeLambda :: TypedIR.Lambda -> TypedIR.Lambda
freezeLambda l = l {TypedIR.lBlock = freezeBlock l.lBlock}