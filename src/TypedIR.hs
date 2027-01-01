{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE PatternSynonyms #-}

module TypedIR(
  TypedExpr(..),
  TypedExprNode(..),
  pattern TEInt, pattern TEFloat, pattern TEBoolean, pattern TEString,
  pattern TENil, pattern TEXVar, pattern TEArray, pattern TEPair,
  TArrayEntry(..),
  TComprehensionGenerator(..),
  pattern TERange, pattern TEArraySpread, pattern TEComprehension,
  pattern TEXLambda, pattern TENLambda, pattern TEApply, pattern TERecord,
  pattern TEHandle, pattern TEParen, pattern TEResume, pattern TELet,
  pattern TEUsing, UsingRelease(..),
  pattern TEPropAccess, pattern TEIfElse,
  pattern TEAnnot,
  pattern TEMatch,
  pattern TEWith,
  pattern TECoerce,
  TypeRep(..),
  TypeShape(..),
  TypeRepProp(..),
  typeRepOfTyp,
  typeRepWithEnums,
  enumCaseReps,
  substTypeArgsInTyp,
  Pattern(..),
  PatternNode(..),
  MatchClause(..),
  TPattern(..),
  TPatternNode(..),
  TMatchClause(..),
  EnumDef(..),
  EnumCase(..),
  atTypedSpan,
  Block,
  Lambda(..),
  Stat(..),
  StatNode(..),
  pattern Bind, pattern Rebind, pattern Expr,
  atTypedStatSpan, blockSpan,
  FunctDecl(..),
  ConstDecl(..),
  Handler(..),
  Scope(..),
  ValueBinding(..),
  TERecordProp(..),
  TopLevelStat(..),
  HandlerClause,
  typeOfTypedExpr,
  typeOfTypedBlock,
  Chunk
)
where
import Types (
    Typ(..),
    CScalar(..),
    EffRow(..),
    ECons(..),
    Expr,
    Taste,
    Mutability,
    TypeArg(..),
    TARecordProp(..),
    LetPattern,
    EffRow,
    TypeScheme,
    EffDef,
    HandlerSig,
    OpaqueDef(..),
    ForeignTypeDef(..),
    ForeignEffectDef(..),
    UsingRelease(..),
    -- NativeHandlerClause,
    TRecordProp(..),
    Funct(..),
    -- NativeLambdaSign(NativeLambdaSign),
    RowDef,
    EffCons, NativeLambdaSign (..), TasteMap,
    Pattern(..), PatternNode(..), MatchClause(..), EnumDef(..), EnumCase(..),
    typeArgToTyp, enumParams, enumCases, enumCaseName, enumCaseFields,
    tasteName
  )
import Data.Scientific (Scientific)
import qualified Data.Text as T
import Data.Text (Text)
import Utils (Pretty (..), TextMap)
import Data.Map (Map)
import Resume (ResumeInfo)
import Span (Span, noSpan, mergeSpan, mergeSpans)
import Module (Module(..))
import Data.Set (Set)
import qualified Data.Map as Map
import qualified Data.Set as Set

type TypeScope  = TextMap Typ

-- | The run-time shape of a type.
--
--   A type argument used to stop at the checker: the interpreter saw no type
--   at all.  A type-directed native such as @parse@ needs the type at run
--   time, so @with@ now carries one through the typed IR as a 'TypeRep'.  The
--   representation is nominal enough to build a value -- an enum keeps its
--   name and its arguments -- and records not only each field's name but also
--   how it is reached, because a @var@ field becomes a cell.
--
--   'TypeRep' is also the seed of a stable runtime representation for a future
--   FFI: it describes a value without depending on the checker's 'Typ'.
data TypeShape
  = ShapeInt
  | ShapeFloat
  | ShapeBoolean
  | ShapeString
  | ShapeBytes
  | ShapeCScalar CScalar
  | ShapeNil
  | ShapeArray TypeRep
  | ShapePair TypeRep TypeRep
  | ShapeRecord [TypeRepProp]
  | ShapeEnum Text [TypeArg]
  | ShapeOpaque Text Text [TypeArg]
  | ShapeForeign Text Text
  | ShapeVar Text
  | ShapeUnsupported Text
  deriving (Eq, Ord, Show)

data TypeRepProp = TypeRepProp {
    trpMut  :: Mutability
  , trpName :: Text
  , trpTyp  :: TypeRep
  } deriving (Eq, Ord, Show)

-- | A type as the interpreter sees it.
--
--   'trEnums' holds the declarations of the enumerations reachable from the
--   type.  A recursive enum is not expanded -- its fields are looked at only
--   when a value is built, and the shape of a value is finite -- so the map is
--   what lets a field of an enum name another enum after elaboration.
data TypeRep = TypeRep {
  trShape :: TypeShape,
  trEnums :: Map Text EnumDef
} deriving (Eq, Ord, Show)

instance Pretty TypeRep where
  pretty (TypeRep s _) = prettyShape s

prettyShape :: TypeShape -> Text
prettyShape = \case
  ShapeInt -> "Int"
  ShapeFloat -> "Float"
  ShapeBoolean -> "Boolean"
  ShapeString -> "String"
  ShapeBytes -> "Bytes"
  ShapeCScalar c -> pretty c
  ShapeNil -> "()"
  ShapeArray t -> "[" <> pretty t <> "]"
  ShapePair a b -> "(" <> pretty a <> ", " <> pretty b <> ")"
  ShapeRecord props -> T.concat [
      "#{",
      T.intercalate "; "
        [T.unwords [pretty m, n, ":", pretty t] | TypeRepProp m n t <- props],
      "}"
    ]
  ShapeEnum n args ->
    n <> if null args then "" else "#[" <> T.intercalate "; " (map pretty args) <> "]"
  ShapeOpaque _ n args ->
    n <> if null args then "" else "#[" <> T.intercalate "; " (map pretty args) <> "]"
  ShapeForeign _ n -> n
  ShapeVar v -> "`" <> v
  ShapeUnsupported what -> what

-- | Build the run-time representation of a type.  The lookup supplies the
--   declaration of an enumeration the type mentions; it is the checker's
--   scope, so a private enum of the current module is the one it finds.
typeRepOfTyp :: (Text -> Maybe EnumDef) -> Typ -> TypeRep
typeRepOfTyp lookupEnum t =
  let env = collectEnums lookupEnum t
  in typeRepWithEnums env t

-- | Build a representation against an already collected enum table.  The
--   interpreter uses it for the field of an enum: the table travels with the
--   outer 'TypeRep', so a value can be built without asking the checker again.
typeRepWithEnums :: Map Text EnumDef -> Typ -> TypeRep
typeRepWithEnums env t = TypeRep (shapeWith env t) env

shapeWith :: Map Text EnumDef -> Typ -> TypeShape
shapeWith env = \case
  TInt -> ShapeInt
  TFloat -> ShapeFloat
  TBoolean -> ShapeBoolean
  TString -> ShapeString
  TBytes -> ShapeBytes
  TCScalar c -> ShapeCScalar c
  TNil -> ShapeNil
  TArray el _ -> ShapeArray (typeRepWithEnums env el)
  TPair a b _ -> ShapePair (typeRepWithEnums env a) (typeRepWithEnums env b)
  TRecord props _ ->
    ShapeRecord [TypeRepProp m n (typeRepWithEnums env t) | TRecordProp m n t _ _ <- props]
  TEnum n args -> ShapeEnum n args
  TVar v -> ShapeVar (tasteName v)
  TFlat n -> ShapeUnsupported ("the opaque type `" <> n <> "`")
  TOpaque m n args -> ShapeOpaque m n args
  TForeign l n -> ShapeForeign l n
  TNothing -> ShapeUnsupported "Nothing"
  TFunct _ -> ShapeUnsupported "a function type"
  TForall {} -> ShapeUnsupported "a polymorphic type"

-- | Collect the declarations of every enumeration a type mentions, directly or
--   through the fields of another enumeration.
--
--   The visited set is keyed by name: an enum that mentions itself stops the
--   walk instead of expanding forever.  A recursive value is still built
--   correctly, because only the value's text is recursive, not its type.
collectEnums :: (Text -> Maybe EnumDef) -> Typ -> Map Text EnumDef
collectEnums lookupEnum = go Set.empty
  where
    go seen = \case
      TEnum n args ->
        let fromArgs = Map.unions [go seen (typeArgToTyp a) | a <- args]
        in case lookupEnum n of
             Nothing -> fromArgs
             Just def
               | Set.member n seen -> fromArgs
               | otherwise ->
                   let seen' = Set.insert n seen
                       sub = zip (enumParams def) args
                       fields =
                         [ substTypeArgsInTyp sub ft
                         | c <- enumCases def, (_, _, ft) <- enumCaseFields c
                         ]
                   in Map.insert n def (Map.unions (fromArgs : map (go seen') fields))
      TArray el _ -> go seen el
      TPair a b _ -> Map.union (go seen a) (go seen b)
      TFunct (Funct i o _) -> Map.union (go seen i) (go seen o)
      TRecord props _ -> Map.unions [go seen t | TRecordProp _ _ t _ _ <- props]
      _ -> Map.empty

-- | The constructors of the enum a representation stands for, with each
--   field's representation already substituted for the enum's type arguments.
enumCaseReps :: TypeRep -> [(Text, [(Mutability, TypeRep)])]
enumCaseReps rep =
  case trShape rep of
    ShapeEnum n args ->
      case Map.lookup n (trEnums rep) of
        Nothing -> []
        Just def ->
          let sub = zip (enumParams def) args
          in [ (enumCaseName c,
                [ (m, typeRepWithEnums (trEnums rep) (substTypeArgsInTyp sub ft))
                | (m, _, ft) <- enumCaseFields c
                ])
             | c <- enumCases def ]
    _ -> []

-- | Substitute the type arguments of a declaration for its parameters.  The
--   checker has the same operation in 'Infer'; this copy keeps the runtime
--   representation independent of the checker.
substTypeArgsInTyp :: [(Taste, TypeArg)] -> Typ -> Typ
substTypeArgsInTyp su = go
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

-- | A value binding in the scope.  The pending row is the effect of forcing
--   the delayed computation the name stands for (T-Var in the paper): the
--   declaration row plus the mention row for a @val@ binding, the row variable
--   that bounds every assignment for a @var@ binding, and the frozen row for
--   an @imm@ binding.  It is kept next to the scheme rather than inside it
--   because a function declaration has no pending row of its own: calling the
--   function is what pays its latent row.
data ValueBinding = ValueBinding {
    vbScheme :: TypeScheme,
    vbExpr   :: Expr,
    vbMut    :: Mutability,
    vbRow    :: EffRow,
    -- | Does applying this value require its type arguments at run time?
    --
    --   A type-directed native (@parse@) always does.  A user function or
    --   lambda becomes type-directed when its body builds a value from one of
    --   its own type parameters; a binding that holds such a value inherits
    --   the flag, so `f with [T]` still feeds the representations.
    vbTypeDirected :: Bool,
    -- | A @module val@ constant: immutable data initialized at module
    --   initialization, not a function that can be applied.
    vbConstant :: Bool
  } deriving Show

type ValueScope = TextMap ValueBinding
type EffScope   = TextMap EffDef

type TypeSubst    = TasteMap Typ
type TypeArgSubst = TasteMap TypeArg
type EffSubst     = TasteMap EffCons
type RowSubst     = TasteMap EffRow

data Scope = Scope {
  types         :: TypeScope,
  values        :: ValueScope,
  effects       :: EffScope,
  -- | The declarations of the enumerations in scope.  A type is enough to
  --   name an enum, but a @match@ has to know its cases to be checked for
  --   exhaustiveness, so the declaration is kept next to the type.
  enums         :: TextMap EnumDef,

  handlerSig    :: Maybe HandlerSig,

  typeSubst     :: TypeSubst,
  typeArgSubst  :: TypeArgSubst,
  effSubst      :: EffSubst,
  rowSubst      :: RowSubst,

  effLacks      :: TasteMap (Set Text),
  rowLacks      :: TasteMap (Set Text),

  parent        :: Maybe Scope,
  -- | Spelling hints, not bindings: for every imported name, the
  --   @Module::name@ the loader would resolve if the reader wrote it.  They
  --   exist so a name that an import renamed can be pointed at the qualified
  --   spelling; they are never added to the table of values.
  qualifiedHints :: [Text],
  -- | Names imported only in the qualified table, with one qualified spelling
  --   for each.  A use of the bare name is pointed at that spelling and at the
  --   selective or wildcard import that would make it unqualified.
  qualifiedOnlyHints :: [(Text, Text)],
  -- | Names an import did not bring because the module's export list leaves
  --   them out, with the module that declares them.  Like 'qualifiedHints'
  --   these are not bindings: they are how a use is told that the name exists
  --   but is private, instead of being offered a did-you-mean for another.
  privateHints :: [(Text, Text)],
  -- | Opaque declarations in scope, keyed by their nominal identity: the
  --   defining module path and the declaration's own name.
  opaques :: Map.Map (Text, Text) OpaqueDef,
  -- | Foreign-type declarations in scope, keyed by the local spelling.
  foreigns :: Map.Map Text ForeignTypeDef,
  -- | Foreign-effect declarations in scope, keyed by the local spelling.
  foreignEffects :: Map.Map Text ForeignEffectDef,
  -- | The file path of the module whose declarations are being checked.
  currentModule :: Text
} deriving (Show)

data TypedExpr = MkTypedExpr {
    teSpan :: Span
  , teNode :: TypedExprNode
  }

-- | The shape of a typed expression, without its position.
data TypedExprNode =
    TEIntNode Integer
  | TEFloatNode Scientific
  | TEBooleanNode Bool
  | TEStringNode Text
  | TENilNode
  | TEXVarNode Text Typ
  | TEArrayNode Typ EffRow [TypedExpr]
  | TEPairNode EffRow TypedExpr TypedExpr
  -- | @[start, step; bound]@: the element type and the three operands.
  | TERangeNode Typ TypedExpr TypedExpr TypedExpr
  -- | An array literal with at least one spread entry.  Ordinary elements are
  --   delayed cells; a spread source is forced to WHNF when the literal is
  --   evaluated and contributes its element cells.
  | TEArraySpreadNode Typ EffRow [TArrayEntry]
  -- | @[ element | pattern1 in source1 [if guard1] | ... ]@: the generators
  --   in source order, the element expression and the result array type.
  | TEComprehensionNode [TComprehensionGenerator] TypedExpr Typ
  | TEXLambdaNode Lambda
  | TENLambdaNode NativeLambdaSign
  | TEApplyNode TypedExpr TypedExpr
  | TERecordNode (Maybe TypedExpr) [TERecordProp] EffRow
  | TEHandleNode Handler Typ
  | TEParenNode Block
  | TEResumeNode TypedExpr Typ
  | TELetNode LetPattern TypedExpr TypedExpr
  -- | @using name = acquire in body@.  'UsingRelease' carries the release
  --   operation selected by the checker so the evaluator can call it
  --   directly on every exit from the body.
  | TEUsingNode Text TypedExpr TypedExpr UsingRelease
  | TEPropAccessNode TypedExpr Text Typ
  | TEIfElseNode TypedExpr TypedExpr TypedExpr
  -- | @e : T@.  The annotation is transparent at run time: the expression is
  --   evaluated as if it were written alone.
  | TEAnnotNode TypedExpr Typ
  -- | @e with [T]@: the expression, the run-time types of its type
  --   arguments, and whether the interpreter must pass them to the value.
  --   For an ordinary polymorphic name the types are erased and the flag is
  --   false; a type-directed native such as @parse@ receives them.
  | TEWithNode TypedExpr [TypeRep] Bool
  -- | A type boundary that seals opaque values with their defining module
  --   and unwraps them where the representation is visible.
  | TECoerceNode TypedExpr Typ TypeRep
  -- | @match e to clauses@: the subject, the type the whole form has, and the
  --   clauses, each with the patterns it accepts, an optional guard and the
  --   block it selects.
  | TEMatchNode TypedExpr Typ [TMatchClause]
  deriving (Show)

-- | One entry of a spread array literal.
data TArrayEntry
  = TAEElem TypedExpr
  | TAESpread TypedExpr
  deriving (Show)

-- | One generator of a comprehension: its pattern, source and optional guard.
data TComprehensionGenerator = TComprehensionGenerator LetPattern TypedExpr (Maybe TypedExpr)
  deriving (Show)

pattern TEInt :: Integer -> TypedExpr
pattern TEInt i <- MkTypedExpr _ (TEIntNode i) where
  TEInt i = MkTypedExpr noSpan (TEIntNode i)

pattern TEFloat :: Scientific -> TypedExpr
pattern TEFloat f <- MkTypedExpr _ (TEFloatNode f) where
  TEFloat f = MkTypedExpr noSpan (TEFloatNode f)

pattern TEBoolean :: Bool -> TypedExpr
pattern TEBoolean b <- MkTypedExpr _ (TEBooleanNode b) where
  TEBoolean b = MkTypedExpr noSpan (TEBooleanNode b)

pattern TEString :: Text -> TypedExpr
pattern TEString s <- MkTypedExpr _ (TEStringNode s) where
  TEString s = MkTypedExpr noSpan (TEStringNode s)

pattern TENil :: TypedExpr
pattern TENil <- MkTypedExpr _ TENilNode where
  TENil = MkTypedExpr noSpan TENilNode

pattern TEXVar :: Text -> Typ -> TypedExpr
pattern TEXVar n t <- MkTypedExpr _ (TEXVarNode n t) where
  TEXVar n t = MkTypedExpr noSpan (TEXVarNode n t)

pattern TEArray :: Typ -> EffRow -> [TypedExpr] -> TypedExpr
pattern TEArray t r es <- MkTypedExpr _ (TEArrayNode t r es) where
  TEArray t r es = MkTypedExpr noSpan (TEArrayNode t r es)

pattern TEPair :: EffRow -> TypedExpr -> TypedExpr -> TypedExpr
pattern TEPair r l e <- MkTypedExpr _ (TEPairNode r l e) where
  TEPair r l e = MkTypedExpr (mergeSpan (teSpan l) (teSpan e)) (TEPairNode r l e)

pattern TERange :: Typ -> TypedExpr -> TypedExpr -> TypedExpr -> TypedExpr
pattern TERange t start step bound <- MkTypedExpr _ (TERangeNode t start step bound) where
  TERange t start step bound =
    MkTypedExpr (mergeSpan (teSpan start) (mergeSpan (teSpan step) (teSpan bound)))
      (TERangeNode t start step bound)

pattern TEArraySpread :: Typ -> EffRow -> [TArrayEntry] -> TypedExpr
pattern TEArraySpread t r entries <- MkTypedExpr _ (TEArraySpreadNode t r entries) where
  TEArraySpread t r entries =
    MkTypedExpr (mergeSpans [teSpan (teArrayEntryExpr e) | e <- entries])
      (TEArraySpreadNode t r entries)

teArrayEntryExpr :: TArrayEntry -> TypedExpr
teArrayEntryExpr (TAEElem e) = e
teArrayEntryExpr (TAESpread e) = e

pattern TEComprehension :: [TComprehensionGenerator] -> TypedExpr -> Typ -> TypedExpr
pattern TEComprehension gens element t <- MkTypedExpr _ (TEComprehensionNode gens element t) where
  TEComprehension gens element t =
    MkTypedExpr (mergeSpans (map teComprehensionGenSpan gens <> [teSpan element]))
      (TEComprehensionNode gens element t)

teComprehensionGenSpan :: TComprehensionGenerator -> Span
teComprehensionGenSpan (TComprehensionGenerator _ source guard) =
  mergeSpan (teSpan source) (maybe noSpan teSpan guard)

pattern TEXLambda :: Lambda -> TypedExpr
pattern TEXLambda l <- MkTypedExpr _ (TEXLambdaNode l) where
  TEXLambda l = MkTypedExpr noSpan (TEXLambdaNode l)

pattern TENLambda :: NativeLambdaSign -> TypedExpr
pattern TENLambda l <- MkTypedExpr _ (TENLambdaNode l) where
  TENLambda l = MkTypedExpr noSpan (TENLambdaNode l)

pattern TEApply :: TypedExpr -> TypedExpr -> TypedExpr
pattern TEApply f x <- MkTypedExpr _ (TEApplyNode f x) where
  TEApply f x = MkTypedExpr (mergeSpan (teSpan f) (teSpan x)) (TEApplyNode f x)

pattern TERecord :: Maybe TypedExpr -> [TERecordProp] -> EffRow -> TypedExpr
pattern TERecord a ps r <- MkTypedExpr _ (TERecordNode a ps r) where
  TERecord a ps r =
    MkTypedExpr (mergeSpans (maybe [] (\x -> [teSpan x]) a <> map (teSpan . terExpr) ps)) (TERecordNode a ps r)

pattern TEHandle :: Handler -> Typ -> TypedExpr
pattern TEHandle h t <- MkTypedExpr _ (TEHandleNode h t) where
  TEHandle h t = MkTypedExpr noSpan (TEHandleNode h t)

pattern TEParen :: Block -> TypedExpr
pattern TEParen b <- MkTypedExpr _ (TEParenNode b) where
  TEParen b = MkTypedExpr noSpan (TEParenNode b)

pattern TEResume :: TypedExpr -> Typ -> TypedExpr
pattern TEResume e t <- MkTypedExpr _ (TEResumeNode e t) where
  TEResume e t = MkTypedExpr (teSpan e) (TEResumeNode e t)

pattern TELet :: LetPattern -> TypedExpr -> TypedExpr -> TypedExpr
pattern TELet p w b <- MkTypedExpr _ (TELetNode p w b) where
  TELet p w b = MkTypedExpr (mergeSpan (teSpan w) (teSpan b)) (TELetNode p w b)

pattern TEUsing :: Text -> TypedExpr -> TypedExpr -> UsingRelease -> TypedExpr
pattern TEUsing n w b rel <- MkTypedExpr _ (TEUsingNode n w b rel) where
  TEUsing n w b rel =
    MkTypedExpr (mergeSpan (teSpan w) (teSpan b)) (TEUsingNode n w b rel)

pattern TEPropAccess :: TypedExpr -> Text -> Typ -> TypedExpr
pattern TEPropAccess e n t <- MkTypedExpr _ (TEPropAccessNode e n t) where
  TEPropAccess e n t = MkTypedExpr (teSpan e) (TEPropAccessNode e n t)

pattern TEIfElse :: TypedExpr -> TypedExpr -> TypedExpr -> TypedExpr
pattern TEIfElse p t f <- MkTypedExpr _ (TEIfElseNode p t f) where
  TEIfElse p t f =
    MkTypedExpr (mergeSpan (teSpan p) (mergeSpan (teSpan t) (teSpan f))) (TEIfElseNode p t f)

-- | @e : T@.  The span is the one of the annotated expression, so an error
--   inside the annotation is reported where the reader reads it.
pattern TEAnnot :: TypedExpr -> Typ -> TypedExpr
pattern TEAnnot e t <- MkTypedExpr _ (TEAnnotNode e t) where
  TEAnnot e t = MkTypedExpr (teSpan e) (TEAnnotNode e t)

pattern TEMatch :: TypedExpr -> Typ -> [TMatchClause] -> TypedExpr
pattern TEMatch e t cs <- MkTypedExpr _ (TEMatchNode e t cs) where
  TEMatch e t cs = MkTypedExpr (teSpan e) (TEMatchNode e t cs)

-- | @e with [T]@.  The node is transparent: its type is the type of the
--   expression it wraps, which already has the type arguments substituted.
pattern TEWith :: TypedExpr -> [TypeRep] -> Bool -> TypedExpr
pattern TEWith e reps passed <- MkTypedExpr _ (TEWithNode e reps passed) where
  TEWith e reps passed = MkTypedExpr (teSpan e) (TEWithNode e reps passed)

pattern TECoerce :: TypedExpr -> Typ -> TypeRep -> TypedExpr
pattern TECoerce e t rep <- MkTypedExpr _ (TECoerceNode e t rep) where
  TECoerce e t rep = MkTypedExpr (teSpan e) (TECoerceNode e t rep)

{-# COMPLETE TEInt, TEFloat, TEBoolean, TEString, TENil, TEXVar, TEArray
   , TEPair, TERange, TEArraySpread, TEComprehension, TEXLambda, TENLambda
   , TEApply, TERecord, TEHandle, TEParen, TEResume, TELet, TEUsing
   , TEPropAccess, TEIfElse, TEAnnot, TEMatch, TEWith, TECoerce #-}

-- | Move a typed expression to the given span.
atTypedSpan :: Span -> TypedExpr -> TypedExpr
atTypedSpan s e = e {teSpan = s}

instance Show TypedExpr where
  show = \case
    TEInt i -> show i
    TEFloat f -> show f
    TEBoolean b -> show b
    TEString s -> show s
    TENil -> "Nil"
    TEXVar v t -> "(XVar " <> show v <> " " <> show t <> ")"
    TEArray t r entries -> "(Array " <> show t <> " " <> show r <> " (" <> unwords (map show entries) <> "))"
    TEPair r l e -> "(Pair " <> show r <> " " <> show l <> " " <> show e <> ")"
    TERange t s st b -> "(Range " <> show t <> " " <> show s <> " " <> show st <> " " <> show b <> ")"
    TEArraySpread t r es -> "(ArraySpread " <> show t <> " " <> show r <> " " <> show es <> ")"
    TEComprehension gens e t ->
      "(Comprehension " <> show gens <> " " <> show e <> " " <> show t <> ")"
    TEXLambda lam -> "(XLambda " <> show lam <> ")"
    TENLambda lam -> "(NLambda " <> show lam <> ")"
    TEApply f x -> "(Apply " <> show f <> " " <> show x <> ")"
    TERecord Nothing props _ -> "(Record " <> show props <> ")"
    TERecord (Just anchor) props r -> "(Record-extend " <> show r <> " " <> show anchor <> " | " <> show props <> ")"
    TEHandle handler t -> "(Handle " <> show handler <> " " <> show t <> ")"
    TEParen (stats, expr) -> "(Paren " <> unwords (map show stats) <> " " <> show expr <> ")"
    TEResume expr t -> "(Resume " <> show expr <> " " <> show t <> ")"
    TELet pat bound body -> "(Let " <> show pat <> " " <> show bound <> " " <> show body <> ")"
    TEUsing n bound body rel -> "(Using " <> show n <> " " <> show bound <> " " <> show body <> " " <> show rel <> ")"
    TEPropAccess expr field t -> "(Prop " <> show expr <> " " <> show field <> " " <> show t <> ")"
    TEIfElse cond thenExpr elseExpr -> "(If " <> show cond <> " " <> show thenExpr <> " " <> show elseExpr <> ")"
    TEAnnot e t -> "(Annot " <> show e <> " " <> show t <> ")"
    TEWith e reps passed -> "(With " <> show e <> " " <> show reps <> " " <> show passed <> ")"
    TECoerce e t _ -> "(Coerce " <> show e <> " " <> show t <> ")"
    TEMatch e t cs -> "(Match " <> show e <> " " <> show t <> " " <> show (length cs) <> ")"

instance Pretty TypedExpr where
  pretty = \case
    TEInt i -> T.pack $ show i
    TEFloat f -> T.pack $ show f
    TEBoolean b -> if b then "true" else "false"
    TEString s -> "'" <> s <> "'"
    TENil -> "()"
    TEXVar n _ -> n
    TEArray _ _ es -> T.concat ["[", T.concat $ map pretty es ,"]"]
    TEPair _ l r -> T.concat ["(", pretty l, ", ", pretty r, ")"]
    TERange _ s st b -> T.concat ["[", pretty s, ", ", pretty st, "; ", pretty b, "]"]
    TEArraySpread _ _ es ->
      T.concat ["[", T.intercalate ", " (map prettyEntry es), "]"]
      where
        prettyEntry (TAEElem e) = pretty e
        prettyEntry (TAESpread e) = "... " <> pretty e
    TEComprehension gens e _ ->
      T.concat [
        "[", pretty e,
        T.concat (map prettyGen gens),
        "]"
      ]
      where
        prettyGen (TComprehensionGenerator p s g) =
          T.concat [
            " | ", T.pack (show p), " in ", pretty s,
            maybe "" (\x -> " if " <> pretty x) g
          ]
    TEXLambda l -> pretty l
    TENLambda _ -> "!closure!"
    TEApply f e -> pretty f <> " " <> pretty e
    TERecord Nothing ps _ -> T.concat ["${", T.intercalate "; " $ map pretty ps, "}"]
    TERecord (Just anchor) ps _ -> T.concat ["${", pretty anchor, " | ", T.intercalate "; " $ map pretty ps, "}"]
    TEHandle h _ -> pretty h
    TEParen b -> "(" <> pretty b <> ")"
    TEResume e _ -> "resume " <> pretty e
    -- -- Let LetPattern TypedExpr TypedExpr
    -- PropAccess e n -> pretty e <> "@" <> n
    TEIfElse p t f -> "if " <> pretty p <> " then " <> pretty t <> " else " <> pretty f
    TEAnnot e t -> pretty e <> " : " <> pretty t
    TEWith e reps _ ->
      pretty e <> " with [" <> T.intercalate "; " (map pretty reps) <> "]"
    TECoerce e _ _ -> pretty e
    TEUsing n bound body _ ->
      "using " <> n <> " = " <> pretty bound <> " in " <> pretty body
    TEMatch e _ cs -> T.concat [
        "match ", pretty e, " to ", T.concat (map ((" " <>) . pretty) cs)
      ]
    e -> T.pack $ show e

data TERecordProp = TERecordProp {
    terMut :: Mutability,
    terName :: Text,
    terType :: Typ,
    terExpr :: TypedExpr
  } deriving Show

instance Pretty TERecordProp

data Lambda = Lambda {
    lTvars :: [Taste],
    lEvars :: [Taste],
    lArg   ::  Text,
    lArgT  ::  Typ,
    lRetT  ::  Typ,
    lFxs   ::  EffRow,
    lBlock ::  Block,
    -- | Does the lambda use one of its own type parameters to build a value?
    --   Such a lambda consumes its type arguments before its value argument.
    lTypeDirected :: Bool
  }

instance Show Lambda where
  show (Lambda ts es arg argT retT fxs block _) =
    concat [
      "(Lambda",
      if null ts then "" else " [" <> unwords (map show ts) <> "]",
      if null es then "" else " {" <> unwords (map show es) <> "}",
      " (", show arg, " : ", show argT, ") : ",
      show fxs, " ", show retT,
      " ", show block,
      ")"
    ]

instance Pretty Lambda where
  pretty (Lambda ts es arg argT retT fxs block _) =
    T.concat [
      "{",
      if null ts then "" else " [" <> T.unwords (map pretty ts) <> "]",
      if null es then "" else " {" <> T.unwords (map pretty es) <> "}",
      " (", pretty arg, " : ", pretty argT, ")",
      case fxs of
        RClosed [] -> " : "
        _ -> " : " <> pretty fxs <> " ",
      pretty retT,
      " = ", pretty block, "}"
    ]

type Block = ([Stat], TypedExpr)

-- | The region a block covers, derived from its parts.
blockSpan :: Block -> Span
blockSpan (stats, e) = mergeSpans (map tStatSpan stats <> [teSpan e])

instance Pretty Block where
  pretty (stats, e) = T.concat [
      T.intercalate "; " $ map pretty stats,
      if null stats then "" else "; ",
      pretty e
    ]

-- | A statement of the typed IR, with the source region it came from.
data Stat = MkStat {
    tStatSpan :: Span
  , tStatNode :: StatNode
  }

-- | The shape of a typed statement, without its position.
data StatNode =
    BindNode Bool Mutability Text TypedExpr
  -- | @x := e@ or @r@a@b := e@: the leading name, the fields walked from it,
  --   and the right-hand side.
  | RebindNode Text [Text] TypedExpr
  | ExprNode TypedExpr
  deriving (Show)

pattern Bind :: Bool -> Mutability -> Text -> TypedExpr -> Stat
pattern Bind rec m n e <- MkStat _ (BindNode rec m n e) where
  Bind rec m n e = MkStat (teSpan e) (BindNode rec m n e)

pattern Rebind :: Text -> [Text] -> TypedExpr -> Stat
pattern Rebind n path e <- MkStat _ (RebindNode n path e) where
  Rebind n path e = MkStat (teSpan e) (RebindNode n path e)

pattern Expr :: TypedExpr -> Stat
pattern Expr e <- MkStat _ (ExprNode e) where
  Expr e = MkStat (teSpan e) (ExprNode e)

{-# COMPLETE Bind, Rebind, Expr #-}

-- | Move a statement to the given span.
atTypedStatSpan :: Span -> Stat -> Stat
atTypedStatSpan s st = st {tStatSpan = s}

instance Show Stat where
  show (MkStat _ n) = show n

instance Pretty Stat where
  pretty = pretty . tStatNode

instance Pretty StatNode where
  pretty = \case
    BindNode rec m n e -> T.concat [pretty m, if rec then " rec" else "", " ", n, " = ", pretty e]
    RebindNode n path e -> T.concat [n, T.concat (map (T.append "@") path), " := ", pretty e]
    ExprNode e -> pretty e

data FunctDecl = FunctDecl {
    fName  :: Text,
    fTvars  :: [Text],
    fEvars  :: [Text],
    fArgs  :: [(Text, Typ)],
    fRet    :: (Maybe EffRow, Typ),
    fBlock :: Block,
    -- | The type parameters the function consumes at run time, in the order
    --   the call supplies them.  Empty for an ordinary function; for a
    --   type-directed one it is the scheme's type variables, which is exactly
    --   what a call writes after `with`.
    fHiddenTypes :: [Text]
  }

instance Show FunctDecl where
  show (FunctDecl n ts es args (retR, retT) block _) =
    concat [
      "(FunctDecl ", show n,
      if null ts then "" else " [" <> unwords (map show ts) <> "]",
      if null es then "" else " {" <> unwords (map show es) <> "}",
      if null args then "()" else unwords (map show args),
      maybe "" ((" " <>) . show) retR,
      show retT,
      show block,
      ")"
    ]

-- | A checked @module val@ declaration.
data ConstDecl = ConstDecl {
    tcName :: Text,
    tcType :: Typ,
    tcExpr :: TypedExpr
  } deriving (Show)

instance Pretty ConstDecl where
  pretty (ConstDecl n t e) =
    T.concat ["module val ", n, " : ", pretty t, " = ", pretty e]

instance Pretty FunctDecl where
  pretty (FunctDecl n ts es args (retR, retT) block _) =
    T.concat [
      "funct ", n,
      if null ts then "" else " [" <> T.unwords ts <> "]",
      if null es then "" else " {" <> T.unwords es <> "}",
      if null args then "()" else T.unwords $
        flip map args $ \(n', t) ->
          T.concat ["(", n', " : ", pretty t,")"],
      " : ",
      maybe "" ((<> " ") . pretty) retR,
      pretty retT, " = ", pretty block
    ]

--eff block clauses then
data Handler =
  -- NativeHandler ECons TypedExpr [NativeHandlerClause] (Maybe NativeLambdaSign)
  -- |
  Handler ECons Block [HandlerClause] Lambda

instance Show Handler where
  show (Handler eff block clauses mThen) =
    concat [
      "(handler (effect ",
      show eff,
      ") (block ",
      show block,
      ") (clauses ", unwords (map show clauses), ")",
      " (then " <> show mThen <> ")",
      ")"
    ]

instance Pretty Handler where
  pretty (Handler eff block clauses _then) =
    T.concat [
      "under ", pretty eff, " to ", pretty block,
      "handle ",
        if null clauses then "" else T.unwords $ map pretty clauses,
      " | then ", pretty _then
    ]

-- op name, lambda, resume amount, args amount
type HandlerClause = (Text, Lambda, ResumeInfo, Int)

instance Pretty HandlerClause where
  pretty (n, lam, _, _) =
    T.concat [
      "| ", n, "(", lam.lArg, " : ", pretty lam.lArgT,
      ") => ", pretty lam.lBlock
    ]

data TopLevelStat =
  SFunctDef FunctDecl
  | SConstDef ConstDecl
  | STypeDef Text [Text] {-[String]-} Typ
  | SEffDef EffDef
  | SRowDef RowDef
  | SEnumDef EnumDef
  | SOpaqueDef OpaqueDef
  | SForeignTypeDef ForeignTypeDef
  | SForeignEffectDef ForeignEffectDef
  deriving (Show)

instance Pretty TopLevelStat where
  pretty = \case
    SFunctDef f -> pretty f
    SConstDef c -> pretty c
    STypeDef n ts t ->
      let ts' = if null ts then "" else T.concat ["[", T.concat ts, "]"] in
      T.concat ["type ", n, ts', " = ", pretty t]
    SEffDef e -> pretty e
    SRowDef r -> pretty r
    SEnumDef e -> pretty e
    SOpaqueDef d ->
      T.concat ["opaque type ", opaqueName d, " = ", pretty (opaqueRepr d)]
    SForeignTypeDef d ->
      T.concat ["foreign '", foreignLibrary d, "' type ", foreignName d, " ", foreignClose d]
    SForeignEffectDef d -> pretty d

type Chunk = Module TopLevelStat

-- | A pattern of a @match@ clause, after checking.
--
--   The checker resolves what a name binds and what a @val@ pattern compares
--   against, so the interpreter never has to look anything up: the comparison
--   is already a typed expression, and every name carries the type it binds.
data TPattern = MkTPattern {
    tpSpan :: Span
  , tpNode :: TPatternNode
  } deriving (Show)

data TPatternNode =
    TPInt Integer
  | TPFloat Scientific
  | TPString Text
  | TPBoolean Bool
  | TPNil
  -- | A name binds the component it stands for, at the type it has there.
  --   A `var` component of an enumeration keeps its mutability, so the name
  --   is a mutable alias of the field cell; every other binder is `val`.
  | TPName Text Typ Mutability
  -- | @val e@a@: the value must equal the one the path holds, by @==@.
  | TPValue TypedExpr
  | TPArray [TPattern] (Maybe TPattern)
  | TPTuple [TPattern]
  | TPCon Text [TPattern]
  | TPAs TPattern Text Typ Mutability
  | TPCast TPattern Typ
  | TPWildcard
  -- | A record pattern: field index in the canonical sorted order, field name,
  --   field mutability and the sub-pattern, plus a partial flag for `...`.
  | TPRecord [(Int, Text, Mutability, TPattern)] Bool
  | TPStarts TPattern TPattern
  | TPEnds TPattern TPattern
  deriving (Show)

instance Pretty TPattern where
  pretty (MkTPattern _ n) = pretty n

instance Pretty TPatternNode where
  pretty = \case
    TPInt i -> T.pack $ show i
    TPFloat f -> T.pack $ show f
    TPString s -> T.concat ["'", s, "'"]
    TPBoolean b -> if b then "true" else "false"
    TPNil -> "()"
    TPName n _ _ -> n
    TPValue e -> T.concat ["val ", pretty e]
    TPArray ps t ->
      T.concat ["[", T.unwords (map pretty ps), maybe "" (("; " <>) . pretty) t, "]"]
    TPTuple ps -> T.intercalate ", " $ map pretty ps
    TPCon n ps -> T.unwords $ ("#" <> n) : map pretty ps
    TPAs p n _ _ -> T.concat [pretty p, " as ", n]
    TPCast p t -> T.concat [pretty p, " : ", pretty t]
    TPWildcard -> "_"
    TPRecord fs partial -> T.concat [
        "#{",
        T.intercalate "; " (
          [T.concat [n, " = ", pretty p] | (_, n, _, p) <- fs]
          <> ["..." | partial]
        ),
        "}"
      ]
    TPStarts l r -> T.concat [pretty l, " |-> ", pretty r]
    TPEnds l r -> T.concat [pretty l, " <-| ", pretty r]

-- | One clause of a @match@: the patterns it accepts, an optional guard and
--   the block it selects.
data TMatchClause = TMatchClause [TPattern] (Maybe TypedExpr) Block
  deriving (Show)

instance Pretty TMatchClause where
  pretty (TMatchClause ps g b) = T.concat [
      "| ", T.unwords $ map pretty ps,
      maybe "" ((" if " <>) . pretty) g,
      " => ", pretty b
    ]

typeOfTypedExpr :: TypedExpr -> Either Text Typ
typeOfTypedExpr = \case
  TEInt _ -> Right TInt
  TEFloat _ -> Right TFloat
  TEBoolean _ -> Right TBoolean
  TEString _ -> Right TString
  TENil -> Right TNil
  TEXVar _ t -> Right t
  -- The payload of the node is the element type, not the type of the array.
  -- Returning it directly made `[5]` have type `Int`, so no array could be
  -- given the annotation `[Int]`; only the empty array slipped through,
  -- because its element type `Nothing` unifies with anything.
  TEArray t r _ -> Right (TArray t r)
  TEPair r l e -> TPair <$> typeOfTypedExpr l <*> typeOfTypedExpr e <*> pure r
  TERange t _ _ _ -> Right (TArray t (RClosed []))
  TEArraySpread t r _ -> Right (TArray t r)
  TEComprehension _ _ t -> Right t
  TEXLambda (TypedIR.Lambda _ _ _ argT retT fxs _ _) -> Right . TFunct $ Funct argT retT fxs
  TENLambda (NativeLambdaSign _ argT retT fxs) -> Right . TFunct $ Funct argT retT fxs
  TEApply f _ ->
    typeOfTypedExpr f >>= \case
      TFunct (Funct _ ret' _) -> pure ret'
      r -> Left $ "typeOfTypedExpr [TEApply]| Apply of non-function: " <> T.pack (show r)
  TERecord _ props r -> Right $ TRecord [TRecordProp mut name t Nothing noSpan | TERecordProp mut name t _ <- props] r
  -- TEWith _ _ _ t -> t
  TEHandle _ t -> Right t
  TEParen block -> typeOfTypedBlock block
  TEResume _ t -> Right t
  TELet _ _ body -> typeOfTypedExpr body
  TEUsing _ _ body _ -> typeOfTypedExpr body
  TEPropAccess _ _ t -> Right t
  TEIfElse _ thenExpr _ -> typeOfTypedExpr thenExpr
  TEAnnot _ t -> Right t
  TEWith e _ _ -> typeOfTypedExpr e
  TECoerce _ t _ -> Right t
  -- The checker stores the type of the whole form in the node: every clause
  -- has that type already, and the clauses may be empty of a common subject.
  TEMatch _ t _ -> Right t

typeOfTypedBlock :: TypedIR.Block -> Either Text Typ
typeOfTypedBlock = typeOfTypedExpr . snd