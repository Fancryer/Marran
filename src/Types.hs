{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Types (
  Taste(..),
  Typ(..),
  CScalar(..),
  OpaqueDef(..),
  ForeignTypeDef(..),
  ForeignEffectDef(..),
  UsingRelease(..),
  EffRow(..),
  EffCons(..),
  ECons(..),
  EffDef(..),
  Expr(..),
  ExprNode(..),
  ArrayExprEntry(..),
  ComprehensionGenerator(..),
  pattern Int,
  pattern Float,
  pattern Boolean,
  pattern String,
  pattern Nil,
  pattern XVar,
  pattern Array,
  pattern Pair,
  pattern XLambda,
  pattern NLambda,
  pattern Apply,
  pattern Record,
  pattern With,
  pattern Handle,
  pattern Paren,
  pattern Resume,
  pattern Let,
  pattern Using,
  pattern PropAccess,
  pattern IfElse,
  pattern Annot,
  pattern Match,
  pattern Range,
  pattern ArraySpread,
  pattern Comprehension,
  atSpan,
  -- Scope(..),
  Block,
  blockSpan,
  -- NativeBlock,
  Stat(..),
  StatNode(..),
  pattern Bind,
  pattern Assign,
  pattern Expr,
  atStatSpan,
  Lambda(..),
  -- NativeLambda(..),
  TopLevelStat(..),
  topLevelSpan,
  topLevelDoc,
  FunctDecl(..),
  ConstDecl(..),
  Handler(..),
  HandlerSig(..),
  Chunk,
  Mutability(..),
  -- NativeHandlerClause,
  NativeLambdaSign(..),
  AtomLetPattern(..),
  TRecordProp(..),
  ERecordProp(..),
  Scheme(..),
  TypeScheme,
  EffScheme,
  TypeArg(..),
  TARecordProp(..),
  Funct(..),
  RowDef(..),
  rowDoc,
  LambdaParam(..),
  LetPattern(..),
  LetPatternRecordProp(..),
  HandlerClause,
  Pattern(..),
  PatternNode(..),
  PatternField(..),
  MatchClause(..),
  EnumDef(..),
  EnumCase(..),
  enumName,
  enumParams,
  enumCases,
  enumCaseName,
  enumCaseFields,
  enumCaseDoc,
  enumCaseSpan,
  enumDoc,
  constructorTyp,
  TasteMap,
  tasteName,
  tasteDisplay,
  metaLevel,
  isSkolem,
  tfunc,
  pureFunct,
  pureTFunc,
  handlerCons,
  effName,
  effDoc,
  effOpDoc,
  effOpSpan,
  countArgs,
  monoScheme,
  typeArgToTyp,
  typToTypeArg
) where
import Data.Char (isDigit)
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Scientific (Scientific)
import Utils (Pretty (..))
import GHC.Generics (Generic)
import Sexp (Sexp (..))
import Text.Printf (PrintfArg (formatArg))
import Data.Set (Set)
import Data.Map (Map)
import qualified Data.Map as Map
import Span (Span, noSpan, mergeSpan, mergeSpans)
import Module (Module(..))
import CScalar (CScalar(..))

-- TODO: replace name-based reachability with binding-identity-based analysis;
-- reduce false positives caused by shadowing.
data Taste =
  Meta Text Int Int     -- name id lvl
  | Skolem Text Int Int -- name id lvl
  | Bound Text Int      -- name id
  deriving (Show, Generic)

instance Sexp Taste

-- | The spelling to show a reader.
--
--   The elaborator invents a 'Meta' for every type variable the program writes
--   without declaring it, and gives it a negative number so it cannot collide
--   with a checker meta.  Such a meta is a variable the reader named: showing
--   `_` would erase the name from every signature that relies on inference.
--   The checker's own metas and skolems are inference state, and printing their
--   counters (`m476`) tells the reader nothing, so an unsolved one stays a
--   hole.  Named bound variables keep the spelling the program wrote.
tasteDisplay :: Taste -> Text
tasteDisplay = \case
  Meta name ident _
    | ident < 0 -> name
    | generated name -> "_"
    | otherwise -> name
  Skolem s _ _
    | generated s -> "_"
    | otherwise -> s
  Bound b ident
    | ident < 0 -> b
    | generated b -> "_"
    | otherwise -> b
  where
    generated name = case T.uncons name of
      Just (prefix, rest) ->
        prefix `elem` ("msb" :: String) && not (T.null rest) && T.all isDigit rest
      Nothing -> False

instance Pretty Taste where
  pretty t = tasteDisplay t

instance Eq Taste where
  Meta _ lid _ == Meta _ rid _ = lid == rid
  Skolem _ lid _ == Skolem _ rid _ = lid == rid
  Bound _ lid == Bound _ rid = lid == rid
  _ == _ = False

instance Ord Taste where
  Meta _ lid _ `compare` Meta _ rid _ = lid `compare` rid
  Skolem _ lid _ `compare` Skolem _ rid _ = lid `compare` rid
  Bound _ lid `compare` Bound _ rid = lid `compare` rid
  Meta {} `compare` _ = GT
  Skolem {} `compare` Meta {} = LT
  Skolem {} `compare` Bound {} = GT
  Bound {} `compare` _ = LT


type TasteMap = Map Taste

-- | An opaque alias: the module that defines it, the declaration's name and
--   its type arguments.  Two opaque types are the same only when all three
--   agree, even when their representations happen to coincide.
data OpaqueDef = OpaqueDef {
    opaqueModule :: Text,
    opaqueName   :: Text,
    opaqueParams :: [Taste],
    opaqueRepr   :: Typ,
    opaqueDoc    :: Maybe Text
  } deriving (Show, Eq, Ord)

-- | A foreign handle declaration: its library, name and release operation.
data ForeignTypeDef = ForeignTypeDef {
    foreignLibrary :: Text,
    foreignName    :: Text,
    foreignClose   :: Text,
    foreignDoc     :: Maybe Text
  } deriving (Show, Eq, Ord)

-- | A declared foreign effect: the logical library and the operation names
--   with the C symbols they resolve to.
data ForeignEffectDef = ForeignEffectDef {
    foreignEffectName    :: Text,
    foreignEffectLibrary :: Text,
    foreignEffectOps     :: [(Text, Text, Funct)],
    foreignEffectDoc     :: Maybe Text,
    foreignEffectOpDocs  :: Map Text (Maybe Text),
    foreignEffectOpSpans :: Map Text Span
  } deriving (Show, Eq)

-- | What a @using@ expression calls on every exit from its body: the release
--   operation of the acquired handle's type, together with the nominal
--   library, type and effect it belongs to.
data UsingRelease = UsingRelease {
    usingReleaseLibrary   :: Text,
    usingReleaseType      :: Text,
    usingReleaseEffect    :: Text,
    usingReleaseOperation :: Text,
    usingReleaseSymbol    :: Text,
    usingReleaseCloseType :: Funct
  } deriving (Show, Eq, Ord)

data Typ =
  TInt
  | TFloat
  | TBoolean
  | TString
  -- | An opaque byte string, backed by one contiguous buffer.
  | TBytes
  | TNil
  | TNothing
  | TCScalar CScalar
  | TFlat Text
  | TArray Typ EffRow
  | TPair Typ Typ EffRow
  | TFunct Funct                -- arg -> row ret
  | TRecord [TRecordProp] EffRow
  -- | A declared enumeration: its name and the arguments of its parameters.
  --   The type is nominal -- two enums that happen to have the same cases are
  --   still two types -- so the name is compared before the arguments.
  | TEnum Text [TypeArg]
  -- | An opaque alias of a module: defining module, declaration name,
  --   arguments.  The representation lives in 'OpaqueDef'.
  | TOpaque Text Text [TypeArg]
  -- | A foreign handle: logical library and declaration name.
  | TForeign Text Text
  | TForall
    [Taste] [Taste] [Taste]
    (TasteMap (Set Text))
    (TasteMap (Set Text))
    Typ -- forall [a1 ... an] {e1 ... en | r1 ... rn} to {el1; ...; eln | rl1; ...; rln} ==> type
  | TVar Taste
  deriving (Show, Ord, Eq)

instance Pretty Typ where
  pretty = \case
    TInt -> "Int"
    TFloat -> "Float"
    TBoolean -> "Boolean"
    TString -> "String"
    TBytes -> "Bytes"
    TNil -> "()"
    TNothing -> "Nothing"
    TCScalar c -> pretty c
    TFlat n -> n
    TArray t r -> "[" <> pretty t <> "]" <> prettyPending r
    TPair l r fx ->
      "(" <> pretty l <> ", " <> pretty r <> ")" <> prettyPending fx
    TFunct f -> pretty f
    TRecord props r ->
      "#{" <> T.intercalate "; " (map pretty props) <>  "}" <> prettyPending r
    TEnum n args ->
      n <> if null args then "" else T.concat ["#[", T.intercalate "; " (map pretty args), "]"]
    TOpaque _ n args ->
      n <> if null args then "" else T.concat ["#[", T.intercalate "; " (map pretty args), "]"]
    TForeign _ n -> n
    TForall ts es rs els rls t
      | null ts && null es && null rs && Map.null els && Map.null rls -> pretty t
      | otherwise -> T.concat [
          "forall ",
          if null ts then "" else "[" <> T.unwords (map tasteDisplay ts) <> "]",
          if null es && null rs then "" else T.concat [
              "{", T.unwords (map tasteDisplay es),
              if null rs then "" else " | " <> T.unwords (map tasteDisplay rs),
              "}"
            ],
          lacks,
          " ==> ", pretty t
        ]
      where
        lacks = case (Map.elems els, Map.elems rls) of
          ([], []) -> ""
          (els', []) -> T.concat [" to {", T.pack $ show els', "}"]
          ([], rls') -> T.concat [" to {|", T.pack $ show rls', "}"]
          (els', rls') -> T.concat [" to {|", T.pack $ show els', " | ", T.pack $ show rls', "}"]

    TVar n -> tasteDisplay n

-- | The pending row of an aggregate type, printed only when it is not empty.
--
--   The paper writes it as @[T]@R@; the empty row is omitted to keep messages
--   short, and a row variable or an open row is always visible because it may
--   still grow.
prettyPending :: EffRow -> Text
prettyPending = \case
  RClosed [] -> ""
  r -> "@" <> pretty r

data Funct = Funct Typ Typ EffRow deriving (Show, Ord, Eq)
instance Pretty Funct where
  pretty (Funct i o fxs) = pretty i <> " -> " <> prettyFxs fxs <> pretty o

instance Pretty ForeignEffectDef where
  pretty def = T.concat [
      "foreign '", foreignEffectLibrary def, "' effect ", foreignEffectName def,
      T.concat
        [ T.concat [" '", sym, "' as ", op, " : ", pretty f]
        | (op, sym, f) <- foreignEffectOps def
        ],
      " end"
    ]


data Scheme a = Scheme {
  _ts :: [Taste],
  _es :: [Taste],
  _rs :: [Taste],
  _effLacks :: TasteMap (Set Text),
  _rowLacks :: TasteMap (Set Text),
  _a :: a
} deriving Show

type TypeScheme = Scheme Typ
-- unused, but potentitally could be implemented for row aliases
type EffScheme = Scheme EffRow

monoScheme :: Typ -> TypeScheme
monoScheme = Scheme [] [] [] Map.empty Map.empty

data TRecordProp = TRecordProp {
    tMut :: Mutability,
    tName :: Text,
    tTyp :: Typ,
    tDoc :: Maybe Text,
    tSpan :: Span
  }
  deriving (Show, Eq, Ord)

instance Pretty TRecordProp where
  pretty (TRecordProp m n t _ _) =
    T.unwords [pretty m, n, ":", pretty t]

data EffRow =
  RClosed [EffCons]       -- Закрытый ряд: {Console; File}
  | ROpen [EffCons] Taste -- Открытый ряд: {console; file | `e}
  | RVar Taste            -- Переменная ряда: `e
  deriving (Show, Ord, Eq, Generic)

instance Sexp EffRow

instance Pretty EffRow where
  pretty = \case
    RClosed cons -> "{" <> T.intercalate "; " (map pretty cons) <> "}"
    ROpen cons t -> "{" <> T.intercalate "; " (map pretty cons) <> " | `" <> tasteDisplay t <> "}"
    RVar n -> "`" <> tasteDisplay n

data EffCons = EffCons ECons | EVar Taste deriving (Ord, Eq, Generic)

data ECons = ECons Text [TypeArg] deriving (Ord, Eq, Generic)

instance Show ECons where
  show (ECons n []) = T.unpack n
  show (ECons n tas) = T.unpack n <> " " <> show tas

instance Pretty ECons where
  pretty (ECons n args) = case args of
    [] -> n
    _ -> n <> "[" <> T.intercalate "; " (map pretty args) <> "]"

instance Sexp ECons
instance Sexp EffCons

instance Show EffCons where
  show = \case
    EffCons (ECons n []) -> "EffCons " <> T.unpack n
    EffCons (ECons n tas) -> "EffCons " <> T.unpack n <> " " <> show tas
    EVar n -> "EVar " <> show n

instance Pretty EffCons where
  pretty = \case
    EffCons e -> pretty e
    EVar n -> "`" <> tasteDisplay n

-- | A declared effect: its name, the type parameters it abstracts over, and
--   its operations.
--
--   The parameters are kept as 'Taste's, not as names, because the operations
--   of the effect mention them by taste: a use site @Loop[Int]@ has to
--   replace exactly the variables the declaration bound, and two different
--   declarations may well use the same parameter name.
data EffDef = EffDef Text [Taste] [(Text, Funct)] (Maybe Text) (Map Text (Maybe Text)) (Map Text Span) deriving Show

effName :: EffDef -> Text
effName (EffDef n _ _ _ _ _) = n

effDoc :: EffDef -> Maybe Text
effDoc (EffDef _ _ _ d _ _) = d

effOpDoc :: EffDef -> Text -> Maybe Text
effOpDoc (EffDef _ _ _ _ docs _) name = Map.findWithDefault Nothing name docs

effOpSpan :: EffDef -> Text -> Maybe Span
effOpSpan (EffDef _ _ _ _ _ spans) name = Map.lookup name spans

instance Pretty EffDef where
  pretty (EffDef n ts ops _ _ _) =
    T.concat [
      "effect ",
      n,
      if null ts then " " else "[" <> T.intercalate "; " (map tasteName ts) <> "] ",
      T.intercalate "; " $ map (\(n', f) -> n' <> " : " <> pretty f) ops,
      " end"
    ]

data RowDef = RowDef Text [Text] EffRow (Maybe Text) deriving (Show, Generic)

rowDoc :: RowDef -> Maybe Text
rowDoc (RowDef _ _ _ d) = d

instance Pretty RowDef where
  pretty (RowDef n ts row _) = T.concat [
      "row ", n,
      if null ts then "" else T.concat ["[", T.intercalate "; " ts, "]"],
      " = ", pretty row
    ]

-- | An expression together with the region of source it came from.  The
--   elaborator copies the position of the AST node it came from; nodes that
--   have no corresponding source text get 'noSpan'.
data Expr = MkExpr {
    exprSpan :: Span
  , exprNode :: ExprNode
  } deriving (Eq, Ord, Show)

-- | The shape of an expression, without its position.
data ExprNode =
    IntNode Integer
  | FloatNode Scientific
  | BooleanNode Bool
  | StringNode Text
  | NilNode
  | XVarNode Text
  | ArrayNode [Expr]
  | PairNode Expr Expr
  | XLambdaNode Lambda
  | NLambdaNode NativeLambdaSign
  | ApplyNode Expr Expr
  | RecordNode (Maybe Expr) [ERecordProp]
  | WithNode Expr [TypeArg] [EffCons] [EffRow]
  | HandleNode Handler
  | ParenNode Block
  | ResumeNode Expr
  | LetNode LetPattern Expr Expr
  -- | @using name = acquire in body@: the handle acquired by @acquire@ is
  --   bound in @body@ and released on every exit from it.
  | UsingNode Text Expr Expr
  | PropAccessNode Expr Text
  | IfElseNode Expr Expr Expr
  -- | @e : T@: the type the reader claims for an expression.
  | AnnotNode Expr Typ
  -- | @match e to clauses@.
  | MatchNode Expr [MatchClause]
  -- | @[start, step; bound]@: a finite range literal.
  | RangeNode Expr Expr Expr
  -- | An array literal with at least one spread entry.
  | ArraySpreadNode [ArrayExprEntry]
  -- | @[ element | pattern1 in source1 [if guard1] | ... ]@: an eager array
  --   comprehension with one or more generators and a result expression.
  | ComprehensionNode [ComprehensionGenerator] Expr
  deriving (Eq, Ord, Show)

-- | One generator of a comprehension: the pattern, its array source and the
--   optional guard that sees this pattern and every earlier one.
data ComprehensionGenerator = ComprehensionGenerator LetPattern Expr (Maybe Expr)
  deriving (Eq, Ord, Show)

-- | One entry of an array literal before typing: an ordinary element or a
--   shallow spread of another array.
data ArrayExprEntry = AEEExp Expr | AEESpread Expr
  deriving (Eq, Ord, Show, Generic)

pattern Int :: Integer -> Expr
pattern Int i <- MkExpr _ (IntNode i) where
  Int i = MkExpr noSpan (IntNode i)

pattern Float :: Scientific -> Expr
pattern Float f <- MkExpr _ (FloatNode f) where
  Float f = MkExpr noSpan (FloatNode f)

pattern Boolean :: Bool -> Expr
pattern Boolean b <- MkExpr _ (BooleanNode b) where
  Boolean b = MkExpr noSpan (BooleanNode b)

pattern String :: Text -> Expr
pattern String s <- MkExpr _ (StringNode s) where
  String s = MkExpr noSpan (StringNode s)

pattern Nil :: Expr
pattern Nil <- MkExpr _ NilNode where
  Nil = MkExpr noSpan NilNode

pattern XVar :: Text -> Expr
pattern XVar n <- MkExpr _ (XVarNode n) where
  XVar n = MkExpr noSpan (XVarNode n)

pattern Array :: [Expr] -> Expr
pattern Array es <- MkExpr _ (ArrayNode es) where
  Array es = MkExpr (mergeSpans (map exprSpan es)) (ArrayNode es)

pattern Pair :: Expr -> Expr -> Expr
pattern Pair l r <- MkExpr _ (PairNode l r) where
  Pair l r = MkExpr (mergeSpan (exprSpan l) (exprSpan r)) (PairNode l r)

pattern XLambda :: Lambda -> Expr
pattern XLambda l <- MkExpr _ (XLambdaNode l) where
  XLambda l = MkExpr noSpan (XLambdaNode l)

pattern NLambda :: NativeLambdaSign -> Expr
pattern NLambda n <- MkExpr _ (NLambdaNode n) where
  NLambda n = MkExpr noSpan (NLambdaNode n)

pattern Apply :: Expr -> Expr -> Expr
pattern Apply f x <- MkExpr _ (ApplyNode f x) where
  Apply f x = MkExpr (mergeSpan (exprSpan f) (exprSpan x)) (ApplyNode f x)

pattern Record :: Maybe Expr -> [ERecordProp] -> Expr
pattern Record a ps <- MkExpr _ (RecordNode a ps) where
  Record a ps =
    MkExpr (mergeSpans (maybe [] (\x -> [exprSpan x]) a <> map (exprSpan . erExpr) ps)) (RecordNode a ps)

pattern With :: Expr -> [TypeArg] -> [EffCons] -> [EffRow] -> Expr
pattern With e ts es rs <- MkExpr _ (WithNode e ts es rs) where
  With e ts es rs = MkExpr (exprSpan e) (WithNode e ts es rs)

pattern Handle :: Handler -> Expr
pattern Handle h <- MkExpr _ (HandleNode h) where
  Handle h = MkExpr noSpan (HandleNode h)

pattern Paren :: Block -> Expr
pattern Paren b <- MkExpr _ (ParenNode b) where
  Paren b = MkExpr noSpan (ParenNode b)

pattern Resume :: Expr -> Expr
pattern Resume e <- MkExpr _ (ResumeNode e) where
  Resume e = MkExpr (exprSpan e) (ResumeNode e)

pattern Let :: LetPattern -> Expr -> Expr -> Expr
pattern Let p w b <- MkExpr _ (LetNode p w b) where
  Let p w b = MkExpr (mergeSpan (exprSpan w) (exprSpan b)) (LetNode p w b)

pattern Using :: Text -> Expr -> Expr -> Expr
pattern Using n w b <- MkExpr _ (UsingNode n w b) where
  Using n w b = MkExpr (mergeSpan (exprSpan w) (exprSpan b)) (UsingNode n w b)

pattern PropAccess :: Expr -> Text -> Expr
pattern PropAccess e n <- MkExpr _ (PropAccessNode e n) where
  PropAccess e n = MkExpr (exprSpan e) (PropAccessNode e n)

pattern IfElse :: Expr -> Expr -> Expr -> Expr
pattern IfElse p t f <- MkExpr _ (IfElseNode p t f) where
  IfElse p t f =
    MkExpr (mergeSpan (exprSpan p) (mergeSpan (exprSpan t) (exprSpan f))) (IfElseNode p t f)

pattern Annot :: Expr -> Typ -> Expr
pattern Annot e t <- MkExpr _ (AnnotNode e t) where
  Annot e t = MkExpr (exprSpan e) (AnnotNode e t)

pattern Match :: Expr -> [MatchClause] -> Expr
pattern Match e cs <- MkExpr _ (MatchNode e cs) where
  Match e cs = MkExpr (exprSpan e) (MatchNode e cs)

pattern Range :: Expr -> Expr -> Expr -> Expr
pattern Range start step bound <- MkExpr _ (RangeNode start step bound) where
  Range start step bound =
    MkExpr (mergeSpan (exprSpan start) (mergeSpan (exprSpan step) (exprSpan bound)))
      (RangeNode start step bound)

pattern ArraySpread :: [ArrayExprEntry] -> Expr
pattern ArraySpread entries <- MkExpr _ (ArraySpreadNode entries) where
  ArraySpread entries =
    MkExpr (mergeSpans [exprSpan e | e <- map entryExpr entries]) (ArraySpreadNode entries)

entryExpr :: ArrayExprEntry -> Expr
entryExpr (AEEExp e) = e
entryExpr (AEESpread e) = e

pattern Comprehension :: [ComprehensionGenerator] -> Expr -> Expr
pattern Comprehension gens element <- MkExpr _ (ComprehensionNode gens element) where
  Comprehension gens element =
    MkExpr (mergeSpans (map genSpan gens <> [exprSpan element]))
      (ComprehensionNode gens element)

genSpan :: ComprehensionGenerator -> Span
genSpan (ComprehensionGenerator _ source guard) =
  mergeSpan (exprSpan source) (maybe noSpan exprSpan guard)

{-# COMPLETE Int, Float, Boolean, String, Nil, XVar, Array, Pair, XLambda
   , NLambda, Apply, Record, With, Handle, Paren, Resume, Let, Using, PropAccess
   , IfElse, Annot, Match, Range, ArraySpread, Comprehension #-}

-- | Move an expression to a different span.  Used by the elaborator, which
--   knows the span of the AST node a node came from.
atSpan :: Span -> Expr -> Expr
atSpan s e = e {exprSpan = s}

instance Pretty Expr where
  pretty (MkExpr _ n) = pretty n

instance Pretty ExprNode where
  pretty = \case
    IntNode i -> T.pack $ show i
    FloatNode f -> T.pack $ show f
    BooleanNode b -> if b then "true" else "false"
    StringNode s -> "'" <> s <> "'"
    NilNode -> "()"
    XVarNode n -> n
    ArrayNode es -> "[" <> T.intercalate " " (map pretty es) <> "]"
    PairNode l r -> "(" <> pretty l <> ", " <> pretty r <> ")"
    XLambdaNode l -> pretty l
    NLambdaNode (NativeLambdaSign n t r fxs) ->
      n <> " : " <> pretty t <> " -> " <> prettyFxs fxs <> pretty r
    ApplyNode f e -> pretty f <> " " <> pretty e
    RecordNode ext props ->
      "#{" <> maybe "" ((<> " | ") . pretty) ext
          <> T.intercalate "; " (map prettyERecordProp props) <> "}"
    WithNode e ts es rs ->
      pretty e <> " with [" <> T.intercalate "; " (map pretty ts) <> "]"
        <> (if null es then "" else " {" <> T.intercalate "; " (map pretty es) <> "}")
        <> (if null rs then "" else " " <> T.intercalate " " (map pretty rs))
    HandleNode h -> pretty h
    ParenNode b -> "(" <> pretty b <> ")"
    ResumeNode e -> "resume " <> pretty e
    LetNode p w b -> "let " <> prettyLetPattern p <> " = " <> pretty w <> " in " <> pretty b
    UsingNode n w b -> "using " <> n <> " = " <> pretty w <> " in " <> pretty b
    PropAccessNode e n -> pretty e <> "@" <> n
    IfElseNode p t f -> "if " <> pretty p <> " then " <> pretty t <> " else " <> pretty f
    AnnotNode e t -> pretty e <> " : " <> pretty t
    MatchNode e cs -> T.concat [
        "match ", pretty e, " to ", T.concat (map ((" " <>) . pretty) cs)
      ]
    RangeNode start step bound ->
      T.concat ["[", pretty start, ", ", pretty step, "; ", pretty bound, "]"]
    ArraySpreadNode entries ->
      T.concat ["[", T.intercalate ", " (map prettyEntry entries), "]"]
      where
        prettyEntry (AEEExp e) = pretty e
        prettyEntry (AEESpread e) = "... " <> pretty e
    ComprehensionNode gens element ->
      T.concat [
        "[", pretty element,
        T.concat (map prettyGen gens),
        "]"
      ]
      where
        prettyGen (ComprehensionGenerator pat source guard) =
          T.concat [
            " | ", prettyLetPattern pat, " in ", pretty source,
            maybe "" (\g -> " if " <> pretty g) guard
          ]

prettyERecordProp :: ERecordProp -> Text
prettyERecordProp p = T.concat [
    pretty (erMut p), " ", erName p,
    maybe "" ((" : " <>) . pretty) (erType p),
    " = ", pretty (erExpr p)
  ]

prettyLetPattern :: LetPattern -> Text
prettyLetPattern = \case
  LPATom a -> prettyAtomLetPattern a
  LPParam (LambdaParam n mt) ->
    "(" <> n <> maybe "" ((" : " <>) . pretty) mt <> ")"
  LPRec (LambdaParam n mt) ->
    "rec " <> n <> maybe "" ((" : " <>) . pretty) mt

prettyAtomLetPattern :: AtomLetPattern -> Text
prettyAtomLetPattern = \case
  ALPNil -> "()"
  ALPUnderscore -> "_"
  ALPPair a b -> "(" <> prettyLetPattern a <> ", " <> prettyLetPattern b <> ")"
  ALPRecord ps ->
    "#{" <> T.intercalate "; " (map prettyLetPatternRecordProp ps) <> "}"

prettyLetPatternRecordProp :: LetPatternRecordProp -> Text
prettyLetPatternRecordProp (LetPatternRecordProp m (LambdaParam n mt) pat) = T.concat [
    pretty m, " ", n,
    maybe "" ((" : " <>) . pretty) mt,
    maybe "" ((" = " <>) . prettyAtomLetPattern) pat
  ]

data TypeArg =
  TAInt
  | TAFloat
  | TABoolean
  | TAString
  | TABytes
  | TANil
  | TANothing
  | TACScalar CScalar
  | TAFlat Text
  | TAArray TypeArg
  | TAPair TypeArg TypeArg
  | TAFunct TypeArg TypeArg
  | TARecord [TARecordProp]
  -- | A declared enumeration used as a type argument, @Maybe[Int]@.
  | TAEnum Text [TypeArg]
  | TAOpaque Text Text [TypeArg]
  | TAForeign Text Text
  | TAVar Taste
  deriving (Eq, Ord, Show, Generic)

instance Sexp TypeArg

instance Pretty TypeArg where
  pretty = \case
    TAInt -> "Int"
    TAFloat -> "Float"
    TABoolean -> "Boolean"
    TANil -> "()"
    TANothing -> "Nothing"
    TAString -> "String"
    TABytes -> "Bytes"
    TACScalar c -> pretty c
    TAFlat n -> n
    TAArray t -> T.concat ["[", pretty t, "]"]
    TAPair l r -> T.concat ["(", pretty l, ", ", pretty r, ")"]
    TAFunct i o -> T.concat [pretty i, " -> ", pretty o]
    TARecord props -> T.concat [
        "#{",
        T.intercalate "; " [T.unwords [pretty m, n, ":", pretty t] | TARecordProp m n t <- props],
        "}"
      ]
    TAEnum n args ->
      n <> if null args then "" else T.concat ["#[", T.intercalate "; " (map pretty args), "]"]
    TAOpaque _ n args ->
      n <> if null args then "" else T.concat ["#[", T.intercalate "; " (map pretty args), "]"]
    TAForeign _ n -> n
    TAVar v -> tasteDisplay v

data TARecordProp = TARecordProp Mutability Text TypeArg deriving (Eq, Ord, Show, Generic)
instance Sexp TARecordProp

data LetPattern = LPATom AtomLetPattern | LPParam LambdaParam | LPRec LambdaParam deriving (Eq, Ord, Show)

data AtomLetPattern =
  ALPNil
  | ALPUnderscore
  | ALPPair LetPattern LetPattern
  | ALPRecord [LetPatternRecordProp]
  deriving (Eq, Ord, Show)

data LetPatternRecordProp =
  LetPatternRecordProp Mutability LambdaParam (Maybe AtomLetPattern) deriving (Eq, Ord, Show)

data LambdaParam = LambdaParam Text (Maybe Typ) deriving (Eq, Ord, Show)
data ERecordProp = ERecordProp {
  erMut :: Mutability,
  erName :: Text,
  erType :: Maybe Typ,
  erExpr :: Expr
} deriving (Show, Eq, Ord)

data NativeLambdaSign = NativeLambdaSign Text Typ Typ EffRow deriving (Eq, Ord, Show)

prettyTvars :: [Taste] -> Bool -> Text
prettyTvars ts skipBrackets =
  if null ts then
    if skipBrackets then "" else "[]"
  else
    "[" <> T.intercalate "; " (map tasteDisplay ts) <> "] "

data Lambda = Lambda {
  lTvars :: [Taste],
  lEvars :: [Taste],
  lArg   ::  Text,
  lArgT  ::  Maybe Typ,
  lRetT  ::  Maybe Typ,
  lFxs   ::  EffRow,
  lBlock ::  Block
} deriving (Eq, Ord)

instance Pretty Lambda where
  pretty (Lambda ts es n t r fxs b) = T.concat [
      "{",
      prettyTvars ts True,
      if null es then "" else "{" <> T.intercalate "; " (map tasteDisplay es) <> "} ",
      "(", n, maybe "" ((" : " <>) . pretty) t, ")",
      signature,
      " = ",
      pretty b,
      "}"
    ]
    where
      -- A binder with no annotation has no type to show; a bare ` : ` before
      -- the body reads like a missing word in a diagnostic.
      signature = case (fxs, r) of
        (RClosed [], Nothing) -> ""
        (RClosed [], Just retT) -> " : " <> pretty retT
        (_, Nothing) -> " : " <> pretty fxs
        (_, Just retT) -> " : " <> prettyFxs fxs <> pretty retT

-- | The binders of a chain of plain lambdas and the block at the end.
--
--   The elaborator encodes a multi-parameter handler clause as one lambda per
--   parameter.  Printing that nesting literally turns a clause into a stack of
--   braces; flattening the unannotated chain gives back the clause the reader
--   wrote.
lambdaParts :: Lambda -> ([Text], Block)
lambdaParts (Lambda _ _ n _ _ _ b) =
  case b of
    ([], MkExpr _ (XLambdaNode inner@(Lambda [] [] _ Nothing Nothing (RClosed []) _))) ->
      let (ns, body) = lambdaParts inner in (n : ns, body)
    _ -> ([n], b)

-- | A latent effect row in a function type: compact, and omitted when empty,
--   because @{}Int@ reads as if the type were mangled.
prettyFxs :: EffRow -> Text
prettyFxs = \case
  RClosed [] -> ""
  fxs -> pretty fxs <> " "

instance Show Lambda where
  show (Lambda ts es arg argT retT fxs block) =
    concat [
      "{",
      concat ["[", intercalate "; " $ map show ts, "]"],
      concat ["{", intercalate "; " $ map show es, "}"],
      T.unpack arg,
      maybe "" ((<> " ") . show) argT,
      show fxs,
      maybe "" ((<> " ") . show) retT,
      " = ",
      show block,
      "}"
    ]

-- type NativeBlock  = (Typ, Expr)
type Block        = ([Stat], Expr)

-- | The region a block covers: from its first statement to its result
--   expression.  Blocks are a pair rather than a record, so the span is
--   derived from the parts that have one.
blockSpan :: Block -> Span
blockSpan (stats, e) = mergeSpans (map statSpan stats <> [exprSpan e])

instance Pretty Block where
  pretty (stats, e) = T.concat [
      T.intercalate "; " $ map pretty stats,
      if null stats then "" else "; ",
      pretty e
    ]

-- | A statement of the IR, with the source region it came from.
data Stat = MkStat {
    statSpan :: Span
  , statNode :: StatNode
  } deriving (Eq, Ord)

-- | The shape of a statement, without its position.
data StatNode =
    BindNode Bool Mutability Text (Maybe Typ) Expr
  | AssignNode Text [Text] Expr
  | ExprNode Expr
  deriving (Eq, Ord, Show)

pattern Bind :: Bool -> Mutability -> Text -> Maybe Typ -> Expr -> Stat
pattern Bind rec m n t e <- MkStat _ (BindNode rec m n t e) where
  Bind rec m n t e = MkStat (exprSpan e) (BindNode rec m n t e)

-- | @x := e@ and @r@a@b := e@: the name, the fields leading to the assigned
--   field (empty for a plain rebinding), and the right-hand side.
pattern Assign :: Text -> [Text] -> Expr -> Stat
pattern Assign n path e <- MkStat _ (AssignNode n path e) where
  Assign n path e = MkStat (exprSpan e) (AssignNode n path e)

pattern Expr :: Expr -> Stat
pattern Expr e <- MkStat _ (ExprNode e) where
  Expr e = MkStat (exprSpan e) (ExprNode e)

{-# COMPLETE Bind, Assign, Expr #-}

-- | Move a statement to the given span.
atStatSpan :: Span -> Stat -> Stat
atStatSpan s st = st {statSpan = s}

instance Pretty Stat where
  pretty = pretty . statNode

instance Pretty StatNode where
  pretty = \case
    BindNode rec m n t e -> T.concat [pretty m, if rec then " rec" else "", " ", n, maybe "" ((" " <>) . pretty) t, " = ", pretty e]
    AssignNode n path e -> T.concat [n, T.concat (map (T.append "@") path), " := ", pretty e]
    ExprNode e -> pretty e

instance Show Stat where
  show = \case
    Bind rec m name typ expr ->
      show m <> (if rec then " rec" else "") <> " " <> T.unpack name <> maybe "" ((" " <>) . show) typ <> " = " <> show expr
    Assign name path expr ->
      T.unpack name <> concatMap ('@' :) (map T.unpack path) <> " := " <> show expr
    Expr expr -> show expr

-- | A pattern of a @match@ clause, after elaboration.
--
--   The elaborator resolves the types a @val@ pattern walks and the type of a
--   cast, so a pattern carries no syntax of its own that the checker would
--   have to look up again.
data Pattern = MkPattern {
    patSpan :: Span
  , patNode :: PatternNode
  } deriving (Eq, Ord, Show)

data PatternNode =
    PInt Integer
  | PFloat Scientific
  | PString Text
  | PNil
  | PBoolean Bool
  -- | A bare name binds the component it stands for.
  | PName Text
  -- | @val r@a@b@: the value must equal the one the path already holds.
  | PVal Expr [Text]
  | PArray [Pattern] (Maybe Pattern)
  | PTuple [Pattern]
  | PCon Text [Pattern]
  | PAs Pattern Text
  | PCast Pattern Typ
  | PWildcard
  | PRecord [PatternField] Bool
  | PStarts Pattern Pattern
  | PEnds Pattern Pattern
  deriving (Eq, Ord, Show)

-- | One field of an elaborated record pattern.
data PatternField = PatternField {
    pfSpan :: Span
  , pfName :: Text
  , pfPattern :: Pattern
  } deriving (Eq, Ord, Show)

instance Pretty Pattern where
  pretty (MkPattern _ n) = pretty n

instance Pretty PatternNode where
  pretty = \case
    PInt i -> T.pack $ show i
    PFloat f -> T.pack $ show f
    PString s -> T.concat ["'", s, "'"]
    PNil -> "()"
    PBoolean b -> if b then "true" else "false"
    PName n -> n
    PVal e ns -> T.concat ["val ", pretty e, T.concat (map ("@" <>) ns)]
    PArray ps t ->
      T.concat ["[", T.unwords $ map pretty ps, maybe "" (("; " <>) . pretty) t, "]"]
    PTuple ps -> T.intercalate ", " $ map pretty ps
    PCon n ps -> T.unwords $ ("#" <> n) : map pretty ps
    PAs p n -> T.concat [pretty p, " as ", n]
    PCast p t -> T.concat [pretty p, " : ", pretty t]
    PWildcard -> "_"
    PRecord fs partial -> T.concat [
        "#{",
        T.intercalate "; " (
          [T.concat [n, " = ", pretty p] | PatternField _ n p <- fs]
          <> ["..." | partial]
        ),
        "}"
      ]
    PStarts l r -> T.concat [pretty l, " |-> ", pretty r]
    PEnds l r -> T.concat [pretty l, " <-| ", pretty r]

-- | A clause of a @match@: the patterns it accepts (more than one for a
--   primitive clause), an optional guard and the block it selects.
data MatchClause = MatchClause [Pattern] (Maybe Expr) Block
  deriving (Eq, Ord, Show)

instance Pretty MatchClause where
  pretty (MatchClause ps g b) = T.concat [
      "| ", T.unwords $ map pretty ps,
      maybe "" ((" if " <>) . pretty) g,
      " => ", pretty b
    ]

-- | One case of a declared enumeration: the constructor and its fields.
--
--   A field is a name, a mutability and a type.  The mutability is how the
--   value the field holds is reached: @val@ is a value, @var@ is a cell the
--   constructor creates, and @imm@ is a snapshot.
data EnumCase = EnumCase Span Text [(Mutability, Text, Typ)] (Maybe Text)
  deriving (Eq, Ord, Show)

enumCaseDoc :: EnumCase -> Maybe Text
enumCaseDoc (EnumCase _ _ _ d) = d

enumCaseSpan :: EnumCase -> Span
enumCaseSpan (EnumCase sp _ _ _) = sp

instance Pretty EnumCase where
  pretty (EnumCase _ n fs _) = T.concat [
      "| ", n,
      T.concat [T.concat [" (", pretty m, " ", f, " : ", pretty t, ")"]
               | (m, f, t) <- fs]
    ]

-- | A declared enumeration after elaboration.
--
--   The type parameters are the rigid variables their fields mention, so a
--   constructor's scheme quantifies exactly them and `Maybe[Int]` substitutes
--   the argument for the variable in every field at once.
data EnumDef = EnumDef Text [Taste] [EnumCase] (Maybe Text)
  deriving (Eq, Ord, Show)

enumName :: EnumDef -> Text
enumName (EnumDef n _ _ _) = n

enumDoc :: EnumDef -> Maybe Text
enumDoc (EnumDef _ _ _ d) = d

enumParams :: EnumDef -> [Taste]
enumParams (EnumDef _ ps _ _) = ps

enumCases :: EnumDef -> [EnumCase]
enumCases (EnumDef _ _ cs _) = cs

enumCaseName :: EnumCase -> Text
enumCaseName (EnumCase _ n _ _) = n

enumCaseFields :: EnumCase -> [(Mutability, Text, Typ)]
enumCaseFields (EnumCase _ _ fs _) = fs

-- | The type of a constructor: one arrow per field, ending in the enum
--   applied to the declaration's parameters.
constructorTyp :: EnumDef -> EnumCase -> Typ
constructorTyp def c =
  buildCurriedEnum
    [t | (_, _, t) <- enumCaseFields c]
    (TEnum (enumName def) (map TAVar (enumParams def)))
  where
    -- A constructor with a `var` field allocates that field's cell, so its
    -- last arrow performs `Var` (a mutable binding is created) and carries
    -- `Cell` (the value owns storage the block did not have before).  The row
    -- is on the type rather than on the application so that the charge cannot
    -- be lost: an aliased constructor (`val c = MkBox; c 1`) or one passed to
    -- a function (`apply2 MkBox`) pays the same row as a direct `MkBox 1`.
    createsCell = any (\(m, _, _) -> m == Var) (enumCaseFields c)
    outRow
      | createsCell = RClosed [EffCons $ ECons "Var" [], EffCons $ ECons "Cell" []]
      | otherwise = RClosed []
    buildCurriedEnum fs out = case fs of
      [] -> out
      [t] -> TFunct (Funct t out outRow)
      (t:ts) -> tfunc t (buildCurriedEnum ts out)

instance Pretty EnumDef where
  pretty (EnumDef n ps cs _) = T.concat [
      "enum ", n,
      if null ps then "" else T.concat ["[", T.unwords (map tasteName ps), "]"],
      T.concat (map ((" " <>) . pretty) cs)
    ]

-- | A top-level declaration with the region of source it came from.  The
--   type checker reports duplicates, which are found after elaboration has
--   thrown the syntax away, so the position has to travel with the node.
data TopLevelStat =
  SFunctDef Span FunctDecl (Maybe Text)
  | SConstDef Span ConstDecl (Maybe Text)
  | STypeDef Span Text [Text] {-[String]-} Typ (Maybe Text)
  | SEffDef Span EffDef (Maybe Text)
  | SForeignEffectDef Span ForeignEffectDef (Maybe Text)
  | SForeignTypeDef Span ForeignTypeDef (Maybe Text)
  | SOpaqueDef Span OpaqueDef (Maybe Text)
  | SRowDef Span RowDef (Maybe Text)
  | SEnumDef Span EnumDef (Maybe Text)
  deriving (Show, Generic)
instance Sexp TopLevelStat where sexp = show

-- | The position of a declaration, whatever its kind.
topLevelSpan :: TopLevelStat -> Span
topLevelSpan = \case
  SFunctDef s _ _ -> s
  SConstDef s _ _ -> s
  STypeDef s _ _ _ _ -> s
  SEffDef s _ _ -> s
  SForeignEffectDef s _ _ -> s
  SForeignTypeDef s _ _ -> s
  SOpaqueDef s _ _ -> s
  SRowDef s _ _ -> s
  SEnumDef s _ _ -> s

topLevelDoc :: TopLevelStat -> Maybe Text
topLevelDoc = \case
  SFunctDef _ _ d -> d
  SConstDef _ _ d -> d
  STypeDef _ _ _ _ d -> d
  SEffDef _ _ d -> d
  SForeignEffectDef _ _ d -> d
  SForeignTypeDef _ _ d -> d
  SOpaqueDef _ _ d -> d
  SRowDef _ _ d -> d
  SEnumDef _ _ d -> d

instance Pretty TopLevelStat where
  pretty = \case
    SFunctDef _ f _ -> pretty f
    SConstDef _ c _ -> pretty c
    STypeDef _ n ps t _ -> T.concat
      [ "type ", n
      , if null ps then "" else T.concat [" [", T.unwords ps, "]"]
      , " = ", pretty t
      ]
    SRowDef _ r _ -> pretty r
    SEffDef _ e _ -> pretty e
    SForeignEffectDef _ e _ -> pretty e
    SForeignTypeDef _ d _ -> T.concat ["foreign '", foreignLibrary d, "' type ", foreignName d, " ", foreignClose d]
    SOpaqueDef _ d _ -> T.concat ["opaque type ", opaqueName d, " = ", pretty (opaqueRepr d)]
    SEnumDef _ e _ -> pretty e

data FunctDecl = FunctDecl {
  fName  :: Text,
  fTvars  :: [Text],
  fEvars  :: [Text],
  fRvars  :: [Text],
  fArgs   :: [(Text, Typ)],
  fRet    :: (Maybe EffRow, Typ),
  fBlock :: Block
}  deriving (Show, Generic)

instance Pretty FunctDecl where
  pretty (FunctDecl n ts es rs args (fx, t) b) =
    T.concat [
      "funct ", n,
      "[" <> T.unwords ts <> "]",
      "{" <> T.unwords es <> (if null rs then "" else " | " <> T.unwords rs) <> "}",
      T.unwords $ map (\(n', t') -> "(" <> n' <> " : " <> pretty t' <> ")") args,
      " : ", maybe "" ((<> " ") . pretty) fx, pretty t, " = ", pretty b
    ]

instance Sexp FunctDecl where sexp = show

-- | An elaborated @module val@ declaration: a name, its monomorphic type and
--   its pure initializer expression.
data ConstDecl = ConstDecl {
    constName :: Text,
    constType :: Typ,
    constExpr :: Expr
  } deriving (Show, Generic)

instance Pretty ConstDecl where
  pretty (ConstDecl n t e) =
    T.concat ["module val ", n, " : ", pretty t, " = ", pretty e]

instance Sexp ConstDecl where sexp = show

--eff block clauses then
data Handler = Handler EffCons Block [HandlerClause] Lambda
  deriving (Eq, Ord, Show)

instance Pretty Handler where
  pretty (Handler eff block clauses thenLam) = T.concat [
      "under ", pretty eff, " to ", pretty block,
      " handle ", T.unwords $ map pretty clauses,
      thenText
    ]
    where
      -- An absent `then` is represented by a synthetic identity with the
      -- placeholder name `.`.  Showing it as a clause would invent syntax the
      -- reader did not write.
      thenText = case thenLam of
        Lambda _ _ "." _ _ _ _ -> ""
        Lambda _ _ n _ _ _ _ ->
          let (ns, body) = lambdaParts thenLam
          in " | then " <> T.unwords (n : ns) <> " => " <> pretty body

-- type NativeHandlerClause  = (Text, NativeLambdaSign)
type HandlerClause = (Text, Lambda)

instance Pretty HandlerClause where
  pretty (n, lam) =
    let (params, body) = lambdaParts lam
        args = case params of
          ["."] -> ""
          _ -> " " <> T.unwords params
    in T.concat [" | ", n, args, " => ", pretty body]


-- eff clauses
data HandlerSig = HandlerSig EffCons [(Text, Funct)] deriving Show

type Chunk = Module TopLevelStat

data Mutability = Val | Var | Imm deriving (Eq, Ord, Generic)

instance Sexp Mutability
instance Pretty Mutability
instance Show Mutability where show = \case Val -> "val"; Var -> "var"; Imm -> "imm"
instance PrintfArg Mutability where formatArg = formatArg . show


tfunc :: Typ -> Typ -> Typ
tfunc i = TFunct . pureFunct i

pureFunct :: Typ -> Typ -> Funct
pureFunct i o = Funct i o $ RClosed []

pureTFunc :: [Typ] -> Maybe Typ
pureTFunc = \case
  [] -> Nothing
  [i, o] -> Just $ tfunc i o
  (i : o) -> tfunc i <$> pureTFunc o

tasteName :: Taste -> Text
tasteName = \case
  Skolem s _ _ -> s
  Meta m _ _ -> m
  Bound b _ -> b

metaLevel :: Taste -> Maybe Int
metaLevel = \case
  Meta _ _ lvl -> Just lvl
  Skolem _ _ lvl -> Just lvl
  _ -> Nothing

isSkolem :: Taste -> Bool
isSkolem Skolem {} = True
isSkolem _ = False

-- | A type argument seen as a type.
--
--   A parameter of a parameterised effect, @effect Loop[T] ... break : T -> ()@,
--   is a type in the operation signatures but a type argument in the effect
--   row @Loop[T]@.  The two live in different constructors ('T'Var' against
--   @TAVar@), so a substitution has to cross between them; these two functions
--   are that crossing.
typeArgToTyp :: TypeArg -> Typ
typeArgToTyp = \case
  TAInt -> TInt
  TAFloat -> TFloat
  TABoolean -> TBoolean
  TAString -> TString
  TABytes -> TBytes
  TANil -> TNil
  TANothing -> TNothing
  TACScalar c -> TCScalar c
  TAFlat n -> TFlat n
  TAArray t -> TArray (typeArgToTyp t) (RClosed [])
  TAPair l r -> TPair (typeArgToTyp l) (typeArgToTyp r) (RClosed [])
  TAFunct i o -> TFunct (Funct (typeArgToTyp i) (typeArgToTyp o) (RClosed []))
  TARecord props -> TRecord [TRecordProp m n (typeArgToTyp t) Nothing noSpan | TARecordProp m n t <- props] (RClosed [])
  TAEnum n args -> TEnum n args
  TAOpaque m n args -> TOpaque m n args
  TAForeign l n -> TForeign l n
  TAVar v -> TVar v

-- | A type seen as a type argument, when it has a type-argument shape.
--   A function type with an effect row has none: effect arguments carry
--   pure arrows only, so such a type cannot appear in an effect row.  An
--   aggregate with a non-empty pending row has none either, for the same
--   reason.
typToTypeArg :: Typ -> Maybe TypeArg
typToTypeArg = \case
  TInt -> Just TAInt
  TFloat -> Just TAFloat
  TBoolean -> Just TABoolean
  TString -> Just TAString
  TBytes -> Just TABytes
  TNil -> Just TANil
  TNothing -> Just TANothing
  TCScalar c -> Just (TACScalar c)
  TFlat n -> Just (TAFlat n)
  TArray t (RClosed []) -> TAArray <$> typToTypeArg t
  TPair l r (RClosed []) -> TAPair <$> typToTypeArg l <*> typToTypeArg r
  TFunct (Funct i o (RClosed [])) -> TAFunct <$> typToTypeArg i <*> typToTypeArg o
  TRecord props (RClosed []) ->
    TARecord <$> traverse (\(TRecordProp m n t _ _) -> TARecordProp m n <$> typToTypeArg t) props
  TEnum n args -> Just (TAEnum n args)
  TOpaque m n args -> Just (TAOpaque m n args)
  TForeign l n -> Just (TAForeign l n)
  TVar v -> Just (TAVar v)
  _ -> Nothing

handlerCons :: Handler -> EffCons
-- handlerCons (NativeHandler cons _ _ _) = cons
handlerCons (Handler cons _ _ _) = cons

-- Funct Typ Typ EffRow
countArgs :: Funct -> Int
countArgs (Funct _ tf _) = case tf of
  TFunct f -> 1 + countArgs f
  _ -> 1