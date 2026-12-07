{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The beta code generator: a function whose body stays inside the first
--   closed subset of the typed IR becomes a BAMSE block.
--
--   The subset is deliberately small and total:
--
--     * scalar values: @Int@, @Float@, @Boolean@, @String@ and @()@;
--     * parameters and @val@/@imm@ bindings whose right-hand side is total;
--     * literals, local reads, annotations, parenthesised blocks and @if@;
--     * saturated calls to another function of the same module and to a
--       whitelisted native.
--
--   There is no recursion, no @var@, no closure, no collection, no handler and
--   no effect other than @sayn@/@say@ in a forced position.  A function
--   outside the subset is simply not compiled: the builder marks its export
--   "not compiled" and @build@ lists it (AO1).  Because every compiled
--   expression is total and effect-free in a delayed position, evaluating it
--   eagerly is observationally the same as the interpreter's delay.
--
--   Generation is two-phase.  'genUnit' analyses and plans; 'assembleUnit'
--   turns the plans into a unit-wide instruction stream once the unit's string
--   table is known.  The archive writer still owns the encoding.
module BamseGen
  ( GenUnit(..)
  , GBlock(..)
  , GConst(..)
  , GNative(..)
  , GEffect(..)
  , genUnit
  , AssembledUnit(..)
  , assembleUnit
  ) where

import Control.Monad (foldM)
import Data.Graph (SCC(..), stronglyConnComp)
import Data.List (nub, nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Scientific (Scientific, coefficient, base10Exponent)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import Data.Word (Word32)

import qualified Builtins
import Bamse
  ( Block(..), Constant(..), EffectEntry(..), EffectOp(..), FloatConst(..)
  , Instruction(..), NameEntry(..), NativeEntry(..), Opcode(..), SpanEntry(..)
  , noEntry
  )
import qualified Module as M
import qualified TypedIR as IR
import qualified Types

-- ---------------------------------------------------------------------------
-- The generated unit
-- ---------------------------------------------------------------------------

-- | A constant as the generator sees it, before string indices exist.
data GConst
  = GInt Integer
  | GFloat FloatConst
  | GString Text
  | GBoolean Bool
  | GNil
  deriving (Eq, Show)

-- | A deterministic order for the constant table.  'FloatConst' has no 'Ord'
--   instance, so the order is by tag and rendered value rather than by the
--   constructor's fields.
constKey :: GConst -> (Int, String)
constKey = \case
  GInt i -> (1, show i)
  GFloat f -> (2, show f)
  GString s -> (3, show s)
  GBoolean b -> (4, show b)
  GNil -> (5, "")

data GNative = GNative
  { gnModule :: Text
  , gnName   :: Text
  , gnArity  :: Word32
  } deriving (Eq, Ord, Show)

data GEffect = GEffect
  { geName :: Text
  , geOps  :: [(Text, Word32)]
  } deriving (Eq, Ord, Show)

-- | A block-local item.  'GLabel' is a position marker: it occupies no
--   instruction and is removed by 'assembleUnit', which resolves every jump
--   target to an absolute instruction index.
data GItem
  = GOp Opcode [GOperand]
  | GLabel Int
  deriving (Eq, Show)

data GOperand
  = OWord Word32
  | OBlock (Text, Text)          -- ^ module key and function name
  | OLabel Int
  | OCont                        -- ^ the instruction after this call
  | ONative (Text, Text)         -- ^ module and name
  | OEffect (Text, Text)         -- ^ effect and operation
  | OConst GConst
  deriving (Eq, Show)

data GBlock = GBlock
  { gbKey   :: (Text, Text)      -- ^ module key and function name
  , gbName  :: Text              -- ^ the name written in @NAME@
  , gbArity :: Int
  , gbSlots :: Int
  , gbItems :: [GItem]
  } deriving (Eq, Show)

data GenUnit = GenUnit
  { guBlocks  :: [GBlock]
  , guNatives :: [GNative]
  , guEffects :: [GEffect]
  , guStrings :: [Text]
  } deriving (Eq, Show)

data AssembledUnit = AssembledUnit
  { auBlocks       :: [Block]
  , auInstructions :: [Instruction]
  , auSpans        :: [SpanEntry]
  , auNames        :: [NameEntry]
  , auConstants    :: [Constant]
  , auNatives      :: [NativeEntry]
  , auEffects      :: [EffectEntry]
  , auBlockOf      :: Map (Text, Text) Int
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Analysis
-- ---------------------------------------------------------------------------

data PlanFun = PlanFun
  { pfKey    :: (Text, Text)
  , pfDecl   :: IR.FunctDecl
  , pfBody   :: PlanBlock
  , pfCalls  :: Set (Text, Text)   -- ^ local callees
  , pfEffect :: Bool               -- ^ performs an effect of its own
  }

data PlanBlock = PlanBlock [PlanStat] PlanExpr

data PlanStat
  = PlanBind Text PlanExpr
  | PlanExprStat PlanExpr

-- | Whether an expression is in a position the interpreter evaluates eagerly.
--   A binding's right-hand side is delayed; a statement or the result of a
--   function is forced.  The generator may evaluate only pure, total
--   expressions eagerly, and it refuses an effect anywhere in a delayed
--   position.
data Forcedness = Forced | Delayed
  deriving (Eq, Show)

data PlanExpr
  = PEConst GConst
  | PELocal Text
  | PECall CallTarget [PlanExpr] Forcedness
  | PEIf PlanExpr PlanExpr PlanExpr
  | PEBlock PlanBlock

data CallTarget
  = TLocal (Text, Text)          -- ^ module key and function name
  | TNative (Text, Text) NativeKind Word32
  deriving (Eq, Show)

data NativeKind = NValue | NOperation Text
  deriving (Eq, Show)

data Ana = Ana
  { anModule :: Map Text IR.FunctDecl
  , anLocals :: Set Text
  , anModKey :: Text
  }

analyzeFun :: Text -> Map Text IR.FunctDecl -> IR.FunctDecl -> Either Text PlanFun
analyzeFun modKey functs fd
  | not (null (IR.fHiddenTypes fd)) = Left "a type-directed function"
  | not (all (supportedTyp . snd) (IR.fArgs fd)) = Left "a non-scalar parameter"
  | not (supportedTyp (snd (IR.fRet fd))) = Left "a non-scalar result"
  | otherwise = do
      body <- analyzeBlock ana Forced (IR.fBlock fd)
      let calls = Set.fromList [ k | TLocal k <- targetsIn body ]
      pure PlanFun
        { pfKey = (modKey, IR.fName fd)
        , pfDecl = fd
        , pfBody = body
        , pfCalls = calls
        , pfEffect = any isOperation (targetsIn body)
        }
  where
    ana = Ana
      { anModule = functs
      , anLocals = Set.fromList (map fst (IR.fArgs fd))
      , anModKey = modKey
      }

supportedTyp :: Types.Typ -> Bool
supportedTyp = \case
  Types.TInt -> True
  Types.TFloat -> True
  Types.TBoolean -> True
  Types.TString -> True
  Types.TNil -> True
  _ -> False

analyzeBlock :: Ana -> Forcedness -> IR.Block -> Either Text PlanBlock
analyzeBlock ana0 ctx (stats, final) = go ana0 stats []
  where
    go _ [] acc = PlanBlock (reverse acc) <$> analyzeExpr ana0 ctx final
    go ana (st : rest) acc = case st of
      IR.Bind m n e
        | m == Types.Var -> Left "a var binding"
        | otherwise -> do
            plan <- analyzeExpr ana Delayed e
            go ana { anLocals = Set.insert n ana.anLocals } rest
               (PlanBind n plan : acc)
      IR.Expr e -> do
        plan <- analyzeExpr ana ctx e
        go ana rest (PlanExprStat plan : acc)
      IR.Rebind _ _ _ -> Left "a rebind"

analyzeExpr :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
analyzeExpr ana ctx = \case
  IR.TEInt i -> pure (PEConst (GInt i))
  IR.TEFloat f -> pure (PEConst (GFloat (floatConst f)))
  IR.TEBoolean b -> pure (PEConst (GBoolean b))
  IR.TEString s -> pure (PEConst (GString s))
  IR.TENil -> pure (PEConst GNil)
  IR.TEAnnot e _ -> analyzeExpr ana ctx e
  IR.TEWith e _ passed
    | passed -> Left "a type-directed call"
    | otherwise -> analyzeExpr ana ctx e
  IR.TEXVar n _ -> case () of
    _
      | Set.member n (anLocals ana) -> pure (PELocal n)
      | Map.member n (anModule ana) -> Left "a function used as a value"
      | otherwise -> Left ("an unknown value " <> n)
  e@IR.TEApply {} -> analyzeCall ana ctx e
  IR.TEIfElse c t f -> PEIf
    <$> analyzeExpr ana ctx c
    <*> analyzeExpr ana ctx t
    <*> analyzeExpr ana ctx f
  IR.TEParen block -> PEBlock <$> analyzeBlock ana ctx block
  _ -> Left "an expression the beta subset does not compile"

-- | Flatten the curried application spine, resolve its head and analyse every
--   argument.  A partial application is rejected: a compiled function value
--   cannot cross the boundary yet.  Arguments are delayed by the interpreter,
--   so they are analysed in a delayed position; an operation there is refused
--   rather than performed early.
analyzeCall :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
analyzeCall ana ctx expr =
  case unfoldApply expr of
    (IR.TEXVar n typ, args) -> do
      target <- resolveCall ana n typ (length args)
      case target of
        TNative _ (NOperation _) _
          | ctx == Delayed -> Left "an effect in a delayed position"
        _ -> pure ()
      plans <- mapM (analyzeExpr ana Delayed) args
      pure (PECall target plans ctx)
    _ -> Left "an application whose head is not a name"

unfoldApply :: IR.TypedExpr -> (IR.TypedExpr, [IR.TypedExpr])
unfoldApply = go []
  where
    go acc (IR.TEApply f x) = go (x : acc) f
    go acc e = (e, acc)

resolveCall :: Ana -> Text -> Types.Typ -> Int -> Either Text CallTarget
resolveCall ana name typ argc
  | Set.member name (anLocals ana) = Left "a call through a local value"
  | Just fd <- Map.lookup name (anModule ana) =
      if argc == length (IR.fArgs fd)
        then pure (TLocal (anModKey ana, name))
        else Left "a partially applied local function"
  | Just b <- findBuiltin name =
      case Builtins.bKind b of
        Builtins.Native
          | Set.member name pureNatives ->
              nativeOf (Builtins.bModule b, Builtins.bName b) NValue
        Builtins.Op eff
          | Set.member name effectNatives ->
              nativeOf (eff, Builtins.bName b) (NOperation eff)
        _ -> Left "a native outside the beta subset"
  | otherwise = Left ("an unknown function " <> name)
  where
    nativeOf key kind = case arityOf typ of
      Just n | n == argc -> pure (TNative key kind (fromIntegral n))
      _ -> Left "a native call with the wrong arity"

findBuiltin :: Text -> Maybe Builtins.Builtin
findBuiltin n = case [ b | b <- Builtins.builtins, Builtins.bName b == n ] of
  (b : _) -> Just b
  [] -> Nothing

-- | The natives whose result depends only on their arguments and whose
--   evaluation always terminates.  Short-circuit connectives are absent: the
--   generator evaluates arguments eagerly, so @false && loop@ would diverge.
pureNatives :: Set Text
pureNatives = Set.fromList
  [ "+", "-", "*", "neg", "abs", "max", "min"
  , "ieq", "ineq", ">", "<", "<=", ">="
  , "not", "^", "nor", "nand"
  , "++", "slen", "is_empty", "starts_with", "ends_with", "contains"
  ]

effectNatives :: Set Text
effectNatives = Set.fromList ["sayn", "say"]

arityOf :: Types.Typ -> Maybe Int
arityOf = \case
  Types.TFunct (Types.Funct _ out _) -> (1 +) <$> arityOf out
  _ -> Just 0

floatConst :: Scientific -> FloatConst
floatConst f
  | coefficient f == 0 = FloatFinite 0 0
  | otherwise = FloatFinite (coefficient f) (base10Exponent f)

isOperation :: CallTarget -> Bool
isOperation = \case
  TNative _ (NOperation _) _ -> True
  _ -> False

targetsIn :: PlanBlock -> [CallTarget]
targetsIn (PlanBlock stats final) =
  concatMap statTargets stats <> exprTargets final
  where
    statTargets = \case
      PlanBind _ e -> exprTargets e
      PlanExprStat e -> exprTargets e

exprTargets :: PlanExpr -> [CallTarget]
exprTargets = \case
  PEConst _ -> []
  PELocal _ -> []
  PECall t args _ -> t : concatMap exprTargets args
  PEIf c t f -> concatMap exprTargets [c, t, f]
  PEBlock (PlanBlock stats final) ->
    concatMap statTargets stats <> exprTargets final
  where
    statTargets = \case
      PlanBind _ e -> exprTargets e
      PlanExprStat e -> exprTargets e

-- ---------------------------------------------------------------------------
-- Which functions can be compiled
-- ---------------------------------------------------------------------------

data Compilable = Compilable
  { cCompilable :: Set (Text, Text)
  , cPure       :: Set (Text, Text)
  } deriving (Eq, Show)

compilableSet :: [PlanFun] -> Compilable
compilableSet plans = loop (Compilable Set.empty Set.empty)
  where
    byKey = Map.fromList [ (pfKey p, p) | p <- plans ]
    keys = Map.keys byKey
    cyclic = cyclicKeys byKey keys
    loop old =
      let new = step old
      in if new == old then new else loop new

    step old = Compilable
      { cCompilable = Set.fromList
          [ k
          | k <- keys
          , not (Set.member k cyclic)
          , all (okEdge old) (localEdges (byKey Map.! k))
          ]
      , cPure = Set.fromList
          [ k
          | k <- keys
          , not (Set.member k cyclic)
          , not (pfEffect (byKey Map.! k))
          , all (\(key, _) -> Set.member key (cPure old))
                (localEdges (byKey Map.! k))
          ]
      }

    -- A local call in a delayed position needs a pure callee; in a forced
    -- position any compilable callee is enough.  A pure function is always
    -- compilable, so both sets grow together.
    okEdge old (key, Forced) =
      Set.member key (cCompilable old) || Set.member key (cPure old)
    okEdge old (key, Delayed) = Set.member key (cPure old)

    localEdges p = [ (k, f) | (TLocal k, f) <- edgesOf p ]

edgesOf :: PlanFun -> [(CallTarget, Forcedness)]
edgesOf pf = targetsWithPos (pfBody pf)

targetsWithPos :: PlanBlock -> [(CallTarget, Forcedness)]
targetsWithPos (PlanBlock stats final) =
  concatMap statEdges stats <> exprEdges final
  where
    statEdges = \case
      PlanBind _ e -> exprEdges e
      PlanExprStat e -> exprEdges e

exprEdges :: PlanExpr -> [(CallTarget, Forcedness)]
exprEdges = \case
  PEConst _ -> []
  PELocal _ -> []
  PECall t args f -> (t, f) : concatMap exprEdges args
  PEIf c t f -> concatMap exprEdges [c, t, f]
  PEBlock (PlanBlock stats final) ->
    concatMap statEdges stats <> exprEdges final
  where
    statEdges = \case
      PlanBind _ e -> exprEdges e
      PlanExprStat e -> exprEdges e

cyclicKeys :: Map (Text, Text) PlanFun -> [(Text, Text)] -> Set (Text, Text)
cyclicKeys byKey keys = Set.fromList
  [ k
  | CyclicSCC ks <- stronglyConnComp
      [ (k, k, Set.toList (pfCalls (byKey Map.! k))) | k <- keys ]
  , k <- ks
  ]

-- ---------------------------------------------------------------------------
-- Generation
-- ---------------------------------------------------------------------------

data CG = CG
  { cgSlots     :: Map Text Int
  , cgNext      :: Int
  , cgNextLabel :: Int
  , cgItems     :: [GItem]     -- ^ reversed
  , cgCompiled  :: Set (Text, Text)
  }

emptyCG :: Set (Text, Text) -> Int -> CG
emptyCG compiled arity = CG
  { cgSlots = Map.empty
  , cgNext = arity
  , cgNextLabel = 0
  , cgItems = []
  , cgCompiled = compiled
  }

emit :: GItem -> CG -> CG
emit item cg = cg { cgItems = item : cg.cgItems }

emitOp :: Opcode -> [GOperand] -> CG -> CG
emitOp op ops = emit (GOp op ops)

newLabel :: CG -> (Int, CG)
newLabel cg = (cg.cgNextLabel, cg { cgNextLabel = cg.cgNextLabel + 1 })

slotFor :: Text -> CG -> Either Text Int
slotFor name cg = case Map.lookup name cg.cgSlots of
  Just i -> Right i
  Nothing -> Left ("no slot for " <> name)

bindSlot :: Text -> CG -> (Int, CG)
bindSlot name cg =
  let i = cg.cgNext
  in (i, cg { cgNext = i + 1
            , cgSlots = Map.insert name i cg.cgSlots })

genFun :: Set (Text, Text) -> PlanFun -> Either Text GBlock
genFun compiled pf = do
  let fd = pf.pfDecl
      cg0 = (emptyCG compiled (length (IR.fArgs fd)))
        { cgSlots = Map.fromList (zip (map fst (IR.fArgs fd)) [0 ..]) }
  cg <- genTail (pf.pfBody) cg0
  pure GBlock
    { gbKey = pf.pfKey
    , gbName = snd pf.pfKey
    , gbArity = length (IR.fArgs fd)
    , gbSlots = cg.cgNext
    , gbItems = reverse cg.cgItems
    }

-- | Generate a block as a value: its statements run, then its final
--   expression leaves one value on the stack.
genValueBlock :: PlanBlock -> CG -> Either Text CG
genValueBlock (PlanBlock stats final) cg0 = do
  cg1 <- foldM genStat cg0 stats
  genExpr final cg1

-- | Generate the body of a function: the final expression returns.
genTail :: PlanBlock -> CG -> Either Text CG
genTail (PlanBlock stats final) cg0 = do
  cg1 <- foldM genStat cg0 stats
  genTailExpr final cg1

genStat :: CG -> PlanStat -> Either Text CG
genStat cg = \case
  PlanBind name rhs -> do
    cg' <- genExpr rhs cg
    let (slot, cg'') = bindSlot name cg'
    pure (emitOp OpStoreLocal [OWord (fromIntegral slot)] cg'')
  PlanExprStat e -> do
    cg' <- genExpr e cg
    pure (emitOp OpPop [] cg')

genTailExpr :: PlanExpr -> CG -> Either Text CG
genTailExpr expr cg = case expr of
  PECall (TLocal _) args _ -> genCall True (callTarget expr) args cg
  PEBlock (PlanBlock stats final) -> do
    cg1 <- foldM genStat cg stats
    genTailExpr final cg1
  _ -> do
    cg' <- genExpr expr cg
    pure (emitOp OpReturn [] cg')
  where
    callTarget (PECall t _ _) = t
    callTarget _ = TLocal ("", "")

genExpr :: PlanExpr -> CG -> Either Text CG
genExpr = \case
  PEConst c -> \cg -> pure (emitOp OpConst [OConst c] cg)
  PELocal n -> \cg -> do
    slot <- slotFor n cg
    pure (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg)
  PECall t args _ -> \cg -> genCall False t args cg
  PEIf c t f -> \cg -> do
    cg1 <- genExpr c cg
    let (elseL, cg2) = newLabel cg1
        (endL, cg3) = newLabel cg2
    cg4 <- genExpr t (emitOp OpJumpIfNot [OLabel elseL] cg3)
    cg5 <- genExpr f (emit (GLabel elseL) (emitOp OpJump [OLabel endL] cg4))
    pure (emit (GLabel endL) cg5)
  PEBlock block -> \cg0 -> do
    let saved = cg0.cgSlots
    cg1 <- genValueBlock block cg0
    pure cg1 { cgSlots = saved }

genCall :: Bool -> CallTarget -> [PlanExpr] -> CG -> Either Text CG
genCall tailCall target args cg0 = do
  cg1 <- case target of
    TLocal key
      | Set.member key cg0.cgCompiled -> pure (emitOp OpClosure [OBlock key, OWord 0] cg0)
      | otherwise -> Left ("a call to an uncompiled local function " <> snd key)
    _ -> pure cg0
  cg2 <- foldM (\cg e -> genExpr e cg) cg1 args
  let n = fromIntegral (length args)
  pure $ case target of
    TLocal _ ->
      if tailCall
        then emitOp OpTailCall [OWord n] cg2
        else emitOp OpCall [OWord n, OCont] cg2
    TNative key NValue arity ->
      emitOp OpNative [ONative key, OWord arity] cg2
    TNative key (NOperation _) arity ->
      emitOp OpPerform [OEffect key, OWord arity] cg2

-- ---------------------------------------------------------------------------
-- Planning a unit
-- ---------------------------------------------------------------------------

genUnit :: [(Text, M.Module IR.TopLevelStat)] -> GenUnit
genUnit modules =
  let plans =
        [ p
        | (modKey, M.Module _ decls) <- modules
        , IR.SFunctDef fd <- decls
        , Right p <- [analyzeFun modKey (dictOf modKey) fd]
        ]
      comp = compilableSet plans
      compiled = [ p | p <- plans, Set.member (pfKey p) (cCompilable comp) ]
      compiledKeys = Set.fromList (map pfKey compiled)
      blocks = [ b | p <- compiled, Right b <- [genFun compiledKeys p] ]
      targets = concatMap (targetsIn . pfBody) compiled
      natives = nub
        [ GNative m n a
        | TNative (m, n) NValue a <- targets
        ]
      effects = effectTable
        [ (eff, n, a)
        | TNative (eff, n) (NOperation _) a <- targets
        ]
      strings = nub
        ( [ s | GString s <- constsOf compiled ]
          <> [ m | GNative m _ _ <- natives ]
          <> [ n | GNative _ n _ <- natives ]
          <> [ e | GEffect e _ <- effects ]
          <> [ o | GEffect _ ops <- effects, (o, _) <- ops ]
          <> [ gbName b | b <- blocks ]
        )
  in GenUnit
      { guBlocks = blocks
      , guNatives = natives
      , guEffects = effects
      , guStrings = strings
      }
  where
    dictOf modKey = case [ m | (k, m) <- modules, k == modKey ] of
      (m : _) -> Map.fromList
        [ (IR.fName fd, fd) | IR.SFunctDef fd <- declsOf m ]
      [] -> Map.empty

    declsOf (M.Module _ decls) = decls

    effectTable entries =
      [ GEffect eff (sortOnArity (nub
          [ (op, a) | (eff', op, a) <- entries, eff' == eff ]))
      | eff <- nub [ e | (e, _, _) <- entries ]
      ]

    sortOnArity = foldr insertOp []
    insertOp x [] = [x]
    insertOp x@(n, _) (y@(n', _) : rest)
      | n <= n' = x : y : rest
      | otherwise = y : insertOp x rest

constsOf :: [PlanFun] -> [GConst]
constsOf = concatMap (constsBlock . pfBody)
  where
    constsBlock (PlanBlock stats final) =
      concatMap statConsts stats <> constsExpr final
    statConsts = \case
      PlanBind _ e -> constsExpr e
      PlanExprStat e -> constsExpr e
    constsExpr = \case
      PEConst (GString s) -> [GString s]
      PEConst _ -> []
      PELocal _ -> []
      PECall _ args _ -> concatMap constsExpr args
      PEIf c t f -> concatMap constsExpr [c, t, f]
      PEBlock (PlanBlock stats final) ->
        concatMap statConsts stats <> constsExpr final

-- ---------------------------------------------------------------------------
-- Assembling
-- ---------------------------------------------------------------------------

assembleUnit :: (Text -> Word32) -> GenUnit -> AssembledUnit
assembleUnit strIndex gen =
  let natives = [ NativeEntry (strIndex m) (strIndex n) a 0
                | GNative m n a <- guNatives gen ]
      nativeIndex = Map.fromList
        [ ((m, n), fromIntegral i)
        | (i, GNative m n _) <- zip [0 :: Int ..] (guNatives gen) ]
      effects = [ EffectEntry (strIndex e)
                    [ EffectOp (strIndex o) a | (o, a) <- ops ]
                | GEffect e ops <- guEffects gen ]
      flatOps = Map.fromList
        [ ((e, o), fromIntegral i)
        | (i, (e, o)) <- zip [0 :: Int ..]
            [ (e, o) | GEffect e ops <- guEffects gen, (o, _) <- ops ]
        ]
      blockOf = Map.fromList
        [ (gb.gbKey, i) | (i, gb) <- zip [0 :: Int ..] (guBlocks gen) ]
      consts = nubBy (==) (sortOn constKey
        [ c | gb <- guBlocks gen, GOp OpConst [OConst c] <- gb.gbItems ])
      constOf = zip consts [0 :: Int ..]
      constants = map (toConstant strIndex) consts
      (blocks, instructions, spans, names) =
        emitBlocks strIndex blockOf constOf nativeIndex flatOps (guBlocks gen)
  in AssembledUnit
      { auBlocks = blocks
      , auInstructions = instructions
      , auSpans = spans
      , auNames = names
      , auConstants = constants
      , auNatives = natives
      , auEffects = effects
      , auBlockOf = blockOf
      }

toConstant :: (Text -> Word32) -> GConst -> Constant
toConstant strIndex = \case
  GInt i -> CInt i
  GFloat f -> CFloat f
  GString s -> CString (strIndex s)
  GBoolean b -> CBoolean b
  GNil -> CNil

emitBlocks ::
     (Text -> Word32)
  -> Map (Text, Text) Int
  -> [(GConst, Int)]
  -> Map (Text, Text) Word32
  -> Map (Text, Text) Word32
  -> [GBlock]
  -> ([Block], [Instruction], [SpanEntry], [NameEntry])
emitBlocks strIndex blockOf constOf nativeIndex flatOps gbs =
  let outputs = go 0 gbs
      blocks = [ b | (b, _, _) <- outputs ]
      instructions = concat [ is | (_, is, _) <- outputs ]
      names = [ NameEntry (fromIntegral i) []
              | (i, _) <- zip [0 :: Int ..] gbs ]
      spans = replicate (length instructions) (SpanEntry noEntry 0 0 0 0)
  in (blocks, instructions, spans, names)
  where
    go :: Int -> [GBlock] -> [(Block, [Instruction], Map Int Int)]
    go _ [] = []
    go offset (gb : rest) =
      let (labels, localInsns) = collect gb.gbItems
          len = length localInsns
          block = Block
            { blockName = strIndex gb.gbName
            , blockArity = fromIntegral gb.gbArity
            , blockFreeVars = 0
            , blockFrameSlots = fromIntegral gb.gbSlots
            , blockCodeOffset = fromIntegral offset
            , blockCodeLength = fromIntegral len
            , blockFlags = 0
            }
          patched =
            [ patch offset labels (offset + i) blockOf constOf nativeIndex flatOps insn
            | (i, insn) <- zip [0 :: Int ..] localInsns
            ]
      in (block, patched, labels) : go (offset + len) rest

    collect :: [GItem] -> (Map Int Int, [GItem])
    collect items =
      let step (labels, revInsns, n) = \case
            GLabel l -> (Map.insert l n labels, revInsns, n)
            GOp op ops -> (labels, GOp op ops : revInsns, n + 1)
          (labels, rev, _) = foldl step (Map.empty, [], 0) items
      in (labels, reverse rev)

patch ::
     Int
  -> Map Int Int
  -> Int
  -> Map (Text, Text) Int
  -> [(GConst, Int)]
  -> Map (Text, Text) Word32
  -> Map (Text, Text) Word32
  -> GItem
  -> Instruction
patch _ _ _ _ _ _ _ (GLabel _) = Instruction OpNop 0 []
patch offset labels absIndex blockOf constOf nativeIndex flatOps (GOp op ops) =
  Instruction op 0 (map resolve ops)
  where
    resolve = \case
      OWord w -> w
      OBlock key -> fromIntegral (Map.findWithDefault 0 key blockOf)
      OLabel l -> fromIntegral (offset + Map.findWithDefault 0 l labels)
      OCont -> fromIntegral (absIndex + 1)
      ONative key -> Map.findWithDefault 0 key nativeIndex
      OEffect key -> Map.findWithDefault 0 key flatOps
      OConst c -> fromIntegral (maybe 0 id (lookup c constOf))
