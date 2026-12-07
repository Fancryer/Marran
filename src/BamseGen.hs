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
--     * saturated calls to another function of the same unit and to a
--       whitelisted native.
--
--   A call to a declaration of another unit is not compiled here: the block is
--   emitted with a @CLOSURE@ reference to the unit's symbol import, and the
--   linker (§5 of the schema) either patches it to the callee's block or keeps
--   it as a boundary reference that the interpreter answers (AB8).  The
--   generator therefore does not need to know how the other unit was compiled,
--   only its unit key and the name it exports.
--
--   There is no recursion, no @var@, no closure, no collection, no handler and
--   no effect other than @sayn@/@say in a forced position.  A function outside
--   the subset is simply not compiled: the builder marks its export "not
--   compiled" and @build@ lists it (AO1).  Compiled code may evaluate a delayed
--   expression eagerly only when it is pure and total, and a call to an
--   imported declaration in a delayed position is emitted with the @delayed@
--   flag, so the evaluator keeps the interpreter's call-by-need rule at the
--   boundary.  A sub-expression compiled code must evaluate inside a delayed
--   region -- an @if@ condition, a statement of a delayed block, an argument of
--   a call performed now -- may contain neither an operation nor such a call; a
--   declaration that needs one is left to the interpreter.  The same holds for
--   a local that still holds a deferred cell, because reading it there would
--   force the call before the interpreter does.
--
--   Generation is two-phase.  'genUnit' analyses and plans; 'assembleUnit'
--   turns the plans into a unit-wide instruction stream once the unit's string
--   table and its import indices are known.  The archive writer still owns the
--   encoding.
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
import Data.Bits ((.|.), shiftL)
import Data.Graph (SCC(..), stronglyConnComp)
import Data.List (nub, nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Scientific (Scientific, coefficient, base10Exponent)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word16)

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
--
--   The 'Word16' is the instruction's flag word.  Beta uses one bit: a call in
--   a delayed position (@CALL.delayed@).
data GItem
  = GOp Word16 Opcode [GOperand]
  | GLabel Int
  deriving (Eq, Show)

data GOperand
  = OWord Word32
  | OBlock (Text, Text)          -- ^ module path and function name of this unit
  | OImport (Text, Text)         -- ^ target unit key and name it exports
  | OLabel Int
  | OCont                        -- ^ the instruction after this call
  | ONative (Text, Text)         -- ^ module and name
  | OEffect (Text, Text)         -- ^ effect and operation
  | OConst GConst
  deriving (Eq, Show)

data GBlock = GBlock
  { gbKey   :: (Text, Text)      -- ^ module path and function name
  , gbName  :: Text              -- ^ the name written in @NAME@
  , gbArity :: Int
  , gbSlots :: Int
  , gbItems :: [GItem]
  } deriving (Eq, Show)

data GenUnit = GenUnit
  { guBlocks  :: [GBlock]
  , guNatives :: [GNative]
  , guEffects :: [GEffect]
    -- | The imports the code actually calls, as @(target unit, declared
    --   name)@.  Every one of them is also in the archive's @SYM @ import
    --   table; the builder checks that before it assembles.
  , guImports :: [(Text, Text)]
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
  , pfCalls  :: Set (Text, Text)   -- ^ local callees, in this unit
    -- | The function performs an effect of its own or calls an imported
    --   declaration, whose body this unit cannot inspect.  Such a function may
    --   not be evaluated eagerly in a delayed position, so it is not a
    --   candidate for that position's callee set.
  , pfImpure :: Bool
  }

data PlanBlock = PlanBlock [PlanStat] PlanExpr

data PlanStat
  = PlanBind Text PlanExpr
  | PlanExprStat PlanExpr

-- | When the interpreter evaluates an expression's value.
--
--   'Forced' is a position the interpreter evaluates now: a statement, the
--   result of a function, or the condition of an @if@ in such a position.
--   'Delayed' is a position whose value is not needed until it is forced: a
--   binding's right-hand side, a call argument, a branch of a delayed @if@.
--   'Strict' is a sub-position the compiled code evaluates eagerly even though
--   the interpreter would delay it -- the condition of a delayed @if@, a
--   statement of a delayed block, or an argument of a call that is itself
--   performed eagerly.  Nothing observable may happen there: no operation and
--   no imported call, only pure total computation.
--
--   The distinction matters at the unit boundary.  An imported call has an
--   effect this unit cannot see, so it may be postponed ('Delayed') but never
--   performed early ('Strict').
data Forcedness = Forced | Delayed | Strict
  deriving (Eq, Show)

data PlanExpr
  = PEConst GConst
  | PELocal Text
  | PECall CallTarget [PlanExpr] Forcedness
  | PEIf PlanExpr PlanExpr PlanExpr
  | PEBlock PlanBlock

data CallTarget
  = TLocal (Text, Text)          -- ^ module path and function name, this unit
  | TImported (Text, Text)       -- ^ target unit key and exported name
  | TNative (Text, Text) NativeKind Word32
  deriving (Eq, Show)

data NativeKind = NValue | NOperation Text
  deriving (Eq, Show)

-- | Everything a function's body may name.
--
--   'anOwnFuns' is the module's own declaration table, which is the only place
--   an unqualified call may find a function; 'anUnitFuns' adds the rest of the
--   unit, so a call to a module the unit contains becomes a local block;
--   'anImports' is the module's resolved table, which is how a call reaches a
--   declaration of another unit; 'anUnitOf' says which unit a module path
--   belongs to.
--
--   'anDeferred' is the set of locals that may hold an unevaluated computation
--   with an observable effect: the result of an imported call, or a local that
--   aliases one.  Compiled code stores such a cell without forcing it, but must
--   not force it in a position the interpreter would postpone, because that
--   would run the effect early.
data Ana = Ana
  { anOwnFuns  :: Map Text IR.FunctDecl
  , anUnitFuns :: Map (Text, Text) IR.FunctDecl
  , anImports  :: Map Text M.Imported
  , anUnitOf   :: Map Text Text
  , anOwnKey   :: Text
  , anModKey   :: Text
  , anLocals   :: Set Text
  , anDeferred :: Set Text
  }

analyzeFun ::
     Text
     -- ^ This unit's key.
  -> Map Text Text
     -- ^ Module path to unit key, for the whole program.
  -> Map (Text, Text) IR.FunctDecl
     -- ^ Every function of this unit.
  -> Text
     -- ^ The module's path.
  -> M.Module IR.TopLevelStat
  -> IR.FunctDecl
  -> Either Text PlanFun
analyzeFun ownKey unitOf unitFuns modKey (M.Module header decls) fd
  | not (null (IR.fHiddenTypes fd)) = Left "a type-directed function"
  | not (all (supportedTyp . snd) (IR.fArgs fd)) = Left "a non-scalar parameter"
  | not (supportedTyp (snd (IR.fRet fd))) = Left "a non-scalar result"
  | otherwise = do
      body <- analyzeBlock ana Forced (IR.fBlock fd)
      let targets = targetsIn body
      pure PlanFun
        { pfKey = (modKey, IR.fName fd)
        , pfDecl = fd
        , pfBody = body
        , pfCalls = Set.fromList [ k | TLocal k <- targets ]
        , pfImpure = any impureTarget targets
        }
  where
    ana = Ana
      { anOwnFuns = Map.fromList
          [ (IR.fName d, d) | IR.SFunctDef d <- decls ]
      , anUnitFuns = unitFuns
      , anImports = Map.fromList
          [ (n, i)
          | (n, i) <- M.tableEntries (M.mhResolved header)
          , M.imKind i == M.KindFunct
          ]
      , anUnitOf = unitOf
      , anOwnKey = ownKey
      , anModKey = modKey
      , anLocals = Set.fromList (map fst (IR.fArgs fd))
      , anDeferred = Set.empty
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
    -- The final expression sees every binding of the block, so the walk has
    -- to carry the environment it accumulated through the statements.
    go ana [] acc = PlanBlock (reverse acc) <$> analyzeExpr ana ctx final
    go ana (st : rest) acc = case st of
      IR.Bind m n e
        | m == Types.Var -> Left "a var binding"
        | otherwise -> do
            -- A binding's right-hand side is a thunk in the interpreter.  It
            -- stays 'Delayed' in a forced or delayed block: creating the cell
            -- has no effect, and the call inside it is not performed until
            -- somebody forces the cell.  In a strict block the whole block is
            -- already being evaluated early, so the right-hand side must be
            -- free of anything observable.
            plan <- analyzeExpr ana (rhsCtx ctx) e
            -- A binding that keeps a deferred computation alive is remembered
            -- so that a later use can refuse to force it early.  Shadowing
            -- only adds to the set: a name that was deferred before stays
            -- refused even if it is bound again to a plain value.
            let locals = Set.insert n ana.anLocals
                deferred
                  | mayDefer ana plan = Set.insert n ana.anDeferred
                  | otherwise = ana.anDeferred
            go ana { anLocals = locals, anDeferred = deferred } rest
               (PlanBind n plan : acc)
      IR.Expr e -> do
        -- A statement is forced when its block runs.  In a delayed block the
        -- compiled code runs it at binding time, so it must be pure.
        plan <- analyzeExpr ana (stmtCtx ctx) e
        go ana rest (PlanExprStat plan : acc)
      IR.Rebind _ _ _ -> Left "a rebind"

-- | The position of a binding's right-hand side inside a block of this
--   context.  A right-hand side is always a thunk; the only difference is
--   that a strict block may not create one that could perform an effect.
rhsCtx :: Forcedness -> Forcedness
rhsCtx Forced = Delayed
rhsCtx Delayed = Delayed
rhsCtx Strict = Strict

-- | The position of a statement expression, which the interpreter forces when
--   it runs the block.
stmtCtx :: Forcedness -> Forcedness
stmtCtx Forced = Forced
stmtCtx Delayed = Strict
stmtCtx Strict = Strict

-- | The position of a sub-expression the compiled code evaluates eagerly even
--   when the enclosing value is delayed: an @if@ condition, a statement, a
--   binding in a strict block.
strictCtx :: Forcedness -> Forcedness
strictCtx Forced = Forced
strictCtx Delayed = Strict
strictCtx Strict = Strict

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
      | Set.member n (anLocals ana) ->
          if Set.member n (anDeferred ana) && ctx == Strict
            then Left "a deferred call used before its time"
            else pure (PELocal n)
      | Map.member n (anOwnFuns ana) -> Left "a function used as a value"
      | Map.member n (anImports ana) -> Left "a function used as a value"
      | otherwise -> Left ("an unknown value " <> n)
  e@IR.TEApply {} -> analyzeCall ana ctx e
  IR.TEIfElse c t f -> PEIf
    <$> analyzeExpr ana (strictCtx ctx) c
    <*> analyzeExpr ana ctx t
    <*> analyzeExpr ana ctx f
  IR.TEParen block -> PEBlock <$> analyzeBlock ana ctx block
  _ -> Left "an expression the beta subset does not compile"

-- | Flatten the curried application spine, resolve its head and analyse every
--   argument.
--
--   The argument context follows what the emitted code does with the argument.
--   In a forced position the call is performed now and its arguments stay
--   delayed, as in the interpreter.  In a delayed or strict position the
--   compiled code performs the call eagerly even though the interpreter would
--   delay it, so every argument has to be a pure total computation: an imported
--   call there would run before its time, and so would a local that still holds
--   one.  An imported callee in a delayed position is the exception the whole
--   boundary mechanism exists for: the call itself is emitted as a delayed
--   call, so its arguments stay delayed too and are forced only when the callee
--   asks for them.
analyzeCall :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
analyzeCall ana ctx expr =
  case unfoldApply expr of
    (IR.TEXVar n typ, args) -> do
      target <- resolveCall ana n typ (length args)
      argCtx <- case (target, ctx) of
        (TImported _, Strict) ->
          Left "an imported call in a strict position"
        (TImported _, Delayed) -> pure Delayed
        (TImported _, Forced) -> pure Delayed
        (TNative _ (NOperation _) _, Forced) -> pure Delayed
        (TNative _ (NOperation _) _, _) ->
          Left "an effect in a delayed position"
        (_, Forced) -> pure Delayed
        (_, _) -> pure Strict
      plans <- mapM (analyzeExpr ana argCtx) args
      pure (PECall target plans ctx)
    _ -> Left "an application whose head is not a name"

-- | Whether a planned expression may produce a cell that still holds an
--   unevaluated computation with an observable effect.
--
--   The generator emits exactly one such cell: an imported call in a delayed
--   position carries @CALL.delayed@, and the evaluator answers it with a
--   deferred cell (AB8).  A bare reference copies that cell, and an @if@ or a
--   parenthesised block hands on the cell of the branch or of the final
--   expression, so those carry the property along.  Every other form leaves a
--   value behind: a native application and a call to a compiled function are
--   performed where they stand, and a call to a pure compiled function cannot
--   reach an imported call at all.
--
--   The question is asked when a binding is analysed, and its answer is what
--   'anDeferred' records.  Storing a deferred cell is harmless; reaching one
--   from a 'Strict' position is not, because compiled code would force it at a
--   point where the interpreter has not asked for it yet.
mayDefer :: Ana -> PlanExpr -> Bool
mayDefer ana = \case
  PELocal n -> Set.member n ana.anDeferred
  PECall (TImported _) _ Delayed -> True
  PECall _ _ _ -> False
  PEIf _ t f -> mayDefer ana t || mayDefer ana f
  PEBlock block -> mayDeferBlock ana block
  PEConst _ -> False

-- | The same question for a block, with the books 'analyzeBlock' keeps for the
--   bindings it walks past.
mayDeferBlock :: Ana -> PlanBlock -> Bool
mayDeferBlock ana0 (PlanBlock stats final) = go ana0 stats
  where
    go ana [] = mayDefer ana final
    go ana (stat : rest) = case stat of
      PlanBind n e ->
        go (if mayDefer ana e
              then ana { anDeferred = Set.insert n ana.anDeferred }
              else ana)
           rest
      PlanExprStat _ -> go ana rest

unfoldApply :: IR.TypedExpr -> (IR.TypedExpr, [IR.TypedExpr])
unfoldApply = go []
  where
    go acc (IR.TEApply f x) = go (x : acc) f
    go acc e = (e, acc)

-- | Resolve the head of a call.  The order is the program's: a local value,
--   then this module's own function, then a name the module imported, then the
--   native scope.  A name imported from another unit becomes an import
--   reference; whether the linker finds a compiled block behind it or the
--   interpreter's declaration is decided after the whole program is built.
resolveCall :: Ana -> Text -> Types.Typ -> Int -> Either Text CallTarget
resolveCall ana name typ argc
  | Set.member name (anLocals ana) = Left "a call through a local value"
  | Just fd <- Map.lookup name (anOwnFuns ana) =
      saturated (TLocal (anModKey ana, name)) (length (IR.fArgs fd))
  | Just imp <- Map.lookup name (anImports ana) = case M.imOrigin imp of
      M.FromModule path
        | Map.lookup (T.pack path) (anUnitOf ana) == Just (anOwnKey ana) ->
            case Map.lookup (T.pack path, M.imName imp) (anUnitFuns ana) of
              Just fd -> saturated (TLocal (T.pack path, M.imName imp))
                                   (length (IR.fArgs fd))
              Nothing -> Left "a name imported from this unit but not declared"
        | otherwise -> case Map.lookup (T.pack path) (anUnitOf ana) of
            Just targetKey -> case arityOf typ of
              Just n | n == argc ->
                pure (TImported (targetKey, M.imName imp))
              _ -> Left "a partially applied imported function"
            Nothing -> Left ("an import from a module that is not built")
      M.FromNative _ -> builtin name typ argc
  | findBuiltin name /= Nothing = builtin name typ argc
  | otherwise = Left ("an unknown function " <> name)
  where
    saturated target arity
      | argc == arity = pure target
      | otherwise = Left "a partially applied function"
    builtin n t nargs = case findBuiltin n of
      Just b -> case Builtins.bKind b of
        Builtins.Native
          | Set.member n pureNatives ->
              nativeOf (Builtins.bModule b, Builtins.bName b) NValue t nargs
        Builtins.Op eff
          | Set.member n effectNatives ->
              nativeOf (eff, Builtins.bName b) (NOperation eff) t nargs
        _ -> Left "a native outside the beta subset"
      Nothing -> Left ("an unknown function " <> n)
    nativeOf key kind t nargs = case arityOf t of
      Just n | n == nargs -> pure (TNative key kind (fromIntegral n))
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

-- | A call whose body this unit cannot inspect: an operation, or a declaration
--   imported from another unit.
impureTarget :: CallTarget -> Bool
impureTarget = \case
  TNative _ (NOperation _) _ -> True
  TImported _ -> True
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
          , not (pfImpure (byKey Map.! k))
          , all (\(key, _) -> Set.member key (cPure old))
                (localEdges (byKey Map.! k))
          ]
      }

    -- Any call that the compiled code performs in a delayed or strict
    -- position must have a pure callee: the interpreter would have delayed the
    -- call, so only a function with no observable effect can be run early.  In
    -- a forced position any compilable callee is enough.  A pure function is
    -- always compilable, so both sets grow together.
    okEdge old (key, Forced) =
      Set.member key (cCompilable old) || Set.member key (cPure old)
    okEdge old (key, Delayed) = Set.member key (cPure old)
    okEdge old (key, Strict) = Set.member key (cPure old)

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
emitOp op = emitOpF 0 op

emitOpF :: Word16 -> Opcode -> [GOperand] -> CG -> CG
emitOpF flags op ops = emit (GOp flags op ops)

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
  PECall t args ctx
    | callable t -> genCall True ctx t args cg
  PEBlock (PlanBlock stats final) -> do
    cg1 <- foldM genStat cg stats
    genTailExpr final cg1
  _ -> do
    cg' <- genExpr expr cg
    pure (emitOp OpReturn [] cg')
  where
    -- A native call leaves its result on the operand stack, so it still needs
    -- a RETURN; only a block call returns for the whole function.
    callable = \case
      TLocal _ -> True
      TImported _ -> True
      TNative _ _ _ -> False

genExpr :: PlanExpr -> CG -> Either Text CG
genExpr = \case
  PEConst c -> \cg -> pure (emitOp OpConst [OConst c] cg)
  PELocal n -> \cg -> do
    slot <- slotFor n cg
    pure (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg)
  PECall t args ctx -> \cg -> genCall False ctx t args cg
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

-- | Emit a call.  A local callee is pushed as a block reference; an imported
--   one as a symbol import.  The delayed flag is set only for an imported call
--   in a delayed position: its body is not visible, so the evaluator must keep
--   the interpreter's call-by-need rule there.
genCall :: Bool -> Forcedness -> CallTarget -> [PlanExpr] -> CG -> Either Text CG
genCall tailCall ctx target args cg0 = do
  cg1 <- case target of
    TLocal key
      | Set.member key cg0.cgCompiled ->
          pure (emitOp OpClosure [OBlock key, OWord 0] cg0)
      | otherwise -> Left ("a call to an uncompiled local function " <> snd key)
    TImported key -> pure (emitOp OpClosure [OImport key, OWord 0] cg0)
    TNative _ _ _ -> pure cg0
  cg2 <- foldM (\cg e -> genExpr e cg) cg1 args
  let n = fromIntegral (length args)
      delayed = case (target, ctx) of
        (TImported _, Delayed) -> 1
        _ -> 0
  pure $ case target of
    TLocal _ ->
      if tailCall
        then emitOp OpTailCall [OWord n] cg2
        else emitOp OpCall [OWord n, OCont] cg2
    TImported _ ->
      if tailCall
        -- A tail position is forced, so the call is performed at once.  The
        -- delayed flag is a property of the position, not of the target.
        then emitOp OpTailCall [OWord n] cg2
        else emitOpF delayed OpCall [OWord n, OCont] cg2
    TNative key NValue arity -> emitOp OpNative [ONative key, OWord arity] cg2
    TNative key (NOperation _) arity ->
      emitOp OpPerform [OEffect key, OWord arity] cg2

-- ---------------------------------------------------------------------------
-- Planning a unit
-- ---------------------------------------------------------------------------

-- | Generate every function of one unit.  @unitOf@ maps a module path to the
--   unit key it was grouped into, which is what says whether an imported name
--   is another module of this unit or a declaration of another unit.
genUnit ::
     Map Text Text
     -- ^ Module path to unit key, for the whole program.
  -> Text
     -- ^ This unit's key.
  -> [(Text, M.Module IR.TopLevelStat)]
  -> GenUnit
genUnit unitOf ownKey modules =
  let unitFuns = Map.fromList
        [ ((modKey, IR.fName fd), fd)
        | (modKey, M.Module _ decls) <- modules
        , IR.SFunctDef fd <- decls
        ]
      plans =
        [ p
        | (modKey, m@(M.Module _ decls)) <- modules
        , IR.SFunctDef fd <- decls
        , Right p <- [analyzeFun ownKey unitOf unitFuns modKey m fd]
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
      imports = nub [ key | TImported key <- targets ]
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
      , guImports = imports
      , guStrings = strings
      }
  where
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

-- | Resolve every operand of the plans.  @importOf@ maps @(target unit,
--   exported name)@ to the index of the archive's @SYM @ import entry; the
--   reference keeps bit 31 set so the evaluator and the linker can tell it from
--   a block of this unit.
assembleUnit ::
     (Text -> Word32)
  -> Map (Text, Text) Word32
  -> GenUnit
  -> AssembledUnit
assembleUnit strIndex importOf gen =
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
        [ c | gb <- guBlocks gen, GOp _ OpConst [OConst c] <- gb.gbItems ])
      constOf = zip consts [0 :: Int ..]
      constants = map (toConstant strIndex) consts
      (blocks, instructions, spans, names) =
        emitBlocks strIndex blockOf constOf nativeIndex flatOps importOf
                   (guBlocks gen)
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
  -> Map (Text, Text) Word32
  -> [GBlock]
  -> ([Block], [Instruction], [SpanEntry], [NameEntry])
emitBlocks strIndex blockOf constOf nativeIndex flatOps importOf gbs =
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
            [ patch offset labels (offset + i) blockOf constOf nativeIndex
                    flatOps importOf insn
            | (i, insn) <- zip [0 :: Int ..] localInsns
            ]
      in (block, patched, labels) : go (offset + len) rest

    collect :: [GItem] -> (Map Int Int, [GItem])
    collect items =
      let step (seen, revInsns, n) = \case
            GLabel l -> (Map.insert l n seen, revInsns, n)
            GOp flags op ops -> (seen, GOp flags op ops : revInsns, n + 1)
          (seen, rev, _) = foldl step (Map.empty, [], 0) items
      in (seen, reverse rev)

patch ::
     Int
  -> Map Int Int
  -> Int
  -> Map (Text, Text) Int
  -> [(GConst, Int)]
  -> Map (Text, Text) Word32
  -> Map (Text, Text) Word32
  -> Map (Text, Text) Word32
  -> GItem
  -> Instruction
patch _ _ _ _ _ _ _ _ (GLabel _) = Instruction OpNop 0 []
patch offset labels absIndex blockOf constOf nativeIndex flatOps importOf
      (GOp flags op ops) =
  Instruction op flags (map resolve ops)
  where
    resolve = \case
      OWord w -> w
      OBlock key -> fromIntegral (Map.findWithDefault 0 key blockOf)
      OImport key -> importRef (Map.findWithDefault 0 key importOf)
      OLabel l -> fromIntegral (offset + Map.findWithDefault 0 l labels)
      OCont -> fromIntegral (absIndex + 1)
      ONative key -> Map.findWithDefault 0 key nativeIndex
      OEffect key -> Map.findWithDefault 0 key flatOps
      OConst c -> fromIntegral (maybe 0 id (lookup c constOf))

-- | The @ref32@ spelling of an import: the high bit says "namespace", the low
--   bits are the index of the @SYM @ import entry.
importRef :: Word32 -> Word32
importRef i = i .|. (1 `shiftL` 31)
