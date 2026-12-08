{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The beta code generator: a function whose body stays inside the first
--   closed subset of the typed IR becomes a BAMSE block.
--
--   The subset is deliberately small and total:
--
--     * scalar values: @Int@, @Float@, @Boolean@, @String@ and @()@, and
--       functions over them;
--     * parameters and @val@/@imm@ bindings whose right-hand side is total;
--     * literals, local reads, annotations, parenthesised blocks and @if@;
--     * lambdas, which become blocks of the unit, and applications through a
--       value, which the machine performs one argument at a time;
--     * saturated and partial calls to another function of the same unit and
--       to a whitelisted native.
--
--   A call to a declaration of another unit is not compiled here: the block is
--   emitted with a @CLOSURE@ reference to the unit's symbol import, and the
--   linker (§5 of the schema) either patches it to the callee's block or keeps
--   it as a boundary reference that the interpreter answers (AB8).  The
--   generator therefore does not need to know how the other unit was compiled,
--   only its unit key and the name it exports.
--
--   There is no recursion, no @var@, no collection, no handler and no effect
--   other than @sayn@/@say in a forced position.  A function outside the
--   subset is simply not compiled: the builder marks its export "not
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

import Control.Monad (foldM, forM)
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
import Data.Word (Word32, Word16, Word8)

import qualified Builtins
import Bamse
  ( Block(..), Constant(..), EffectEntry(..), EffectOp(..), EnumCase(..)
  , EnumEntry(..), EnumField(..), FloatConst(..)
  , Instruction(..), NameEntry(..), NativeEntry(..), Opcode(..), SpanEntry(..)
  , TypeEntry(..), noEntry
  )
import qualified Module as M
import qualified TypedIR as IR
import qualified Types
import Ilyn (enumNamesOf)
import TypeText (encodeTypeText, encodeTypeTextIn, encodeTypeTextInWith)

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
  -- | A record layout: its name (empty for the structural records of the
  --   language), the canonical text of its type, and the mutability of each
  --   field in the canonical sorted order.  The type text is interned in the
  --   @TYPE@ table and the constant refers to it by index.
  | GCtor Text Text [Word8]
  -- | An enumeration case: the case name, the declaration it belongs to, the
  --   canonical text of its type, the mutability of each field, and the
  --   enumerations that text mentions.  The declaration is what fills the
  --   @ENUM@ table, and the mentioned names let a type that applies it to
  --   another enumeration of this unit reach the table too; the case name and
  --   the field mutabilities are what the machine builds the value from.
  | GEnumCase Text IR.EnumDef Text [Word8] [Text]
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
  GCtor n t muts -> (6, show n <> " " <> T.unpack t <> " " <> show muts)
  GEnumCase n d t muts names ->
    (7, show n <> " " <> T.unpack (Types.enumName d) <> " " <> T.unpack t
        <> " " <> show muts <> " " <> T.unpack (T.intercalate "," names))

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
    -- | The captured cells a closure of this block carries.  A lambda block
    --   has them, a declared function has none.
  , gbFreeVars :: Int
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
    -- | The enumerations the compiled constructors name, which is what the
    --   archive's @ENUM@ table carries.
  , guEnums   :: [IR.EnumDef]
    -- | The module id of each enumeration of this unit, for the canonical
    --   type texts of the @ENUM@ table.
  , guEnumModules :: Map Text Text
  } deriving (Eq, Show)

data AssembledUnit = AssembledUnit
  { auBlocks       :: [Block]
  , auInstructions :: [Instruction]
  , auSpans        :: [SpanEntry]
  , auNames        :: [NameEntry]
  , auConstants    :: [Constant]
    -- | The unit's @TYPE@ table: the canonical text of every record type a
    --   constructor names, deduplicated and sorted.  A constant's
    --   @typeIndex@ points here.
  , auTypes        :: [TypeEntry]
  , auEnums        :: [EnumEntry]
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

-- | How a call is emitted.  'Later' carries the @delayed@ flag: the evaluator
--   allocates the cell and performs the call only when the value is forced, so
--   a delayed position whose operands reach a deferred computation keeps the
--   interpreter's time instead of forcing it early.
data Deferred = Now | Later
  deriving (Eq, Show)

data PlanExpr
  = PEConst GConst
  | PELocal Text
  | PECall CallTarget [PlanExpr] Forcedness Deferred
  | PEApply PlanExpr [PlanExpr] Forcedness Deferred
  | PELambda PlanLambda
  | PEIf PlanExpr PlanExpr PlanExpr
  | PEBlock PlanBlock
  -- | An array literal.  The interpreter allocates a thunk for each element,
  --   so every element is planned in a delayed position whatever position the
  --   literal stands in: the cells are the interpreter's, and a call inside
  --   them keeps its own time.
  | PEArray [PlanExpr]
  -- | A pair.  Its two components are thunks in the interpreter, so they are
  --   delayed positions for the same reason an array's elements are.
  | PEPair PlanExpr PlanExpr
  -- | A record literal.  Its fields are thunks in the interpreter, so they
  --   are delayed positions, and the constant is the layout the constructor
  --   needs: the canonical text of the record's type and the mutability of
  --   each field.  The fields are planned in canonical sorted order, which is
  --   the order the machine builds the record's environment in.
  | PEConstruct GConst [PlanExpr]
  -- | A field read.  The operand is the field's index in the canonical sorted
  --   order of the receiver's record type, as @FIELDGET@ expects.
  | PEFieldGet Int PlanExpr

-- | A lambda the generator turns into a block of its own.  'plCaps' lists the
--   cells the closure captures, in the order the creation site pushes them;
--   the lambda's frame holds its parameter first, then those captures.
--
--   'plKey' is filled in after planning, when the unit numbers its lambdas.
data PlanLambda = PlanLambda
  { plKey  :: (Text, Text)
  , plArg  :: Text
  , plBody :: PlanBlock
  , plCaps :: [Text]
  }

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
--   with an observable effect: a call emitted in the delayed form, or a local
--   that aliases one.  Compiled code stores such a cell without forcing it, but
--   must not force it in a position the interpreter would postpone, because
--   that would run the effect early.
--
--   'anPure' is the set of this unit's functions with no observable effect.
--   It decides whether a call in a delayed position may be performed at binding
--   time: that is unobservable only for a pure callee, and a call to anything
--   else takes the delayed form instead.
data Ana = Ana
  { anOwnFuns  :: Map Text IR.FunctDecl
  , anUnitFuns :: Map (Text, Text) IR.FunctDecl
  , anImports  :: Map Text M.Imported
  , anUnitOf   :: Map Text Text
  , anOwnKey   :: Text
  , anModKey   :: Text
  , anLocals   :: Set Text
  , anDeferred :: Set Text
  , anPure     :: Set (Text, Text)
    -- | The constructors of the enumerations this unit declares, by the name
    --   a case is written with.  A nullary constructor is a value and a case
    --   with fields is a function; both are planned into the one constructor
    --   instruction the machine has.
  , anCtors    :: Map Text IR.EnumDef
    -- | The module that declares each enumeration of this unit, which is
    --   what the canonical type text of an enum has to name.
  , anEnums    :: Map Text Text
  }

analyzeFun ::
     Set (Text, Text)
     -- ^ This unit's pure functions, from the first planning pass.
  -> Text
     -- ^ This unit's key.
  -> Map Text Text
     -- ^ Module path to unit key, for the whole program.
  -> Map (Text, Text) IR.FunctDecl
     -- ^ Every function of this unit.
  -> Map Text IR.EnumDef
     -- ^ The constructors this unit declares, by case name.
  -> Map Text Text
     -- ^ Each enumeration of this unit and the module that declares it.
  -> Text
     -- ^ The module's path.
  -> M.Module IR.TopLevelStat
  -> IR.FunctDecl
  -> Either Text PlanFun
analyzeFun pureFuns ownKey unitOf unitFuns ctors enumModules modKey
           (M.Module header decls) fd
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
        , pfImpure = any impureTarget targets || hasValueCall body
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
      , anPure = pureFuns
      , anCtors = ctors
      , anEnums = enumModules
      }

supportedTyp :: Types.Typ -> Bool
supportedTyp = \case
  Types.TInt -> True
  Types.TFloat -> True
  Types.TBoolean -> True
  Types.TString -> True
  Types.TNil -> True
  -- A function is a value like any other: the machine keeps it as a closure
  -- and applies it through the interpreter's application, so a parameter or a
  -- result may be a function as long as its argument and result types are
  -- themselves supported.
  Types.TFunct (Types.Funct arg ret _) -> supportedTyp arg && supportedTyp ret
  -- An aggregate is a value: the machine keeps it as one address and never
  -- looks inside unless a native or the program does.  Its components have to
  -- be supported types for the same reason a function's argument and result
  -- do, so `[[Int]]` and `(Int, String)` pass and a record inside an array
  -- does not.
  Types.TArray t _ -> supportedTyp t
  Types.TPair l r _ -> supportedTyp l && supportedTyp r
  -- A record is an environment of cells.  The machine builds one from the
  -- values of a literal and reads a field by its canonical index, so a
  -- @val@ field of a supported type is enough.  A @var@ or @imm@ field
  -- carries state or a snapshot, which is a later stage, so a record that has
  -- one stays with the interpreter.
  Types.TRecord props _ ->
    all (\(Types.TRecordProp mut _ t) -> mut == Types.Val && supportedTyp t)
        props
  -- An enumeration is one address carrying its constructor and the cells of
  -- its fields; the machine builds and passes it without looking inside, so
  -- any enumeration a declaration mentions is supported.
  Types.TEnum _ _ -> True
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
        -- An @imm@ binding copies the thunk and its environment; a compiled
        -- binding would keep the cell itself, so two readers would share one
        -- force where the interpreter runs the effect twice.  The snapshot
        -- that would make the copy is a later stage (Q31 ii), so the
        -- declaration stays with the interpreter.
        | m == Types.Imm -> Left "an imm binding"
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
  e@(IR.TEXVar n typ) -> case () of
    _
      | Set.member n (anLocals ana) ->
          if Set.member n (anDeferred ana) && ctx == Strict
            then Left "a deferred call used before its time"
            else pure (PELocal n)
      | Just def <- Map.lookup n (anCtors ana) ->
          if null (caseFieldsOf def n)
            then analyzeConstructor ana e def n []
            else Left "a constructor used as a value"
      | Just _ <- Map.lookup n (anImports ana), Just 0 <- arityOf typ -> do
          -- A nullary constructor of an enumeration of another unit is a
          -- plain value there, exported like a declaration.  Calling the
          -- import with no arguments returns it, exactly as the adapter
          -- returns any other interpreted value.
          (target, _) <- resolveCall ana n typ
          analyzeSaturated ana ctx target []
      | Map.member n (anOwnFuns ana) -> Left "a function used as a value"
      | Map.member n (anImports ana) -> Left "a function used as a value"
      | otherwise -> Left ("an unknown value " <> n)
  IR.TEXLambda lam -> analyzeLambda ana lam
  e@IR.TEApply {} -> analyzeCall ana ctx e
  IR.TEIfElse c t f -> PEIf
    <$> analyzeExpr ana (strictCtx ctx) c
    <*> analyzeExpr ana ctx t
    <*> analyzeExpr ana ctx f
  IR.TEParen block -> PEBlock <$> analyzeBlock ana ctx block
  -- `[e1 … en]` allocates a thunk per element in the interpreter, so the
  -- elements are delayed positions even when the literal itself is built
  -- eagerly: creating the cells has no observable effect, and an impure call
  -- there takes the delayed form instead of running now.
  IR.TEArray _ _ es -> PEArray <$> mapM (analyzeExpr ana Delayed) es
  IR.TEPair _ l r -> PEPair
    <$> analyzeExpr ana Delayed l
    <*> analyzeExpr ana Delayed r
  -- A record literal, and a record update: the checker expands an update to
  -- the base's full field list, where an inherited field is a read through
  -- the base, so both are the same literal to the evaluator.  The fields are
  -- thunks in the interpreter, so each is a delayed position; building the
  -- record only allocates the environment.
  e@(IR.TERecord _ props _) -> analyzeRecord ana e props
  -- A field read forces the receiver to weak head normal form and then hands
  -- on the field's cell.  The receiver is planned strictly even in a delayed
  -- position: the machine forces it where the read stands, and a deferred
  -- computation there would run before the interpreter would run it.
  IR.TEPropAccess recv field -> do
    typ <- IR.typeOfTypedExpr recv
    case typ of
      Types.TRecord props _ ->
        case [ (i, p)
             | (i, p) <- zip [0 ..] (sortOn Types.tName props)
             , Types.tName p == field
             ] of
          (i, p) : _
            | Types.tMut p == Types.Val ->
                PEFieldGet i <$> analyzeExpr ana (strictCtx ctx) recv
            | otherwise -> Left "a field that is not a value"
          [] -> Left ("a field the record type does not have: " <> field)
      _ -> Left "a field read of a value that is not a record"
  _ -> Left "an expression the compiled subset does not compile"

-- | Plan a record literal.  The type of the literal is interned as the
--   @TYPE@ entry the constructor points at, and the fields are put in the
--   canonical sorted order so their indices are the ones @FIELDGET@ uses.
analyzeRecord ::
     Ana -> IR.TypedExpr -> [IR.TERecordProp] -> Either Text PlanExpr
analyzeRecord ana _expr props
  | any ((/= Types.Val) . IR.terMut) props =
      Left "a record with a mutable field"
  | otherwise = do
      -- The layout is the record's field list, not the literal's inferred row:
      -- building the record allocates its cells and performs no effect, and
      -- the row the checker gives a literal is a fresh variable on every
      -- occurrence.  A closed row makes two literals with the same fields
      -- share one entry.
      let layout = Types.TRecord
            [ Types.TRecordProp (IR.terMut p) (IR.terName p) (IR.terType p)
            | p <- props ]
            (Types.RClosed [])
      text <- case encodeTypeText layout of
        Left reason -> Left ("a record type that cannot be interned: " <> reason)
        Right t -> Right t
      let sorted = sortOn IR.terName props
          muts = map (mutabilityByte . IR.terMut) sorted
      fields <- mapM (analyzeExpr ana Delayed . IR.terExpr) sorted
      pure (PEConstruct (GCtor "" text muts) fields)

-- | The fields of the case a constructor name stands for.
caseFieldsOf :: IR.EnumDef -> Text -> [(Types.Mutability, Text, Types.Typ)]
caseFieldsOf def name =
  case [ Types.enumCaseFields c
       | c <- Types.enumCases def, Types.enumCaseName c == name ] of
    fields : _ -> fields
    [] -> []

-- | A constructor is the machine's one constructor instruction: the constant
--   names the case and the mutability of each field, and the fields are the
--   cells the stack carries.  It allocates, so it can be planned in any
--   position; the fields themselves are thunks in the interpreter and stay
--   delayed.
--
--   The canonical text of the case's type has to name the declaration, so the
--   unit has to know the module of every enumeration the type mentions.  A
--   type that mentions an enumeration of another unit is refused: writing the
--   wrong module would make the loader resolve a different declaration.
analyzeConstructor ::
     Ana -> IR.TypedExpr -> IR.EnumDef -> Text -> [IR.TypedExpr]
  -> Either Text PlanExpr
analyzeConstructor ana expr def name args = do
  typ <- IR.typeOfTypedExpr expr
  text <- case typ of
    Types.TEnum ename eargs -> case Map.lookup ename (anEnums ana) of
      Nothing -> Left ("an enumeration of another unit: " <> ename)
      Just own -> case encodeTypeTextIn own (anEnums ana)
                                     (Types.TEnum ename eargs) of
        Left reason -> Left ("an enum type that cannot be interned: " <> reason)
        Right t -> Right t
    _ -> Left "a constructor whose value is not an enumeration"
  let fields = caseFieldsOf def name
      muts = [ mutabilityByte m | (m, _, _) <- fields ]
  plans <- mapM (analyzeExpr ana Delayed) args
  pure (PEConstruct (GEnumCase name def text muts (enumNamesOf typ)) plans)

-- | The byte @CONSTRUCT@ stores for a field's mutability, as the schema's
--   constant tag fixes it: 0 @val@, 1 @var@, 2 @imm@.
mutabilityByte :: Types.Mutability -> Word8
mutabilityByte = \case
  Types.Val -> 0
  Types.Var -> 1
  Types.Imm -> 2

-- | A lambda becomes a block with one parameter and the free cells of its
--   body as captures.  The body runs in a forced position, as a function body
--   does, so an operation or a call there is emitted the way it is in any
--   other body.
analyzeLambda :: Ana -> IR.Lambda -> Either Text PlanExpr
analyzeLambda ana lam
  | lam.lTypeDirected || not (null lam.lTvars) =
      Left "a type-directed lambda"
  | otherwise = do
      let outer = ana.anLocals
      body <- analyzeBlock ana { anLocals = Set.insert lam.lArg outer }
                            Forced lam.lBlock
      let free = Set.delete lam.lArg (freePlanBlock body)
          caps = Set.toList (Set.intersection free outer)
      pure (PELambda (PlanLambda
        { plKey = (anModKey ana, "")
        , plArg = lam.lArg
        , plBody = body
        , plCaps = caps
        }))

-- | The names a plan reads from outside the bindings it introduces itself.
--   A lambda expression is closed by its captures: the creation site has to
--   supply those cells, and nothing inside the block reads an outer name
--   directly.
freePlanBlock :: PlanBlock -> Set Text
freePlanBlock (PlanBlock stats final) = go Set.empty stats
  where
    go bound [] = Set.difference (freePlanExpr final) bound
    go bound (stat : rest) = case stat of
      PlanBind n e ->
        Set.union (Set.difference (freePlanExpr e) bound)
                  (go (Set.insert n bound) rest)
      PlanExprStat e ->
        Set.union (Set.difference (freePlanExpr e) bound) (go bound rest)

freePlanExpr :: PlanExpr -> Set Text
freePlanExpr = \case
  PEConst _ -> Set.empty
  PELocal n -> Set.singleton n
  PECall _ args _ _ -> Set.unions (map freePlanExpr args)
  PEApply headExpr args _ _ ->
    Set.unions (map freePlanExpr (headExpr : args))
  PELambda pl -> Set.fromList pl.plCaps
  PEIf c t f -> Set.unions (map freePlanExpr [c, t, f])
  PEBlock block -> freePlanBlock block
  PEArray es -> Set.unions (map freePlanExpr es)
  PEPair l r -> Set.union (freePlanExpr l) (freePlanExpr r)
  PEConstruct _ es -> Set.unions (map freePlanExpr es)
  PEFieldGet _ e -> freePlanExpr e

-- | Flatten the curried application spine, resolve its head and analyse every
--   argument.
--
--   The argument context follows what the emitted code does with the argument.
--   In a forced position the call is performed now and its arguments stay
--   delayed, as in the interpreter.  In a strict position the compiled code
--   performs the call eagerly even though the interpreter would delay it, so
--   every argument has to be a pure total computation: an imported call there
--   would run before its time, and so would a local that still holds one.
--
--   A delayed position may postpone the whole application, so the delayed
--   form is the general rule there.  The eager form is still tried first for
--   a pure callee whose arguments need no postponement: it is computed at
--   binding time, which is unobservable and leaves no cell behind.  If an
--   argument needs the deferred computation the strict analysis refuses, the
--   call is emitted in the delayed form and its arguments are analysed as the
--   interpreter would analyse them.  The cell then holds the application, and
--   forcing it runs the call in the interpreter's order.  An imported callee,
--   an operation, and a local callee with an effect always take the delayed
--   form: their effect must not happen at binding time.
analyzeCall :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
analyzeCall ana ctx expr =
  case unfoldApply expr of
    (IR.TEXVar n typ, args)
      | Set.member n (anLocals ana) ->
          analyzeValueCall ana ctx (PELocal n) args
      | Just def <- Map.lookup n (anCtors ana) ->
          if length args == length (caseFieldsOf def n)
            then analyzeConstructor ana expr def n args
            else Left "a constructor applied to the wrong number of fields"
      | otherwise -> do
          (target, arity) <- resolveCall ana n typ
          let argc = length args
          if argc < arity
            then analyzePartial ana ctx target args
            else if argc == arity
              then analyzeSaturated ana ctx target args
              else Left "an over-applied function"
    (headExpr, args) -> do
      headPlan <- analyzeExpr ana ctx headExpr
      analyzeValueCall ana ctx headPlan args

-- | A call whose callee is a value rather than a declaration.  The callee has
--   to be evaluated before the arguments are applied; in a delayed position
--   that evaluation is pure (a local read or a closure allocation), and the
--   whole application is postponed.  A strict position may not run a function
--   whose effects this unit cannot see, so such a call is refused there.
analyzeValueCall ::
     Ana -> Forcedness -> PlanExpr -> [IR.TypedExpr] -> Either Text PlanExpr
analyzeValueCall ana ctx headPlan args
  | ctx == Strict = Left "a call through a value in a strict position"
  | otherwise = do
      plans <- mapM (analyzeExpr ana Delayed) args
      pure (PEApply headPlan plans ctx
        (case ctx of Forced -> Now; _ -> Later))

-- | A partial application only builds the closure: no body runs and no
--   operation is performed, so it can be constructed in any position.  Its
--   arguments are captured as cells, exactly as the interpreter delays them.
analyzePartial ::
     Ana -> Forcedness -> CallTarget -> [IR.TypedExpr]
  -> Either Text PlanExpr
analyzePartial ana ctx target args = case target of
  TNative _ (NOperation _) _ -> Left "a partially applied operation"
  _ -> do
    plans <- mapM (analyzeExpr ana Delayed) args
    pure (PECall target plans ctx Now)

-- | A saturated application, planned by the position it stands in.
analyzeSaturated ::
     Ana -> Forcedness -> CallTarget -> [IR.TypedExpr] -> Either Text PlanExpr
analyzeSaturated ana ctx target args = do
  (form, plans) <- case (target, ctx) of
    -- A strict position runs before the interpreter would, so nothing
    -- observable may happen there: the call is performed now and only
    -- pure computation may reach it.
    (TImported _, Strict) ->
      Left "an imported call in a strict position"
    (TNative _ (NOperation _) _, Strict) ->
      Left "an effect in a strict position"
    (TLocal key, Strict)
      | not (Set.member key ana.anPure) ->
          Left "an impure call in a strict position"
    (_, Strict) -> do
      plans <- mapM (analyzeExpr ana Strict) args
      pure (Now, plans)
    -- A delayed position may postpone the whole application: the cell
    -- runs it when the value is forced, exactly as the interpreter does.
    -- An imported call and an operation always take that form, because
    -- their effect must not happen at binding time.
    (TImported _, Delayed) -> do
      plans <- mapM (analyzeExpr ana Delayed) args
      pure (Later, plans)
    (TNative _ (NOperation _) _, Delayed) -> do
      plans <- mapM (analyzeExpr ana Delayed) args
      pure (Later, plans)
    -- A local callee with an effect is the whole point of the delayed
    -- form: the call runs when the value is forced, as in the interpreter.
    (TLocal key, Delayed)
      | not (Set.member key ana.anPure) -> do
          plans <- mapM (analyzeExpr ana Delayed) args
          pure (Later, plans)
    -- A pure call whose arguments need no postponement is still performed
    -- at binding time: it leaves no cell and no effect behind.
    (_, Delayed) -> case mapM (analyzeExpr ana Strict) args of
      Right plans -> pure (Now, plans)
      Left _ -> do
        plans <- mapM (analyzeExpr ana Delayed) args
        pure (Later, plans)
    (_, Forced) -> do
      plans <- mapM (analyzeExpr ana Delayed) args
      pure (Now, plans)
  pure (PECall target plans ctx form)

-- | Whether a planned expression may produce a cell that still holds an
--   unevaluated computation with an observable effect.
--
--   The delayed emission form produces such a cell, and an imported call or an
--   operation in a delayed position always takes that form.  A bare reference
--   copies the cell, and an @if@ or a parenthesised block hands on the cell of
--   the branch or of the final expression, so those carry the property along.
--   An eager call is performed where it stands and leaves a value behind; when
--   its callee is a compiled pure function, every deferred cell the callee
--   could return is pure as well, so its result never carries an observable
--   computation.
--
--   The question is asked when a binding is analysed, and its answer is what
--   'anDeferred' records.  Storing a deferred cell is harmless; reaching one
--   from a 'Strict' position is not, because compiled code would force it at a
--   point where the interpreter has not asked for it yet.
mayDefer :: Ana -> PlanExpr -> Bool
mayDefer ana = \case
  PELocal n -> Set.member n ana.anDeferred
  PECall _ _ _ Later -> True
  PECall _ _ _ Now -> False
  PEApply _ _ _ Later -> True
  PEApply _ _ _ Now -> False
  PELambda _ -> False
  PEIf _ t f -> mayDefer ana t || mayDefer ana f
  PEBlock block -> mayDeferBlock ana block
  PEConst _ -> False
  -- An aggregate is not forced by the cell that holds it, but an element that
  -- keeps an observable computation is still a deferred thing a later strict
  -- position must not reach through the aggregate.
  PEArray es -> any (mayDefer ana) es
  PEPair l r -> mayDefer ana l || mayDefer ana r
  PEConstruct _ es -> any (mayDefer ana) es
  PEFieldGet _ e -> mayDefer ana e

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
--
--   The arity is the number of value arguments the declaration takes.  A call
--   with fewer builds a partial; 'analyzeCall' decides that, because a partial
--   application has its own position rules.
resolveCall :: Ana -> Text -> Types.Typ -> Either Text (CallTarget, Int)
resolveCall ana name typ
  | Set.member name (anLocals ana) = Left "a call through a local value"
  | Just fd <- Map.lookup name (anOwnFuns ana) =
      pure (TLocal (anModKey ana, name), length (IR.fArgs fd))
  | Just imp <- Map.lookup name (anImports ana) = case M.imOrigin imp of
      M.FromModule path
        | Map.lookup (T.pack path) (anUnitOf ana) == Just (anOwnKey ana) ->
            case Map.lookup (T.pack path, M.imName imp) (anUnitFuns ana) of
              Just fd -> pure ( TLocal (T.pack path, M.imName imp)
                              , length (IR.fArgs fd) )
              Nothing -> Left "a name imported from this unit but not declared"
        | otherwise -> case Map.lookup (T.pack path) (anUnitOf ana) of
            Just targetKey -> case arityOf typ of
              Just n -> pure (TImported (targetKey, M.imName imp), n)
              Nothing -> Left "an imported function of unknown arity"
            Nothing -> Left ("an import from a module that is not built")
      M.FromNative _ -> builtin name typ
  | findBuiltin name /= Nothing = builtin name typ
  | otherwise = Left ("an unknown function " <> name)
  where
    builtin n t = case findBuiltin n of
      Just b -> case Builtins.bKind b of
        Builtins.Native
          | Set.member n pureNatives ->
              nativeOf (Builtins.bModule b, Builtins.bName b) NValue t
        Builtins.Op eff
          | Set.member n effectNatives ->
              nativeOf (eff, Builtins.bName b) (NOperation eff) t
        _ -> Left "a native outside the compiled subset"
      Nothing -> Left ("an unknown function " <> n)
    nativeOf key kind t = case arityOf t of
      Just n -> pure (TNative key kind (fromIntegral n), n)
      Nothing -> Left "a native of unknown arity"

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
  -- The aggregate readers.  `alen` only reads the length and `fst`/`snd` take
  -- a pair apart; none of them forces an element or a component, so an
  -- aggregate whose parts are still deferred keeps them deferred.
  , "alen", "fst", "snd"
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

-- | A call whose callee this unit cannot inspect: an operation, a declaration
--   imported from another unit, or a function value.  The last has no declared
--   effect row the generator can read, so it makes its caller impure: an eager
--   copy of the call could otherwise run an unseen operation at binding time.
impureTarget :: CallTarget -> Bool
impureTarget = \case
  TNative _ (NOperation _) _ -> True
  TImported _ -> True
  _ -> False

-- | Does the body apply a value (a local closure or a lambda)?  Such a call
--   is impure for the purposes of the eager form, because the closure may
--   perform any effect of its own.
hasValueCall :: PlanBlock -> Bool
hasValueCall (PlanBlock stats final) =
  any statCall stats || exprCall final
  where
    statCall = \case
      PlanBind _ e -> exprCall e
      PlanExprStat e -> exprCall e

exprCall :: PlanExpr -> Bool
exprCall = \case
  PEConst _ -> False
  PELocal _ -> False
  PECall _ args _ _ -> any exprCall args
  PEApply _ _ _ _ -> True
  PELambda pl -> hasValueCall pl.plBody
  PEIf c t f -> any exprCall [c, t, f]
  PEBlock block -> hasValueCall block
  PEArray es -> any exprCall es
  PEPair l r -> exprCall l || exprCall r
  PEConstruct _ es -> any exprCall es
  PEFieldGet _ e -> exprCall e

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
  PECall t args _ _ -> t : concatMap exprTargets args
  PEApply headExpr args _ _ ->
    concatMap exprTargets (headExpr : args)
  PELambda pl -> targetsIn pl.plBody
  PEIf c t f -> concatMap exprTargets [c, t, f]
  PEBlock block -> targetsIn block
  PEArray es -> concatMap exprTargets es
  PEPair l r -> exprTargets l <> exprTargets r
  PEConstruct _ es -> concatMap exprTargets es
  PEFieldGet _ e -> exprTargets e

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

    localEdges p = [ (k, edgePosition f d) | (TLocal k, f, d) <- edgesOf p ]

    -- A call emitted in the delayed form runs when the value is forced, which
    -- is what the interpreter would do, so its callee only has to be compiled.
    -- An eager call in a delayed or strict position still needs a pure callee.
    edgePosition _ Later = Forced
    edgePosition f Now = f

edgesOf :: PlanFun -> [(CallTarget, Forcedness, Deferred)]
edgesOf pf = targetsWithPos (pfBody pf)

targetsWithPos :: PlanBlock -> [(CallTarget, Forcedness, Deferred)]
targetsWithPos (PlanBlock stats final) =
  concatMap statEdges stats <> exprEdges final
  where
    statEdges = \case
      PlanBind _ e -> exprEdges e
      PlanExprStat e -> exprEdges e

exprEdges :: PlanExpr -> [(CallTarget, Forcedness, Deferred)]
exprEdges = \case
  PEConst _ -> []
  PELocal _ -> []
  PECall t args f d -> (t, f, d) : concatMap exprEdges args
  PEApply headExpr args _ _ ->
    concatMap exprEdges (headExpr : args)
  PELambda pl -> targetsWithPos pl.plBody
  PEIf c t f -> concatMap exprEdges [c, t, f]
  PEBlock block -> targetsWithPos block
  PEArray es -> concatMap exprEdges es
  PEPair l r -> exprEdges l <> exprEdges r
  PEConstruct _ es -> concatMap exprEdges es
  PEFieldGet _ e -> exprEdges e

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
    -- | The captures of the block being generated, by their index.  A
    --   declared function has none; a lambda block reads them with @LOADCAP@.
  , cgCaps      :: Map Text Int
  , cgNext      :: Int
  , cgNextLabel :: Int
  , cgItems     :: [GItem]     -- ^ reversed
  , cgCompiled  :: Set (Text, Text)
  }

emptyCG :: Set (Text, Text) -> Int -> CG
emptyCG compiled arity = CG
  { cgSlots = Map.empty
  , cgCaps = Map.empty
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
    , gbFreeVars = 0
    , gbSlots = cg.cgNext
    , gbItems = reverse cg.cgItems
    }

-- | Number the lambdas of a function and collect them.  A block reference is
--   a unit-wide index, so every lambda needs a key of its own; the pre-order
--   walk gives outer lambdas the lower numbers and lets the body refer to the
--   lambdas nested in it.
numberOne :: (Int, [PlanFun], [PlanLambda]) -> PlanFun
          -> (Int, [PlanFun], [PlanLambda])
numberOne (n, funs, lams) pf =
  let (body', lams', n') = numberBlock (fst (pfKey pf)) n (pfBody pf)
  in (n', funs <> [pf { pfBody = body' }], lams <> lams')

lambdaBlockName :: Int -> Text
lambdaBlockName n = "<lambda>" <> T.pack (show n)

numberBlock :: Text -> Int -> PlanBlock -> (PlanBlock, [PlanLambda], Int)
numberBlock modKey n0 (PlanBlock stats final) =
  let (stats', lams, n1) = foldl step ([], [], n0) stats
      (final', lams', n2) = numberExpr modKey n1 final
  in (PlanBlock stats' final', lams <> lams', n2)
  where
    step (ss, ls, n) stat = case stat of
      PlanBind name e ->
        let (e', ls', n') = numberExpr modKey n e
        in (ss <> [PlanBind name e'], ls <> ls', n')
      PlanExprStat e ->
        let (e', ls', n') = numberExpr modKey n e
        in (ss <> [PlanExprStat e'], ls <> ls', n')

numberExpr :: Text -> Int -> PlanExpr -> (PlanExpr, [PlanLambda], Int)
numberExpr modKey n = \case
  PEConst c -> (PEConst c, [], n)
  PELocal name -> (PELocal name, [], n)
  PECall target args ctx form ->
    let (args', lams, n') = numberExprs modKey n args
    in (PECall target args' ctx form, lams, n')
  PEApply headExpr args ctx form ->
    let (head', lams, n1) = numberExpr modKey n headExpr
        (args', lams', n2) = numberExprs modKey n1 args
    in (PEApply head' args' ctx form, lams <> lams', n2)
  PELambda pl ->
    let key = (modKey, lambdaBlockName n)
        (body', inner, n') = numberBlock modKey (n + 1) (plBody pl)
        pl' = pl { plKey = key, plBody = body' }
    in (PELambda pl', pl' : inner, n')
  PEIf c t f ->
    let (c', l1, n1) = numberExpr modKey n c
        (t', l2, n2) = numberExpr modKey n1 t
        (f', l3, n3) = numberExpr modKey n2 f
    in (PEIf c' t' f', l1 <> l2 <> l3, n3)
  PEBlock block ->
    let (block', lams, n') = numberBlock modKey n block
    in (PEBlock block', lams, n')
  PEArray es ->
    let (es', lams, n') = numberExprs modKey n es
    in (PEArray es', lams, n')
  PEPair l r ->
    let (l', lams1, n1) = numberExpr modKey n l
        (r', lams2, n2) = numberExpr modKey n1 r
    in (PEPair l' r', lams1 <> lams2, n2)
  PEConstruct ctor es ->
    let (es', lams, n') = numberExprs modKey n es
    in (PEConstruct ctor es', lams, n')
  PEFieldGet i e ->
    let (e', lams, n') = numberExpr modKey n e
    in (PEFieldGet i e', lams, n')

numberExprs :: Text -> Int -> [PlanExpr] -> ([PlanExpr], [PlanLambda], Int)
numberExprs modKey n0 = foldl step ([], [], n0)
  where
    step (es, ls, n) e =
      let (e', ls', n') = numberExpr modKey n e
      in (es <> [e'], ls <> ls', n')

-- | A lambda is a block of its own.  Its frame holds the parameter first, then
--   the captured cells, so a variable read is either a local slot or a capture
--   operand; the captured names are bound in the block by 'cgCaps'.
genLambda :: Set (Text, Text) -> PlanLambda -> Either Text GBlock
genLambda compiled pl = do
  let cg0 = (emptyCG compiled 1)
        { cgSlots = Map.singleton pl.plArg 0
        , cgCaps = Map.fromList (zip pl.plCaps [0 ..])
        , cgNext = 1 + length pl.plCaps
        }
  cg <- genTail pl.plBody cg0
  pure GBlock
    { gbKey = pl.plKey
    , gbName = snd pl.plKey
    , gbArity = 1
    , gbFreeVars = length pl.plCaps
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
  PECall t args _ctx deferred
    | callable t -> genCall True t args deferred cg
  PEApply headExpr args _ctx deferred ->
    genValueCall True headExpr args deferred cg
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
  PELocal n -> loadVar n
  PECall t args _ctx deferred -> \cg ->
    genCall False t args deferred cg
  PEApply headExpr args _ctx deferred -> \cg ->
    genValueCall False headExpr args deferred cg
  PELambda pl -> \cg0 -> do
    cg1 <- foldM (\cg n -> loadVar n cg) cg0 pl.plCaps
    pure (emitOp OpClosure
      [OBlock pl.plKey, OWord (fromIntegral (length pl.plCaps))] cg1)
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
  PEArray es -> \cg0 -> do
    cg1 <- foldM (\cg e -> genExpr e cg) cg0 es
    pure (emitOp OpArray [OWord (fromIntegral (length es))] cg1)
  PEPair l r -> \cg0 -> do
    cg1 <- genExpr l cg0
    cg2 <- genExpr r cg1
    pure (emitOp OpPair [] cg2)
  PEConstruct ctor fields -> \cg0 -> do
    cg1 <- foldM (\cg e -> genExpr e cg) cg0 fields
    pure (emitOp OpConstruct
      [OConst ctor, OWord (fromIntegral (length fields))] cg1)
  PEFieldGet i e -> \cg0 -> do
    cg1 <- genExpr e cg0
    pure (emitOp OpFieldGet [OWord (fromIntegral i)] cg1)

-- | Load a name from the block being generated: a local slot shadows a
--   capture of the same name, which is how a parameter or a binding inside a
--   lambda hides the outer cell.
loadVar :: Text -> CG -> Either Text CG
loadVar name cg
  | Just i <- Map.lookup name cg.cgSlots =
      pure (emitOp OpLoadLocal [OWord (fromIntegral i)] cg)
  | Just i <- Map.lookup name cg.cgCaps =
      pure (emitOp OpLoadCap [OWord 0, OWord (fromIntegral i)] cg)
  | otherwise = Left ("no slot or capture for " <> name)

-- | Emit a call.  A local callee is pushed as a block reference; an imported
--   one as a symbol import.  A call in the delayed form carries the
--   @delayed@ flag: the evaluator allocates a cell and runs the call when the
--   value is forced, exactly where the interpreter would run it.
--
--   A call with fewer arguments than the declaration takes leaves the closure
--   a partial application creates: the machine boxes the block and prefix, and
--   the rest of the arguments complete it later.  A native below its arity is
--   the same idea, and @NATIVE@ already says so by taking the number of
--   supplied arguments.
genCall ::
     Bool
  -> CallTarget
  -> [PlanExpr]
  -> Deferred
  -> CG
  -> Either Text CG
genCall tailCall target args deferred cg0 = do
  cg1 <- case target of
    TLocal key
      | Set.member key cg0.cgCompiled ->
          pure (emitOp OpClosure [OBlock key, OWord 0] cg0)
      | otherwise -> Left ("a call to an uncompiled local function " <> snd key)
    TImported key -> pure (emitOp OpClosure [OImport key, OWord 0] cg0)
    TNative _ _ _ -> pure cg0
  cg2 <- foldM (\cg e -> genExpr e cg) cg1 args
  let n = fromIntegral (length args)
      flag = case deferred of
        Later -> 1
        Now -> 0
  pure $ case target of
    TLocal _ ->
      if tailCall
        then emitOpF flag OpTailCall [OWord n] cg2
        else emitOpF flag OpCall [OWord n, OCont] cg2
    TImported _ ->
      if tailCall
        then emitOpF flag OpTailCall [OWord n] cg2
        else emitOpF flag OpCall [OWord n, OCont] cg2
    TNative key NValue _ ->
      emitOpF flag OpNative [ONative key, OWord n] cg2
    TNative key (NOperation _) _ ->
      emitOpF flag OpPerform [OEffect key, OWord n] cg2

-- | A call whose callee is a value: a local closure, a lambda, or a partial
--   the program already holds.  The callee is on the stack below its
--   arguments, and @CALL@ applies it one argument at a time, which is exactly
--   the interpreter's curried application.
genValueCall ::
     Bool -> PlanExpr -> [PlanExpr] -> Deferred -> CG -> Either Text CG
genValueCall tailCall headExpr args deferred cg0 = do
  cg1 <- genExpr headExpr cg0
  cg2 <- foldM (\cg e -> genExpr e cg) cg1 args
  let n = fromIntegral (length args)
      flag = case deferred of
        Later -> 1
        Now -> 0
  pure $ if tailCall
    then emitOpF flag OpTailCall [OWord n] cg2
    else emitOpF flag OpCall [OWord n, OCont] cg2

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
      -- The purity of a function does not depend on how a call is emitted, so
      -- a first pass can plan with every local callee assumed pure and still
      -- yield the right pure set: 'cPure' reads the call graph and the
      -- effects, not the emission form.  The second pass uses that set to
      -- decide between the eager and the delayed form, and to refuse a call
      -- in a strict position only when its callee really has an effect.
      unitEnums =
        [ (modKey, def)
        | (modKey, M.Module _ decls) <- modules
        , IR.SEnumDef def <- decls
        ]
      ctors = Map.fromList
        [ (Types.enumCaseName c, def)
        | (_, def) <- unitEnums, c <- Types.enumCases def
        ]
      enumModules = Map.fromList
        [ (Types.enumName def, ownKey) | (_, def) <- unitEnums ]
      analyze pureFuns =
        [ p
        | (modKey, m@(M.Module _ decls)) <- modules
        , IR.SFunctDef fd <- decls
        , Right p <- [analyzeFun pureFuns ownKey unitOf unitFuns ctors
                                 enumModules modKey m fd]
        ]
      pureFuns = cPure (compilableSet (analyze (Set.fromList (Map.keys unitFuns))))
      plans = analyze pureFuns
      comp = compilableSet plans
      compiled = [ p | p <- plans, Set.member (pfKey p) (cCompilable comp) ]
      compiledKeys = Set.fromList (map pfKey compiled)
      -- Every lambda becomes a block of its own, so the walk that numbers
      -- them also collects them: a lambda nested in another has to be
      -- generated too, and its key is what the enclosing block refers to.
      (_, numbered, lambdas) = foldl numberOne (0 :: Int, [], []) compiled
      blocks = [ b | p <- numbered, Right b <- [genFun compiledKeys p] ]
            <> [ b | pl <- lambdas, Right b <- [genLambda compiledKeys pl] ]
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
      consts = constsOf compiled
      -- The table has to describe every enumeration a published type names,
      -- so an enumeration whose field type mentions another one of this unit
      -- joins the table as well.  The order is the order of the declarations,
      -- which keeps the archive deterministic.
      enums = sortOn Types.enumName
        [ def
        | (_, def) <- unitEnums
        , Types.enumName def `Set.member` namedEnums ]
      namedEnums = closeEnumNames
        (Set.fromList (concat [ ns | GEnumCase _ _ _ _ ns <- consts ]))
      closeEnumNames names =
        let next = Set.union names (Set.fromList
              [ Types.enumName def
              | (_, def) <- unitEnums
              , Types.enumName def `Set.member` names
              , n <- concatMap fieldEnumNames (Types.enumCases def) ])
        in if next == names then names else closeEnumNames next
      fieldEnumNames c =
        concatMap (enumNamesOf . \(_, _, t) -> t) (Types.enumCaseFields c)
      strings = nub
        ( [ s | GString s <- consts ]
          <> [ n | GCtor n _ _ <- consts ]
          <> [ n | GEnumCase n _ _ _ _ <- consts ]
          <> [ m | GNative m _ _ <- natives ]
          <> [ n | GNative _ n _ <- natives ]
          <> [ e | GEffect e _ <- effects ]
          <> [ o | GEffect _ ops <- effects, (o, _) <- ops ]
          <> [ gbName b | b <- blocks ]
          <> [ Types.enumName def | def <- enums ]
          <> [ "a" <> T.pack (show i)
             | def <- enums
             , i <- [0 .. length (Types.enumParams def) - 1] ]
          <> [ Types.enumCaseName c | def <- enums, c <- Types.enumCases def ]
          <> [ fn
             | def <- enums, c <- Types.enumCases def
             , (_, fn, _) <- Types.enumCaseFields c ]
        )
  in GenUnit
      { guBlocks = blocks
      , guNatives = natives
      , guEffects = effects
      , guImports = imports
      , guStrings = strings
      , guEnums = enums
      , guEnumModules = enumModules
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
      PECall _ args _ _ -> concatMap constsExpr args
      PEApply headExpr args _ _ ->
        concatMap constsExpr (headExpr : args)
      PELambda pl -> constsBlock pl.plBody
      PEIf c t f -> concatMap constsExpr [c, t, f]
      PEBlock block -> constsBlock block
      PEArray es -> concatMap constsExpr es
      PEPair l r -> constsExpr l <> constsExpr r
      PEConstruct ctor es -> ctor : concatMap constsExpr es
      PEFieldGet _ e -> constsExpr e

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
        [ c | gb <- guBlocks gen, GOp _ _ ops <- gb.gbItems, OConst c <- ops ])
      constOf = zip consts [0 :: Int ..]
      -- An enumeration's fields are rendered on their own with the
      -- declaration's parameters seeded, so a field that names the second
      -- parameter keeps it.  An enum whose fields cannot be interned -- one
      -- that mentions an enum of another unit, which this unit cannot name --
      -- is left out of the table; its constructors still name the case.
      enumInfo =
        [ (def, cases)
        | def <- guEnums gen
        , Right cases <- [enumFieldTexts (guEnumModules gen) def]
        ]
      enumTypeTexts =
        [ t | (_, cases) <- enumInfo, (_, fields) <- cases, (_, _, t) <- fields ]
      types = nubBy (==) (sortOn typeText
        ( [ TypeEntry t | c <- consts, t <- ctorTypeTexts c ]
          <> [ TypeEntry t | t <- enumTypeTexts ] ))
      typeOf = Map.fromList
        [ (typeText t, fromIntegral i)
        | (i, t) <- zip [0 :: Int ..] types ]
      constants = map (toConstant strIndex typeOf) consts
      enums =
        [ EnumEntry
            { enumName = strIndex (Types.enumName def)
            , enumParams =
                [ strIndex ("a" <> T.pack (show i))
                | i <- [0 .. length (Types.enumParams def) - 1] ]
            , enumCases =
                [ EnumCase
                    { caseName = strIndex cname
                    , caseFields =
                        [ EnumField m (strIndex fn) (typeIndexOf t)
                        | (m, fn, t) <- fields ]
                    }
                | (cname, fields) <- cases ]
            }
        | (def, cases) <- enumInfo ]
      typeIndexOf t = Map.findWithDefault 0 t typeOf
      (blocks, instructions, spans, names) =
        emitBlocks strIndex blockOf constOf nativeIndex flatOps importOf
                   (guBlocks gen)
  in AssembledUnit
      { auBlocks = blocks
      , auInstructions = instructions
      , auSpans = spans
      , auNames = names
      , auConstants = constants
      , auTypes = types
      , auEnums = enums
      , auNatives = natives
      , auEffects = effects
      , auBlockOf = blockOf
      }

toConstant :: (Text -> Word32) -> Map Text Word32 -> GConst -> Constant
toConstant strIndex typeOf = \case
  GInt i -> CInt i
  GFloat f -> CFloat f
  GString s -> CString (strIndex s)
  GBoolean b -> CBoolean b
  GNil -> CNil
  GCtor name t muts -> CCtor
    (strIndex name)
    (Map.findWithDefault 0 t typeOf)
    (fromIntegral (length muts))
    muts
  GEnumCase name _ t muts _ -> CCtor
    (strIndex name)
    (Map.findWithDefault 0 t typeOf)
    (fromIntegral (length muts))
    muts

-- | The type texts a constructor constant names.  A record has one; an enum
--   case has one too, the type of the enumeration the case belongs to.
ctorTypeTexts :: GConst -> [Text]
ctorTypeTexts = \case
  GCtor _ t _ -> [t]
  GEnumCase _ _ t _ _ -> [t]
  _ -> []

-- | The cases of an enumeration with each field's canonical type text, the
--   declaration's parameters seeded so a field keeps the parameter it names.
enumFieldTexts ::
     Map Text Text -> IR.EnumDef -> Either Text [(Text, [(Word8, Text, Text)])]
enumFieldTexts modules def =
  forM (Types.enumCases def) $ \c -> do
    fields <- forM (Types.enumCaseFields c) $ \(m, fn, ft) -> do
      t <- encodeTypeTextInWith (Map.findWithDefault "" (Types.enumName def)
                                                    modules)
                                modules
                                (Types.enumParams def)
                                ft
      pure (mutabilityByte m, fn, t)
    pure (Types.enumCaseName c, fields)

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
            , blockFreeVars = fromIntegral gb.gbFreeVars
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
