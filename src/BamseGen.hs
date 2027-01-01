{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The BAMSE code generator: a function whose body stays inside the compiled
--   subset of the typed IR becomes a BAMSE block.
--
--   The subset is deliberately small and total:
--
--     * scalar values: @Int@, @Float@, @Boolean@, @String@ and @()@, and
--       functions over them;
--     * parameters and @val@ bindings whose right-hand side is total;
--     * a @var@ binding and an assignment to it.  The slot keeps a box that
--       names the binding's current cell, so a read follows the binding and a
--       closure or a delayed block that captured the box sees a later
--       assignment, exactly as the interpreter's shared environment does.  The
--       machine logs the interpreter's mutation events for the three
--       operations;
--     * literals, local reads, annotations, parenthesised blocks and @if@;
--     * lambdas, which become blocks of the unit, and applications through a
--       value, which the machine performs one argument at a time;
--     * saturated and partial calls to another function of the same unit and
--       to a whitelisted native;
--     * recursion, direct or mutual, within the unit.  A call in a syntactic
--       tail position -- the result of a function, an @if@ branch, a block, the
--       accepting clause of a @match@ -- replaces the frame, so a tail loop
--       keeps the frame stack flat as the interpreter's own tail calls do.
--
--   A call to a declaration of another unit is not compiled here: the block is
--   emitted with a @CLOSURE@ reference to the unit's symbol import, and the
--   linker (§5 of the schema) either patches it to the callee's block or keeps
--   it as a boundary reference that the interpreter answers (AB8).  The
--   generator therefore does not need to know how the other unit was compiled,
--   only its unit key and the name it exports.
--
--   There is no @imm@ binding, no @let@, no collection, no handler and no
--   effect other than @sayn@/@say in a forced position.  A function outside the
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
  , GGlobal(..)
  , GBlock(..)
  , GConst(..)
  , GNative(..)
  , GEffect(..)
  , GHandler(..)
  , GHandlerClause(..)
  , genUnit
  , AssembledUnit(..)
  , assembleUnit
  , unclassifiedNatives
  ) where

import Control.Monad (foldM, forM, forM_, unless)
import qualified Data.ByteString as BS
import Data.Bits ((.|.), shiftL)
import Data.Graph (SCC(..), stronglyConnComp)
import Data.List (elemIndex, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Scientific (Scientific, base10Exponent, coefficient, normalize)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word16, Word8)

import qualified Builtins
import CScalar (cScalarConversionNames, cScalarNames)
import Bamse
  ( ArgTuple(..), Block(..), Constant(..), EffectEntry(..), EffectOp(..)
  , EnumCase(..), EnumEntry(..), EnumField(..), FloatConst(..)
  , Global(..)
  , HandlerCapture(..), HandlerClause(..), HandlerEntry(..)
  , Instruction(..), NameEntry(..), NativeEntry(..), Opcode(..), PatternEntry(..)
  , PatternKind(..), SpanEntry(..), TypeEntry(..), noEntry
  )
import qualified Module as M
import qualified TypedIR as IR
import qualified Types
import Ilyn (enumNamesOf)
import Interpreter (builtinOpArity, freeVars)
import Resume (ResumeInfo(..))
import Span (Span, noSpan, isNoSpan)
import qualified Span as S
import Utils (pretty)
import TypeText (encodeTypeTextIn, encodeTypeTextInWith, encodeTypeRepText)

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
  -- | A native constant's value.
  | GBytes BS.ByteString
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
  GBytes b -> (8, show b)

-- | Remove repeats from a list that is already sorted by a key their
--   equality follows.  @nubBy@ compares every element with every later one,
--   which turns a unit with a large constant table into a quadratic pass, so
--   the tables use this instead: equal elements are adjacent after the sort.
dedupeSorted :: Eq a => [a] -> [a]
dedupeSorted [] = []
dedupeSorted (x : xs) = x : go x xs
  where
    go _ [] = []
    go previous (y : ys)
      | y == previous = go previous ys
      | otherwise = y : go y ys

data GNative = GNative
  { gnModule :: Text
  , gnName   :: Text
  , gnArity  :: Word32
  } deriving (Eq, Ord, Show)

data GEffect = GEffect
  { geName :: Text
  , geOps  :: [(Text, Word32)]
  } deriving (Eq, Ord, Show)

-- | A handler the unit installs.  The component blocks (body, clauses and
--   @then@) are ordinary blocks of the unit; they share one capture vector,
--   and 'ghCaptures' says which slot of the installing frame each captured
--   cell lives in.  The key is the body block, which is unique within a unit
--   and is what the @HANDLE@ operand names.
data GHandler = GHandler
  { ghBodyKey  :: (Text, Text)
  , ghEffect   :: Text
  , ghThen     :: (Text, Text)
  , ghCaptures :: [Word32]
  , ghClauses  :: [GHandlerClause]
  } deriving (Eq, Show)

data GHandlerClause = GHandlerClause
  { ghcOperation :: Text
  , ghcArity     :: Word32
  , ghcBlock     :: (Text, Text)
  , ghcFlags     :: Word32
  } deriving (Eq, Show)

-- | A block-local item.  'GLabel' is a position marker: it occupies no
--   instruction and is removed by 'assembleUnit', which resolves every jump
--   target to an absolute instruction index.  'GHandlerDef' is metadata in
--   the same stream: it fills the @HAND@ table and takes no code slot.
--
--   The 'Word16' is the instruction's flag word.  Beta uses one bit: a call in
--   a delayed position (@CALL.delayed@).
data GItem
  = GOp Span Word16 Opcode [GOperand]
  | GLabel Int
  | GHandlerDef GHandler
  deriving (Eq, Show)

data GOperand
  = OWord Word32
  | OBlock (Text, Text)          -- ^ module path and function name of this unit
  | OImport (Text, Text, Text)   -- ^ target unit key, module key and exported name
  | OGlobal (Text, Text)         -- ^ module path and constant name of this unit
  | OLabel Int
  | OCont                        -- ^ the instruction after this call
  | ONative (Text, Text)         -- ^ module and name
  | OEffect (Text, Text)         -- ^ effect and operation
  | OHandler (Text, Text)        -- ^ the handler whose body block this key names
  | OConst GConst
  -- | A pattern of the unit's @PAT@ table, keyed by the kind and the
  --   canonical text the shared pretty-printer writes.
  | OPattern (PatternKind, Text)
  -- | The type arguments of a @with@, as canonical texts of the unit's
  --   @TYPE@ table.  The assembler interns them and names the tuple.
  | OTypeArgs [Text]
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

-- | One @GLOB@ entry: a module constant and the block that initializes it.
data GGlobal = GGlobal
  { ggKey       :: (Text, Text)      -- ^ module path and constant name
  , ggName      :: Text              -- ^ qualified name written in @GLOB@
  , ggInitBlock :: Maybe (Text, Text) -- ^ block key; 'Nothing' when uncompiled
  } deriving (Eq, Show)

data GenUnit = GenUnit
  { guBlocks  :: [GBlock]
  , guGlobals :: [GGlobal]
  , guNatives :: [GNative]
  , guEffects :: [GEffect]
    -- | The handlers the compiled code installs, in emission order.  The
    --   @HAND@ table is this list; @HANDLE@ names an entry by its body key.
  , guHandlers :: [GHandler]
    -- | The imports the code actually calls, as @(target unit, module key,
    --   published name)@.  Every one of them is also in the archive's @SYM @
    --   import table; the builder checks that before it assembles.
  , guImports :: [(Text, Text, Text)]
  , guStrings :: [Text]
    -- | The enumerations the compiled constructors name, which is what the
    --   archive's @ENUM@ table carries.
  , guEnums   :: [IR.EnumDef]
    -- | The module id of each enumeration of this unit, for the canonical
    --   type texts of the @ENUM@ table.
  , guEnumModules :: Map Text Text
    -- | The patterns the compiled clauses name, each with the kind the
    --   disassembler prints.  They fill the @PAT@ table and the operand of
    --   @MATCH@; an archive without a compiled match keeps the table empty.
  , guPatterns :: [(PatternKind, Text)]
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
  , auArgTuples    :: [ArgTuple]
  , auPatterns     :: [PatternEntry]
  , auNatives      :: [NativeEntry]
  , auEffects      :: [EffectEntry]
  , auHandlers     :: [HandlerEntry]
  , auGlobals      :: [Global]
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
  -- | A mutable binding.  The interpreter allocates a thunk and logs
  --   @EvCreate@; the machine allocates the binding's own cell with
  --   @FRESHVAR@, which logs the same event, and stores that cell in the slot.
  --   A later @:=@ replaces the slot's cell, which is what the interpreter's
  --   environment rebinding does.
  | PlanVarBind Text PlanExpr
  -- | A binding whose cell is the right-hand side's own, which is what a
  --   recursive @val@ is: the cell is the one the closure captures, so the
  --   machine must not put a fresh cell in front of it the way 'PlanBind'
  --   does for the interpreter's per-binding thunk.
  | PlanLetBind Text PlanExpr
  -- | @x := e@ on a mutable binding of this frame: the right-hand side is the
  --   new thunk, and the slot is redirected to it.  The old cell is untouched,
  --   so an alias made before the assignment keeps reading the old value,
  --   exactly as the interpreter's environment left it.
  | PlanRebind Text PlanExpr
  -- | @r@a@b := e@: the write lands in the record the path reaches, and the
  --   right-hand side is a deferred call of a block that takes the base name
  --   as its parameter.  The machine walks the path, gives that block a copy
  --   of the spine as it was before the write, then replaces the field's cell
  --   in the real record.  The plan carries the base name for diagnostics,
  --   whether the base binding is `var` (the read counts and the copy is a
  --   box), the receiver plan, the field names in order, and the block.  The
  --   span is the statement's, because a write the snapshot froze is refused
  --   there and the interpreter reports it at the statement.
  | PlanPathRebind Span Text Bool PlanExpr [Text] PlanLambda
  -- | @imm x = e@: a snapshot of the cells the right-hand side closes over, or
  --   of the value it made.  The binding's cell is the snapshot itself, so no
  --   @FRESH@ stands in front of it.  The span is the statement's, which is
  --   where the interpreter reports a snapshot that cannot be taken.
  | PlanImmBind Span Text PlanImm
  | PlanExprStat PlanExpr

-- | The two shapes an @imm@ binding compiles to.  'ImmLazy' is the
--   interpreter's thunk over a frozen environment: a zero-argument block whose
--   captured cells are frozen, called on the first force.  'ImmEager' is a
--   value the right-hand side made where the binding stands; the checker
--   allows it only when that value is not a function that would allocate a
--   `var` field on a later call, so copying it is what the interpreter does.
data PlanImm
  = ImmLazy PlanLambda
  | ImmEager PlanExpr

-- | The expression a snapshot contributes to the plan traversals.  A lazy one
--   is shaped like a lambda: the creation site supplies its captures, and
--   nothing inside the block reads an outer name directly.
immExpr :: PlanImm -> PlanExpr
immExpr = \case
  ImmLazy lam -> PELambda lam
  ImmEager e -> e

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

-- | A declaration the interpreter already bound, mentioned as a value rather
--   than called.  The machine pushes the very cell the interpreter holds, so
--   `===` and a partial application see the same object a fully interpreted
--   run sees.  A declaration of this unit is named by the unit's own key: the
--   archive imports its own declaration, so the run resolves it against the
--   interpreter's environment exactly as it resolves an import of another
--   unit, whether or not the header publishes the name.
data ValueRef
  = ValueImport (Text, Text, Text)
  | ValueNative (Text, Text) Word32
  deriving (Eq, Show)

-- | Where an operation's name is looked up.  A handler binds its operations in
--   an environment of its own, and code written inside the handler is written
--   in that environment; a name no enclosing handler binds is looked up in the
--   interpreter's root environment and then on the handler stack, whatever
--   environment the code happens to run under.
data OperationScope
  = OpLexical
  | OpDynamic
  deriving (Eq, Show)

-- | The scope of a name the handler analysis found, telling @OPVALUE@ which
--   environment to start its lookup from.
operationScopeFor :: Ana -> Text -> OperationScope
operationScopeFor ana n
  | Map.member n (anShadow ana) = OpLexical
  | otherwise = OpDynamic

-- | @OPVALUE@'s flag bit 1, @lexical@: the name is the binding an enclosing
--   handler made.  Without it the lookup starts from the root environment.
operationScopeFlag :: OperationScope -> Word16
operationScopeFlag = \case
  OpDynamic -> 0
  OpLexical -> 2

-- | The @CLOSURE@ flag bit that keeps an imported declaration as the
--   interpreter's binding.  The linker normally rewrites a compiled import to
--   the callee's block; a value mention must keep the import so that the
--   address the machine pushes is the one the interpreter bound.
closureValueFlag :: Word16
closureValueFlag = 2

-- | @FRESHVAR@'s flag: make the box without the @EvCreate@ a `var` statement
--   logs.  A record pattern binds a name to a cell that already exists, and
--   the interpreter counts no creation there.
quietBoxFlag :: Word16
quietBoxFlag = 2

-- | @SELFCLOSURE@'s flag: the cell holds the delayed call of the block instead
--   of the block's closure.  A recursive `val` whose right-hand side is not a
--   lambda binds a thunk, so its cell must run the block on the first force.
selfCellFlag :: Word16
selfCellFlag = 2

data PlanExpr
  = PEConst GConst
  -- | A read of a @module val@ constant: a local @GLOB@ entry of this unit or
  --   a symbol import of kind @val@ from another unit.
  | PELoadGlobal Span GlobalRef
  | PELocal Text
  -- | A read of a mutable binding.  It logs the @EvRead@ the interpreter's
  --   environment lookup logs, and its cell is the one the binding holds now.
  --   The plain form is a binding the interpreter never counts.
  | PELocalVar Text
  -- | A copy of a mutable binding's box that keeps naming the cell the binding
  --   holds now.  The right-hand side of an assignment is a thunk over the
  --   environment *before* the assignment, so it reads the old cell through
  --   such a copy while the binding itself moves on.
  | PEForkVar Text
  -- | A declaration used as a value, not applied.  The interpreter binds a
  --   declaration and a native once; the machine names that binding, so every
  --   mention is the same address.
  | PEValue ValueRef
  -- | The span is the application's: a diagnostic the callee raises names
  --   the call a reader can find, and the machine reports it as the span of
  --   the instruction the call became.
  | PECall Span CallTarget [PlanExpr] Forcedness Deferred
  | PEApply Span PlanExpr [PlanExpr] Forcedness Deferred
  -- | A @with@ on a type-directed value: the value and the canonical type
  --   texts of its arguments.  The machine builds a value waiting for those
  --   types, and an application after it consumes one per type.
  | PETypeApp Span PlanExpr [Text]
  | PELambda PlanLambda
  -- | A lambda that captures a cell for itself.  The index names the capture
  --   slot the machine fills with the cell it creates, which is how a local
  --   recursive binding ties its own knot: the block reads the cell it is
  --   stored in.
  | PESelfLambda PlanLambda Int
  -- | A `val` whose right-hand side is not a lambda and names itself.  The
  --   machine makes the binding's cell and fills it with the delayed call of a
  --   zero-argument block whose captures include that cell, so the first force
  --   runs the right-hand side; a read of the name inside it reaches the cell
  --   that is still being forced, which is the blackhole the interpreter
  --   reports as @E0020@.  The span is the right-hand side's, so the force
  --   reports it where the interpreter does; the index names the cell's
  --   capture slot.
  | PESelfCell Span PlanLambda Int
  -- | An effect operation mentioned where a value stands.  The interpreter
  --   looks the name up in the environment chain, where a built-in operation
  --   is a binding of the root environment, and otherwise resolves it through
  --   the handler stack, allocating the closure that performs the effect when
  --   it is applied.  The machine asks the same lookup, so the value, the
  --   cell it lives in and the ambiguity report are the interpreter's.  The
  --   scope says which environment the lookup starts from: a name an
  --   enclosing handler binds is read from that handler's environment, and
  --   every other name from the root, where a built-in operation lives and a
  --   name no binding names reaches the handler stack.
  | PEOperationValue Span (Text, Text) Int OperationScope
  -- | @let pattern = bound in body@.  The bindings are cells of the current
  --   frame and are visible only in the body.  The last field records whether
  --   the body may hand on an unevaluated computation.
  | PELet PlanLetPattern PlanExpr PlanExpr Bool
  -- | An @under … handle@ expression.  The body, the clauses and the
  --   @then@ block are blocks of the unit with one shared capture vector.
  | PEHandle PlanHandler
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
  -- | A field read.  The operands are the field's index in the canonical
  --   sorted order of the receiver's record type and the field's mutability:
  --   reading a `var` field logs the `EvRead` the interpreter logs.
  | PEFieldGet Int Types.Mutability PlanExpr
  -- | A @match@: the subject, and the clauses in the order the checker saw
  --   them.  The subject is forced where the match stands, and a clause's
  --   bindings are cells of the frame, so the body reads them as locals.
  | PEMatch PlanExpr [PlanMatchClause]

data GlobalRef
  = LocalGlobal (Text, Text)
  | ImportedGlobal (Text, Text, Text)
  deriving (Eq, Show)

-- | A planned @module val@ initializer.  The expression becomes a zero-argument
--   block stored in @GLOB.initBlock@.
data PlanGlobal = PlanGlobal
  { pgModuleKey :: Text
  , pgBlockKey  :: (Text, Text)
  , pgGlobalKey :: (Text, Text)
  , pgGlobName  :: Text
  , pgExpr      :: PlanExpr
  }

-- | One clause of a @match@.  The written patterns of a clause are
--   alternatives of the same value and bind the same names, so they share the
--   clause's slots; a guard runs after a pattern accepted the subject.
data PlanMatchClause = PlanMatchClause
  { pmcAlternatives :: [PlanAlternative]
  , pmcGuard        :: Maybe PlanExpr
  , pmcBody         :: PlanBlock
  }

-- | One written pattern, with the kind and canonical text the @PAT@ entry
--   needs.  Both come from the checker's pattern, not from the plan, so the
--   table says what the source wrote.
data PlanAlternative = PlanAlternative
  { paPattern :: PlanPattern
  , paKind    :: PatternKind
  , paText    :: Text
  } deriving (Eq, Show)

-- | The pattern of a compiled @let@.  A pair is destructured by
--   @PAIRGET@: the subject is forced once and each component is bound as the
--   cell the pair holds, so a component stays as lazy as it was.  A record is
--   destructured by @FIELDGET@ the same way, one component per canonical field
--   index; a field may be bound directly or matched by a nested pattern.  A
--   name binds the cell of the right-hand side itself, without a fresh cell,
--   and keeps the mutability the pattern gives it.
data PlanLetPattern
  = PLPName Types.Mutability Text
  | PLPWild
  | PLPPair PlanLetPattern PlanLetPattern
  | PLPRecord [(Int, PlanLetPattern)]
  deriving (Eq, Show)

planLetNames :: PlanLetPattern -> [Text]
planLetNames = \case
  PLPName _ n -> [n]
  PLPWild -> []
  PLPPair l r -> planLetNames l <> planLetNames r
  PLPRecord fs -> concatMap (planLetNames . snd) fs

-- | The names a pattern binds with @var@.  A record pattern is the only place
--   a @let@ can introduce one; the body reads and assigns it like any other
--   mutable local.
planLetMut :: PlanLetPattern -> [Text]
planLetMut = \case
  PLPName m n -> [ n | m == Types.Var ]
  PLPWild -> []
  PLPPair l r -> planLetMut l <> planLetMut r
  PLPRecord fs -> concatMap (planLetMut . snd) fs

-- | What a compiled pattern tests.
--
--   A constructor carries its arity, because the interpreter's pattern only
--   accepts a case with the same number of fields.  A pair pattern is the
--   only tuple shape the language has.
data PlanPattern
  = PPWild
  | PPName Text Types.Mutability
  | PPConst GConst
  | PPCon Text Int [(Types.Mutability, PlanPattern)]
  | PPTuple PlanPattern PlanPattern
  | PPAs PlanPattern Text Types.Mutability
  -- | @[a b]@, @[a; rest]@ or @[a b; rest]@: the prefix patterns and the
  --   optional tail.  The interpreter compares the length and slices the
  --   remainder out of the subject's buffer; the machine does the same.
  | PPArray [PlanPattern] (Maybe PlanPattern)
  -- | A record pattern: field index in the canonical sorted order, field
  --   mutability and sub-pattern, plus the partial flag.
  | PPRecord [(Int, Types.Mutability, PlanPattern)] Bool
  deriving (Eq, Show)

-- | A lambda the generator turns into a block of its own.  'plCaps' lists the
--   cells the closure captures, in the order the creation site pushes them;
--   the lambda's frame holds its parameters first, then those captures.  A
--   handler body is the same shape with no parameters, and a handler clause
--   is the shape with the operation's parameters.
--
--   'plKey' is filled in after planning, when the unit numbers its lambdas.
data PlanLambda = PlanLambda
  { plKey  :: (Text, Text)
  , plArgs :: [Text]
  , plBody :: PlanBlock
  , plCaps :: [Text]
  }

-- | A planned handler.  The body block has no parameters, a clause block has
--   the operation's parameters and the @then@ block has one.  All three name
--   the same capture list, so the frame the machine builds at @HANDLE@ is
--   exactly the one every component expects.
data PlanHandler = PlanHandler
  { phEffect   :: Text
  , phBody     :: PlanLambda
  , phClauses  :: [PlanClause]
  , phThen     :: PlanLambda
  -- | Whether the whole handler is a delayed computation.  In a position the
  --   interpreter does not evaluate until the value is forced, the machine
  --   allocates a cell that installs the handler when something forces it, so
  --   a handler bound to an unforced @val@ performs nothing.
  , phDeferred :: Bool
  }

data PlanClause = PlanClause
  { pcOperation :: Text
  , pcArity     :: Word32
  -- | Whether the clause mentions @resume@.  Its block then takes the
  --   operation's continuation as one more parameter, after the arguments.
  , pcResume    :: Bool
  , pcBlock     :: PlanLambda
  }

data CallTarget
  = TLocal (Text, Text)          -- ^ module path and function name, this unit
  | TImported (Text, Text, Text) -- ^ target unit key, module key and exported name
  | TNative (Text, Text) NativeKind Word32
  -- | A polymorphic comparison specialized to @Int@: the native key is kept
  --   for partial and delayed applications, while a saturated eager call uses
  --   the fused opcode.
  | TIntCompare (Text, Text) Opcode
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
--   'anPure' is the set of this unit's functions the machine may run before
--   the interpreter would run them: no observable effect, and no cycle in the
--   call graph, because a recursive function may never produce a value.  It
--   decides whether a call in a delayed position may be performed at binding
--   time: that is unobservable only for such a callee, and a call to anything
--   else takes the delayed form instead.
data Ana = Ana
  { anOwnFuns  :: Map Text IR.FunctDecl
  , anOwnConsts :: Map Text IR.ConstDecl
  , anCompiledConsts :: Set (Text, Text)
  , anUnitFuns :: Map (Text, Text) IR.FunctDecl
  , anImports  :: Map Text M.Imported
  , anUnitOf   :: Map Text Text
  , anOwnKey   :: Text
  , anModKey   :: Text
  , anLocals   :: Set Text
  , anDeferred :: Set Text
    -- | The mutable bindings in scope.  A read of one is observable -- the
    --   interpreter counts it -- so it may not happen in a position the
    --   machine evaluates earlier than the interpreter would.  A capture is
    --   the binding's box, which follows an assignment, so a deferred block
    --   or a lambda reads the binding again when it runs, as the interpreter's
    --   thunk reads the environment.
  , anMut      :: Set Text
    -- | The mutable bindings whose current cell is pinned by a rebinding's
    --   right-hand side.  The block that side becomes reads a fork of the box,
    --   so the name still means the old cell; assigning it from inside would
    --   write the fork instead of the binding, and the analysis refuses that.
  , anFixed    :: Set Text
    -- | The hidden type parameters of the function or lambda being planned.
    --   They are locals like a value parameter, but a `with [T]` that names
    --   one passes its cell as the type argument instead of writing a
    --   canonical text.
  , anHidden   :: Set Text
  , anPure     :: Set (Text, Text)
    -- | Operations declared by the effects of this unit, by the name a use
    --   writes: the effect that provides it and its arity.  A name declared
    --   by more than one effect stays a list and is refused at a call.
  , anOps      :: Map Text [(Text, Int)]
    -- | The operations an enclosing handler body or clause binds, by the name
    --   a call writes.  The interpreter enters a fresh environment there and
    --   binds each clause's operation in it, so inside a body or a clause an
    --   operation shadows a function, an import or a native of the same name.
    --   The @then@ block runs in the handler's own environment and is not
    --   affected.
  , anShadow   :: Map Text (Text, Int)
    -- | The constructors of the enumerations this unit declares, by the name
    --   a case is written with.  A nullary constructor is a value and a case
    --   with fields is a function; both are planned into the one constructor
    --   instruction the machine has.
  , anCtors    :: Map Text IR.EnumDef
    -- | The module that declares each enumeration of this unit, which is
    --   what the canonical type text of an enum has to name.
  , anEnums    :: Map Text Text
    -- | The qualified spellings of this module, keyed by the spelling a use
    --   writes.  The checker and the interpreter resolve one to the local
    --   binding it copies; the generator has to do the same before it can
    --   plan the call.
  , anQualified :: Map Text M.QualifiedAlias
    -- | The name a unit publishes for a declaration, by target unit,
    --   declaring module key and declaration name.  A module may rename an
    --   export, and an import row names what the target publishes, so a
    --   cross-unit call has to translate the declaration it resolved into that
    --   name.
  , anPublished :: Map (Text, Text, Text) Text
    -- | The normalized module key of every source path, matching @ilyn@.
    --   The module key tells declarations of two modules in one merged unit
    --   apart.
  , anModuleKeys :: Map FilePath Text
  }

baseAna ::
     Set (Text, Text)
  -> Text
  -> Map Text Text
  -> Map (Text, Text) IR.FunctDecl
  -> Map Text [(Text, Int)]
  -> Map Text IR.EnumDef
  -> Map Text Text
  -> Map (Text, Text, Text) Text
  -> Map FilePath Text
  -> Set (Text, Text)
  -> Text
  -> M.Module IR.TopLevelStat
  -> Ana
baseAna pureFuns ownKey unitOf unitFuns unitOps ctors enumModules published
        moduleKeys compiledConsts modKey (M.Module header decls) = Ana
  { anOwnFuns = Map.fromList
      [ (IR.fName d, d) | IR.SFunctDef d <- decls ]
  , anOwnConsts = Map.fromList
      [ (IR.tcName c, c) | IR.SConstDef c <- decls ]
  , anCompiledConsts = compiledConsts
  , anUnitFuns = unitFuns
  , anImports = Map.fromList
      [ (n, i)
      | (n, i) <- M.tableEntries (M.mhResolved header)
      -- An operation of a native effect is imported with the effect
      -- namespace, and an alias of one is still the call a use writes.  A
      -- constant is a value import as well, and its read becomes LOADGLOBAL.
      , M.imKind i == M.KindFunct || M.imKind i == M.KindEffect
          || M.imKind i == M.KindVal
      ]
  , anUnitOf = unitOf
  , anOwnKey = ownKey
  , anModKey = modKey
  , anLocals = Set.empty
  , anDeferred = Set.empty
  , anMut = Set.empty
  , anFixed = Set.empty
  , anHidden = Set.empty
  , anPure = pureFuns
  , anOps = unitOps
  , anShadow = Map.empty
  , anCtors = ctors
  , anEnums = enumModules
  , anQualified = Map.fromList (M.qualifiedAliases header)
  , anPublished = published
  , anModuleKeys = moduleKeys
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
  -> Map Text [(Text, Int)]
     -- ^ Operations of the effects this unit declares.
  -> Map Text IR.EnumDef
     -- ^ The constructors this unit declares, by case name.
  -> Map Text Text
     -- ^ Each enumeration of this unit and the module that declares it.
  -> Map (Text, Text, Text) Text
     -- ^ The name a unit publishes for a declaration.
  -> Map FilePath Text
     -- ^ Normalized module keys by source path.
  -> Set (Text, Text)
     -- ^ The module constants of this unit that are compiled.
  -> Text
     -- ^ The module's path.
  -> M.Module IR.TopLevelStat
  -> IR.FunctDecl
  -> Either Text PlanFun
analyzeFun pureFuns ownKey unitOf unitFuns unitOps ctors enumModules published
           moduleKeys compiledConsts modKey m fd
  | not (all (supportedTyp . snd) (IR.fArgs fd)) = Left "a non-scalar parameter"
  | not (supportedTyp (snd (IR.fRet fd))) = Left "a non-scalar result"
  -- The hidden type parameters take the leading frame slots, and a value
  -- parameter may not reuse one of their names: a slot is addressed by name.
  | length (nub (IR.fHiddenTypes fd <> map fst (IR.fArgs fd)))
      /= length (IR.fHiddenTypes fd) + length (IR.fArgs fd) =
      Left "a parameter that shadows a type parameter"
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
    ana = (baseAna pureFuns ownKey unitOf unitFuns unitOps ctors
                   enumModules published moduleKeys compiledConsts modKey m)
      { anLocals = Set.fromList
          (IR.fHiddenTypes fd <> map fst (IR.fArgs fd))
      , anDeferred = Set.fromList (map fst (IR.fArgs fd))
      , anHidden = Set.fromList (IR.fHiddenTypes fd)
      }

analyzeGlobal ::
     Set (Text, Text)
  -> Text
  -> Map Text Text
  -> Map (Text, Text) IR.FunctDecl
  -> Map Text [(Text, Int)]
  -> Map Text IR.EnumDef
  -> Map Text Text
  -> Map (Text, Text, Text) Text
  -> Map FilePath Text
  -> Set (Text, Text)
  -> Text
  -> M.Module IR.TopLevelStat
  -> IR.ConstDecl
  -> Either Text PlanGlobal
analyzeGlobal pureFuns ownKey unitOf unitFuns unitOps ctors enumModules published
              moduleKeys compiledConsts modKey m@(M.Module header _) cd = do
  body <- analyzeExpr ana Forced (IR.tcExpr cd)
  pure PlanGlobal
    { pgModuleKey = modKey
    , pgBlockKey = (modKey, "$const:" <> IR.tcName cd)
    , pgGlobalKey = (modKey, IR.tcName cd)
    , pgGlobName = M.mhName header <> "::" <> IR.tcName cd
    , pgExpr = body
    }
  where
    ana = baseAna pureFuns ownKey unitOf unitFuns unitOps ctors
                  enumModules published moduleKeys compiledConsts modKey m

supportedTyp :: Types.Typ -> Bool
supportedTyp = \case
  Types.TInt -> True
  Types.TFloat -> True
  Types.TBoolean -> True
  Types.TString -> True
  Types.TNil -> True
  -- An opaque host value: a socket, a byte buffer, a process handle.  The
  -- machine never looks inside; it passes the value to the native that made it
  -- and back, exactly as the interpreter does.
  Types.TBytes -> True
  Types.TCScalar _ -> True
  Types.TFlat _ -> True
  Types.TNothing -> True
  -- A type variable is erased at run time: the machine is dynamically typed, so
  -- any value may stand behind it, and a native or a value call dispatches on
  -- the value it actually receives.
  Types.TVar _ -> True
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
  -- values of a literal and reads a field by its canonical index, so a field
  -- of a supported type is enough, and a @var@ one is the cell a read and a
  -- write share, which both engines address the same way.  An @imm@ field
  -- carries a snapshot, which is a later stage, so a record that has one
  -- stays with the interpreter.
  Types.TRecord props _ ->
    all (\(Types.TRecordProp mut _ t _ _) -> mut /= Types.Imm && supportedTyp t)
        props
  -- An enumeration is one address carrying its constructor and the cells of
  -- its fields; the machine builds and passes it without looking inside, so
  -- any enumeration a declaration mentions is supported.
  Types.TEnum _ _ -> True
  _ -> False

-- | The constructors of this unit that allocate a `var` field.  The
--   interpreter keeps the same set in its state; a snapshot cannot freeze a
--   thunk whose expression applies one, because the constructor is a native
--   whose code freezing cannot rewrite, so 'bindImm' builds the value first
--   and copies that instead.
immVarCtors :: Ana -> Set Text
immVarCtors ana = Set.fromList
  [ Types.enumCaseName c
  | def <- Map.elems (anCtors ana)
  , c <- Types.enumCases def
  , any (\(m, _, _) -> m == Types.Var) (Types.enumCaseFields c)
  ]

-- | Does the right-hand side mention a constructor with a `var` field?  The
--   interpreter asks exactly this of the expression's free names, so the
--   compiled snapshot takes the eager shape on the same programs.
immEager :: Ana -> IR.TypedExpr -> Bool
immEager ana e =
  not (Set.null (Set.intersection (immVarCtors ana) (freeVars e)))

analyzeBlock :: Ana -> Forcedness -> IR.Block -> Either Text PlanBlock
analyzeBlock ana0 ctx (stats, final) = go ana0 stats []
  where
    -- The final expression sees every binding of the block, so the walk has
    -- to carry the environment it accumulated through the statements.
    go ana [] acc = PlanBlock (reverse acc) <$> analyzeExpr ana ctx final
    go ana (st : rest) acc = case st of
      IR.Bind _ Types.Var n e -> do
        -- A mutable binding.  Its right-hand side is a thunk over the
        -- environment *before* the binding -- the interpreter's `var` is not
        -- recursive -- so it is planned with the outer environment and the
        -- name is added afterwards.  The machine creates the binding's cell
        -- with `FRESHVAR`, which logs the `EvCreate` the interpreter logs, and
        -- the right-hand side is a delayed block so that it runs on the first
        -- force, exactly as the interpreter's thunk does.  An eager plan would
        -- perform a read of another mutable binding at binding time, and the
        -- interpreter would perform it only when the cell is forced, so a
        -- binding nobody forces would report an extra read.
        plan <- analyzeDeferredExpr ana e
        let inner = ana { anLocals = Set.insert n ana.anLocals
                        , anMut = Set.insert n ana.anMut
                        -- The binding's cell always holds a thunk, and every
                        -- assignment puts another one there, so a read of it is
                        -- a deferred computation like any other.
                        , anDeferred = Set.insert n ana.anDeferred }
        go inner rest (PlanVarBind n plan : acc)
      IR.Bind _ Types.Imm n e -> do
        -- The interpreter copies the values the right-hand side closes over:
        -- 'bindImm' snapshots the free cells of its thunk, unless the
        -- right-hand side applies a constructor with a `var` field, whose
        -- native code freezing cannot rewrite, in which case it builds the
        -- value first and copies that.  The machine does the same with one
        -- @FREEZE@: the lazy form freezes the captured cells and defers a
        -- block of the right-hand side; the eager form evaluates the value
        -- where the binding stands and copies it.  An @imm@ is not recursive,
        -- so the name is not in scope in the right-hand side.
        plan <- if immEager ana e
          then ImmEager <$> analyzeExpr ana Forced e
          else do
            body <- analyzeBlock ana Forced ([], e)
            let free = freePlanBlock body
                caps = Set.toList (Set.intersection free (anLocals ana))
            pure (ImmLazy PlanLambda
              { plKey = (anModKey ana, "")
              , plArgs = []
              , plBody = body
              , plCaps = caps
              })
        -- The snapshot holds a value: a lazy one is a delayed computation, so
        -- a strict position may not force it, exactly as a deferred `val`.
        let deferred = case plan of
              ImmLazy _ -> True
              ImmEager rhs -> mayDefer ana rhs
        go ana { anLocals = Set.insert n ana.anLocals
               , anDeferred = if deferred
                   then Set.insert n ana.anDeferred
                   else ana.anDeferred
               , anMut = Set.delete n ana.anMut
               , anFixed = Set.delete n ana.anFixed }
           rest (PlanImmBind (IR.tStatSpan st) n plan : acc)
      -- The remaining binding is a `val`: the interpreter gives it a thunk of
      -- its own, and the compiled binding puts a `FRESH` cell in front of the
      -- right-hand side's cell to match.
      IR.Bind isRec Types.Val n e -> do
            -- A binding's right-hand side is a thunk in the interpreter.  It
            -- stays 'Delayed' in a forced or delayed block: creating the cell
            -- has no effect, and the call inside it is not performed until
            -- somebody forces the cell.  In a strict block the whole block is
            -- already being evaluated early, so the right-hand side must be
            -- free of anything observable.
            --
            -- The eager plan runs the right-hand side where the binding
            -- stands.  When that would force a cell the interpreter leaves
            -- alone until the binding is used -- a parameter or another
            -- deferred call read in a strict position -- the right-hand side
            -- becomes a block of its own and the binding a delayed call of
            -- it, so the machine builds the same thunk and runs it on the
            -- first force.
            --
            -- A @val rec@ whose right-hand side names itself is the recursive
            -- form.  The flag and the free occurrence select it together: an
            -- ordinary `val x = + x 1` with an outer `x` reads the outer
            -- binding, while `val rec x = ...` without a self-mention is an
            -- ordinary `val`.  A recursive lambda captures the cell the
            -- binding will occupy, so the machine creates that cell itself
            -- and must not put a fresh one in front, while the interpreter's
            -- thunk cell is exactly what the closure captures.
            let selfRec = isRec && Set.member n (freeVars e)
                inner = if selfRec
                  then ana { anLocals = Set.insert n ana.anLocals
                           , anMut = Set.delete n ana.anMut
                           , anFixed = Set.delete n ana.anFixed }
                  else ana
            plan0 <- case analyzeExpr inner (rhsCtx ctx) e of
              Right p -> pure p
              Left _ -> analyzeDeferredExpr inner e
            -- A lambda that closes over a mutable binding is a thunk in the
            -- interpreter: `val f = {...}` binds a thunk whose expression is
            -- the lambda, and a snapshot taken before `f` is forced freezes
            -- that thunk's environment without counting the mutable capture.
            -- Building the closure eagerly would make the snapshot copy a
            -- closure instead and count the capture as an `EvSnapRead`, so
            -- the right-hand side stays deferred until the first force.
            plan <- case plan0 of
              PELambda lam
                | any (`Set.member` anMut inner) lam.plCaps ->
                    analyzeDeferredExpr inner e
              _ -> pure plan0
            (stat, env, used) <- case plan of
              PELambda lam
                | selfRec
                , Just idx <- elemIndex n (plCaps lam) ->
                    pure (PlanLetBind n (PESelfLambda lam idx), inner,
                          PESelfLambda lam idx)
              _ | selfRec -> do
                    -- A non-function right-hand side that names itself is a
                    -- thunk in the interpreter, and its own cell is what it
                    -- reads.  The block runs on the first force, so its body
                    -- is planned in a forced position, as a function body is;
                    -- the self name is one of its captures.
                    body <- analyzeBlock inner Forced ([], e)
                    let caps = Set.toList
                          (Set.intersection (freePlanBlock body)
                             (anLocals inner))
                        lam = PlanLambda
                          { plKey = (anModKey ana, "")
                          , plArgs = []
                          , plBody = body
                          , plCaps = caps
                          }
                        idx = maybe 0 id (elemIndex n caps)
                    let self = PESelfCell (IR.teSpan e) lam idx
                    pure (PlanLetBind n self, inner, self)
                | otherwise -> pure (PlanBind n plan, ana, plan)
            -- A binding that keeps a deferred computation alive is remembered
            -- so that a later use can refuse to force it early.  Shadowing
            -- only adds to the set: a name that was deferred before stays
            -- refused even if it is bound again to a plain value.
            let locals = Set.insert n env.anLocals
                deferred
                  | mayDefer env used = Set.insert n env.anDeferred
                  | otherwise = env.anDeferred
            go env { anLocals = locals, anDeferred = deferred
                   -- A `val` shadows a mutable binding of the same spelling,
                   -- so the name is no longer a mutable one inside the block,
                   -- and no longer a pinned one either.
                   , anMut = Set.delete n env.anMut
                   , anFixed = Set.delete n env.anFixed }
               rest (stat : acc)
      IR.Expr e -> do
        -- A statement is forced when its block runs.  In a delayed block the
        -- compiled code runs it at binding time, so it must be pure.
        plan <- analyzeExpr ana (stmtCtx ctx) e
        go ana rest (PlanExprStat plan : acc)
      IR.Rebind n path e
        | Set.member n (anFixed ana) ->
            Left "an assignment to a binding inside its own right-hand side"
        | Set.member n (anLocals ana) -> do
            -- The write is a statement either way.  A plain name redirects the
            -- binding's box; a path reaches a record and replaces the field's
            -- cell in it.  The right-hand side is delayed in both cases.
            case path of
              [] | Set.member n (anMut ana) -> do
                rhs <- analyzeRebindRhs
                         ana { anFixed = Set.insert n ana.anFixed } n e
                go ana rest (PlanRebind n rhs : acc)
              [] -> Left "an assignment to a binding that is not `var`"
              _ -> do
                let baseVar = Set.member n (anMut ana)
                rhs <- analyzePathRebindRhs baseVar ana n e
                -- The receiver is the binding's cell, not the value it holds:
                -- a mutable binding's slot holds its box, and the machine
                -- decides at run time whether naming the record counts a read
                -- and whether the right-hand side gets a copy of the box.
                go ana rest (PlanPathRebind (IR.tStatSpan st) n baseVar
                              (PELocal n) path rhs : acc)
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

-- | The canonical text of one type argument of a @with@.
--
--   Every enumeration the type reaches has to be declared in this unit: the
--   archive describes an enum by the fields of its declaration, and a
--   declaration whose own fields name an enum of another unit is not written
--   (the canonical text needs the other module).  A missing declaration would
--   make the machine build a different value than the interpreter, so the
--   declaration that needs it stays interpreted.
typeArgText :: Ana -> IR.TypeRep -> Either Text Text
typeArgText ana rep = do
  forM_ (Map.elems (IR.trEnums rep)) $ \def -> do
    unless (Map.member (Types.enumName def) (anEnums ana)) $
      Left ("a type argument reaches the enumeration `"
              <> Types.enumName def <> "`, which this unit does not declare")
    -- The declaration's own fields have to be writable too: an enum whose
    -- field names an enum of another unit has no @ENUM@ entry, so the
    -- machine could not build any of its cases.
    case enumFieldTexts (anEnums ana) def of
      Left _ -> Left ("a type argument reaches the enumeration `"
                        <> Types.enumName def
                        <> "`, whose fields this unit cannot describe")
      Right _ -> pure ()
  encodeTypeRepText (anModKey ana) (anEnums ana) rep

-- | The value a `with` applies its type arguments to, planned as a value
--   rather than a call.  A native, an imported declaration, or a function of
--   this unit is pushed as a partial with no arguments; a local cell is read as
--   it is.  A type-directed function is curried like any other, so a partial
--   with no value arguments still consumes its hidden type parameters one at a
--   time.
analyzeTypeValue ::
     Ana -> Span -> Forcedness -> Text -> Types.Typ -> Either Text PlanExpr
analyzeTypeValue ana sp ctx n typ
  | Set.member n (anLocals ana) =
      if Set.member n (anDeferred ana) && ctx == Strict
        then Left "a deferred call used before its time"
        else localPlan ana ctx n
  | Map.member n (anCtors ana) = Left "a constructor used as a value"
  | otherwise = do
      (target, _) <- resolveCall ana n typ
      case target of
        TNative {} -> pure (PECall sp target [] Forced Now)
        TIntCompare {} -> pure (PECall sp target [] Forced Now)
        TImported {} -> pure (PECall sp target [] Forced Now)
        TLocal {} -> pure (PECall sp target [] Forced Now)

-- | The plan of a name bound in this frame.  A mutable binding is a cell the
--   program can read, and the interpreter counts each read, so it takes its own
--   plan form and opcode.  The read may only stand where the interpreter reads:
--   a forced position evaluates it where it is written, a strict one would run
--   it earlier, and a delayed one is a thunk in the interpreter that re-reads
--   the binding when it is forced -- a capture cannot reproduce that, so the
--   caller falls back to the interpreter.
localPlan :: Ana -> Forcedness -> Text -> Either Text PlanExpr
localPlan ana ctx n
  | Set.member n (anMut ana) = case ctx of
      -- A mutable binding's cell holds a thunk, and every assignment puts
      -- another one there.  A strict position would force it at a point the
      -- interpreter has not asked for it yet, which is the same rule that
      -- keeps a deferred call out of a strict position.
      Strict -> Left "a deferred call used before its time"
      -- A forced position reads the binding where the interpreter reads it,
      -- and a delayed one captures the binding's box: the box follows an
      -- assignment, so the block reads the binding again when it is forced,
      -- exactly as the interpreter's thunk reads the environment.  The delayed
      -- case reaches this function only inside the block
      -- 'analyzeDeferredExpr' builds, where the read is forced.
      _ -> pure (PELocalVar n)
  | otherwise = pure (PELocal n)

-- | Is this a bare read of a mutable binding?  The interpreter evaluates an
--   atomic argument where the call stands even in a delayed position
--   ('delayArg'), so such an argument keeps a forced position here too.
bareMutLocal :: Ana -> IR.TypedExpr -> Bool
bareMutLocal ana = \case
  IR.TEXVar n _ -> Set.member n (anMut ana)
  _ -> False

-- | The position of an argument of an application whose closure is built where
--   the plan stands.  A bare mutable local is an atom the interpreter
--   evaluates there ('delayArg'), so its read happens there too; every other
--   argument stays a cell.  A strict position keeps the delayed form, because
--   the read itself is an effect the strict position may not perform early.
argumentPlan :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
argumentPlan ana ctx e = analyzeExpr ana
  (if ctx /= Strict && bareMutLocal ana e then Forced else Delayed) e

-- | Plan an expression the interpreter leaves in a cell until something
--   forces it.  Compiled code evaluates such an expression where it stands
--   only when that is safe; when the eager plan would force a cell the
--   interpreter has not asked for yet, the expression becomes a block of its
--   own and the cell a delayed call of that block, so the evaluation happens
--   on the first force, exactly where the interpreter runs it.
analyzeExpr :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
analyzeExpr ana Delayed e =
  case analyzeExprNow ana Delayed e of
    Right plan
      -- An eager plan that reads a mutable binding performs the read now; the
      -- interpreter reads the binding when the cell is forced.  The deferred
      -- block performs the read on the first force instead, and it may only do
      -- so when it does not freeze the binding, which `analyzeDeferredExpr`
      -- checks.
      | mentionsMut ana plan -> analyzeDeferredExpr ana e
      | otherwise -> Right plan
    Left _ -> analyzeDeferredExpr ana e
analyzeExpr ana ctx e = analyzeExprNow ana ctx e

-- | Does planning this expression in place read a mutable binding?  The names
--   of the enclosing block are the mutable candidates, and an expression that
--   mentions one may or may not read it now.
--
--   A lambda does not: it captures the binding's box, and the box follows an
--   assignment, so the read happens when the block runs.  A handler in a
--   delayed position is installed by its own opcode, which allocates the cell
--   and runs the body on the first force, so its blocks are not read now
--   either.  Everything else that mentions a candidate reads it as the
--   expression is evaluated, which is earlier than the interpreter would in a
--   delayed position.
mentionsMut :: Ana -> PlanExpr -> Bool
mentionsMut ana plan =
  not (Set.null (Set.intersection (readsNow plan) (anMut ana)))

-- | The mutable names an expression reads where it stands.  A lambda is
--   opaque: its body runs when the block is called, not when the closure is
--   made.  The other traversals keep to the shape of 'freePlanExpr', because
--   the two questions differ only at the closures.
readsNow :: PlanExpr -> Set Text
readsNow = \case
  PEConst _ -> Set.empty
  PELoadGlobal _ _ -> Set.empty
  PELocal _ -> Set.empty
  PELocalVar n -> Set.singleton n
  PEForkVar _ -> Set.empty
  PEValue _ -> Set.empty
  PECall _ _ args _ _ -> Set.unions (map readsNow args)
  PEApply _ headExpr args _ _ ->
    Set.unions (map readsNow (headExpr : args))
  PETypeApp _ e _ -> readsNow e
  PELambda _ -> Set.empty
  PESelfLambda _ _ -> Set.empty
  PESelfCell _ _ _ -> Set.empty
  PEOperationValue _ _ _ _ -> Set.empty
  PELet _ bound body _ -> Set.union (readsNow bound) (readsNow body)
  PEHandle _ -> Set.empty
  PEIf c t f -> Set.unions (map readsNow [c, t, f])
  PEBlock block -> readsNowBlock block
  PEArray es -> Set.unions (map readsNow es)
  PEPair l r -> Set.union (readsNow l) (readsNow r)
  PEConstruct _ es -> Set.unions (map readsNow es)
  PEFieldGet _ _ e -> readsNow e
  PEMatch subject clauses -> Set.unions
    ( readsNow subject :
      [ maybe Set.empty readsNow c.pmcGuard `Set.union` readsNowBlock c.pmcBody
      | c <- clauses
      ])

readsNowBlock :: PlanBlock -> Set Text
readsNowBlock (PlanBlock stats final) = Set.unions
  ( map readsNowStat stats <> [readsNow final] )

readsNowStat :: PlanStat -> Set Text
readsNowStat = \case
  PlanBind _ e -> readsNow e
  PlanVarBind _ e -> readsNow e
  PlanLetBind _ e -> readsNow e
  PlanRebind _ e -> readsNow e
  PlanPathRebind _ _ _ recv _ _ -> readsNow recv
  PlanImmBind _ _ plan -> readsNow (immExpr plan)
  PlanExprStat e -> readsNow e

-- | The compiled value of a native constant, if the generator knows it.
nativeConstantPlan :: Text -> Text -> Maybe GConst
nativeConstantPlan "Bytes" "empty" = Just (GBytes BS.empty)
nativeConstantPlan _ _ = Nothing

-- | The normalized module key of a source path.  The map comes from the
--   builder and matches @ilyn@; a path outside it keeps its spelling so a
--   diagnostic still names something useful.
moduleKeyOfPath :: Ana -> FilePath -> Text
moduleKeyOfPath ana path =
  Map.findWithDefault (T.pack path) path (anModuleKeys ana)

-- | A constant named by an unqualified or qualified spelling.  Returns
--   'Nothing' when the name is not a constant; a constant that cannot be
--   read (an uncompiled local constant, or a native outside the subset) is
--   'Left' so the enclosing declaration stays interpreted.
constantPlan :: Ana -> Span -> Text -> Maybe (Either Text PlanExpr)
constantPlan ana sp name =
  case Map.lookup name (anOwnConsts ana) of
    Just _ -> Just (localConst (anModKey ana) name)
    Nothing -> case Map.lookup name (anImports ana) of
      Just imp | M.imKind imp == M.KindVal -> Just (importConst imp)
      _ -> Nothing
  where
    localConst path n
      | Set.member (path, n) (anCompiledConsts ana) =
          Right (PELoadGlobal sp (LocalGlobal (path, n)))
      | otherwise = Left ("a constant that is not compiled: " <> n)
    importConst imp = case M.imOrigin imp of
      M.FromNative moduleName ->
        maybe (Left "a native constant outside the compiled subset")
              (Right . PEConst) (nativeConstantPlan moduleName (M.imName imp))
      M.FromModule path -> fromPath (moduleKeyOfPath ana path) (M.imName imp)

    fromPath modKey n =
      case Map.lookup modKey (anUnitOf ana) of
        Just targetKey
          | targetKey == anOwnKey ana -> localConst modKey n
          | otherwise -> Right (PELoadGlobal sp (ImportedGlobal
              (targetKey, modKey,
               publishedName (anPublished ana) targetKey modKey n)))
        Nothing -> Left ("an import from a module that is not built: " <> modKey)

aliasConstantPlan :: Ana -> Span -> M.QualifiedAlias -> Maybe (Either Text PlanExpr)
aliasConstantPlan ana sp alias
  | M.qaKind alias /= M.KindVal = Nothing
  | otherwise = Just $ case M.qaOrigin alias of
      M.FromNative moduleName ->
        maybe (Left "a native constant outside the compiled subset")
              (Right . PEConst) (nativeConstantPlan moduleName (M.qaName alias))
      M.FromModule path ->
        let p = moduleKeyOfPath ana path
            n = M.qaName alias
        in case Map.lookup p (anUnitOf ana) of
            Just targetKey
              | targetKey == anOwnKey ana ->
                  if Set.member (p, n) (anCompiledConsts ana)
                    then Right (PELoadGlobal sp (LocalGlobal (p, n)))
                    else Left ("a constant that is not compiled: " <> n)
              | otherwise -> Right (PELoadGlobal sp (ImportedGlobal
                  (targetKey, p,
                   publishedName (anPublished ana) targetKey p n)))
            Nothing -> Left ("an import from a module that is not built: " <> p)

analyzeExprNow :: Ana -> Forcedness -> IR.TypedExpr -> Either Text PlanExpr
analyzeExprNow ana ctx = \case
  IR.TEInt i -> pure (PEConst (GInt i))
  IR.TEFloat f -> pure (PEConst (GFloat (floatConst f)))
  IR.TEBoolean b -> pure (PEConst (GBoolean b))
  IR.TEString s -> pure (PEConst (GString s))
  IR.TENil -> pure (PEConst GNil)
  IR.TEAnnot e _ -> analyzeExpr ana ctx e
  -- An opaque boundary seals or strips a run-time tag; the machine carries no
  -- such tag, so a function that needs it stays interpreted.
  IR.TECoerce {} -> Left "an opaque type boundary"
  e@(IR.TEWith (IR.TEXVar n typ) reps True)
    -- A type argument that is one of the callee's hidden parameters is already
    -- a cell holding the representation: the caller passes that cell as the
    -- leading argument instead of writing a canonical text, which a variable
    -- has none.
    | [IR.TypeRep (IR.ShapeVar v) _] <- reps, Set.member v (anHidden ana) -> do
        body <- analyzeTypeValue ana (IR.teSpan e) ctx n typ
        pure (PEApply (IR.teSpan e) body [PELocal v] ctx
          (case ctx of Forced -> Now; _ -> Later))
    | otherwise -> do
        body <- analyzeTypeValue ana (IR.teSpan e) ctx n typ
        texts <- mapM (typeArgText ana) reps
        pure (PETypeApp (IR.teSpan e) body texts)
  -- `with` on a value that is not a name: an ordinary polymorphic expression
  -- erases its arguments, and the only passing values are natives, imports
  -- and local cells, which are names.  The checker never wraps a lambda here:
  -- a type-directed lambda's type does not quantify its parameters, so only a
  -- name can carry the `with`.
  IR.TEWith _ _ True -> Left "a type-directed call through a value"
  IR.TEWith e _ False -> analyzeExpr ana ctx e
  e@(IR.TEXVar n typ) -> case () of
    _
      | Set.member n (anLocals ana) ->
          if Set.member n (anDeferred ana) && ctx == Strict
            then Left "a deferred call used before its time"
            else localPlan ana ctx n
      -- A clause body runs with its own operations bound around the enclosing
      -- environment, so an operation named as a value is that binding, the way
      -- `resolveCall` already prefers it for a call.
      | Just (eff, arity) <- Map.lookup n (anShadow ana) ->
          pure (PEOperationValue (IR.teSpan e) (eff, n) arity OpLexical)
      | Just constant <- constantPlan ana (IR.teSpan e) n -> constant
      -- A declaration named as a value is the binding the interpreter made
      -- for it, so every mention is that one address and `===` agrees with an
      -- interpreted run.  A constructor of a case with fields is the partial
      -- the interpreter built, a nullary one the value it bound; a function
      -- of this unit or of another module of it is the same.
      | Just def <- Map.lookup n (anCtors ana) ->
          let ctorMod = Map.findWithDefault (anModKey ana)
                          (Types.enumName def) (anEnums ana)
          in pure (PEValue (ValueImport (anOwnKey ana, ctorMod, n)))
      | Map.member n (anOwnFuns ana) ->
          pure (PEValue (ValueImport (anOwnKey ana, anModKey ana, n)))
      -- A qualified spelling is a binding of its own, made from the module's
      -- import or declaration of that local name.  A body-local `let` of the
      -- same spelling does not take it away, so the plan resolves the alias
      -- itself rather than re-entering the lexical scope.
      | Just alias <- Map.lookup n (anQualified ana) ->
          case aliasConstantPlan ana (IR.teSpan e) alias of
            Just constant -> constant
            Nothing -> do
              (target, _) <- resolveAlias ana alias typ
              case target of
                TImported key -> pure (PEValue (ValueImport key))
                TLocal key -> pure (PEValue (ValueImport
                  (anOwnKey ana, fst key, snd key)))
                TNative key NValue arity -> pure (PEValue (ValueNative key arity))
                TIntCompare key _ -> pure (PEValue (ValueNative key 2))
                TNative key (NOperation _) arity ->
                  pure (PEOperationValue (IR.teSpan e) key (fromIntegral arity)
                    OpDynamic)
      | Just _ <- Map.lookup n (anImports ana) -> do
          -- An imported declaration or a native used as a value.  Both live in
          -- the interpreter's environment, so the machine can name the binding
          -- itself instead of allocating a second function object here.
          (target, _) <- resolveCall ana n typ
          case target of
            TImported key -> pure (PEValue (ValueImport key))
            TNative (m, native) NValue arity ->
              pure (PEValue (ValueNative (m, native) arity))
            TIntCompare key _ -> pure (PEValue (ValueNative key 2))
            TLocal key -> pure (PEValue (ValueImport
              (anOwnKey ana, fst key, snd key)))
            -- A native operation is a binding of the interpreter's root
            -- environment, and the machine can name the same one.
            TNative key (NOperation _) arity ->
              pure (PEOperationValue (IR.teSpan e) key (fromIntegral arity)
                OpDynamic)
      -- An operation of an effect this unit declares is not a binding the
      -- interpreter made; naming it resolves on the handler stack when the
      -- name is evaluated.  An operation two effects provide is the
      -- ambiguity that lookup reports, so any one of them may name it here:
      -- the machine reads only the name.
      | Just entries <- Map.lookup n (anOps ana) ->
          let (eff, arity) = operationKeyArity entries
          in pure (PEOperationValue (IR.teSpan e) (eff, n) arity OpDynamic)
      | otherwise -> Left ("an unknown value " <> n)
  IR.TEXLambda lam -> analyzeLambda ana lam
  -- `resume` is the clause's hidden last parameter, so applying it is an
  -- ordinary application of a local value.  The interpreter evaluates the
  -- argument before it calls the continuation, and the continuation may hand
  -- the argument on without forcing it, so the argument has to be free of
  -- effects but need not be a value: it is analysed in a strict position.
  e@(IR.TEResume arg _) -> do
    argPlan <- analyzeExpr ana Strict arg
    pure (PEApply (IR.teSpan e) (PELocal "resume") [argPlan] ctx
      (case ctx of Forced -> Now; _ -> Later))
  IR.TEHandle handler _ -> analyzeHandler ana ctx handler
  e@IR.TEApply {} -> analyzeCall ana ctx e
  IR.TELet _ _ _ | ctx == Delayed ->
    -- The interpreter makes a thunk of a delayed position and evaluates the
    -- `let` only when that thunk is forced.  Compiled code would evaluate the
    -- right-hand side here, so the whole form becomes a block of its own.
    Left "a let binding in a delayed position"
  IR.TELet pat bound body -> analyzeLet ana ctx pat bound body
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
  e@(IR.TERange elemT start step bound) -> do
    let name = case elemT of
          Types.TFloat -> "range."
          _ -> "range"
        target = TNative ("Arrays", name) NValue 3
    analyzeSaturated ana (IR.teSpan e) (IR.teSpan e) ctx target 3 [start, step, bound]
  e@(IR.TEArraySpread _ _ entries) -> do
    plans <- mapM (\case
      IR.TAEElem x -> PEArray <$> ((:[]) <$> analyzeExpr ana Delayed x)
      IR.TAESpread x -> analyzeExpr ana Delayed x) entries
    let outer = PEArray plans
        target = TNative ("Arrays", "concat") NValue 1
    planNative (IR.teSpan e) ctx target [outer]
  e@(IR.TEComprehension gens element _) ->
    planComprehension ana ctx e gens element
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
  IR.TEPropAccess recv field _ -> do
    typ <- IR.typeOfTypedExpr recv
    case typ of
      Types.TRecord props _ ->
        case [ (i, p)
             | (i, p) <- zip [0 ..] (sortOn Types.tName props)
             , Types.tName p == field
             ] of
          (i, p) : _ ->
            PEFieldGet i (Types.tMut p)
              <$> analyzeExpr ana (strictCtx ctx) recv
          [] -> Left ("a field the record type does not have: " <> field)
      _ -> Left "a field read of a value that is not a record"
  -- A `match` forces the subject where it stands, so the subject is planned
  -- strictly: in a delayed position compiled code would otherwise run an
  -- effect the interpreter has not asked for yet.  A clause's bindings are
  -- cells of the frame, and a guard runs only after a pattern accepted the
  -- subject, so both see the clause's names as locals.
  IR.TEMatch subject _ clauses -> do
    subjectPlan <- analyzeExpr ana (strictCtx ctx) subject
    PEMatch subjectPlan <$> mapM (analyzeMatchClause ana ctx) clauses
  _ -> Left "an expression the compiled subset does not compile"

-- | Plan a native call whose arguments are already planned.  Spread builds
--   one outer array of parts before calling @Arrays::concat@; the position
--   rules are the ones 'analyzeSaturated' applies to an ordinary native call.
planNative :: Span -> Forcedness -> CallTarget -> [PlanExpr] -> Either Text PlanExpr
planNative sp ctx target plans = case (target, ctx) of
  (TNative _ (NOperation _) _, Strict) -> Left "an effect in a strict position"
  (TNative (_, n) NValue _, Strict)
    | Set.member n impureNatives -> Left "an observable native in a strict position"
  (TNative _ (NOperation _) _, Delayed) -> pure (PECall sp target plans Delayed Later)
  (TNative (_, n) NValue _, Delayed)
    | Set.member n impureNatives -> pure (PECall sp target plans Delayed Later)
  (_, Strict) -> pure (PECall sp target plans Strict Now)
  (_, Delayed) -> pure (PECall sp target plans Delayed Now)
  (_, Forced) -> pure (PECall sp target plans Forced Now)

-- | Plan an eager array comprehension as nested native @Arrays::foldl@
--   calls.  Each generator binds its pattern, checks its guard and then runs
--   the remaining generators; the innermost generator forces the element to
--   WHNF and appends it to the accumulator.  The order is the interpreter's
--   left-to-right nested order.
planComprehension ::
     Ana -> Forcedness -> IR.TypedExpr -> [IR.TComprehensionGenerator]
  -> IR.TypedExpr -> Either Text PlanExpr
planComprehension ana ctx whole gens element
  | ctx == Strict = Left "an observable native in a strict position"
  | otherwise = planGens ana ctx (PEArray []) gens
  where
    sp = IR.teSpan whole
    planGens _ _ _ [] = Left "a comprehension without generators"
    planGens anaCur ctxCur accExpr (IR.TComprehensionGenerator pat source guard : rest) = do
      elemT <- case IR.typeOfTypedExpr source of
        Right (Types.TArray t _) -> pure t
        _ -> Left "a comprehension source that is not an array"
      patPlan <- planComprehensionPattern elemT pat
      let patNames = Set.fromList (planLetNames patPlan)
          patMut = Set.fromList (planLetMut patPlan)
          inner = anaCur
            { anLocals = Set.union patNames (anLocals anaCur)
            , anMut = Set.union patMut (anMut anaCur `Set.difference` patNames)
            , anFixed = anFixed anaCur `Set.difference` patNames
            , anDeferred = anDeferred anaCur `Set.difference` patNames
            }
          accName = "$comp_acc"
          xName = "$comp_x"
          foldlTarget = TNative ("Arrays", "foldl") NValue 3
          sourcePlanCtx = case ctxCur of
            Forced -> Forced
            _ -> Delayed
      sourcePlan <- analyzeExpr anaCur sourcePlanCtx source
      truePlan <- if null rest
        then do
          elementPlan <- analyzeExpr inner Forced element
          let forcedElement = PECall sp
                (TNative ("Memory", "whnf") NValue 1)
                [elementPlan] Forced Now
              appendPlan = PECall sp
                (TNative ("Arrays", "append") NValue 2)
                [forcedElement, PELocal accName] Forced Now
          pure appendPlan
        else planGens inner Forced (PELocal accName) rest
      bodyExpr <- case guard of
        Nothing -> pure truePlan
        Just g -> do
          guardPlan <- analyzeExpr inner Forced g
          pure (PEIf guardPlan truePlan (PELocal accName))
      let bodyPlan = PELet patPlan (PELocal xName) bodyExpr (mayDefer inner bodyExpr)
          free = Set.difference (freePlanExpr bodyPlan)
            (Set.union patNames (Set.fromList [accName, xName]))
          caps = Set.toList (Set.intersection free (anLocals anaCur))
          callback = PELambda (PlanLambda
            { plKey = (anModKey anaCur, "")
            , plArgs = [accName, xName]
            , plBody = PlanBlock [] bodyPlan
            , plCaps = caps
            })
          form = case ctxCur of
            Forced -> Now
            _ -> Later
      pure (PECall sp foldlTarget [callback, accExpr, sourcePlan] ctxCur form)

planComprehensionPattern :: Types.Typ -> Types.LetPattern -> Either Text PlanLetPattern
planComprehensionPattern typ = \case
  Types.LPParam (Types.LambdaParam n _) -> pure (PLPName Types.Val n)
  Types.LPRec (Types.LambdaParam n _) -> pure (PLPName Types.Val n)
  Types.LPATom atom -> planLetPattern typ atom

-- | Plan a @let@.  The interpreter evaluates the right-hand side where the
--   @let@ stands, so it is planned in a forced position: a call there is
--   performed now and its cell may still be read without forcing.  The body
--   keeps the surrounding position.  A delayed position never reaches here:
--   'analyzeExprNow' refuses it, so 'analyzeExpr' wraps the whole form in a
--   block that runs on the first force.
--
--   A `let rec` whose name occurs free in the right-hand side is recursive.
--   A lambda becomes a self closure that captures the cell the machine creates
--   for it; any other right-hand side becomes a deferred self cell.  A `let
--   rec` without that occurrence is an ordinary alias, exactly like a plain
--   `let`.
analyzeLet ::
     Ana -> Forcedness -> Types.LetPattern -> IR.TypedExpr -> IR.TypedExpr
  -> Either Text PlanExpr
analyzeLet ana ctx pat bound body = case pat of
  -- A recursive `let` whose name occurs free in the right-hand side ties a
  -- knot: a lambda becomes a self closure, and any other right-hand side a
  -- deferred self cell.  The interpreter makes this form a thunk over a
  -- scope that already contains the name.
  Types.LPRec (Types.LambdaParam n _)
    | Set.member n (freeVars bound) -> do
        let inner = ana { anLocals = Set.insert n ana.anLocals
                        , anMut = Set.delete n (anMut ana)
                        , anFixed = Set.delete n (anFixed ana) }
        boundPlan <- analyzeExpr inner Forced bound
        case boundPlan of
          PELambda lam
            | Just idx <- elemIndex n (plCaps lam) -> do
                bodyPlan <- analyzeExpr inner ctx body
                pure (PELet (PLPName Types.Val n) (PESelfLambda lam idx) bodyPlan
                        (mayDefer inner bodyPlan))
          _ -> do
            bodyBlock <- analyzeBlock inner Forced ([], bound)
            let caps = Set.toList
                  (Set.intersection (freePlanBlock bodyBlock)
                     (anLocals inner))
                lam = PlanLambda
                  { plKey = (anModKey ana, "")
                  , plArgs = []
                  , plBody = bodyBlock
                  , plCaps = caps
                  }
                idx = maybe 0 id (elemIndex n caps)
                self = PESelfCell (IR.teSpan bound) lam idx
            bodyPlan <- analyzeExpr inner ctx body
            pure (PELet (PLPName Types.Val n) self bodyPlan
                    (mayDefer inner bodyPlan))
  -- A `let rec` that does not mention itself, and every plain `let`, binds
  -- the cell the right-hand side left: an alias.  An annotation is only a
  -- type and no longer changes that.
  Types.LPRec (Types.LambdaParam n _) -> do
    boundPlan <- analyzeExpr ana Forced bound
    pureLet ana (PLPName Types.Val n) boundPlan
  Types.LPParam (Types.LambdaParam n _) -> do
    boundPlan <- analyzeExpr ana Forced bound
    pureLet ana (PLPName Types.Val n) boundPlan
  Types.LPATom atom -> do
    boundTyp <- IR.typeOfTypedExpr bound
    patPlan <- planLetPattern boundTyp atom
    boundPlan <- analyzeExpr ana Forced bound
    pureLet ana patPlan boundPlan
  where
    -- The pattern's names are cells of the current frame.  A name that may
    -- hold an unevaluated computation is remembered as deferred, so a later
    -- strict position refuses to force it early; the body's position decides
    -- whether the `let` itself hands on such a cell.
    pureLet env patPlan boundPlan = do
      let boundDefers = mayDefer env boundPlan
          names = Set.fromList (planLetNames patPlan)
          inner = env
            { anLocals = Set.union names env.anLocals
            , anMut = Set.union (Set.fromList (planLetMut patPlan))
                       (anMut env `Set.difference` names)
            , anFixed = anFixed env `Set.difference` names
            , anDeferred = if boundDefers
                then Set.union names env.anDeferred
                else env.anDeferred
            }
      bodyPlan <- analyzeExpr inner ctx body
      pure (PELet patPlan boundPlan bodyPlan (mayDefer inner bodyPlan))

-- | The pattern of a compiled @let@.  The subject's type names the fields, so
--   a record pattern is compiled to the canonical indices of its fields: the
--   machine reads a record's fields in sorted-name order, which is the order
--   the plan's index counts.  A field with a nested pattern is forced only by
--   that pattern, exactly as 'needsValue' forces it in the interpreter.
planLetPattern :: Types.Typ -> Types.AtomLetPattern -> Either Text PlanLetPattern
planLetPattern typ = \case
  Types.ALPUnderscore -> pure PLPWild
  Types.ALPNil -> pure PLPWild
  Types.ALPPair l r -> case typ of
    Types.TPair lt rt _ -> PLPPair <$> planAtomLet lt l <*> planAtomLet rt r
    _ -> Left "a pair pattern for a value that is not a pair"
  Types.ALPRecord props -> case typ of
    Types.TRecord fields _ -> PLPRecord <$> mapM (planField fields) props
    _ -> Left "a record pattern for a value that is not a record"

-- | One property of a record pattern.  The name is the field's, and its
--   mutability is the pattern's; the checker has already made both agree with
--   the record's own property.  A nested pattern replaces the plain name.
planField ::
     [Types.TRecordProp] -> Types.LetPatternRecordProp
  -> Either Text (Int, PlanLetPattern)
planField fields (Types.LetPatternRecordProp m (Types.LambdaParam n _) nested) =
  case [ (i, p)
       | (i, p) <- zip [0 ..] (sortOn Types.tName fields)
       , Types.tName p == n
       ] of
    (i, field) : _ -> case nested of
      Nothing -> pure (i, PLPName m n)
      Just sub -> do
        subPlan <- planAtomLet field.tTyp (Types.LPATom sub)
        pure (i, subPlan)
    [] -> Left ("a field the record type does not have: " <> n)

planAtomLet :: Types.Typ -> Types.LetPattern -> Either Text PlanLetPattern
planAtomLet typ = \case
  Types.LPParam (Types.LambdaParam n _) -> pure (PLPName Types.Val n)
  Types.LPRec (Types.LambdaParam n _) -> pure (PLPName Types.Val n)
  Types.LPATom atom -> planLetPattern typ atom

-- | Plan a record literal.  The type of the literal is interned as the
--   @TYPE@ entry the constructor points at, and the fields are put in the
--   canonical sorted order so their indices are the ones @FIELDGET@ uses.
analyzeRecord ::
     Ana -> IR.TypedExpr -> [IR.TERecordProp] -> Either Text PlanExpr
analyzeRecord ana _expr props = do
      -- The layout is the record's field list, not the literal's inferred row:
      -- building the record allocates its cells and performs no effect, and
      -- the row the checker gives a literal is a fresh variable on every
      -- occurrence.  A closed row makes two literals with the same fields
      -- share one entry.
      let layout = Types.TRecord
            [ Types.TRecordProp (IR.terMut p) (IR.terName p) (IR.terType p) Nothing noSpan
            | p <- props ]
            (Types.RClosed [])
      text <- case encodeTypeTextIn (anModKey ana) (anEnums ana) layout of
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

-- | One clause of a @match@.  The written patterns of a clause are
--   alternatives of the same value, so all of them bind the same names and
--   one set of slots serves the clause.  A guard is evaluated in the
--   interpreter's clause environment, after a pattern has bound the fields.
analyzeMatchClause ::
     Ana -> Forcedness -> IR.TMatchClause -> Either Text PlanMatchClause
analyzeMatchClause ana ctx (IR.TMatchClause patterns guard block) = do
  alternatives <- mapM alternative patterns
  let binders = concatMap (patternBinders . paPattern) alternatives
      binds = Set.fromList (map fst binders)
      patMut = Set.fromList [n | (n, m) <- binders, m == Types.Var]
      inner = ana { anLocals = Set.union binds ana.anLocals
                  , anMut = Set.union patMut (anMut ana `Set.difference` binds)
                  , anFixed = anFixed ana `Set.difference` binds }
  guardPlan <- traverse (analyzeExpr inner (strictCtx ctx)) guard
  bodyPlan <- analyzeBlock inner ctx block
  pure (PlanMatchClause alternatives guardPlan bodyPlan)
  where
    alternative p = do
      plan <- planPattern ana p
      pure (PlanAlternative plan (patternKindOf p) (pretty p))

-- | A pattern the machine can test and bind.  The forms the interpreter
--   matches by evaluating an expression or by slicing an array stay with the
--   interpreter, so a declaration that writes one is not compiled: a `val`
--   pattern compares with @==@, and an array pattern with a tail shares the
--   subject's buffer.
planPattern :: Ana -> IR.TPattern -> Either Text PlanPattern
planPattern ana (IR.MkTPattern _ node) = case node of
  IR.TPWildcard -> pure PPWild
  IR.TPName n _ m -> pure (PPName n m)
  IR.TPInt i -> pure (PPConst (GInt i))
  IR.TPFloat f -> pure (PPConst (GFloat (floatConst f)))
  IR.TPString s -> pure (PPConst (GString s))
  IR.TPBoolean b -> pure (PPConst (GBoolean b))
  IR.TPNil -> pure (PPConst GNil)
  IR.TPCon n ps -> do
    let muts = case Map.lookup n (anCtors ana) of
          Just def -> [m | (m, _, _) <- caseFieldsOf def n]
          Nothing -> []
        mutAt i = case drop i muts of
          (m : _) -> m
          [] -> Types.Val
    planned <- mapM (planPattern ana) ps
    pure (PPCon n (length ps) (zipWith (\i p -> (mutAt i, p)) [0 ..] planned))
  IR.TPTuple [l, r] -> PPTuple <$> planPattern ana l <*> planPattern ana r
  IR.TPAs p n _ m -> PPAs <$> planPattern ana p <*> pure n <*> pure m
  IR.TPTuple _ -> Left "a tuple pattern that is not a pair"
  IR.TPValue _ -> Left "a value pattern"
  IR.TPArray ps tailP -> PPArray <$> mapM (planPattern ana) ps <*> traverse (planPattern ana) tailP
  IR.TPRecord fs partial -> PPRecord
    <$> mapM (\(i, _, m, p) -> do p' <- planPattern ana p; pure (i, m, p')) fs
    <*> pure partial
  IR.TPCast {} -> Left "a cast pattern"
  IR.TPStarts {} -> Left "a starts pattern"
  IR.TPEnds {} -> Left "an ends pattern"

-- | The binders a pattern introduces, in source order, with their mutability.
patternBinders :: PlanPattern -> [(Text, Types.Mutability)]
patternBinders = \case
  PPWild -> []
  PPName n m -> [(n, m)]
  PPConst _ -> []
  PPCon _ _ ps -> concatMap (patternBinders . snd) ps
  PPTuple l r -> patternBinders l <> patternBinders r
  PPAs p n m -> (n, m) : patternBinders p
  PPArray ps t -> concatMap patternBinders ps <> maybe [] patternBinders t
  PPRecord fs _ -> concatMap (patternBinders . third3) fs
    where third3 (_, _, p) = p

-- | The name a pattern binds, in the order the source writes them.
patternNames :: PlanPattern -> [Text]
patternNames = map fst . patternBinders

-- | The kind the @PAT@ entry carries: the disassembler's label for the
--   pattern, taken from the checker's shape rather than from the plan.
patternKindOf :: IR.TPattern -> PatternKind
patternKindOf (IR.MkTPattern _ node) = case node of
  IR.TPInt _ -> PatternLiteral
  IR.TPFloat _ -> PatternLiteral
  IR.TPString _ -> PatternLiteral
  IR.TPBoolean _ -> PatternLiteral
  IR.TPNil -> PatternLiteral
  IR.TPName {} -> PatternBind
  IR.TPWildcard -> PatternWildcard
  IR.TPAs {} -> PatternAs
  IR.TPCast {} -> PatternCast
  IR.TPArray {} -> PatternArray
  IR.TPTuple {} -> PatternTuple
  IR.TPCon {} -> PatternConstructor
  IR.TPRecord {} -> PatternRecord
  IR.TPValue {} -> PatternVal
  IR.TPStarts {} -> PatternStarts
  IR.TPEnds {} -> PatternEnds

-- | A binding whose right-hand side the compiled code may not evaluate where
--   it stands.  The right-hand side becomes a block of its own, with the cells
--   it reads as captures, and the binding a delayed call of that block: the
--   machine builds the thunk the interpreter builds and the body runs on the
--   first force.  The block's body runs in a forced position, which is where
--   the interpreter evaluates the thunk's expression.
analyzeDeferredExpr :: Ana -> IR.TypedExpr -> Either Text PlanExpr
analyzeDeferredExpr ana e = do
  body <- analyzeBlock ana Forced ([], e)
  let free = freePlanBlock body
      caps = Set.toList (Set.intersection free (anLocals ana))
  pure (PEApply (IR.teSpan e)
          (PELambda (PlanLambda
            { plKey = (anModKey ana, "")
            , plArgs = []
            , plBody = body
            , plCaps = caps
            }))
          [] Forced Later)

-- | The right-hand side of an assignment.  The interpreter builds the new
--   cell in an environment that pins the assigned name to the cell it held
--   *before* the assignment, so `x := + x 1` reads the old value.  Compiled
--   code pins the name the same way: the block takes a fork of the binding's
--   box as its parameter, and the fork keeps naming the old cell after the
--   assignment points the binding at the new one.
analyzeRebindRhs :: Ana -> Text -> IR.TypedExpr -> Either Text PlanExpr
analyzeRebindRhs ana name e = do
  body <- analyzeBlock ana Forced ([], e)
  let args = [name]
      free = Set.difference (freePlanBlock body) (Set.fromList args)
      caps = Set.toList (Set.intersection free (anLocals ana))
  pure (PEApply (IR.teSpan e)
          (PELambda (PlanLambda
            { plKey = (anModKey ana, "")
            , plArgs = args
            , plBody = body
            , plCaps = caps
            }))
          [PEForkVar name] Forced Later)

-- | The right-hand side of a path assignment.  The interpreter builds the new
--   cell in an environment that binds the base name to a copy of the record
--   spine as it was *before* the write, so `r@a := + r@a 1` reads the old
--   value.  Compiled code passes the same copy to this block as its parameter.
--   The copy keeps the base binding's mutability: a `var` base is a box the
--   block may read (counting the read) and assign, exactly as the interpreter's
--   inner environment has it.
analyzePathRebindRhs ::
     Bool -> Ana -> Text -> IR.TypedExpr -> Either Text PlanLambda
analyzePathRebindRhs baseVar ana name e = do
  let inner = if baseVar
                then ana { anMut = Set.insert name ana.anMut }
                else ana
  body <- analyzeBlock inner Forced ([], e)
  let args = [name]
      free = Set.difference (freePlanBlock body) (Set.fromList args)
      caps = Set.toList (Set.intersection free (anLocals ana))
  pure PlanLambda
    { plKey = (anModKey ana, "")
    , plArgs = args
    , plBody = body
    , plCaps = caps
    }

-- | A lambda becomes a block with one parameter and the free cells of its
--   body as captures.  The body runs in a forced position, as a function body
--   does, so an operation or a call there is emitted the way it is in any
--   other body.
--
--   A type-directed lambda consumes its type parameters as leading hidden
--   parameters first, exactly as a declared function does: the closure is a
--   @VTypeApp@ away from being applied, and the application feeds one
--   representation per parameter before the value argument.  The body sees
--   each parameter as a local binding, and a `with [T]` that names one passes
--   that cell instead of a canonical text, so the body reads the same
--   representation the interpreter binds.
analyzeLambda :: Ana -> IR.Lambda -> Either Text PlanExpr
analyzeLambda ana lam
  -- A slot is addressed by name, so a value parameter may not reuse the
  -- spelling of one of the lambda's type parameters.
  | length (nub (tvars <> [lam.lArg])) /= length tvars + 1 =
      Left "a parameter that shadows a type parameter"
  | otherwise = do
      let outer = ana.anLocals
          shadowed = Set.delete lam.lArg (anMut ana)
          inner = ana
            { anLocals = Set.union (Set.fromList (lam.lArg : tvars)) outer
            , anMut = shadowed
            , anFixed = Set.delete lam.lArg (anFixed ana)
            , anHidden = Set.union (Set.fromList tvars) (anHidden ana)
            }
      body <- analyzeBlock inner Forced lam.lBlock
      let free = freePlanBlock body
            `Set.difference` Set.fromList (lam.lArg : tvars)
          caps = Set.toList (Set.intersection free outer)
      pure (PELambda (PlanLambda
        { plKey = (anModKey ana, "")
        , plArgs = tvars <> [lam.lArg]
        , plBody = body
        , plCaps = caps
        }))
  where
    typed = lam.lTypeDirected && not (null lam.lTvars)
    tvars = [ Types.tasteName t | t <- lam.lTvars, typed ]

-- | An @under … handle@ expression.  Every component is a block of its own,
--   and they share one capture vector: the body, the clauses and the @then@
--   block all run in the handler's lexical environment, so a name captured
--   for one of them is available to all of them.  The machine builds that one
--   vector at @HANDLE@ and passes it to each block.
--
--   A clause that mentions @resume@ takes the operation's continuation as one
--   more parameter, and the machine passes the same one-shot continuation the
--   interpreter binds.  Returning from such a clause without having resumed
--   is itself the one resumption, exactly as in the interpreter; the value is
--   computed before the return becomes the resumption, so a @resume@ under a
--   branch or behind a call takes control where it stands.
analyzeHandler :: Ana -> Forcedness -> IR.Handler -> Either Text PlanExpr
analyzeHandler ana ctx (IR.Handler fx body clauses thenLam) = do
  -- A strict position evaluates a value the interpreter has not asked for
  -- yet, so installing a handler there could run its body early.  A delayed
  -- position is safe: the emitted @HANDLE@ allocates a cell and installs the
  -- handler only when the cell is forced, which is where the interpreter's
  -- thunk would run.  A forced position installs it where it stands.
  if ctx == Strict then Left "a handler in a strict position" else pure ()
  let outer = anLocals ana
      -- The interpreter binds every clause's operation in a fresh environment
      -- around the handled body and the clauses, so within them those names
      -- shadow anything the enclosing scope provides.  An inner handler's
      -- names win over an outer one's.  `then` is evaluated in the handler's
      -- own environment and sees no such binding.
      shadowed = Map.fromList
        [ (name, (effectLabel fx, arity))
        | (name, _, _, arity) <- clauses ]
      -- A binding of the same name outside the handler is shadowed too: the
      -- operation environment is inserted between the body and the namespace
      -- it was written in.  A binding introduced inside the body or a clause
      -- still wins, because it is added to the local set as the block is
      -- walked.
      outer' = outer `Set.difference` Map.keysSet shadowed
      inner = ana
        { anShadow = Map.union shadowed (anShadow ana)
        , anLocals = outer'
        }
  (bodyBlock, bodyCaps) <- planHandlerBlock inner outer' [] body
  clausePlans <- mapM (planClause inner outer') clauses
  (thenBlock, thenCaps) <- planThen outer thenLam
  let caps = Set.toList (Set.unions
        (bodyCaps : thenCaps : [ c | (_, c) <- clausePlans ]))
      shareCaps pl = pl { plCaps = caps }
      handler = PlanHandler
        { phEffect = effectLabel fx
        , phBody = shareCaps bodyBlock
        , phClauses =
            [ c { pcBlock = shareCaps (pcBlock c) } | (c, _) <- clausePlans ]
        , phThen = shareCaps thenBlock
        , phDeferred = ctx /= Forced
        }
  pure (PEHandle handler)
  where
    effectLabel (Types.ECons name _) = name

    planClause inner outer (name, lam, resume, arity) = do
      (args, clauseBody) <- flattenLambda lam
      unless (length args == fromIntegral arity) $
        Left "a handler clause does not match the operation's arity"
      -- The continuation is not a source parameter: the VM passes it after the
      -- operation's arguments, and only to a clause that mentions `resume`.
      let resumes = case resume of
            NoResume -> False
            _ -> True
          params = if resumes then args <> ["resume"] else args
      (block, caps) <- planHandlerBlock inner outer params clauseBody
      pure ( PlanClause
        { pcOperation = name
        , pcArity = fromIntegral (length args)
        , pcResume = resumes
        , pcBlock = block
        }, caps)

    planThen outer lam = do
      (args, thenBody) <- flattenLambda lam
      case args of
        [_] -> pure ()
        _ -> Left "a handler then clause does not take one argument"
      (block, caps) <- planHandlerBlock ana outer args thenBody
      pure (block, caps)

-- | A component of a handler: its parameters are locals of the block, and
--   everything else it reads from outside is a capture.
planHandlerBlock ::
     Ana -> Set Text -> [Text] -> IR.Block
  -> Either Text (PlanLambda, Set Text)
planHandlerBlock ana outer args body = do
  planned <- analyzeBlock ana { anLocals = Set.union (Set.fromList args) outer
                              , anMut = anMut ana `Set.difference` Set.fromList args
                              , anFixed = anFixed ana `Set.difference` Set.fromList args }
                          Forced body
  let free = Set.difference (freePlanBlock planned) (Set.fromList args)
      caps = Set.intersection free outer
  pure ( PlanLambda
    { plKey = (anModKey ana, "")
    , plArgs = args
    , plBody = planned
    , plCaps = []
    }, caps)

-- | Unroll the curried lambda of a clause or of @then@ into its parameter
--   list and the innermost body.
flattenLambda :: IR.Lambda -> Either Text ([Text], IR.Block)
flattenLambda = go []
  where
    go acc lam
      | lam.lTypeDirected || not (null lam.lTvars) = Left "a type-directed lambda"
      | otherwise = case lam.lBlock of
          ([], IR.TEXLambda inner) -> go (acc <> [lam.lArg]) inner
          block -> Right (acc <> [lam.lArg], block)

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
      -- A mutable binding's right-hand side is planned outside the name, so a
      -- mention of the name there is an outer binding and stays free.
      PlanVarBind n e ->
        Set.union (freePlanExpr e) (go (Set.insert n bound) rest)
      -- The right-hand side of a recursive binding closes over the name it
      -- binds, so that name is not free from outside either.
      PlanLetBind n e ->
        Set.union (Set.difference (freePlanExpr e) bound)
                  (go (Set.insert n bound) rest)
      PlanRebind _ e -> Set.union (freePlanExpr e) (go bound rest)
      -- The block closes over the names it captures and takes the base name as
      -- its parameter, so nothing in it is free except those captures.
      PlanPathRebind _ _ _ recv _ lam ->
        Set.union (freePlanExpr recv)
                  (Set.union (freePlanExpr (PELambda lam)) (go bound rest))
      -- An `imm` is not recursive, so the right-hand side is planned outside
      -- the name: a mention of it there is an outer binding and stays free.
      PlanImmBind _ n plan ->
        Set.union (freePlanExpr (immExpr plan)) (go (Set.insert n bound) rest)
      PlanExprStat e ->
        Set.union (Set.difference (freePlanExpr e) bound) (go bound rest)

freePlanExpr :: PlanExpr -> Set Text
freePlanExpr = \case
  PEConst _ -> Set.empty
  PELoadGlobal _ _ -> Set.empty
  PELocal n -> Set.singleton n
  PELocalVar n -> Set.singleton n
  PEForkVar n -> Set.singleton n
  PEValue _ -> Set.empty
  PECall _ _ args _ _ -> Set.unions (map freePlanExpr args)
  PEApply _ headExpr args _ _ ->
    Set.unions (map freePlanExpr (headExpr : args))
  PETypeApp _ e _ -> freePlanExpr e
  PELambda pl -> Set.fromList pl.plCaps
  -- The cell the machine creates for the lambda is the binding, so the self
  -- name is not read from outside.
  PESelfLambda pl idx ->
    Set.delete (pl.plCaps !! idx) (Set.fromList pl.plCaps)
  PESelfCell _ pl idx ->
    Set.delete (pl.plCaps !! idx) (Set.fromList pl.plCaps)
  PEOperationValue _ _ _ _ -> Set.empty
  -- The right-hand side is evaluated outside the binding, so its names are
  -- free even when the pattern binds one of them; only the body is under the
  -- new names.  A recursive binding does not need an exception: its own
  -- 'PESelfLambda' already leaves the name it ties out.
  PELet pat bound body _ ->
    Set.union (freePlanExpr bound)
      (Set.difference (freePlanExpr body)
        (Set.fromList (planLetNames pat)))
  PEHandle h -> Set.fromList (concatMap plCaps
    (phBody h : phThen h : map pcBlock (phClauses h)))
  PEIf c t f -> Set.unions (map freePlanExpr [c, t, f])
  PEBlock block -> freePlanBlock block
  PEArray es -> Set.unions (map freePlanExpr es)
  PEPair l r -> Set.union (freePlanExpr l) (freePlanExpr r)
  PEConstruct _ es -> Set.unions (map freePlanExpr es)
  PEFieldGet _ _ e -> freePlanExpr e
  -- A clause's pattern bindings are its own: the body reads them as locals,
  -- so they are not free, while everything else the guard and the body name
  -- comes from outside.
  PEMatch subject clauses ->
    let clauseFree :: PlanMatchClause -> Set Text
        clauseFree c =
          Set.difference
            (maybe Set.empty freePlanExpr c.pmcGuard
               <> freePlanBlock c.pmcBody)
            (Set.fromList
               (concatMap (patternNames . paPattern) c.pmcAlternatives))
    in Set.unions (freePlanExpr subject : map clauseFree clauses)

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
    (calleeVar@(IR.TEXVar n typ), args)
      | Set.member n (anLocals ana) -> do
          headPlan <- localPlan ana ctx n
          analyzeValueCall ana (IR.teSpan expr) ctx headPlan args
      | Just def <- Map.lookup n (anCtors ana) ->
          let fields = length (caseFieldsOf def n)
          in case compare (length args) fields of
            EQ -> analyzeConstructor ana expr def n args
            LT -> do
              -- Fewer fields than the case takes is a partial application:
              -- the interpreter's constructor value is a @VPartial@, and
              -- applying it stores the arguments it has.  The machine names
              -- that same binding and calls it, so the value is the one the
              -- interpreter would build.  A bare mutable local is read where
              -- the application stands, as 'delayArg' does; if that read has
              -- to wait for a force, the enclosing delayed position turns the
              -- whole application into a block, so the argument is the
              -- binding's own cell rather than a wrapper around it.
              plans <- mapM (argumentPlan ana ctx) args
              let ctorMod = Map.findWithDefault (anModKey ana)
                              (Types.enumName def) (anEnums ana)
              pure (PECall (IR.teSpan expr)
                      (TImported (anOwnKey ana, ctorMod, n))
                      plans Forced Now)
            GT -> Left "a constructor applied to the wrong number of fields"
      | otherwise -> do
          (target, arity) <- resolveCall ana n typ
          let argc = length args
              headSpan = IR.teSpan calleeVar
          if argc < arity
            then analyzePartial ana (IR.teSpan expr) headSpan ctx target args
            else
              -- A saturated or over-applied call.  The machine's @CALL@ and
              -- @TAILCALL@ apply the arguments beyond the callee's arity to
              -- its result, one at a time, exactly as the interpreter's
              -- curried application does, so both are the same plan.
              analyzeSaturated ana (IR.teSpan expr) headSpan ctx target arity args
    (headExpr, args) -> do
      headPlan <- analyzeExpr ana ctx headExpr
      analyzeValueCall ana (IR.teSpan expr) ctx headPlan args

-- | A call whose callee is a value rather than a declaration.  The callee has
--   to be evaluated before the arguments are applied; in a delayed position
--   that evaluation is pure (a local read or a closure allocation), and the
--   whole application is postponed.  A strict position may not run a function
--   whose effects this unit cannot see, so such a call is refused there.
analyzeValueCall ::
     Ana -> Span -> Forcedness -> PlanExpr -> [IR.TypedExpr]
  -> Either Text PlanExpr
analyzeValueCall ana sp ctx headPlan args
  | ctx == Strict = Left "a call through a value in a strict position"
  | otherwise = do
      plans <- mapM (analyzeExpr ana Delayed) args
      pure (PEApply sp headPlan plans ctx
        (case ctx of Forced -> Now; _ -> Later))

-- | A partial application only builds the closure: no body runs and no
--   operation is performed, so it can be constructed in any position.  Its
--   arguments are captured as cells, exactly as the interpreter delays them.
--
--   The plan records a forced position whatever position the partial stands
--   in, because the value being built is the closure itself: nothing is
--   postponed for a callee to run, so admission only has to know that the
--   callee is a block the closure can name, not that it is pure.  A partial of
--   a recursive -- hence never pure -- function compiles for the same reason.
analyzePartial ::
     Ana -> Span -> Span -> Forcedness -> CallTarget -> [IR.TypedExpr]
  -> Either Text PlanExpr
analyzePartial ana sp headSp ctx target args = case target of
  -- Applying fewer arguments than the operation takes is applying a value:
  -- the interpreter looks the name up and calls the closure it finds, and a
  -- partial of it is the closure it returns.  The value stands where the
  -- operation stands, so the position decides when the lookup runs.
  TNative key (NOperation _) arity -> do
    plans <- mapM (analyzeExpr ana Delayed) args
    pure (PEApply sp (PEOperationValue headSp key (fromIntegral arity)
                       (operationScopeFor ana (snd key))) plans ctx
      (case ctx of Forced -> Now; _ -> Later))
  _ -> do
    -- Building the closure evaluates its arguments the way 'delayArg' does:
    -- an atom where the application stands, everything else as a cell.  A
    -- bare mutable local read has to happen where the interpreter reads it;
    -- when that is a later force, the enclosing delayed position defers the
    -- whole application instead of wrapping the argument alone.
    plans <- mapM (argumentPlan ana ctx) args
    pure (PECall sp target plans Forced Now)

-- | A saturated application, planned by the position it stands in.
analyzeSaturated ::
     Ana -> Span -> Span -> Forcedness -> CallTarget -> Int -> [IR.TypedExpr]
  -> Either Text PlanExpr
analyzeSaturated ana sp headSp ctx target arity args = do
  (form, plans) <- case (target, ctx) of
    -- A strict position runs before the interpreter would, so nothing
    -- observable may happen there: the call is performed now and only
    -- pure computation may reach it.
    (TImported _, Strict) ->
      Left "an imported call in a strict position"
    (TNative _ (NOperation _) _, Strict) ->
      Left "an effect in a strict position"
    (TNative (_, n) NValue _, Strict)
      | Set.member n impureNatives ->
          Left "an observable native in a strict position"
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
    -- A native whose evaluation can be observed -- a division that may
    -- perform `Error`, `try`, `assert` -- is deferred as a whole, exactly
    -- like an impure local callee.
    (TNative (_, n) NValue _, Delayed)
      | Set.member n impureNatives -> do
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
      -- The interpreter evaluates this application now, so every argument the
      -- callee forces is read at the same point: a field of a record the
      -- caller passed may be taken apart here, and a call in the argument runs
      -- its effect now, which is where the interpreter's force of the same
      -- argument runs it.  An argument the callee may ignore stays a delayed
      -- cell.  An argument beyond the callee's arity is applied to its result,
      -- so only the result's own closure decides when to read it: it is a
      -- delayed cell, except that a bare mutable local is read where the
      -- application stands, as 'delayArg' does.
      plans <- mapM
        (\(i, a) -> analyzeExpr ana
            (if (i < arity && forcesArgument target i) || bareMutLocal ana a
               then Forced else Delayed) a)
        (zip [0 ..] args)
      pure (Now, plans)
  -- A call of an operation is the interpreter's application of the value the
  -- name denotes: `evalExpr` reads the name where it stands and only then
  -- applies the value where the call stands.  The two positions are the ones a
  -- diagnostic names -- an ambiguous name, or a name with no binding, is the
  -- name's -- so the plan keeps them apart instead of folding both into one
  -- instruction with one span.
  pure $ case target of
    TNative key (NOperation _) _ ->
      PEApply sp (PEOperationValue headSp key arity
                   (operationScopeFor ana (snd key))) plans ctx form
    _ -> PECall sp target plans ctx form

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
  PELocalVar n -> Set.member n ana.anDeferred
  PEForkVar _ -> False
  PEValue _ -> False
  PECall _ _ _ _ Later -> True
  PECall _ _ _ _ Now -> False
  PEApply _ _ _ _ Later -> True
  PEApply _ _ _ _ Now -> False
  PETypeApp _ e _ -> mayDefer ana e
  PELambda _ -> False
  PESelfLambda _ _ -> False
  -- The binding's cell holds a delayed computation, so reaching it from a
  -- strict position is the same refusal a delayed call gets.
  PESelfCell _ _ _ -> True
  -- The value exists as soon as the lookup returns; nothing is postponed.
  PEOperationValue _ _ _ _ -> False
  -- The answer is computed where the `let` is planned, against the body's own
  -- names, and travels with the plan.
  PELet _ _ _ d -> d
  PEHandle h -> phDeferred h || mayDeferBlock ana (plBody (phThen h))
  PEIf _ t f -> mayDefer ana t || mayDefer ana f
  PEBlock block -> mayDeferBlock ana block
  PEConst _ -> False
  PELoadGlobal _ _ -> False
  -- An aggregate is not forced by the cell that holds it, but an element that
  -- keeps an observable computation is still a deferred thing a later strict
  -- position must not reach through the aggregate.
  PEArray es -> any (mayDefer ana) es
  PEPair l r -> mayDefer ana l || mayDefer ana r
  PEConstruct _ es -> any (mayDefer ana) es
  PEFieldGet _ _ e -> mayDefer ana e
  -- The value of a match is the value of the clause that accepted the
  -- subject, and a guard is a pure condition, so only the bodies can hand on
  -- an unevaluated computation.
  PEMatch _ clauses -> any (mayDeferBlock ana . pmcBody) clauses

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
      PlanVarBind n e ->
        go (if mayDefer ana e
              then ana { anDeferred = Set.insert n ana.anDeferred }
              else ana)
           rest
      PlanLetBind _ _ -> go ana rest
      PlanRebind _ _ -> go ana rest
      PlanPathRebind _ _ _ _ _ _ -> go ana rest
      PlanImmBind _ n plan ->
        let deferred = case plan of
              ImmLazy _ -> True
              ImmEager rhs -> mayDefer ana rhs
        in go (if deferred
                 then ana { anDeferred = Set.insert n ana.anDeferred }
                 else ana)
              rest
      PlanExprStat _ -> go ana rest

unfoldApply :: IR.TypedExpr -> (IR.TypedExpr, [IR.TypedExpr])
unfoldApply = go []
  where
    go acc (IR.TEApply f x) = go (x : acc) f
    go acc e = (e, acc)

-- | The name the target unit publishes for a declaration.  They differ only
--   when the target's module renamed the declaration in its export list; an
--   import row names the export, not the declaration.
publishedName :: Map (Text, Text, Text) Text -> Text -> Text -> Text -> Text
publishedName published targetKey moduleKey declared =
  Map.findWithDefault declared (targetKey, moduleKey, declared) published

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
  -- A body or a clause of a handler runs with the clause's operations bound
  -- around the enclosing environment, so an operation wins over a function, an
  -- import or a native of the same name -- even though outside the handler
  -- the same name is that other value.
  | Just (eff, arity) <- Map.lookup name (anShadow ana) =
      pure (TNative (eff, name) (NOperation eff) (fromIntegral arity), arity)
  | Just fd <- Map.lookup name (anOwnFuns ana) =
      pure (TLocal (anModKey ana, name), length (IR.fArgs fd))
  | Just imp <- Map.lookup name (anImports ana) = importTarget ana imp typ
  | Just b <- findBuiltinAny name = builtinTarget (Builtins.bModule b) name typ
  | Just alias <- Map.lookup name (anQualified ana) = resolveAlias ana alias typ
  | Just entries <- Map.lookup name (anOps ana) =
      -- A name two effects of this unit declare is resolved when it is
      -- evaluated, on the handler stack, which is where the interpreter
      -- resolves every operation name that no binding names.  The effect this
      -- plan names is then only a spelling for the operation's name: the
      -- machine reads the name and a run-time lookup reports the ambiguity.
      let (eff, arity) = operationKeyArity entries
      in pure (TNative (eff, name) (NOperation eff) (fromIntegral arity), arity)
  | otherwise = Left ("an unknown function " <> name)

-- | The target an entry of the module's resolved table names.  A declaration
--   of another unit becomes an import; a declaration of a module this unit
--   contains becomes a local block; a native becomes the native the root
--   environment binds.
importTarget :: Ana -> M.Imported -> Types.Typ -> Either Text (CallTarget, Int)
importTarget ana imp typ = case M.imOrigin imp of
  M.FromModule path ->
    let modKey = moduleKeyOfPath ana path in
    case Map.lookup modKey (anUnitOf ana) of
      Just targetKey
        | targetKey == anOwnKey ana ->
            case Map.lookup (modKey, M.imName imp) (anUnitFuns ana) of
              Just fd -> pure ( TLocal (modKey, M.imName imp)
                              , length (IR.fArgs fd) )
              Nothing -> Left "a name imported from this unit but not declared"
        | otherwise -> case arityOf typ of
            Just n -> pure (TImported
              (targetKey, modKey,
               publishedName (anPublished ana) targetKey modKey (M.imName imp)), n)
            Nothing -> Left "an imported function of unknown arity"
      Nothing -> Left ("an import from a module that is not built")
  M.FromNative moduleName -> builtinTarget moduleName (M.imName imp) typ

-- | Resolve a qualified spelling through the binding it copies.  The checker
--   and the interpreter make the spelling a binding of the module: they look
--   the local name up in the module's own environment, which an import or a
--   declaration fills, and never in a body's lexical scope.  A `let` of the
--   same unqualified name therefore does not take the qualified one away, and
--   neither does a parameter: the plan resolves the import or the declaration
--   the module bound, not the local that happens to share the spelling.
resolveAlias ::
     Ana -> M.QualifiedAlias -> Types.Typ -> Either Text (CallTarget, Int)
resolveAlias ana alias typ
  | Just imp <- Map.lookup local (anImports ana) = importTarget ana imp typ
  | Just fd <- Map.lookup local (anOwnFuns ana) =
      pure (TLocal (anModKey ana, local), length (IR.fArgs fd))
  | otherwise =
      Left ("a qualified name `" <> local <> "` with no module-level binding")
  where
    local = M.qaLocal alias

-- | A native name, resolved by what the native is.
builtinTarget :: Text -> Text -> Types.Typ -> Either Text (CallTarget, Int)
builtinTarget moduleName n t = case findBuiltin moduleName n of
  Just b -> case Builtins.bKind b of
    Builtins.Native
      | Just prim <- comparisonOp moduleName n t ->
          pure (TIntCompare (Builtins.bModule b, Builtins.bName b) prim, 2)
      | Set.member n pureNatives || Set.member n impureNatives ->
          nativeOf (Builtins.bModule b, Builtins.bName b) NValue t
    -- A type-directed native is a value that needs its type arguments
    -- first.  It is treated like an observable native: a bad text
    -- performs `Error`, so a strict position must not run it early.
    Builtins.TypeDirected
      | Set.member n impureNatives ->
          nativeOf (Builtins.bModule b, Builtins.bName b) NValue t
    Builtins.Op eff
      | Set.member n effectNatives ->
          case builtinOpArity (Builtins.bName b) of
            -- The declaration's arity, not the instantiated type's: a
            -- polymorphic result can add an arrow the call does not take.
            Just ar -> pure (TNative (eff, Builtins.bName b) (NOperation eff)
                               (fromIntegral ar), ar)
            Nothing -> nativeOf (eff, Builtins.bName b) (NOperation eff) t
    _ -> Left "a native outside the compiled subset"
  Nothing -> Left ("an unknown function " <> n)
  where
    nativeOf key kind ty = case arityOf ty of
      Just k -> pure (TNative key kind (fromIntegral k), k)
      Nothing -> Left "a native of unknown arity"

-- | The effect and arity an operation name is planned under.  When more than
--   one effect of the unit declares the name the interpreter still resolves it
--   at run time, and only the name reaches the machine; the smallest effect
--   name keeps the archive deterministic.
operationKeyArity :: [(Text, Int)] -> (Text, Int)
operationKeyArity entries = case sortOn fst (nub entries) of
  (first : _) -> first
  [] -> error "operationKeyArity: an operation has no key"

findBuiltin :: Text -> Text -> Maybe Builtins.Builtin
findBuiltin moduleName n = case
  [ b | b <- Builtins.builtins
      , Builtins.bName b == n
      , Builtins.bModule b == moduleName
  ] of
  (b : _) -> Just b
  [] -> Nothing

findBuiltinAny :: Text -> Maybe Builtins.Builtin
findBuiltinAny n = case [ b | b <- Builtins.builtins, Builtins.bName b == n ] of
  (b : _) -> Just b
  [] -> Nothing

-- | The natives whose evaluation cannot be observed: they force only flat data
--   (a number, a string, a boolean, a byte string) or measure an array without
--   looking at its elements, never report a failure, always terminate, and
--   never apply a function or hand an unevaluated cell to the caller.  Such a
--   call may run where the interpreter would not have run it yet, because no
--   effect happens and the value is the same either way.
--
--   A value that is a cell of an aggregate is not flat here: the cell may
--   hold an observable computation.  The strict argument check refuses one
--   through a local or a parameter, and every native that would reach into a
--   cell is in 'impureNatives' below.
--
--   The short-circuit connectives belong here.  Their second argument is
--   planned as a delayed position, and an argument that may hold an effectful
--   cell makes the whole application take the delayed form, so the compiled
--   call still does not force what the interpreter would not force.
pureNatives :: Set Text
pureNatives = Set.fromList $
  [ "+", "-", "*", "pred", "neg", "abs", "max", "min"
  , ">", "<", "<=", ">="
  , "+.", "-.", "*.", "/.", "%.", "neg.", "abs.", "max.", "min."
  , "<.", ">.", "<=.", ">=.", "compare_float_total"
  , "to_float"
  -- The floating-point library: the host functions are total over every
  -- `Float`, including the infinities and NaN, and no result is an `Error`.
  , "sqrt", "cbrt", "pow", "exp", "log", "log2", "log10"
  , "sin", "cos", "tan", "asin", "acos", "atan", "atan2"
  , "not", "||", "&&", "^", "nor", "nand"
  -- Strings are flat: a `String` holds no cells, so forcing one never runs a
  -- program's computation.
  , "++", "length", "is_empty", "starts_with", "ends_with", "index_of"
  , "sub", "split", "trim", "upper", "lower", "contains", "replace"
  , "compare", "chars"
  -- Bytes are flat as well.  `split` and `to_array` build fresh cells of
  -- their own, and `length`/`slice`/... only read the buffer.
  , "length", "slice", "repeat", "to_array", "find"
  -- An array's length and emptiness do not depend on its elements; `empty`
  -- and `length` force the array value itself and nothing inside it.
  , "empty"
  -- `id` and `const` return an argument untouched, so they never force one.
  -- A call over a cell that may hold an effect takes the delayed form like any
  -- other call over such an argument.
  , "id", "const"
  -- Reading a C scalar into a Mårran `Int` or `Float` is total and flat.
  ] <> [ snd (cScalarConversionNames c) | (_, c) <- cScalarNames ]

-- | The natives the generator may call even though evaluating them can be
--   observed, because they reach further than a flat value:
--
--   - they report a failure: `/` and `%` and `assert` through the `Error`
--     effect, `quot`, `rem`, `to_int`, `floor`, `ceil`, `round`, `trunc`,
--     `ord`, `chr`, `head`, `tail`, `at`, `bytes_at` and `bytes_of_array`
--     through the same effect or a diagnostic, and `parse` through both;
--   - they hand an unevaluated cell on: `fst`, `snd`, `head`, `tail`, `at`,
--     `take`, `drop`, `prepend`, `append`, `concat` and `zip`, so a component
--     the interpreter still has not run would be forced early by whoever
--     receives it;
--   - they force a value they were given: `force`, `whnf`, `join`,
--     `bytes_concat`, `show`, `==`, `!=`, `===`, `!==`, so a cell of an
--     aggregate would run its computation early;
--   - they apply a function the program passed: `map`, `filter`, `any`, `all`,
--     `foldl`, `foldr`, `flip`, `compose`, `apply`, `curry`, `uncurry`, `try`.
--
--   A delayed position defers the whole application, and a strict position
--   refuses it, so the observation happens when the interpreter would make it.
impureNatives :: Set Text
impureNatives = Set.fromList $
  [ "/", "%", "quot", "rem", "to_int", "floor", "ceil", "round", "trunc"
  , "ord", "chr", "head", "tail", "at", "of_array"
  , "range", "range."
  , "parse", "try", "assert"
  , "fst", "snd", "take", "drop", "prepend", "append", "concat", "zip"
  , "force", "whnf", "join", "concat", "show", "==", "!=", "===", "!=="
  , "and", "or"
  , "map", "filter", "any", "all", "foldl", "foldr"
  , "flip", "compose", "apply", "curry", "uncurry"
  -- Converting a Mårran number to a C scalar can fail through `Error`.
  ] <> [ fst (cScalarConversionNames c) | (_, c) <- cScalarNames ]

-- | The operations of the built-in effects.  They are compiled as `PERFORM`
--   like an operation a unit declares: the machine asks the handler stack,
--   whose bottom frames are the built-in effect handlers, so no native table
--   entry is needed.  Deriving the set from 'Builtins' keeps a new operation
--   from silently staying outside the compiled subset.
effectNatives :: Set Text
effectNatives = Set.fromList
  [ Builtins.bName b
  | b <- Builtins.builtins
  , Builtins.Op _ <- [Builtins.bKind b]
  ]

-- | Native constants are values read without a call, not call targets.
constantNatives :: Set Text
constantNatives = Set.fromList
  [ Builtins.bName b
  | b <- Builtins.builtins
  , Builtins.Constant <- [Builtins.bKind b]
  ]

-- | The names the standard library offers that none of the three groups names.
--   Every builtin is pure, observable, or an operation, so this list is empty;
--   a test fails when a new name is added without a decision about how it
--   compiles, instead of leaving it silently to the interpreter.
unclassifiedNatives :: [Text]
unclassifiedNatives =
  [ Builtins.bName b
  | b <- Builtins.builtins
  , Builtins.bName b `Set.notMember` pureNatives
  , Builtins.bName b `Set.notMember` impureNatives
  , Builtins.bName b `Set.notMember` effectNatives
  , Builtins.bName b `Set.notMember` constantNatives
  ]

-- | The arguments a native leaves unevaluated.  A call in a forced position
--   reads the arguments its callee forces at the point of the call, but one
--   the callee may never look at has to stay a cell, exactly as the
--   interpreter keeps it: @const (noisy ()) 1@ must not run @noisy@.
lazyNativeArguments :: Map (Text, Text) [Int]
lazyNativeArguments = Map.fromList
  [ (("Functions", "id"), [0])
  , (("Functions", "const"), [0, 1])
  -- A short-circuit connective forces the second argument only when the
  -- first does not decide the result.
  , (("Booleans", "||"), [1]), (("Booleans", "&&"), [1])
  , (("Bytes", "empty"), [0])
  , (("Functions", "apply"), [1])
  , (("Functions", "flip"), [1, 2])
  , (("Functions", "compose"), [2])
  , (("Functions", "curry"), [1, 2])
  -- A higher-order native applies the function only when it has an element
  -- to apply it to: `map (make ()) []` never runs `make`.
  , (("Arrays", "map"), [0]), (("Arrays", "filter"), [0])
  , (("Arrays", "any"), [0]), (("Arrays", "all"), [0])
  , (("Arrays", "foldl"), [0, 1]), (("Arrays", "foldr"), [0, 1])
  , (("Arrays", "prepend"), [0]), (("Arrays", "append"), [0])
  , (("Error", "try"), [1])
  , (("Error", "assert"), [1])
  ]

-- | Whether a native forces the argument at that position.  Every native not
--   named in 'lazyNativeArguments' reads every argument it receives.
nativeForces :: (Text, Text) -> Int -> Bool
nativeForces key i = maybe True (notElem i) (Map.lookup key lazyNativeArguments)

-- | The built-in operations that force every argument.  A user-declared
--   operation may ignore one, so its arguments stay delayed; the built-in
--   ones have no such case.
forcingOperations :: Set (Text, Text)
forcingOperations = Set.fromList
  [ ("Output", "say"), ("Output", "sayn"), ("Output", "esay")
  , ("Output", "esayn"), ("Output", "trace"), ("Error", "error")
  ]

-- | Does the callee read this argument when it is applied?
forcesArgument :: CallTarget -> Int -> Bool
forcesArgument = \case
  TNative key NValue _ -> nativeForces key
  TIntCompare _ _ -> const True
  TNative key (NOperation _) _ ->
    const (Set.member key forcingOperations)
  _ -> const False

arityOf :: Types.Typ -> Maybe Int
arityOf = \case
  Types.TFunct (Types.Funct _ out _) -> (1 +) <$> arityOf out
  _ -> Just 0

floatConst :: Scientific -> FloatConst
floatConst f
  -- `Scientific` keeps the zeros a literal was written with: `1.0` is
  -- coefficient 10 at exponent -1.  The constant table is canonical only when
  -- the coefficient has no trailing zero, and the value is the same, so the
  -- normal form is what the archive stores.
  | coefficient g == 0 = FloatFinite 0 0
  | otherwise = FloatFinite (coefficient g) (base10Exponent g)
  where g = normalize f

-- | A call whose callee this unit cannot inspect: an operation, a native whose
--   evaluation can be observed, a declaration imported from another unit, or a
--   function value.  The last has no declared effect row the generator can
--   read, so it makes its caller impure: an eager copy of the call could
--   otherwise run an unseen operation at binding time.
impureTarget :: CallTarget -> Bool
impureTarget = \case
  TNative _ (NOperation _) _ -> True
  TNative (_, n) NValue _ -> Set.member n impureNatives
  TIntCompare _ _ -> False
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
      PlanVarBind _ e -> exprCall e
      PlanLetBind _ e -> exprCall e
      PlanRebind _ e -> exprCall e
      -- The write is observable, and the block may perform any call the
      -- interpreter would run when the new cell is forced.
      PlanPathRebind _ _ _ _ _ _ -> True
      -- A lazy snapshot runs its block on the first force, not now; the eager
      -- form evaluates its value where the binding stands.
      PlanImmBind _ _ plan -> exprCall (immExpr plan)
      PlanExprStat e -> exprCall e

exprCall :: PlanExpr -> Bool
exprCall = \case
  PEConst _ -> False
  PELoadGlobal _ _ -> False
  PELocal _ -> False
  PELocalVar _ -> False
  PEForkVar _ -> False
  PEValue _ -> False
  PECall _ _ args _ _ -> any exprCall args
  PEApply _ _ _ _ _ -> True
  PETypeApp _ e _ -> exprCall e
  PELambda pl -> hasValueCall pl.plBody
  PESelfLambda pl _ -> hasValueCall pl.plBody
  PESelfCell _ pl _ -> hasValueCall pl.plBody
  -- Building an operation value performs no effect; the lookup is the same one
  -- the interpreter makes where the name stands.
  PEOperationValue _ _ _ _ -> False
  PELet _ bound body _ -> exprCall bound || exprCall body
  PEHandle h ->
    hasValueCall (plBody (phBody h))
      || hasValueCall (plBody (phThen h))
      || any (hasValueCall . plBody . pcBlock) (phClauses h)
  PEIf c t f -> any exprCall [c, t, f]
  PEBlock block -> hasValueCall block
  PEArray es -> any exprCall es
  PEPair l r -> exprCall l || exprCall r
  PEConstruct _ es -> any exprCall es
  PEFieldGet _ _ e -> exprCall e
  PEMatch subject clauses ->
    let blockCalls :: PlanBlock -> Bool
        blockCalls (PlanBlock stats final) =
          any (\case
                 PlanBind _ e -> exprCall e
                 PlanVarBind _ e -> exprCall e
                 PlanLetBind _ e -> exprCall e
                 PlanRebind _ e -> exprCall e
                 PlanPathRebind _ _ _ _ _ _ -> True
                 PlanImmBind _ _ plan -> exprCall (immExpr plan)
                 PlanExprStat e -> exprCall e) stats
            || exprCall final
        clauseCalls :: PlanMatchClause -> Bool
        clauseCalls c = any exprCall c.pmcGuard || blockCalls c.pmcBody
    in exprCall subject || any clauseCalls clauses

targetsIn :: PlanBlock -> [CallTarget]
targetsIn (PlanBlock stats final) =
  concatMap statTargets stats <> exprTargets final
  where
    statTargets = \case
      PlanBind _ e -> exprTargets e
      PlanVarBind _ e -> exprTargets e
      PlanLetBind _ e -> exprTargets e
      PlanRebind _ e -> exprTargets e
      PlanPathRebind _ _ _ recv _ lam ->
        exprTargets recv <> exprTargets (PELambda lam)
      PlanImmBind _ _ plan -> exprTargets (immExpr plan)
      PlanExprStat e -> exprTargets e

-- | The declarations a block mentions as values.  They are not calls, so they
--   do not make the block impure, but their @NAT @ and @SYM @ entries still
--   have to reach the unit's tables.
valueTargetsIn :: PlanBlock -> [CallTarget]
valueTargetsIn (PlanBlock stats final) =
  concatMap statTargets stats <> localTargets final
  where
    statTargets = \case
      PlanBind _ e -> localTargets e
      PlanVarBind _ e -> localTargets e
      PlanLetBind _ e -> localTargets e
      PlanRebind _ e -> localTargets e
      PlanPathRebind _ _ _ recv _ lam ->
        localTargets recv <> localTargets (PELambda lam)
      PlanImmBind _ _ plan -> localTargets (immExpr plan)
      PlanExprStat e -> localTargets e
    localTargets = \case
      PEConst _ -> []
      PELoadGlobal _ (LocalGlobal _) -> []
      PELoadGlobal _ (ImportedGlobal key) -> [TImported key]
      PELocal _ -> []
      PELocalVar _ -> []
      PEForkVar _ -> []
      PEValue (ValueImport key) -> [TImported key]
      PEValue (ValueNative key arity) -> [TNative key NValue arity]
      PECall _ _ args _ _ -> concatMap localTargets args
      PEApply _ headExpr args _ _ ->
        concatMap localTargets (headExpr : args)
      PETypeApp _ e _ -> localTargets e
      PELambda pl -> valueTargetsIn pl.plBody
      PESelfLambda pl _ -> valueTargetsIn pl.plBody
      PESelfCell _ pl _ -> valueTargetsIn pl.plBody
      PEOperationValue _ key arity _ ->
        [TNative key (NOperation (fst key)) (fromIntegral arity)]
      PELet _ bound body _ ->
        localTargets bound <> localTargets body
      PEHandle h ->
        valueTargetsIn (plBody (phBody h))
          <> valueTargetsIn (plBody (phThen h))
          <> concatMap (valueTargetsIn . plBody . pcBlock) (phClauses h)
      PEIf c t f -> concatMap localTargets [c, t, f]
      PEBlock block -> valueTargetsIn block
      PEArray es -> concatMap localTargets es
      PEPair l r -> localTargets l <> localTargets r
      PEConstruct _ es -> concatMap localTargets es
      PEFieldGet _ _ e -> localTargets e
      PEMatch subject clauses ->
        localTargets subject
          <> concatMap (\c -> maybe [] localTargets c.pmcGuard
                               <> valueTargetsIn c.pmcBody) clauses

exprTargets :: PlanExpr -> [CallTarget]
exprTargets = \case
  PEConst _ -> []
  PELoadGlobal _ _ -> []
  PELocal _ -> []
  PELocalVar _ -> []
  PEForkVar _ -> []
  PEValue _ -> []
  PECall _ t args _ _ -> t : concatMap exprTargets args
  PEApply _ headExpr args _ _ ->
    concatMap exprTargets (headExpr : args)
  PETypeApp _ e _ -> exprTargets e
  PELambda pl -> targetsIn pl.plBody
  PESelfLambda pl _ -> targetsIn pl.plBody
  PESelfCell _ pl _ -> targetsIn pl.plBody
  PEOperationValue _ key arity _ ->
    [TNative key (NOperation (fst key)) (fromIntegral arity)]
  PELet _ bound body _ -> exprTargets bound <> exprTargets body
  PEHandle h ->
    targetsIn (plBody (phBody h))
      <> targetsIn (plBody (phThen h))
      <> concatMap (targetsIn . plBody . pcBlock) (phClauses h)
  PEIf c t f -> concatMap exprTargets [c, t, f]
  PEBlock block -> targetsIn block
  PEArray es -> concatMap exprTargets es
  PEPair l r -> exprTargets l <> exprTargets r
  PEConstruct _ es -> concatMap exprTargets es
  PEFieldGet _ _ e -> exprTargets e
  PEMatch subject clauses ->
    exprTargets subject
      <> concatMap (\c -> maybe [] exprTargets c.pmcGuard <> targetsIn c.pmcBody)
                   clauses

-- ---------------------------------------------------------------------------
-- Which functions can be compiled
-- ---------------------------------------------------------------------------

data Compilable = Compilable
  { cCompilable :: Set (Text, Text)
  , cPure       :: Set (Text, Text)
  } deriving (Eq, Show)

-- | The declarations of a unit that the machine can run, and the smaller set
--   it may run before the interpreter would.
--
--   Both are fixed points of the same step, but from opposite ends.  A
--   declaration is compilable together with its callees, so the iteration
--   starts from every declaration and drops the ones whose callees are not
--   admitted: a recursive group therefore keeps all its members, and a group
--   that reaches an undeclarable call loses all of them.
--
--   Purity is the other question.  A function is pure when nothing it calls
--   can be observed and when it is sure to produce a value, so a cyclic
--   declaration is never pure: the interpreter postpones a call in a delayed
--   position, and running a recursive body there could loop where the
--   interpreter would not.  The purity set therefore does not start from the
--   whole unit -- a cycle would keep itself in -- but excludes the cyclic
--   declarations explicitly and cascades to their callers.
compilableSet :: [PlanFun] -> Compilable
compilableSet plans = loop (Compilable allKeys allKeys)
  where
    byKey = Map.fromList [ (pfKey p, p) | p <- plans ]
    keys = Map.keys byKey
    allKeys = Set.fromList keys
    cyclic = cyclicKeys byKey keys
    loop old =
      let new = step old
      in if new == old then new else loop new

    step old = Compilable
      { cCompilable = Set.fromList
          [ k
          | k <- keys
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

    -- A call the compiler performs where the interpreter would too -- a
    -- forced position -- may always fall back to the interpreter's own
    -- binding, so any local callee is admitted there.  A call the interpreter
    -- would have delayed or that runs before the interpreter asks for it must
    -- have a pure callee: only a function with no observable effect can run
    -- early.  A pure function is always compilable.
    okEdge _ (_, Forced) = True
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
      PlanVarBind _ e -> exprEdges e
      PlanLetBind _ e -> exprEdges e
      PlanRebind _ e -> exprEdges e
      PlanPathRebind _ _ _ recv _ lam ->
        exprEdges recv <> exprEdges (PELambda lam)
      PlanImmBind _ _ plan -> exprEdges (immExpr plan)
      PlanExprStat e -> exprEdges e

exprEdges :: PlanExpr -> [(CallTarget, Forcedness, Deferred)]
exprEdges = \case
  PEConst _ -> []
  PELoadGlobal _ _ -> []
  PELocal _ -> []
  PELocalVar _ -> []
  PEForkVar _ -> []
  PEValue _ -> []
  PECall _ t args f d -> (t, f, d) : concatMap exprEdges args
  PEApply _ headExpr args _ _ ->
    concatMap exprEdges (headExpr : args)
  PETypeApp _ e _ -> exprEdges e
  PELambda pl -> targetsWithPos pl.plBody
  -- The body of a self lambda runs when it is called, so its calls take the
  -- positions the lambda body gives them, exactly like a plain lambda's.
  PESelfLambda pl _ -> targetsWithPos pl.plBody
  PESelfCell _ pl _ -> targetsWithPos pl.plBody
  PEOperationValue _ _ _ _ -> []
  PELet _ bound body _ -> exprEdges bound <> exprEdges body
  PEHandle h ->
    targetsWithPos (plBody (phBody h))
      <> targetsWithPos (plBody (phThen h))
      <> concatMap (targetsWithPos . plBody . pcBlock) (phClauses h)
  PEIf c t f -> concatMap exprEdges [c, t, f]
  PEBlock block -> targetsWithPos block
  PEArray es -> concatMap exprEdges es
  PEPair l r -> exprEdges l <> exprEdges r
  PEConstruct _ es -> concatMap exprEdges es
  PEFieldGet _ _ e -> exprEdges e
  PEMatch subject clauses ->
    exprEdges subject
      <> concatMap (\c -> maybe [] exprEdges c.pmcGuard
                            <> targetsWithPos c.pmcBody) clauses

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
  , cgArity     :: Int
  , cgNext      :: Int
  , cgNextLabel :: Int
  , cgItems     :: [GItem]     -- ^ reversed
  , cgCompiled  :: Set (Text, Text)
    -- | This unit's key, the name a fallback import uses.
  , cgOwnKey    :: Text
    -- | The span an instruction emitted right now reports.  A call sets it to
    --   the application's own span for as long as it emits; everything else
    --   leaves it alone, so nested calls keep their own positions.
  , cgSpan      :: Span
  }

emptyCG :: Text -> Set (Text, Text) -> Int -> CG
emptyCG ownKey compiled arity = CG
  { cgSlots = Map.empty
  , cgCaps = Map.empty
  , cgArity = arity
  , cgNext = arity
  , cgNextLabel = 0
  , cgItems = []
  , cgCompiled = compiled
  , cgOwnKey = ownKey
  , cgSpan = noSpan
  }

emit :: GItem -> CG -> CG
emit item cg = cg { cgItems = item : cg.cgItems }

emitOp :: Opcode -> [GOperand] -> CG -> CG
emitOp op = emitOpF 0 op

emitOpF :: Word16 -> Opcode -> [GOperand] -> CG -> CG
emitOpF flags op ops cg = emit (GOp cg.cgSpan flags op ops) cg

-- | Generate something under a source position.  The position is the
--   instruction's, not the whole subtree's: a nested call sets its own and
--   restores this one when it is done.
withSpan :: Span -> (CG -> Either Text CG) -> CG -> Either Text CG
withSpan sp action cg = do
  cg' <- action cg { cgSpan = sp }
  pure cg' { cgSpan = cg.cgSpan }

newLabel :: CG -> (Int, CG)
newLabel cg = (cg.cgNextLabel, cg { cgNextLabel = cg.cgNextLabel + 1 })

-- | The frame slot a captured cell already occupies: a local slot is itself,
--   and a capture of the current block follows the block's parameters.
captureSlot :: Text -> CG -> Either Text Word32
captureSlot name cg = case Map.lookup name cg.cgSlots of
  Just i -> Right (fromIntegral i)
  Nothing -> case Map.lookup name cg.cgCaps of
    Just i -> Right (fromIntegral (cg.cgArity + i))
    Nothing -> Left ("no slot or capture for " <> name)

bindSlot :: Text -> CG -> (Int, CG)
bindSlot name cg =
  let i = cg.cgNext
  in (i, cg { cgNext = i + 1
            , cgSlots = Map.insert name i cg.cgSlots })

-- | Generate a zero-argument block for a @module val@ initializer.
genGlobal :: Text -> Set (Text, Text) -> PlanGlobal -> Either Text GBlock
genGlobal ownKey compiled pg = do
  let cg0 = emptyCG ownKey compiled 0
  cg <- genTail (PlanBlock [] (pgExpr pg)) cg0
  pure GBlock
    { gbKey = pgBlockKey pg
    , gbName = snd (pgGlobalKey pg)
    , gbArity = 0
    , gbFreeVars = 0
    , gbSlots = cg.cgNext
    , gbItems = reverse cg.cgItems
    }

genFun :: Text -> Set (Text, Text) -> PlanFun -> Either Text GBlock
genFun ownKey compiled pf = do
  let fd = pf.pfDecl
      -- A type-directed function consumes one representation per hidden type
      -- parameter before its first value argument, so those leading slots are
      -- part of the block's arity and of its frame.
      params = IR.fHiddenTypes fd <> map fst (IR.fArgs fd)
      cg0 = (emptyCG ownKey compiled (length params))
        { cgSlots = Map.fromList (zip params [0 ..]) }
  cg <- genTail (pf.pfBody) cg0
  pure GBlock
    { gbKey = pf.pfKey
    , gbName = snd pf.pfKey
    , gbArity = length params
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

numberGlobal :: (Int, [PlanGlobal], [PlanLambda]) -> PlanGlobal
             -> (Int, [PlanGlobal], [PlanLambda])
numberGlobal (n, globals', lams) pg =
  let (expr', lams', n') = numberExpr (pgModuleKey pg) n (pgExpr pg)
  in (n', globals' <> [pg { pgExpr = expr' }], lams <> lams')

lambdaBlockName :: Int -> Text
lambdaBlockName n = "<lambda>" <> T.pack (show n)

-- | Give one lambda-shaped block its key and number the lambdas inside it.
numberLambda ::
     Text -> Int -> PlanLambda
  -> (PlanLambda, [PlanLambda], Int)
numberLambda modKey n pl =
  let key = (modKey, lambdaBlockName n)
      (body', inner, n') = numberBlock modKey (n + 1) (plBody pl)
  in (pl { plKey = key, plBody = body' }, pl { plKey = key, plBody = body' } : inner, n')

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
      PlanVarBind name e ->
        let (e', ls', n') = numberExpr modKey n e
        in (ss <> [PlanVarBind name e'], ls <> ls', n')
      PlanLetBind name e ->
        let (e', ls', n') = numberExpr modKey n e
        in (ss <> [PlanLetBind name e'], ls <> ls', n')
      PlanRebind name e ->
        let (e', ls', n') = numberExpr modKey n e
        in (ss <> [PlanRebind name e'], ls <> ls', n')
      PlanPathRebind sp name baseVar recv path lam ->
        let (recv', ls1, n1) = numberExpr modKey n recv
            (lam', ls2, n2) = numberLambda modKey n1 lam
        in (ss <> [PlanPathRebind sp name baseVar recv' path lam']
             , ls <> ls1 <> ls2, n2)
      PlanImmBind sp name plan -> case plan of
        ImmLazy lam ->
          let (lam', ls', n') = numberLambda modKey n lam
          in (ss <> [PlanImmBind sp name (ImmLazy lam')], ls <> ls', n')
        ImmEager e ->
          let (e', ls', n') = numberExpr modKey n e
          in (ss <> [PlanImmBind sp name (ImmEager e')], ls <> ls', n')
      PlanExprStat e ->
        let (e', ls', n') = numberExpr modKey n e
        in (ss <> [PlanExprStat e'], ls <> ls', n')

numberExpr :: Text -> Int -> PlanExpr -> (PlanExpr, [PlanLambda], Int)
numberExpr modKey n = \case
  PEConst c -> (PEConst c, [], n)
  PELoadGlobal sp ref -> (PELoadGlobal sp ref, [], n)
  PELocal name -> (PELocal name, [], n)
  PELocalVar name -> (PELocalVar name, [], n)
  PEForkVar name -> (PEForkVar name, [], n)
  PEValue ref -> (PEValue ref, [], n)
  PECall sp target args ctx form ->
    let (args', lams, n') = numberExprs modKey n args
    in (PECall sp target args' ctx form, lams, n')
  PEApply sp headExpr args ctx form ->
    let (head', lams, n1) = numberExpr modKey n headExpr
        (args', lams', n2) = numberExprs modKey n1 args
    in (PEApply sp head' args' ctx form, lams <> lams', n2)
  PETypeApp sp e texts ->
    let (e', lams, n') = numberExpr modKey n e
    in (PETypeApp sp e' texts, lams, n')
  PELambda pl ->
    let (pl', lams, n') = numberLambda modKey n pl
    in (PELambda pl', lams, n')
  -- A recursive lambda is a block like any other; the self name is one of its
  -- captures, so numbering the captures does not change what it closes over.
  PESelfLambda pl i ->
    let (pl', lams, n') = numberLambda modKey n pl
    in (PESelfLambda pl' i, lams, n')
  PESelfCell sp pl i ->
    let (pl', lams, n') = numberLambda modKey n pl
    in (PESelfCell sp pl' i, lams, n')
  PEOperationValue sp key arity scope -> (PEOperationValue sp key arity scope, [], n)
  PELet pat bound body d ->
    let (bound', l1, n1) = numberExpr modKey n bound
        (body', l2, n2) = numberExpr modKey n1 body
    in (PELet pat bound' body' d, l1 <> l2, n2)
  PEHandle h ->
    let (body', ls0, n0) = numberLambda modKey n (phBody h)
        step (cs, ls, k) c =
          let (b', ls', k') = numberLambda modKey k (pcBlock c)
          in (cs <> [c { pcBlock = b' }], ls <> ls', k')
        (clauses', ls1, n1) = foldl step ([], ls0, n0) (phClauses h)
        (then', ls2, n2) = numberLambda modKey n1 (phThen h)
    in (PEHandle h { phBody = body', phClauses = clauses', phThen = then' }
       , ls1 <> ls2, n2)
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
  PEFieldGet i m e ->
    let (e', lams, n') = numberExpr modKey n e
    in (PEFieldGet i m e', lams, n')
  PEMatch subject clauses ->
    let (subject', lams0, n0) = numberExpr modKey n subject
        step (cs, ls, k) c =
          let (guard', ls1, k1) = case c.pmcGuard of
                Nothing -> (Nothing, ls, k)
                Just g -> let (g', l', k') = numberExpr modKey k g
                          in (Just g', l', k')
              (body', ls2, k2) = numberBlock modKey k1 c.pmcBody
          in (cs <> [c { pmcGuard = guard', pmcBody = body' }], ls1 <> ls2, k2)
        (clauses', lams, n') = foldl step ([], lams0, n0) clauses
    in (PEMatch subject' clauses', lams, n')

numberExprs :: Text -> Int -> [PlanExpr] -> ([PlanExpr], [PlanLambda], Int)
numberExprs modKey n0 = foldl step ([], [], n0)
  where
    step (es, ls, n) e =
      let (e', ls', n') = numberExpr modKey n e
      in (es <> [e'], ls <> ls', n')

-- | A lambda is a block of its own.  Its frame holds the parameter first, then
--   the captured cells, so a variable read is either a local slot or a capture
--   operand; the captured names are bound in the block by 'cgCaps'.
genLambda :: Text -> Set (Text, Text) -> PlanLambda -> Either Text GBlock
genLambda ownKey compiled pl = do
  let arity = length pl.plArgs
      cg0 = (emptyCG ownKey compiled arity)
        { cgSlots = Map.fromList (zip pl.plArgs [0 ..])
        , cgCaps = Map.fromList (zip pl.plCaps [0 ..])
        , cgNext = arity + length pl.plCaps
        }
  cg <- genTail pl.plBody cg0
  pure GBlock
    { gbKey = pl.plKey
    -- A lambda has no name, and the interpreter prints one as `<lambda>`.
    -- The key keeps the number that tells two blocks apart; the name the
    -- archive carries is what a printed closure reads.
    , gbName = "<lambda>"
    , gbArity = arity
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
genTail = genTailBlock

-- | A block that ends a function or a branch of one.  Its statements run in
--   order, and its last expression is the tail position every syntactic tail
--   of the language funnels into: a call there becomes @TAILCALL@, so the
--   callee replaces the frame instead of growing the stack, as the
--   interpreter's own tail calls do (Q7 c).
genTailBlock :: PlanBlock -> CG -> Either Text CG
genTailBlock (PlanBlock stats final) cg0 = do
  let saved = cg0.cgSlots
  cg1 <- foldM genStat cg0 stats
  cg2 <- genTailExpr final cg1
  -- The block's own bindings end with it, as they do for a block generated as
  -- a value; the slots themselves stay counted, because the frame has to hold
  -- them.
  pure cg2 { cgSlots = saved }

genStat :: CG -> PlanStat -> Either Text CG
genStat cg = \case
  PlanBind name rhs -> do
    cg' <- genExpr rhs cg
    let (slot, cg'') = bindSlot name cg'
    -- The interpreter gives a @val@ a thunk cell of its own, and `===`
    -- compares cells: a binding that stored the right-hand side's cell
    -- directly would make `val y = x` answer true for `=== x y`.
    pure (emitOp OpStoreLocal [OWord (fromIntegral slot)]
            (emitOp OpFresh [] cg''))
  -- A mutable binding's cell is its own as well, and creating it is the
  -- @EvCreate@ the interpreter logs, which is what @FRESHVAR@ says.
  PlanVarBind name rhs -> do
    cg' <- genExpr rhs cg
    let (slot, cg'') = bindSlot name cg'
    pure (emitOp OpStoreLocal [OWord (fromIntegral slot)]
            (emitOp OpFreshVar [] cg''))
  -- A recursive binding's own cell is the one the closure captures, so it is
  -- stored as the machine made it; a fresh cell in front would mean the
  -- self-call reads a different binding than an outside call.
  PlanLetBind name rhs -> do
    cg' <- genExpr rhs cg
    let (slot, cg'') = bindSlot name cg'
    pure (emitOp OpStoreLocal [OWord (fromIntegral slot)] cg'')
  -- An assignment points the binding's box at the cell its right-hand side
  -- made, which leaves the old cell to the aliases that already hold it,
  -- exactly as the interpreter redirects the environment binding.  The box
  -- stays where it is, so a closure that captured it sees the assignment.
  -- @STOREVAR@ is the @EvRebind@ the interpreter logs.
  PlanRebind name rhs -> genExpr rhs cg >>= storeVar name
  -- @r@a@b := e@.  The stack carries the receiver, the base name and the path
  -- (as string cells, so the machine can walk the record by name), and the
  -- right-hand side as a block.  @FIELDSET@ pops the block, walks the path,
  -- builds the old spine for it, and writes the field's new cell.  A write is
  -- a statement, so the instruction leaves nothing on the stack.
  PlanPathRebind sp name baseVar recv path lam -> do
    cg1 <- genExpr recv cg
    cg2 <- foldM (\c s -> pure (emitOp OpConst [OConst (GString s)] c)) cg1
            (name : path)
    cg3 <- genExpr (PELambda lam) cg2
    -- The statement's position is on the write itself: a field the snapshot
    -- froze is refused here, and the interpreter reports that at the statement.
    withSpan sp (\cg' -> pure (emitOp OpFieldSet
      [ OWord (fromIntegral (length path))
      , OWord (if baseVar then 1 else 0) ] cg')) cg3
  -- A snapshot: the lazy form freezes the captured cells and hands out the
  -- deferred call; the eager form copies the value the right-hand side made.
  -- Either way the binding's cell is the snapshot itself.
  PlanImmBind sp name plan -> do
    cg1 <- case plan of
      ImmLazy lam -> do
        cg0 <- foldM (\c n -> loadVar n c) cg lam.plCaps
        -- The position is on the `FREEZE` itself: freezing a capture the
        -- snapshot cannot take (a `resume` continuation) is reported there,
        -- and the deferred call remembers the same position.
        withSpan sp (\cg' -> pure (emitOp OpFreeze
          [ OBlock lam.plKey
          , OWord (fromIntegral (length lam.plCaps)) ] cg')) cg0
      ImmEager rhs -> do
        cg0 <- genExpr rhs cg
        withSpan sp (\cg' -> pure
          (emitOpF 2 OpFreeze [OWord 0, OWord 0] cg')) cg0
    let (slot, cg2) = bindSlot name cg1
    pure (emitOp OpStoreLocal [OWord (fromIntegral slot)] cg2)
  PlanExprStat e -> do
    cg' <- genExpr e cg
    pure (emitOp OpPop [] cg')

genTailExpr :: PlanExpr -> CG -> Either Text CG
genTailExpr expr cg = case expr of
  PECall sp t args _ctx deferred
    | callable t -> withSpan sp (genCall True t args deferred) cg
  PEApply sp headExpr args _ctx deferred ->
    withSpan sp (genValueCall True headExpr args deferred) cg
  PEBlock block -> genTailBlock block cg
  -- Both branches are tail positions of the @if@, so a call in either one is
  -- the caller's last act and replaces its frame.  Nothing follows the
  -- branches: each one returns.
  PEIf c t f -> do
    cg1 <- genExpr c cg
    let (elseL, cg2) = newLabel cg1
    cg3 <- genTailExpr t (emitOp OpJumpIfNot [OLabel elseL] cg2)
    genTailExpr f (emit (GLabel elseL) cg3)
  -- The accepted clause's body is the match's value, so in a tail position it
  -- is a tail position of the function as well.
  PEMatch subject clauses -> genMatch True subject clauses cg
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
      TIntCompare _ _ -> False

genExpr :: PlanExpr -> CG -> Either Text CG
genExpr = \case
  PEConst c -> \cg -> pure (emitOp OpConst [OConst c] cg)
  PELoadGlobal _ ref -> \cg -> pure (emitOp OpLoadGlobal
    [ case ref of
        LocalGlobal key -> OGlobal key
        ImportedGlobal key -> OImport key ] cg)
  PELocal n -> loadVar n
  PELocalVar n -> loadVarVar n
  PEForkVar n -> forkVar n
  PEValue (ValueImport key) -> \cg ->
    pure (emitOpF closureValueFlag OpClosure [OImport key, OWord 0] cg)
  PEValue (ValueNative key _) -> \cg ->
    pure (emitOp OpNativeValue [ONative key] cg)
  PECall sp t args _ctx deferred -> \cg ->
    withSpan sp (genCall False t args deferred) cg
  PEApply sp headExpr args _ctx deferred -> \cg ->
    withSpan sp (genValueCall False headExpr args deferred) cg
  PELambda pl -> \cg0 -> do
    cg1 <- foldM (\cg n -> loadVar n cg) cg0 pl.plCaps
    pure (emitOp OpClosure
      [OBlock pl.plKey, OWord (fromIntegral (length pl.plCaps))] cg1)
  PESelfLambda pl idx -> \cg0 -> do
    -- Every other capture is loaded as usual; the machine makes the cell this
    -- lambda binds and puts it where the lambda reads its own name, so the
    -- self-call and an outside call see one binding.
    cg1 <- foldM (\cg n -> loadVar n cg) cg0
      [ n | (i, n) <- zip [0 ..] pl.plCaps, i /= idx ]
    pure (emitOp OpSelfClosure
      [ OBlock pl.plKey
      , OWord (fromIntegral (length pl.plCaps - 1))
      , OWord (fromIntegral idx) ] cg1)
  PEOperationValue sp key _ scope -> \cg ->
    withSpan sp (\cg' -> pure (emitOpF (operationScopeFlag scope)
      OpOperationValue [OEffect key] cg')) cg
  PESelfCell sp pl idx -> \cg0 -> withSpan sp (\cg0' -> do
    -- The same knot, tied to a delayed call instead of a closure: the cell is
    -- in the capture vector, so the block reads it as the binding's value.
    cg1 <- foldM (\cg n -> loadVar n cg) cg0'
      [ n | (i, n) <- zip [0 ..] pl.plCaps, i /= idx ]
    pure (emitOpF selfCellFlag OpSelfClosure
      [ OBlock pl.plKey
      , OWord (fromIntegral (length pl.plCaps - 1))
      , OWord (fromIntegral idx) ] cg1)) cg0
  PELet pat bound body _ -> genLet pat bound body
  PEHandle h -> \cg0 -> do
    -- All components name the same capture list, so one vector is built here
    -- and stored in the handler entry.  A capture is a cell in a slot of the
    -- installing frame or in its own capture vector; the entries are
    -- @(0, slot)@, the schema's address of a frame slot.
    slots <- mapM (`captureSlot` cg0) (plCaps (phBody h))
    let handler = GHandler
          { ghBodyKey = plKey (phBody h)
          , ghEffect = phEffect h
          , ghThen = plKey (phThen h)
          , ghCaptures = slots
          , ghClauses =
              [ GHandlerClause
                  { ghcOperation = pcOperation c
                  , ghcArity = pcArity c
                  , ghcBlock = plKey (pcBlock c)
                  , ghcFlags = if pcResume c then 1 else 0
                  }
              | c <- phClauses h ]
          }
    -- In a delayed position the instruction allocates a cell instead of
    -- installing the handler: the body and its clauses then run when the
    -- value is forced, as the interpreter's thunk does.
    pure (emitOpF (if phDeferred h then 1 else 0) OpHandle
      [ OHandler (plKey (phBody h))
      , OBlock (plKey (phBody h))
      , OCont
      ] (emit (GHandlerDef handler) cg0))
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
  PEFieldGet i m e -> \cg0 -> do
    cg1 <- genExpr e cg0
    pure (emitOp OpFieldGet
      [OWord (fromIntegral i), OWord (fromIntegral (mutabilityByte m))] cg1)
  PETypeApp _ e texts -> \cg0 -> do
    cg1 <- genExpr e cg0
    pure (emitOp OpTypeApp [OTypeArgs texts] cg1)
  PEMatch subject clauses -> genMatch False subject clauses

-- | Compile a @let@.  The right-hand side is evaluated where the @let@
--   stands and the name binds its cell itself, as the interpreter's `let`
--   does; no fresh cell is made.  A pattern that destructures its subject
--   forces that subject first.  The bindings end with the body.
genLet :: PlanLetPattern -> PlanExpr -> PlanExpr -> CG -> Either Text CG
genLet pat bound body cg0 = do
  let saved = cg0.cgSlots
  cg1 <- genExpr bound cg0
  cg2 <- destructure pat cg1
  cg3 <- genExpr body cg2
  pure cg3 { cgSlots = saved }
  where
    destructure :: PlanLetPattern -> CG -> Either Text CG
    destructure p cg = case p of
      PLPName m n ->
        let (slot, cg') = bindSlot n cg
            -- A record pattern's `var` name keeps the cell the record holds:
            -- the box stands in front of that cell, so a read is the counted
            -- read and an assignment moves the box.  The cell already exists,
            -- so this is not the `EvCreate` a `var` statement logs.  The box
            -- is made before the slot stores it.
            cg'' = case m of
              Types.Var -> emitOpF quietBoxFlag OpFreshVar [] cg'
              _ -> cg'
        in pure (emitOp OpStoreLocal [OWord (fromIntegral slot)] cg'')
      -- A wildcard keeps the cell without forcing it: the interpreter reads
      -- the address and matches nothing, so a component that is still a thunk
      -- does not run.  The slot is never read; it only keeps the value off the
      -- operand stack.
      PLPWild ->
        let (slot, cg') = freshSlot cg
        in pure (emitOp OpStoreLocal [OWord (fromIntegral slot)] cg')
      PLPPair l r -> do
        -- The subject stays the cell the right-hand side left; the component
        -- reads force it, which is the one force the interpreter makes before
        -- matching a destructuring pattern.
        let (slot, cg') = freshSlot cg
            cg'' = emitOp OpStoreLocal [OWord (fromIntegral slot)] cg'
        cgL <- component cg'' slot 0 l
        component cgL slot 1 r
      PLPRecord fields -> do
        -- The interpreter forces the record once before it looks at any
        -- field; `FIELDGET` would force it anyway, but doing it here keeps the
        -- order even when the first field is a wildcard.
        let (slot, cg') = freshSlot cg
            cg'' = emitOp OpStoreLocal [OWord (fromIntegral slot)]
                     (emitOp OpForce [] cg')
        foldM (field slot) cg'' fields
    -- A component leaves its own cell on the stack, and the nested pattern
    -- consumes it: a name stores that cell, a pair destructures it again, and
    -- a wildcard drops it unforced.
    component :: CG -> Int -> Int -> PlanLetPattern -> Either Text CG
    component cg slot i p =
      destructure p (emitOp OpPairGet [OWord (fromIntegral i)]
        (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg))
    -- A pattern reads a field without counting a read, even when the field
    -- is `var`: the interpreter's @matchPattern@ takes the cell directly, so
    -- the second operand is 0.  The name then binds the cell the field
    -- already has, which is still what the pattern promises.
    field :: Int -> CG -> (Int, PlanLetPattern) -> Either Text CG
    field slot cg (i, p) =
      destructure p (emitOp OpFieldGet [OWord (fromIntegral i), OWord 0]
        (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg))

-- | A slot that holds a pattern's intermediate value.  It has no name: the
--   only reader is the test of the nested pattern, which is generated right
--   after the cell is stored.
freshSlot :: CG -> (Int, CG)
freshSlot cg = (cg.cgNext, cg { cgNext = cg.cgNext + 1 })

-- | Compile a @match@ into tests and jumps.
--
--   The subject is stored once, in a slot of its own, and every test reloads
--   it, so the operand stack stays empty between a test and the branch it
--   guards.  Each clause's bindings are slots allocated before any of its
--   alternatives is generated: the alternatives of one clause bind the same
--   names, so whichever accepts the subject fills the slots the body reads.
--   A test jumps to the clause's failure label instead of allocating a
--   Boolean, and a failing clause falls through to the next one.
--
--   The checker proves the clause set total, so the fall-through of the last
--   clause is unreachable; it ends at the match's own label, which is where
--   the accepted clause's value is left on the stack.
--
--   'tailPos' says whether the match is the last thing its function does.  A
--   clause body is then generated as a tail block, so a recursive call in the
--   accepting clause -- the whole point of a recursive match -- replaces the
--   frame instead of stacking one more, and the body returns for itself.
genMatch :: Bool -> PlanExpr -> [PlanMatchClause] -> CG -> Either Text CG
genMatch tailPos subject clauses cg0 = do
  let saved = cg0.cgSlots
  cg1 <- genExpr subject cg0
  let (subjectSlot, cg2) = freshSlot cg1
      cg3 = emitOp OpStoreLocal [OWord (fromIntegral subjectSlot)]
              (emitOp OpForce [] cg2)
      (endL, cg4) = newLabel cg3
  cg5 <- foldM (genMatchClause tailPos subjectSlot endL) cg4 clauses
  -- Nothing reaches the match's end: the checker proves the clause set total,
  -- so the failure of the last clause is impossible.  A tail match still ends
  -- in a RETURN, which fails on the empty stack such a path would leave; the
  -- fall-through of the last clause must not run into the next block.
  let cg6 | tailPos = emitOp OpReturn [] (emit (GLabel endL) cg5)
          | otherwise = emit (GLabel endL) cg5
  pure cg6 { cgSlots = saved }

genMatchClause :: Bool -> Int -> Int -> CG -> PlanMatchClause -> Either Text CG
genMatchClause tailPos subjectSlot endL cg0 clause = do
  let names = nub (concatMap (patternNames . paPattern) clause.pmcAlternatives)
      cg1 = foldl (\cg n -> snd (bindSlot n cg)) cg0 names
      (bodyL, cg2) = newLabel cg1
      (nextL, cg3) = newLabel cg2
  -- The clause's body is emitted in the middle of the alternative chain, so
  -- every alternative jumps over it to @bodyL@ and a failure falls into the
  -- next alternative or, at the end, into the next clause.
  cg4 <- genAlternatives subjectSlot bodyL nextL clause.pmcAlternatives cg3
  let cg5 = emit (GLabel bodyL) cg4
  cg6 <- case clause.pmcGuard of
    Nothing -> pure cg5
    Just guard -> do
      cgG <- genExpr guard cg5
      pure (emitOp OpJumpIfNot [OLabel nextL] cgG)
  cg7 <- if tailPos
    then genTailBlock clause.pmcBody cg6
    else genExpr (PEBlock clause.pmcBody) cg6
  pure $ emit (GLabel nextL)
    (if tailPos then cg7 else emitOp OpJump [OLabel endL] cg7)

-- | The written patterns of one clause, in order.  Every alternative but the
--   last has a failure label of its own, placed after the jump into the body;
--   the last one jumps straight to the clause's failure label.
genAlternatives ::
     Int -> Int -> Int -> [PlanAlternative] -> CG -> Either Text CG
genAlternatives subjectSlot bodyL nextL = go
  where
    go [] cg = pure cg
    go [alt] cg = genAlternative subjectSlot bodyL nextL alt cg
    go (alt : rest) cg = do
      let (failL, cg1) = newLabel cg
      cg2 <- genAlternative subjectSlot bodyL failL alt cg1
      go rest (emit (GLabel failL) cg2)

genAlternative :: Int -> Int -> Int -> PlanAlternative -> CG -> Either Text CG
genAlternative subjectSlot bodyL failL alt cg0 = do
  let cg1 = emitOp OpMatch [OPattern (paKind alt, paText alt)] cg0
  cg2 <- genPattern cg1 subjectSlot (paPattern alt) failL
  pure (emitOp OpJump [OLabel bodyL] cg2)

-- | The tests of one pattern.  A test reads the cell the enclosing position
--   left in @slot@ and jumps to the failure label when the subject does not
--   fit; a binding stores the cell itself, so the body reads the same value
--   the interpreter's clause environment holds.
genPattern :: CG -> Int -> PlanPattern -> Int -> Either Text CG
genPattern cg0 slot0 pat0 failL = go cg0 slot0 pat0
  where
    -- @slot@ is where the enclosing position left the cell this pattern
    -- tests.  A nested pattern is handed the fresh slot its parent stored the
    -- field or component in, so the tests descend the value, not the clause's
    -- subject.
    go cg slot pat = case pat of
      PPWild -> pure cg
      PPName n _ -> store cg slot n
      PPAs p n _ -> store cg slot n >>= \cg' -> go cg' slot p
      PPConst k -> pure (emitOp OpTestConst [OConst k, OLabel failL]
                           (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg))
      PPCon name arity ps -> do
        let c1 = emitOp OpCase
                   [ OConst (GString name)
                   , OWord (fromIntegral arity)
                   , OLabel failL ]
                   (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg)
        foldM (\c (i, (m, p)) -> case m of
                  Types.Var -> descendVar c slot i p
                  _ -> descend c slot OpCaseField i p)
              c1 (zip [0 ..] ps)
      PPArray ps tailP -> do
        let arity = length ps
            exact = maybe 0 (const 1) tailP
            c1 = emitOp OpArrayTest
                   [ OWord (fromIntegral arity)
                   , OWord exact
                   , OLabel failL ]
                   (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg)
        c2 <- foldM (\c (i, p) -> descend c slot OpArrayField i p)
                    c1 (zip [0 ..] ps)
        case tailP of
          Nothing -> pure c2
          Just t -> descend c2 slot OpArrayRest arity t
      PPTuple l r -> do
        c1 <- descend cg slot OpPairGet 0 l
        descend c1 slot OpPairGet 1 r
      PPRecord fs _ ->
        foldM (\c (i, m, p) -> case m of
                  Types.Var -> descendRecordVar c slot i p
                  _ -> descendRecordField c slot i m p)
              cg fs

    store cg slot n = case Map.lookup n cg.cgSlots of
      Nothing -> Left ("no slot for the pattern binding " <> n)
      Just i -> pure (emitOp OpStoreLocal [OWord (fromIntegral i)]
                        (emitOp OpLoadLocal [OWord (fromIntegral slot)] cg))

    descend cg slot op i pat = descendF 0 cg slot op i pat

    descendF flags cg slot op i pat = do
      let (tmp, c1) = freshSlot cg
          c2 = emitOp OpStoreLocal [OWord (fromIntegral tmp)]
                 (emitOpF flags op [OWord (fromIntegral i)]
                   (emitOp OpLoadLocal [OWord (fromIntegral slot)] c1))
      go c2 tmp pat

    -- A `var` field's entry is its box cell.  A binder that names the field
    -- stores the box itself, so reading and assigning it go through LOADVAR
    -- and STOREVAR and update the field; a pattern that inspects the field
    -- first reads the box (LOADVAR counts the Read) and checks the target.
    descendVar cg slot i pat = do
      let (tmp, c1) = freshSlot cg
          c2 = emitOp OpStoreLocal [OWord (fromIntegral tmp)]
                 (emitOp OpCaseField [OWord (fromIntegral i)]
                   (emitOp OpLoadLocal [OWord (fromIntegral slot)] c1))
      goVarField c2 tmp pat

    -- A record pattern field: `FIELDGET` pushes the field cell, or with flag
    -- bit 1 a linked box for a `var` field binder.
    descendRecordField cg slot i m pat = do
      let (tmp, c1) = freshSlot cg
          c2 = emitOp OpStoreLocal [OWord (fromIntegral tmp)]
                 (emitOp OpFieldGet [OWord (fromIntegral i), OWord (fromIntegral (mutabilityByte m))]
                   (emitOp OpLoadLocal [OWord (fromIntegral slot)] c1))
      go c2 tmp pat

    descendRecordVar cg slot i pat = do
      let (tmp, c1) = freshSlot cg
          c2 = emitOp OpStoreLocal [OWord (fromIntegral tmp)]
                 (emitOpF 2 OpFieldGet [OWord (fromIntegral i), OWord 1]
                   (emitOp OpLoadLocal [OWord (fromIntegral slot)] c1))
      goVarField c2 tmp pat

    goVarField cg slot pat = case pat of
      PPWild -> pure cg
      PPName n m
        | m == Types.Var -> store cg slot n
        | otherwise -> do
            (cg', tmp) <- unwrapBox cg slot
            store cg' tmp n
      PPAs p n m
        | m == Types.Var -> store cg slot n >>= \cg' -> goVarField cg' slot p
        | otherwise -> do
            (cg', tmp) <- unwrapBox cg slot
            cg'' <- store cg' tmp n
            go cg'' tmp p
      _ -> do
        (cg', tmp) <- unwrapBox cg slot
        go cg' tmp pat

    unwrapBox cg slot = do
      let (tmp, c1) = freshSlot cg
          c2 = emitOp OpStoreLocal [OWord (fromIntegral tmp)]
                 (emitOp OpLoadVar [OWord (fromIntegral slot)] c1)
      pure (c2, tmp)

-- | Load a name from the block being generated: a local slot shadows a
--   capture of the same name, which is how a parameter or a binding inside a
--   lambda hides the outer cell.  A mutable binding takes @LOADVAR@, which
--   logs the read the interpreter's environment lookup logs.
loadVar :: Text -> CG -> Either Text CG
loadVar name cg
  | Just i <- Map.lookup name cg.cgSlots =
      pure (emitOp OpLoadLocal [OWord (fromIntegral i)] cg)
  | Just i <- Map.lookup name cg.cgCaps =
      pure (emitOp OpLoadCap [OWord 0, OWord (fromIntegral i)] cg)
  | otherwise = Left ("no slot or capture for " <> name)

-- | A read of a mutable binding, which the machine counts.  The cell a slot or
--   a capture holds is the binding's box, and the machine pushes the cell the
--   box names.
loadVarVar :: Text -> CG -> Either Text CG
loadVarVar name cg
  | Just i <- Map.lookup name cg.cgSlots =
      pure (emitOp OpLoadVar [OWord (fromIntegral i)] cg)
  | Just i <- Map.lookup name cg.cgCaps =
      pure (emitOp OpLoadCapVar [OWord 0, OWord (fromIntegral i)] cg)
  | otherwise = Left ("no slot or capture for " <> name)

-- | Give a mutable binding a new cell.  The box stays in the slot or in the
--   capture vector, so every holder of it follows the assignment.
storeVar :: Text -> CG -> Either Text CG
storeVar name cg
  | Just i <- Map.lookup name cg.cgSlots =
      pure (emitOp OpStoreVar [OWord (fromIntegral i)] cg)
  | Just i <- Map.lookup name cg.cgCaps =
      pure (emitOp OpStoreCapVar [OWord 0, OWord (fromIntegral i)] cg)
  | otherwise = Left ("no slot or capture for " <> name)

-- | A copy of a mutable binding's box, which the machine fills as a block
--   parameter: the block then reads the cell the binding held when the copy
--   was made, whatever the binding does afterwards.
forkVar :: Text -> CG -> Either Text CG
forkVar name cg
  | Just i <- Map.lookup name cg.cgSlots =
      pure (emitOp OpForkVar [OWord (fromIntegral i)] cg)
  | Just i <- Map.lookup name cg.cgCaps =
      pure (emitOp OpForkCapVar [OWord 0, OWord (fromIntegral i)] cg)
  | otherwise = Left ("no slot or capture for " <> name)

-- | A polymorphic comparison whose instantiated call type is
--   @Int -> Int -> Boolean@.  Only @Conv::==@ and @Conv::!=@ have a fused
--   instruction; other element types stay on the generic native call.
comparisonOp :: Text -> Text -> Types.Typ -> Maybe Opcode
comparisonOp moduleName n t
  | moduleName == "Conv"
  , Just prim <- lookup n [("==", OpIntEq), ("!=", OpIntNeq)]
  , isIntComparison t = Just prim
  | otherwise = Nothing

isIntComparison :: Types.Typ -> Bool
isIntComparison
  (Types.TFunct (Types.Funct Types.TInt
    (Types.TFunct (Types.Funct Types.TInt Types.TBoolean _)) _)) = True
isIntComparison _ = False

-- | The fused instruction for a saturated call of an integer native, or
--   'Nothing' for a name that has none.  Only the operators whose native body
--   is exactly "force the two arguments left to right, check the shape,
--   allocate the result" are here.  `/` and `%` report through `Error`, and
--   the float operators would each need their own instruction, so they keep
--   @NATIVE@.
fusedIntOp :: Text -> Maybe Opcode
fusedIntOp = \case
  "+" -> Just OpIntAdd
  "-" -> Just OpIntSub
  "*" -> Just OpIntMul
  "<" -> Just OpIntLt
  ">" -> Just OpIntGt
  "<=" -> Just OpIntLe
  ">=" -> Just OpIntGe
  _ -> Nothing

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
      | otherwise ->
          -- The declaration is left to the interpreter.  Its own binding is
          -- the one an interpreted run calls, so the call goes through the
          -- unit's own import exactly as an imported callee would.
          pure (emitOp OpClosure
            [OImport (cg0.cgOwnKey, fst key, snd key), OWord 0] cg0)
    TImported key -> pure (emitOp OpClosure [OImport key, OWord 0] cg0)
    TNative _ _ _ -> pure cg0
    TIntCompare _ _ -> pure cg0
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
    TNative key@(_, nativeNm) NValue arity
      | deferred == Now
      , fromIntegral (length args) == arity
      , Just prim <- fusedIntOp nativeNm ->
          emitOp prim [] cg2
      | otherwise ->
          emitOpF flag OpNative [ONative key, OWord n] cg2
    TIntCompare key prim
      | deferred == Now
      , length args == 2 ->
          emitOp prim [] cg2
      | otherwise ->
          emitOpF flag OpNative [ONative key, OWord n] cg2
    TNative key (NOperation _) _ ->
      -- A direct call of an operation is planned as the application of the
      -- value the name denotes, so this path is the one `analyzeTypeValue`
      -- takes for a type-directed call: the span is the name's and there is
      -- nothing to tell apart.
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
     -- ^ Module key to unit key, for the whole program.
  -> Text
     -- ^ This unit's key.
  -> Map (Text, Text, Text) Text
     -- ^ The name a unit publishes for a declaration.
  -> Map Text Text
     -- ^ Every enumeration of the program and the module that declares it.
  -> Map FilePath Text
     -- ^ Normalized module keys by source path.
  -> [(Text, M.Module IR.TopLevelStat)]
  -> GenUnit
genUnit unitOf ownKey publishedNames programEnums moduleKeys modules =
  let unitFuns = Map.fromList
        [ ((modKey, IR.fName fd), fd)
        | (modKey, M.Module _ decls) <- modules
        , IR.SFunctDef fd <- decls
        ]
      -- The constants of this unit, in declaration order, with the module
      -- header name used in diagnostics.
      unitConsts =
        [ (modKey, M.mhName header, cd)
        | (modKey, M.Module header decls) <- modules
        , IR.SConstDef cd <- decls
        ]
      allConstKeys = Set.fromList
        [ (modKey, IR.tcName cd) | (modKey, _, cd) <- unitConsts ]
      moduleMap = Map.fromList [ (modKey, m) | (modKey, m) <- modules ]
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
      -- The operations this unit's own effects declare.  A call to one is a
      -- @PERFORM@; the handler search stays dynamic, so the table only has to
      -- name the effect and the arity.
      unitOps = Map.fromListWith (<>)
        [ (opName, [(eff, opArity funct)])
        | (_, M.Module _ decls) <- modules
        , IR.SEffDef (Types.EffDef eff _ ops _ _ _) <- decls
        , (opName, funct) <- ops
        ]
      opArity (Types.Funct _ out _) = 1 + maybe 0 id (arityOf out)
      analyzeFuns pureSet compiledConsts =
        [ p
        | (modKey, m@(M.Module _ decls)) <- modules
        , IR.SFunctDef fd <- decls
        , Right p <- [analyzeFun pureSet ownKey unitOf unitFuns unitOps ctors
                                 programEnums publishedNames moduleKeys
                                 compiledConsts modKey m fd]
        ]
      analyzeConsts pureSet compiledConsts =
        [ (key, result)
        | (modKey, _, cd) <- unitConsts
        , let key = (modKey, IR.tcName cd)
        , Set.member key compiledConsts
        , Just m <- [Map.lookup modKey moduleMap]
        , let result = analyzeGlobal pureSet ownKey unitOf unitFuns unitOps ctors
                         programEnums publishedNames moduleKeys
                         compiledConsts modKey m cd
        ]
      -- Start with every constant as compiled; if an initializer falls
      -- outside the compiled subset, remove it and retry so declarations that
      -- read it stay interpreted too.
      fixConsts compiledSet =
        let results = analyzeConsts pureFuns compiledSet
            failed = [ key | (key, Left _) <- results ]
        in if null failed
             then (compiledSet, [ g | (_, Right g) <- results ])
             else fixConsts (compiledSet `Set.difference` Set.fromList failed)
      -- Pure functions are computed with every constant assumed compiled;
      -- the final function pass uses the settled constant set.
      pureFuns = cPure (compilableSet
        (analyzeFuns (Set.fromList (Map.keys unitFuns)) allConstKeys))
      (finalConsts, globalPlans) = fixConsts allConstKeys
      plans = analyzeFuns pureFuns finalConsts
      comp = compilableSet plans
      compiled = [ p | p <- plans, Set.member (pfKey p) (cCompilable comp) ]
      compiledKeys = Set.fromList (map pfKey compiled)
      -- Every lambda becomes a block of its own, so the walk that numbers
      -- them also collects them: a lambda nested in another has to be
      -- generated too, and its key is what the enclosing block refers to.
      (n0, numbered, lambdas) = foldl numberOne (0 :: Int, [], []) compiled
      (_, numberedGlobals, globalLambdas) =
        foldl numberGlobal (n0, [], []) globalPlans
      allLambdas = lambdas <> globalLambdas
      globalBlocks = [ PlanBlock [] (pgExpr g) | g <- numberedGlobals ]
      -- The patterns the compiled clauses write, deduplicated and ordered, so
      -- two builds of the same unit write the same @PAT@ table.
      patterns = patternRefs (map pfBody numbered <> map plBody allLambdas
                              <> globalBlocks)
      blocks = [ b | p <- numbered,
                     Right b <- [genFun ownKey compiledKeys p] ]
            <> [ b | pl <- allLambdas,
                     Right b <- [genLambda ownKey compiledKeys pl] ]
            <> [ b | g <- numberedGlobals,
                     Right b <- [genGlobal ownKey compiledKeys g] ]
      handlers = [ h | b <- blocks, GHandlerDef h <- b.gbItems ]
      targets = concatMap (targetsIn . pfBody) compiled
             <> concatMap (valueTargetsIn . pfBody) compiled
             <> concatMap targetsIn globalBlocks
             <> concatMap valueTargetsIn globalBlocks
      natives = nub
        ( [ GNative m n a
          | TNative (m, n) NValue a <- targets
          ]
          <> [ GNative m n 2
             | TIntCompare (m, n) _ <- targets
             ] )
      effects = effectTable
        ([ (eff, n, a)
         | TNative (eff, n) (NOperation _) a <- targets ]
         -- A handler can name an effect whose operations this unit never
         -- performs -- the body may hand them to an interpreted callee or to
         -- another unit.  Its clauses still have to be in the table, because
         -- a HAND entry indexes the operations of its own effect.
         <> [ (ghEffect h, ghcOperation c, ghcArity c)
            | h <- handlers, c <- ghClauses h ])
      -- A call to a declaration this unit left to the interpreter is an
      -- import of the unit's own name, so the run reaches the one binding the
      -- interpreter made for it.
      imports = nub
        ( [ key | TImported key <- targets ]
          <> [ (ownKey, fst key, snd key)
             | TLocal key <- targets
             , not (Set.member key compiledKeys) ] )
      consts = constsOf (map pfBody numbered <> globalBlocks)
      globalByKey = Map.fromList
        [ (pgGlobalKey g, g) | g <- numberedGlobals ]
      globals =
        [ case Map.lookup (modKey, IR.tcName cd) globalByKey of
            Just g -> GGlobal (pgGlobalKey g) (pgGlobName g)
                              (Just (pgBlockKey g))
            Nothing -> GGlobal (modKey, IR.tcName cd)
                                (headerName <> "::" <> IR.tcName cd) Nothing
        | (modKey, headerName, cd) <- unitConsts
        ]
      -- Every enumeration this unit declares is published, not only the ones
      -- its own code builds: another unit may name one in a type argument (a
      -- `with`, or a record field), and the linked image has to carry the
      -- declaration for the machine to build a value of it.  The order is the
      -- order of the declarations, which keeps the archive deterministic.
      enums = sortOn Types.enumName [ def | (_, def) <- unitEnums ]
      strings = nub
        ( [ s | GString s <- consts ]
          <> [ n | GCtor n _ _ <- consts ]
          <> [ n | GEnumCase n _ _ _ _ <- consts ]
          <> [ m | GNative m _ _ <- natives ]
          <> [ n | GNative _ n _ <- natives ]
          <> [ e | GEffect e _ <- effects ]
          <> [ o | GEffect _ ops <- effects, (o, _) <- ops ]
          <> [ gbName b | b <- blocks ]
          <> [ ggName g | g <- globals ]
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
      , guGlobals = globals
      , guNatives = natives
      , guEffects = effects
      , guHandlers = handlers
      , guImports = imports
      , guStrings = strings
      , guEnums = enums
      , guEnumModules = programEnums
      , guPatterns = patterns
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

constsOf :: [PlanBlock] -> [GConst]
constsOf = concatMap constsBlock
  where
    constsBlock (PlanBlock stats final) =
      concatMap statConsts stats <> constsExpr final
    statConsts = \case
      PlanBind _ e -> constsExpr e
      PlanVarBind _ e -> constsExpr e
      PlanLetBind _ e -> constsExpr e
      PlanRebind _ e -> constsExpr e
      PlanPathRebind _ name _ recv path lam ->
        GString name : map GString path
          <> constsExpr recv <> constsExpr (PELambda lam)
      PlanImmBind _ _ plan -> constsExpr (immExpr plan)
      PlanExprStat e -> constsExpr e
    patternConsts = \case
      PPConst (GString s) -> [GString s]
      PPConst _ -> []
      PPCon name _ ps -> GString name : concatMap (patternConsts . snd) ps
      PPTuple l r -> patternConsts l <> patternConsts r
      PPAs p _ _ -> patternConsts p
      PPArray ps t -> concatMap patternConsts ps <> maybe [] patternConsts t
      PPRecord fs _ -> concatMap (\(_, _, p) -> patternConsts p) fs
      PPWild -> []
      PPName _ _ -> []
    constsExpr = \case
      PEConst (GString s) -> [GString s]
      PEConst _ -> []
      PELoadGlobal _ _ -> []
      PELocal _ -> []
      PELocalVar _ -> []
      PEForkVar _ -> []
      PEValue _ -> []
      PECall _ _ args _ _ -> concatMap constsExpr args
      PEApply _ headExpr args _ _ ->
        concatMap constsExpr (headExpr : args)
      PETypeApp _ e _ -> constsExpr e
      PELambda pl -> constsBlock pl.plBody
      PESelfLambda pl _ -> constsBlock pl.plBody
      PESelfCell _ pl _ -> constsBlock pl.plBody
      PEOperationValue _ _ _ _ -> []
      PELet _ bound body _ -> constsExpr bound <> constsExpr body
      PEHandle h ->
        constsBlock (plBody (phBody h))
          <> constsBlock (plBody (phThen h))
          <> concatMap (constsBlock . plBody . pcBlock) (phClauses h)
      PEIf c t f -> concatMap constsExpr [c, t, f]
      PEBlock block -> constsBlock block
      PEArray es -> concatMap constsExpr es
      PEPair l r -> constsExpr l <> constsExpr r
      PEConstruct ctor es -> ctor : concatMap constsExpr es
      PEFieldGet _ _ e -> constsExpr e
      -- A test names the case it accepts as a string constant, and a literal
      -- pattern is a constant of its own kind; both have to reach the string
      -- and constant tables even though no expression writes them.
      PEMatch subject clauses ->
        constsExpr subject <> concatMap clauseConsts clauses
    clauseConsts c =
      concatMap (patternConsts . paPattern) c.pmcAlternatives
        <> maybe [] constsExpr c.pmcGuard
        <> constsBlock c.pmcBody

-- | The patterns the compiled code names, each with the kind the @PAT@ entry
--   carries.  The order is the kind and then the text, so the table does not
--   depend on the order in which the clauses were generated.
patternRefs :: [PlanBlock] -> [(PatternKind, Text)]
patternRefs = nub . sortOn id . concatMap blockRefs
  where
    blockRefs (PlanBlock stats final) =
      concatMap statRefs stats <> exprRefs final
    statRefs = \case
      PlanBind _ e -> exprRefs e
      PlanVarBind _ e -> exprRefs e
      PlanLetBind _ e -> exprRefs e
      PlanRebind _ e -> exprRefs e
      PlanPathRebind _ _ _ recv _ lam ->
        exprRefs recv <> exprRefs (PELambda lam)
      PlanImmBind _ _ plan -> exprRefs (immExpr plan)
      PlanExprStat e -> exprRefs e
    exprRefs = \case
      PEConst _ -> []
      PELoadGlobal _ _ -> []
      PELocal _ -> []
      PELocalVar _ -> []
      PEForkVar _ -> []
      PEValue _ -> []
      PECall _ _ args _ _ -> concatMap exprRefs args
      PEApply _ headExpr args _ _ -> concatMap exprRefs (headExpr : args)
      PETypeApp _ e _ -> exprRefs e
      PELambda pl -> blockRefs pl.plBody
      PESelfLambda pl _ -> blockRefs pl.plBody
      PESelfCell _ pl _ -> blockRefs pl.plBody
      PEOperationValue _ _ _ _ -> []
      PELet _ bound body _ -> exprRefs bound <> exprRefs body
      PEHandle h ->
        blockRefs (plBody (phBody h))
          <> blockRefs (plBody (phThen h))
          <> concatMap (blockRefs . plBody . pcBlock) (phClauses h)
      PEIf c t f -> concatMap exprRefs [c, t, f]
      PEBlock block -> blockRefs block
      PEArray es -> concatMap exprRefs es
      PEPair l r -> exprRefs l <> exprRefs r
      PEConstruct _ es -> concatMap exprRefs es
      PEFieldGet _ _ e -> exprRefs e
      PEMatch subject clauses ->
        exprRefs subject <> concatMap clauseRefs clauses
    clauseRefs c =
      [ (paKind a, paText a) | a <- c.pmcAlternatives ]
        <> maybe [] exprRefs c.pmcGuard
        <> blockRefs c.pmcBody

-- ---------------------------------------------------------------------------
-- Assembling
-- ---------------------------------------------------------------------------

-- | Resolve every operand of the plans.  @importOf@ maps @(target unit,
--   module key, exported name)@ to the index of the archive's @SYM @ import
--   entry; the
--   reference keeps bit 31 set so the evaluator and the linker can tell it from
--   a block of this unit.
assembleUnit ::
     (Text -> Word32)
  -> (Text -> Word32)
  -> Map (Text, Text, Text) Word32
  -> GenUnit
  -> AssembledUnit
assembleUnit strIndex fileOf importOf gen =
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
      globalOf = Map.fromList
        [ (ggKey g, fromIntegral i)
        | (i, g) <- zip [0 :: Int ..] (guGlobals gen) ]
      globals =
        [ Global
            { globalName = strIndex (ggName g)
            , globalInitBlock = case ggInitBlock g of
                Nothing -> noEntry
                Just key -> fromIntegral (Map.findWithDefault 0 key blockOf)
            , globalFlags = 1
            }
        | g <- guGlobals gen ]
      effectOf = Map.fromList
        [ (geName e, fromIntegral i)
        | (i, e) <- zip [0 :: Int ..] (guEffects gen) ]
      opOf = Map.fromList
        [ ((geName e, op), fromIntegral i)
        | e <- guEffects gen
        , (i, (op, _)) <- zip [0 :: Int ..] (geOps e) ]
      handlers =
        [ HandlerEntry
            { handlerEffect =
                Map.findWithDefault 0 (ghEffect h) effectOf
            , handlerThen =
                fromIntegral (Map.findWithDefault 0 (ghThen h) blockOf)
            , handlerCaptures = [ HandlerCapture 0 i | i <- ghCaptures h ]
            , handlerClauses =
                [ HandlerClause
                    { clauseOperation =
                        Map.findWithDefault 0 (ghEffect h, ghcOperation c) opOf
                    , clauseArity = ghcArity c
                    , clauseBlock =
                        fromIntegral (Map.findWithDefault 0 (ghcBlock c) blockOf)
                    , clauseFlags = ghcFlags c
                    }
                | c <- ghClauses h ]
            }
        | h <- guHandlers gen
        ]
      consts = dedupeSorted (sortOn constKey
        [ c | gb <- guBlocks gen, GOp _ _ _ ops <- gb.gbItems, OConst c <- ops ])
      -- A constant operand names its entry in the sorted table.  Finding it
      -- by walking a list makes every @CONST@ linear in the table's size, so
      -- a block that names many constants assembles quadratically; the key
      -- the sort already uses is the map's key too.
      constOf = Map.fromList
        [ (constKey c, fromIntegral i) | (i, c) <- zip [0 :: Int ..] consts ]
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
      -- The type arguments of every `with` the code performs, deduplicated
      -- and sorted by their canonical bytes.  Each tuple names its types by
      -- index, so the texts join the same table the constructors use.
      typeArgTuples = nub (sortOn id
        [ ts | gb <- guBlocks gen, GOp _ _ _ ops <- gb.gbItems
             , OTypeArgs ts <- ops ])
      types = dedupeSorted (sortOn typeText
        ( [ TypeEntry t | c <- consts, t <- ctorTypeTexts c ]
          <> [ TypeEntry t | t <- enumTypeTexts ]
          <> [ TypeEntry t | ts <- typeArgTuples, t <- ts ] ))
      typeOf = Map.fromList
        [ (typeText t, fromIntegral i)
        | (i, t) <- zip [0 :: Int ..] types ]
      typeIndexOf t = Map.findWithDefault 0 t typeOf
      argTuples = [ ArgTuple [ typeIndexOf t | t <- ts ] | ts <- typeArgTuples ]
      tupleOf = Map.fromList
        [ (ts, fromIntegral i)
        | (i, ts) <- zip [0 :: Int ..] typeArgTuples ]
      patternOf = Map.fromList
        [ (k, fromIntegral i) | (i, k) <- zip [0 :: Int ..] (guPatterns gen) ]
      patterns = [ PatternEntry k t | (k, t) <- guPatterns gen ]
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
      handlerOf = Map.fromList
        [ (ghBodyKey h, fromIntegral i)
        | (i, h) <- zip [0 :: Int ..] (guHandlers gen) ]
      (blocks, instructions, spans, names) =
        emitBlocks strIndex fileOf blockOf constOf nativeIndex flatOps
                   importOf globalOf patternOf handlerOf tupleOf (guBlocks gen)
  in AssembledUnit
      { auBlocks = blocks
      , auInstructions = instructions
      , auSpans = spans
      , auNames = names
      , auConstants = constants
      , auTypes = types
      , auEnums = enums
      , auArgTuples = argTuples
      , auPatterns = patterns
      , auNatives = natives
      , auEffects = effects
      , auHandlers = handlers
      , auGlobals = globals
      , auBlockOf = blockOf
      }

toConstant :: (Text -> Word32) -> Map Text Word32 -> GConst -> Constant
toConstant strIndex typeOf = \case
  GInt i -> CInt i
  GFloat f -> CFloat f
  GString s -> CString (strIndex s)
  GBoolean b -> CBoolean b
  GNil -> CNil
  GBytes b -> CBytes b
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
  -> (Text -> Word32)
  -> Map (Text, Text) Int
  -> Map (Int, String) Word32
  -> Map (Text, Text) Word32
  -> Map (Text, Text) Word32
  -> Map (Text, Text, Text) Word32
  -> Map (Text, Text) Word32
  -> Map (PatternKind, Text) Word32
  -> Map (Text, Text) Word32
  -> Map [Text] Word32
  -> [GBlock]
  -> ([Block], [Instruction], [SpanEntry], [NameEntry])
emitBlocks strIndex fileOf blockOf constOf nativeIndex flatOps importOf
           globalOf patternOf handlerOf tupleOf gbs =
  let outputs = go 0 gbs
      blocks = [ b | (b, _, _, _) <- outputs ]
      instructions = concat [ is | (_, is, _, _) <- outputs ]
      names = [ NameEntry (fromIntegral i) []
              | (i, _) <- zip [0 :: Int ..] gbs ]
      spans = concat [ ss | (_, _, ss, _) <- outputs ]
  in (blocks, instructions, spans, names)
  where
    go :: Int -> [GBlock] ->
      [(Block, [Instruction], [SpanEntry], Map Int Int)]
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
                    flatOps importOf globalOf patternOf handlerOf tupleOf insn
            | (i, insn) <- zip [0 :: Int ..] localInsns
            ]
          spans =
            [ entry | GOp sp _ _ _ <- localInsns, let entry = toSpanEntry sp ]
      in (block, patched, spans, labels) : go (offset + len) rest
      where
        toSpanEntry sp
          | isNoSpan sp = SpanEntry noEntry 0 0 0 0
          | otherwise =
              let fi = fileOf (S.spanFile sp)
              in if fi == noEntry
                   then SpanEntry noEntry 0 0 0 0
                   else SpanEntry fi
                          (fromIntegral (S.spanStartLine sp))
                          (fromIntegral (S.spanStartColumn sp))
                          (fromIntegral (S.spanEndLine sp))
                          (fromIntegral (S.spanEndColumn sp))

    collect :: [GItem] -> (Map Int Int, [GItem])
    collect items =
      let step (seen, revInsns, n) = \case
            GLabel l -> (Map.insert l n seen, revInsns, n)
            GOp sp flags op ops -> (seen, GOp sp flags op ops : revInsns, n + 1)
            GHandlerDef _ -> (seen, revInsns, n)
          (seenFinal, rev, _) = foldl step (Map.empty, [], 0) items
      in (seenFinal, reverse rev)

patch ::
     Int
  -> Map Int Int
  -> Int
  -> Map (Text, Text) Int
  -> Map (Int, String) Word32
  -> Map (Text, Text) Word32
  -> Map (Text, Text) Word32
  -> Map (Text, Text, Text) Word32
  -> Map (Text, Text) Word32
  -> Map (PatternKind, Text) Word32
  -> Map (Text, Text) Word32
  -> Map [Text] Word32
  -> GItem
  -> Instruction
patch _ _ _ _ _ _ _ _ _ _ _ _ (GLabel _) = Instruction OpNop 0 []
patch _ _ _ _ _ _ _ _ _ _ _ _ (GHandlerDef _) = Instruction OpNop 0 []
patch offset labels absIndex blockOf constOf nativeIndex flatOps importOf globalOf
      patternOf handlerOf tupleOf (GOp _ flags op ops) =
  Instruction op flags (map resolve ops)
  where
    resolve = \case
      OWord w -> w
      OBlock key -> fromIntegral (Map.findWithDefault 0 key blockOf)
      OImport key -> importRef (Map.findWithDefault 0 key importOf)
      OGlobal key -> Map.findWithDefault 0 key globalOf
      OLabel l -> fromIntegral (offset + Map.findWithDefault 0 l labels)
      OCont -> fromIntegral (absIndex + 1)
      ONative key -> Map.findWithDefault 0 key nativeIndex
      OEffect key -> Map.findWithDefault 0 key flatOps
      OHandler key -> Map.findWithDefault 0 key handlerOf
      OConst c -> Map.findWithDefault 0 (constKey c) constOf
      OPattern k -> Map.findWithDefault 0 k patternOf
      OTypeArgs ts -> Map.findWithDefault 0 ts tupleOf

-- | The @ref32@ spelling of an import: the high bit says "namespace", the low
--   bits are the index of the @SYM @ import entry.
importRef :: Word32 -> Word32
importRef i = i .|. (1 `shiftL` 31)
