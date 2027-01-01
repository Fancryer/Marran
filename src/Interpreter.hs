{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Interpreter
  ( interpret, interpretProgram, interpretProgramWithPolicy, prepareSnapshotBenchmark, InterpError(..), errorCodeOf, heapError
  -- | The shared run-time API.
  --
  --   TROLL is a second evaluator over the same store, environment and
  --   scheduler (AB1).  It needs the cells, the environment, the application
  --   rule and the top-level harness, not a second copy of any of them, so the
  --   pieces it shares are exported here rather than duplicated in a module
  --   that would then drift from the interpreter.
  , Interp, Value(..), ForeignHandle(..), FloatValue(..), Address, Env(..), EnvId, Defer(..)
  , BlockClosure(..)
  , useUtf8Streams, runTop, runTopWithPolicy, programMainSpan, reportProgramEvents
  , alloc, applyValue, readCell, writeCell, forceValue, whnfAddr, rtError
  , allocForeignHandle, releaseForeignHandle, foreignHandleLive, unwindToIds
  , currentCleanupIds
  , whnfShape, stripOpaques, coerceAddress
  -- | Read one argument of an integer native.  The fused integer instructions
  --   of the machine use it, so their forcing order and failure message are
  --   the interpreter's, not a second copy that could drift.
  , forceIntArg
  , deferApply, freezeCell, freezeArgument, freezeCapture
  -- | Run an action as snapshot code when the flag asks for it, and refuse a
  --   freshly built enumeration whose content contains mutable state.  The
  --   machine shares these so hidden polymorphic and closure values give the
  --   same @E0020@ in both engines.
  , inFrozenIf, checkFrozenEnum, registerEnumDefs
  -- | Run a snapshot copy with a memo of its own.  @bindImm@ and @freezeCell@
  --   share one table per snapshot so the copy keeps the graph's sharing and
  --   terminates on a cycle; a compiled @FREEZE@ does the same by clearing the
  --   table around the copies it makes.
  , withFreshFreezeMemo
  -- The aggregate constructor the machine shares with the interpreter, so an
  -- array built by either engine is the same value and not a second shape.
  , vArrayValue
  -- | Enumeration fields: a `var` field is a box cell whose content names the
  --   current value cell, so a pattern binder can mutate it in place.
  , mkEnumFields, enumFieldTarget
  , currentEnv, setCurrentEnv, getEnv, newEnv, modifyEnv, recordFields
  -- | The position a diagnostic raised right now reports.  The interpreter
  --   moves it with 'atSpan'; the machine moves it from the span the archive
  --   records for the instruction it is executing.
  , currentSpan, setCurrentSpan, atSpan
  , evalProgram, findBindingEnvMaybe
  -- | The names an expression reads from its environment.  A compiled @imm@
  --   binding asks the same question the interpreter's @bindImm@ asks -- does
  --   the right-hand side mention a constructor with a `var` field -- so the
  --   two engines choose the same shape for a snapshot.
  , freeVars
  -- The dispatcher TROLL shares with the interpreter: an operation performed
  -- by compiled code searches the same handler stack and builds the same
  -- closure the interpreter's own name lookup returns.
  , findStackOperation, findBindingEnv, makeEffectClosure, builtinOpArity, nativeKey
  -- | A fresh identity for a handler the machine installs, from the same
  --   counter the interpreter uses, so a resumed continuation cannot mistake
  --   one engine's handler for the other's.
  , freshHandlerId
  -- | The handler stack itself.  A compiled @HANDLE@ installs the same
  --   'HandlerFrame' the interpreter does, and an aborting clause unwinds to
  --   the stack as it was when that handler was installed.
  , HandlerFrame(..), getHandlerStack, setHandlerStack
  -- | The @resume@ a clause binds.  Both engines build the same one-shot
  --   continuation from the operation's continuation, so the liveness check,
  --   the one-shot set and the environment it restores are shared.
  , makeResumeCont, finishResume
  -- | A mutation event and the counter it moves.  The machine logs the same
  --   three a compiled `var` produces, into the same counters (AB4).
  , Event(..), logEvent
  ) where

import qualified TypedIR as IR
import CScalar (CScalar(..), CScalarValue(..), cScalarConversionNames, cScalarIsFloat)
import Types (
    Typ(..),
    Funct(..),
    TRecordProp(..),
    Mutability(..),
    ECons(..),
    EffCons(..),
    LetPattern(..),
    AtomLetPattern(..),
    LetPatternRecordProp(..),
    LambdaParam(..), EffRow (..),
    TypeArg(..),
    TARecordProp(..),
    tasteName,
    typeArgToTyp,
    EnumDef, enumName, enumParams, enumCases, enumCaseName, enumCaseFields,
    OpaqueDef(..), ForeignTypeDef(..), ForeignEffectDef(..), UsingRelease(..)
  )
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Scientific (Scientific, fromFloatDigits, normalize, scientific, toRealFloat)
import Control.Monad.Cont (ContT(..), callCC)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Span (Span, noSpan, spanFile)
import Module (Module(..), ModuleHeader(..), Imported(..), ImportOrigin(..), Unit(..), Program(..), tableEntries, DeclKind(..), QualifiedAlias(..), qualifiedAliases)
import Utils (TextMap, Pretty (..))
import Data.Foldable (find)
import Data.List (intercalate, nub, sort)
import TypedIR (
    TypedExpr(..),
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
    TypeRep(..), TypeShape(..), TypeRepProp(..),
    enumCaseReps, substTypeArgsInTyp, typeOfTypedExpr,
    TPattern(..), TPatternNode(..), TMatchClause(..),
    Lambda(..), Block, TERecordProp(..))
import Control.Monad.State.Strict
import Control.Monad (foldM, forM, forM_, void, unless, when, zipWithM, (>=>))
import Infer (freezeMutability, freeze, freezeBlock, freezeLambda, touches)
import qualified Data.Set as Set
import qualified Data.IntSet as IS
import Data.Set (Set)
import qualified Eff
import qualified Parser
import System.Random (randomIO, randomRIO, mkStdGen, setStdGen)
import Data.Char (chr, isAlpha, isAlphaNum, isDigit, isSpace)
import System.CPUTime (getCPUTime)
import Control.Concurrent (threadDelay, forkIO, newEmptyMVar, putMVar, takeMVar)
import Resume (ResumeInfo(..))
import Text.Printf (printf)
import Text.Read (readMaybe)
import Data.Maybe (isJust, listToMaybe, fromMaybe)
import Control.Exception (AsyncException (..), IOException, evaluate, fromException, throwIO, try)
import System.IO.Error (isEOFError)
import System.Environment (lookupEnv, setEnv, unsetEnv, getEnvironment)
import System.Exit (ExitCode (..), exitWith)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.Process as Proc
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Info (os)
import qualified Data.Text.IO as TIO
import qualified Data.ByteString as BS
import Data.Word (Word8, Word64)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified System.IO as SIO
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Float (double2Float, float2Double)
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (getCurrentTimeZone, timeZoneMinutes)

import qualified Data.Vector as V
import Data.IORef
import qualified Builtins
import qualified FFIRuntime as FR
import ForeignPolicy (ForeignPolicy(..), ForeignLibrary(..))
import qualified Data.IntMap.Strict as IM
import Data.IntMap.Strict (IntMap)

-- Address to Int
addrToInt :: Address -> Int
addrToInt = addrId

class Stringify a where
  stringify :: a -> Interp Text
  default stringify :: (Pretty a) => a -> Interp Text
  stringify = pure . pretty

-- | The run-time value of a @Float@.  A finite value keeps the exact decimal
--   `Scientific` representation the language prints and compares; the three
--   IEEE specials are separate because `Scientific` cannot hold them.  `math`
--   produces them (`sqrt` of a negative, `log` of zero), and `compare_float`
--   orders them (D10 of @design/stdlib-0.2.7.md@).
data FloatValue
  = Finite !Scientific
  | PosInfinity
  | NegInfinity
  | NotANumber
  deriving (Show)

-- | The text @show@ writes for a float.
floatText :: FloatValue -> Text
floatText = \case
  Finite f -> T.pack (show f)
  PosInfinity -> "Infinity"
  NegInfinity -> "-Infinity"
  NotANumber -> "NaN"

-- | IEEE equality: a NaN is equal to nothing, not even itself, and the
--   infinities are equal to themselves.
floatEquals :: FloatValue -> FloatValue -> Bool
floatEquals NotANumber _ = False
floatEquals _ NotANumber = False
floatEquals (Finite x) (Finite y) = x == y
floatEquals PosInfinity PosInfinity = True
floatEquals NegInfinity NegInfinity = True
floatEquals _ _ = False

-- | IEEE order: `Nothing` means an unordered pair, which every relational
--   operation answers with `False`.
floatOrder :: FloatValue -> FloatValue -> Maybe Ordering
floatOrder NotANumber _ = Nothing
floatOrder _ NotANumber = Nothing
floatOrder NegInfinity NegInfinity = Just EQ
floatOrder NegInfinity _ = Just LT
floatOrder _ NegInfinity = Just GT
floatOrder PosInfinity PosInfinity = Just EQ
floatOrder PosInfinity _ = Just GT
floatOrder _ PosInfinity = Just LT
floatOrder (Finite x) (Finite y) = Just (compare x y)

-- | The total order of D10: `NaN` equals itself and sorts after `+Infinity`,
--   so a `Map[Float]` or a sort over floats is total.
floatTotalOrder :: FloatValue -> FloatValue -> Ordering
floatTotalOrder NotANumber NotANumber = EQ
floatTotalOrder NotANumber _ = GT
floatTotalOrder _ NotANumber = LT
floatTotalOrder x y = maybe EQ id (floatOrder x y)

-- | Convert to the host double.  This is only the bridge to a host function or
--   to the IEEE result of an operation with a special; finite decimals stay in
--   `Scientific` on the ordinary path.
floatToDouble :: FloatValue -> Double
floatToDouble = \case
  Finite f -> toRealFloat f
  PosInfinity -> 1 / 0
  NegInfinity -> (-1) / 0
  NotANumber -> 0 / 0

-- | A host double back to a run-time float: a NaN or an infinity becomes the
--   matching special, and a finite result is stored as the decimal the host
--   printed.
floatFromDouble :: Double -> FloatValue
floatFromDouble x
  | isNaN x = NotANumber
  | isInfinite x = if x > 0 then PosInfinity else NegInfinity
  | otherwise = Finite (fromFloatDigits x)

-- | The inclusive range of a C integer scalar, or 'Nothing' for the
--   floating-point scalars.  `CSize` is the 64-bit unsigned size type of the
--   FFI ABI.
cScalarRange :: CScalar -> Maybe (Integer, Integer)
cScalarRange = \case
  CInt8 -> Just (-128, 127)
  CInt16 -> Just (-32768, 32767)
  CInt32 -> Just (-2147483648, 2147483647)
  CInt64 -> Just (-9223372036854775808, 9223372036854775807)
  CUInt8 -> Just (0, 255)
  CUInt16 -> Just (0, 65535)
  CUInt32 -> Just (0, 4294967295)
  CUInt64 -> Just (0, 18446744073709551615)
  CSize -> Just (0, 18446744073709551615)
  CFloat -> Nothing
  CDouble -> Nothing

cScalarValuesEqual :: CScalarValue -> CScalarValue -> Bool
cScalarValuesEqual (CScalarInteger a) (CScalarInteger b) = a == b
cScalarValuesEqual (CScalarFloating a) (CScalarFloating b) =
  floatEquals (floatFromDouble a) (floatFromDouble b)
cScalarValuesEqual _ _ = False

-- | A total order as the -1/0/1 an `Int`-returning native reports.
orderingToInt :: Ordering -> Integer
orderingToInt = \case
  LT -> -1
  EQ -> 0
  GT -> 1

-- | A delayed call and how a snapshot copies it.  'deferCopy' freezes every
--   address the application closes over and answers an action built from the
--   copies, so forcing the copy runs the call again instead of sharing the
--   original's result.  A snapshot of a thunk in the interpreter does the same
--   with the thunk's environment, and the deferred cell has to answer the same
--   way for the two engines to stay byte-identical.
data Defer = Defer
  { deferRun :: Interp Address
  , deferCopy :: Interp Defer
  -- | The position of the call that made the cell.  A delayed computation that
  --   needs itself reports the position of the expression that formed the
  --   cycle, and for a deferred call that expression is the call.
  , deferSpan :: Span
  }

-- | Allocate the cell of a delayed application.  @run@ performs it on the
--   argument addresses; the copier hands it the frozen copies instead.  A
--   delayed call built by frozen code keeps that context when it is forced,
--   and its snapshot copy always runs as frozen code.
deferApply :: Bool -> [Address] -> ([Address] -> Interp Address) -> Interp Address
deferApply frozen args run = do
  sp <- currentSpan
  alloc (VDefer (Defer (inFrozenIf frozen (run args)) (copy sp) sp))
  where
    copy sp = do
      args' <- mapM freezeArgument args
      pure (Defer (inFrozenIf True (run args')) (copy sp) sp)

-- | A closure whose code is a block of the BAMSE image rather than a typed
--   expression.  The machine owns the block and its operand stack; the
--   interpreter only needs to know how to apply the value, how to print it and
--   how a snapshot copies it.
--
--   'bcArgs' is the argument prefix a partial application has already
--   received, and 'bcCaps' is the lexical environment the block was created
--   with.  Both are addresses so that a snapshot can freeze them: the same
--   representation the interpreter's own partials use.  'bcRun' takes the
--   complete argument list and the captures and runs the block; it captures
--   the code image, which a snapshot does not rewrite.
data BlockClosure = BlockClosure
  { bcName  :: Text
  , bcArity :: Int
  , bcArgs  :: [Address]
  , bcCaps  :: [Address]
    -- | Whether the copy is part of a snapshot.  The interpreter rewrites the
    --   code of a frozen closure; the machine keeps one plan per block, so the
    --   bit travels with the closure and makes its frames run the frozen
    --   rules (no stores, no creations, no reads of captured `var`s).
  , bcFrozen :: Bool
  , bcRun   :: Bool -> [Address] -> [Address] -> Interp Address
  }

-- | Feed one argument to a compiled closure.  Before the arity is reached the
--   value stays a closure that remembers the prefix; at the arity the block
--   runs.  A compiled function is curried in the language, but a block takes
--   its whole parameter list at once, so the prefix is what bridges the two.
applyBlockClosure :: BlockClosure -> Address -> Interp Address
applyBlockClosure bc argAddr = do
  frozenNow <- gets sFrozen
  let frz = bcFrozen bc || frozenNow
  let args' = bcArgs bc <> [argAddr]
      (ready, rest) = splitAt (bcArity bc) args'
  if length ready < bcArity bc
    then alloc (VBlockClosure bc { bcArgs = ready, bcFrozen = frz })
    else do
      result <- inFrozenIf frz (bcRun bc frz ready (bcCaps bc))
      foldM applyValue result rest

-- | A live foreign handle: the logical library, the declared foreign type,
--   the table entry that owns the raw resource token, and the generation of
--   that entry.  The handle itself is immutable; identity is the pair of
--   entry and generation, not the cell that holds the value.
data ForeignHandle = ForeignHandle {
    fhLibrary    :: Text
  , fhType       :: Text
  , fhEntry      :: Int
  , fhGeneration :: Int
  } deriving (Eq, Ord, Show)

-- | One row of the runtime handle table.  The raw C token is stored here,
--   never in the Mårran value; 'feLive' turns a released entry into a stale
--   handle that is rejected before any C call.
data ForeignEntry = ForeignEntry {
    feLibrary    :: Text
  , feType       :: Text
  , feToken      :: Word64
  , feGeneration :: Int
  , feLive       :: Bool
  } deriving (Eq, Show)

-- | The runtime description of one foreign operation, captured when its
--   module environment is built.  Types stay as declared; opaque aliases are
--   expanded against the program's opaque declarations at call time.
data ForeignOpRuntime = ForeignOpRuntime {
    forEffect      :: Text
  , forOperation   :: Text
  , forLibrary     :: Text
  , forSymbol      :: Text
  , forArgType     :: Typ
  , forResultType  :: Typ
  -- | Just (library, type) when this operation is the release operation of a
  --   foreign type; a successful call then releases the handle entry.
  , forReleaseType :: Maybe (Text, Text)
  } deriving (Show)

-- | An active @using@ scope: the handle it owns and the release operation
--   selected by the checker.  The stack is kept in chronological order, newest
--   first, so unwinding closes inner scopes before outer ones.
data UseCleanup = UseCleanup {
    ucId      :: Int
  , ucHandle  :: ForeignHandle
  , ucRelease :: ForeignOpRuntime
  } deriving (Show)

-- | Значения во время выполнения
data Value
  = VInt Integer
  | VFloat FloatValue
  | VBoolean Bool
  | VString Text
  -- | An immutable, contiguous byte string.  The buffer is shared, never
  --   copied, by a snapshot; `to_array` is the only unpacking.
  | VBytes BS.ByteString
  -- | A value of a C scalar boundary type.  The payload is kept in the range
  --   of the declared type; the constructor makes the type distinct from
  --   `Int` and `Float` even where the payload is an integer or a double.
  | VCScalar CScalar CScalarValue
  -- | An opaque value: the defining module, the declaration name and the
  --   hidden representation.  It is transparent to evaluation and sealed only
  --   for rendering outside the defining module.
  | VOpaque Text Text Address
  -- | An opaque foreign handle.  The table entry lives in 'InterpState';
  --   only the identity travels in the value, so snapshots preserve it.
  | VForeign ForeignHandle
  | VNil
  | VArray (V.Vector Address)
  | VPair Address Address
  | VRecord EnvId
  -- | A value of a declared enumeration: the constructor it was built with
  --   and its fields.  The mutability of a field is part of the value, because
  --   a constructor with a `var` field creates a cell and reading it costs
  --   `Read`, exactly as a `var` field of a record does.
  | VEnum Text [(Mutability, Address)]
  | VClosure EnvId (Maybe (IntMap Address)) (Maybe Code) (Address -> Interp Address)
  -- | A native function applied to some of its arguments.
  --
  --   A curried native used to keep the arguments it had already received
  --   inside the Haskell closure of its next stage, where a snapshot could not
  --   see them: `share`ing such a value would leave the snapshot aliasing live
  --   cells.  Keeping the arguments as addresses, next to the pure Haskell
  --   code that consumes them, makes them copyable -- exactly as the argument
  --   environments of a user function's partial application are.
  | VPartial EnvId Text [Address] Int ([Address] -> Interp Address)
  -- | A closure of compiled code.  The block, its captures and the arguments
  --   a partial has received are the whole state; the interpreter applies it
  --   and prints it the way it applies and prints its own closures.
  | VBlockClosure BlockClosure
  | VThunk TypedExpr EnvId
  -- | The delayed right-hand side of an @imm@ binding.  It evaluates as
  --   snapshot code and its value may not be an enumeration with mutable
  --   content, even when that value was built after the snapshot by a native
  --   such as @parse@ through a hidden type parameter.
  | VImmThunk TypedExpr EnvId
  | VBThunk Block EnvId
  -- | A tail call waiting for the driver.  Function bodies do not call
  --   themselves in Haskell: `evalBlockTail` returns one of these cells, and
  --   'chaseValue' applies it in a loop.  The cell never escapes to the
  --   program: every reader forces it first.  The span is the application
  --   that asked for the call, so a diagnostic raised by the callee points at
  --   the call a reader can find.  The 'Bool' keeps the frozen context of
  --   snapshot code across the tail call, so a value built by the callee is
  --   still checked against the snapshot rules.
  | VTailCall Bool Span Address Address
  -- | A forwarding cell.  A tail call does not wait for its result before the
  --   cells of the chain that reached it are memoised: writing the eventual
  --   value would mean carrying their addresses across the whole loop.  They
  --   are pointed at the cell the call returned instead, so the chain is
  --   shared and released immediately; 'readCell' follows the pointer.  Like
  --   'VTailCall' it is interpreter plumbing and never a program value.
  | VIndirect Address
  -- | The box of a mutable binding in compiled code.  A binding a program can
  --   assign to lives in a frame slot that holds this box, and the box names
  --   the cell that holds the binding's current value.  A read yields the cell
  --   the box names and an assignment replaces that target, so a closure that
  --   captured the box sees the assignment the way the interpreter's shared
  --   environment does.  The box never reaches a program: only the machine
  --   holds one, and the interpreter only has to copy it in a snapshot.
  | VVarBox Address (Maybe (EnvId, Text))
  -- | A call whose evaluation is delayed until the value is demanded.  The
  --   action runs the call and answers the cell that holds its result, so a
  --   compiled binding can keep the interpreter's call-by-need rule even when
  --   the call itself is compiled.  It is transient plumbing like
  --   'VTailCall': every reader forces it.  A snapshot copies it, freezing the
  --   callee and arguments the action closes over, exactly as it copies a
  --   thunk.
  | VDefer Defer
  -- | A run-time type, carried by @with@.  It is a value so that a
  --   type-directed native can receive it as a hidden argument, and so that
  --   @parse with [Int]@ can be stored, passed and applied like any function.
  | VType IR.TypeRep
  -- | A value waiting for its type arguments: @parse with [Int]@.  Applying it
  --   first feeds the representations to the underlying function and then the
  --   real argument.
  | VTypeApp Address [IR.TypeRep]
  | VBottom
  -- deriving Show

-- | The canonical text form of a byte string: lowercase, two-digit hex
--   literals.  It is exactly what `parse with [Bytes]` accepts.
prettyBytes :: BS.ByteString -> Text
prettyBytes b =
  "[" <> T.intercalate ", " (map byte (BS.unpack b)) <> "]"
  where
    byte w = "0x" <> T.pack (printf "%02x" (fromIntegral w :: Int))

-- | Split a byte string on a non-empty separator, keeping every piece.
splitBytesOn :: BS.ByteString -> BS.ByteString -> [BS.ByteString]
splitBytesOn sep hay
  | BS.null sep = [hay]
  | otherwise = go hay
  where
    go s =
      let (prefix, rest) = BS.breakSubstring sep s
      in if BS.null rest
           then [prefix]
           else prefix : go (BS.drop (BS.length sep) rest)

-- | Build the run-time representation of an array from its elements.
vArrayValue :: [Address] -> Value
vArrayValue = VArray . V.fromList

-- | Make the field entries of an enumeration value.  A @var@ field keeps a
--   box cell in front of the value cell, so a pattern binder can be a mutable
--   alias of the field and an assignment changes the field's current cell
--   without moving the box.
mkEnumFields :: [Mutability] -> [Address] -> Interp [(Mutability, Address)]
mkEnumFields muts args = zipWithM box muts args
  where
    box Var a = do
      f <- alloc (VVarBox a Nothing)
      pure (Var, f)
    box m a = pure (m, a)

-- | The value cell a field entry currently names.  A @var@ entry is a box;
--   reading the box is not a Read of the field value, so this helper logs
--   nothing.
enumFieldTarget :: Mutability -> Address -> Interp Address
enumFieldTarget Var f = readCell f >>= \case
  VVarBox t _ -> pure t
  _ -> pure f
enumFieldTarget _ a = pure a

instance Show Value where
  show = \case
    VInt i -> concat ["(VInt ", show i, ")"]
    VFloat f -> concat ["(VFloat ", show f, ")"]
    VBoolean b -> concat ["(VBoolean ", show b, ")"]
    VString s -> concat ["(VString '", show s, "')"]
    VBytes b -> concat ["(VBytes ", show b, ")"]
    VCScalar c v -> concat ["(VCScalar ", show c, " ", show v, ")"]
    VOpaque m n a -> concat ["(VOpaque ", T.unpack m, " ", T.unpack n, " ", show a, ")"]
    VForeign h -> concat ["(VForeign ", T.unpack (fhLibrary h), "::", T.unpack (fhType h), " ", show (fhEntry h), " ", show (fhGeneration h), ")"]
    VNil -> "VNil"
    VArray as -> concat ["(VArray [", unwords $ map show (V.toList as), "])"]
    VPair l r -> concat ["(VPair ", show l, " ", show r, ")"]
    VRecord fields -> "!record" <> show fields <> "!"
    VEnum n fs -> concat ["(VEnum ", T.unpack n, " [", unwords $ map (show . snd) fs, "])"]
    VClosure _ _ code _ -> T.unpack (codeName code)
    VPartial _ name args _ _ -> T.unpack (T.concat ["(VPartial ", name, " ", T.pack (show (length args)), ")"])
    VBlockClosure bc -> T.unpack (T.unwords
      [ "(VBlockClosure", bcName bc
      , T.pack (show (bcArity bc))
      , T.pack (show (length (bcArgs bc)))
      , T.pack (show (length (bcCaps bc))), ")" ])
    VThunk te _ -> "!vthunk" <> show te <> "!"
    VImmThunk te _ -> "!vthunk" <> show te <> "!"
    VBThunk b _ -> "!bthunk" <> show b <> "!"
    VTailCall _ _ f x -> concat ["(VTailCall ", show f, " ", show x, ")"]
    VIndirect a -> concat ["(VIndirect ", show a, ")"]
    VVarBox a link -> concat ["(VVarBox ", show a, maybe "" (const " field") link, ")"]
    VDefer _ -> "!defer!"
    VType r -> concat ["(VType ", show (pretty r), ")"]
    VTypeApp _ reps -> concat ["(VTypeApp ", show reps, ")"]
    VBottom -> "!bottom!"

instance Pretty Value where
  pretty = \case
    VInt i -> T.pack $ show i
    VFloat f -> floatText f
    VBoolean True -> "true"
    VBoolean False -> "false"
    VString s -> s
    VBytes b -> prettyBytes b
    VCScalar c v -> pretty c <> " " <> pretty v
    VOpaque _ n _ -> "<" <> n <> ">"
    VForeign h -> T.concat ["<handle ", fhLibrary h, "::", fhType h, " #", T.pack (show (fhEntry h)), ">"]
    VNil -> "()"
    VPair l r -> T.concat ["(", pretty l, ", ", pretty r, ")"]
    VArray vals -> "[" <> T.intercalate ", " (map pretty $ V.toList vals) <> "]"
    VRecord eid -> "!record[" <> pretty eid <> "]!"
    VEnum n fs -> T.intercalate " " (n : map (pretty . snd) fs)
    VClosure _ _ code _ -> codeName code
    -- A native that has not received an argument yet is still the whole
    -- function, and prints by its name; only a partial says so.
    VPartial _ name args _ _ -> if null args then name else partialName name
    VBlockClosure bc -> if null (bcArgs bc) then bcName bc else partialName (bcName bc)
    VThunk e _env -> T.concat ["!vthunk: ", pretty e,"!"]
    VImmThunk e _env -> T.concat ["!vthunk: ", pretty e,"!"]
    VBThunk b _env -> T.concat ["!vthunk: ", pretty b,"!"]
    VTailCall _ _ _ _ -> "<tail call>"
    VIndirect a -> pretty a
    VVarBox a _ -> pretty a
    VDefer _ -> "<deferred call>"
    VType r -> pretty r
    VTypeApp _ reps -> "<" <> T.intercalate " " (map pretty reps) <> ">"
    VBottom -> "⊥"

instance Stringify Value where
  stringify = \case
    VInt i -> pure $ pretty i
    VFloat f -> pure $ floatText f
    VBoolean True -> pure "true"
    VBoolean False -> pure "false"
    VString s -> pure s
    VBytes b -> pure (prettyBytes b)
    VCScalar _ v -> pure $ case v of
      CScalarInteger i -> T.pack (show i)
      CScalarFloating d -> floatText (floatFromDouble d)
    VOpaque m n inner -> do
      sp <- currentSpan
      if spanFile sp == m
        then forceDisplayValue inner >>= stringify
        else pure ("<" <> n <> ">")
    VForeign h -> pure $ pretty (VForeign h)
    VNil -> pure "()"
    VPair l r -> do
      l' <- stringify l
      r' <- stringify r
      pure $ T.concat ["(", l', ", ", r', ")"]
    VArray vals -> do
      vals' <- mapM stringify (V.toList vals)
      pure $ "[" <> T.intercalate ", " vals' <> "]"
    VRecord eid -> do
      env <- getEnv eid
      bindings' <- go env []
      pure $ "#{" <> T.intercalate "; " bindings' <> "}"
      where
        go :: Env -> [Text] -> Interp [Text]
        go env' acc = do
          bindings' <- forM (Map.toList env'.bindings)
            (\(n, (m, a)) -> do
              a' <- stringify a
              pure $ T.unwords [pretty m, n, "=", a'])
          case env'.parent of
            Nothing -> pure $ acc <> bindings'
            Just p -> do
              e <- getEnv p
              go e bindings'
    -- An enum prints as its constructor applied to its fields, without the
    -- `#` the pattern writes: `Some 5`, `None`.
    VEnum n fs -> do
      fields <- mapM (\(m, a) -> enumFieldTarget m a >>= stringify) fs
      pure $ T.intercalate " " (n : fields)
    VClosure _ _ code _ -> pure $ codeName code
    VPartial _ name args _ _ -> pure $ if null args then name else partialName name
    VBlockClosure bc -> pure $ if null (bcArgs bc) then bcName bc else partialName (bcName bc)
    VThunk e _env -> pure $ T.concat ["!vthunk: ", pretty e,"!"]
    VImmThunk e _env -> pure $ T.concat ["!vthunk: ", pretty e,"!"]
    VBThunk b _env -> pure $ T.concat ["!bthunk: ", pretty b,"!"]
    VTailCall _ _ _ _ -> pure "<tail call>"
    VIndirect a -> stringify a
    VVarBox a _ -> stringify a
    VDefer _ -> pure "<deferred call>"
    VType r -> pure $ pretty r
    VTypeApp _ reps -> pure $ T.concat ["<", T.intercalate " " (map pretty reps), ">"]
    VBottom -> pure "⊥"

-- | A cell of the store.
--
--   The value lives in an 'IORef', so the store is the Haskell heap: GHC traces
--   it precisely, collects cycles and keeps anything a captured continuation
--   still points at.  A hand-written mark-and-sweep could not do that here —
--   the interpreter is CPS over @callCC@, so addresses live in Haskell stack
--   frames and would be freed under the running code.
data Address = Address {
    addrId   :: !Int
  , addrCell :: IORef Value
  }
instance Eq Address where a == b = addrId a == addrId b
instance Ord Address where compare a b = compare (addrId a) (addrId b)
instance Show Address where show a = "Address " <> show (addrId a)
instance Pretty Address where pretty a = T.pack $ printf "#%08x" (addrId a)

instance Stringify Address where
  stringify a = readCell a >>= stringify

-- | An environment: a scope of bindings plus the scope it extends.
--
--   'bindings' is an 'IORef' because a rebind writes into the scope where the
--   name was declared; the scope keeps its identity, so every closure that
--   captured it sees the new binding, exactly as the model's @S-Rebind@ does.
data EnvId = EnvId {
    envId   :: !Int
  , envCell :: IORef Env
  }
instance Eq EnvId where a == b = envId a == envId b
instance Ord EnvId where compare a b = compare (envId a) (envId b)
instance Show EnvId where show e = "EnvId " <> show (envId e)
instance Pretty EnvId where pretty e = T.pack $ printf "&%08x" (envId e)

data Env = Env {
  bindings :: TextMap (Mutability, Address),
  parent   :: Maybe EnvId,
  -- | The fields of a record in canonical order, cached when a compiled
  --   @FIELDGET@ first reads them.  'Nothing' means the cache has not been
  --   built yet, or a binding change dropped it; 'recordFields' rebuilds it
  --   from the bindings.  A read then indexes this vector instead of walking
  --   the map, so the read does not allocate an order list.
  fieldCache :: Maybe (V.Vector (Mutability, Address))
}

-- TODO: instance Stringify Env (using #{parent | bindings})

getEnv :: EnvId -> Interp Env
getEnv = liftIO . readIORef . envCell

-- | The fields of a record in canonical order, the order a compiled
--   @FIELDGET@ indexes.  The order is @Map.elems@ of the bindings, so it is
--   built once and kept on the scope; a binding change goes through
--   'modifyEnv', which clears it.  A read then costs an index instead of
--   walking and allocating the whole binding map.
recordFields :: EnvId -> Interp (V.Vector (Mutability, Address))
recordFields eid = do
  env <- getEnv eid
  case fieldCache env of
    Just fields -> pure fields
    Nothing -> do
      let fields = V.fromList (Map.elems env.bindings)
      _ <- updateEnv eid env {fieldCache = Just fields}
      pure fields

updateEnv :: EnvId -> Env -> Interp EnvId
updateEnv eid env = do
  liftIO $ writeIORef (envCell eid) env
  pure eid

newEnv :: Env -> Interp EnvId
newEnv env = do
  n <- nextFrom =<< gets sNextEnv
  ref <- liftIO $ newIORef env
  pure EnvId {envId = n, envCell = ref}

-- | The scope the evaluator is in, and the position it is at.
--
--   Both change on almost every expression, call and block, and a state field
--   is not a variable: writing one copies the whole 'InterpState' record.  A
--   copy per expression was one of the largest allocations in the evaluator,
--   so the two hot fields live behind an 'IORef' and a write is a write.
currentEnv :: Interp EnvId
currentEnv = gets sEnv >>= liftIO . readIORef

setCurrentEnv :: EnvId -> Interp ()
setCurrentEnv e = gets sEnv >>= \ref -> liftIO $ writeIORef ref e

currentSpan :: Interp Span
currentSpan = gets sSpan >>= liftIO . readIORef

-- | Move the position a diagnostic reports without a scope to restore it.
--   Compiled code calls this before an instruction so that an error raised
--   there names the source expression the instruction came from.
setCurrentSpan :: Span -> Interp ()
setCurrentSpan sp = do
  ref <- gets sSpan
  liftIO $ writeIORef ref sp

-- | Take the next number of a counter.  The interpreter is single-threaded
--   within one run, so a read and a write are enough.
nextFrom :: IORef Int -> Interp Int
nextFrom ref = do
  n <- liftIO $ readIORef ref
  liftIO $ writeIORef ref $! n + 1
  pure n

-- | A fresh handler identity.  A handler runs its clauses under this id, and a
--   captured continuation checks it is still on the stack.
freshHandlerId :: Interp Int
freshHandlerId = nextFrom =<< gets sNextHandler

getHandlerStack :: Interp [HandlerFrame]
getHandlerStack = gets sKstack

setHandlerStack :: [HandlerFrame] -> Interp ()
setHandlerStack stack = modify $ \s -> s { sKstack = stack }

modifyCurrentEnv :: (Env -> Env) -> Interp EnvId
modifyCurrentEnv f = flip modifyEnv f =<< currentEnv

-- | Update a scope.  A record read caches the canonical field order beside
--   the bindings, and any change of @bindings@ can reorder them, so the
--   update clears the cache; the next compiled read rebuilds it.
modifyEnv :: EnvId -> (Env -> Env) -> Interp EnvId
modifyEnv eid f = updateEnv eid . forgetFields . f =<< getEnv eid
  where
    forgetFields env = env {fieldCache = Nothing}

findBindingEnv :: EnvId -> Text -> Interp (EnvId, Mutability, Address)
findBindingEnv eid name = do
  found <- findBindingEnvMaybe eid name
  case found of
    Just frame -> pure frame
    Nothing -> do
      op <- findStackOperation name
      case op of
        Nothing -> rtError $ "`" <> name <> "` is not in scope"
        Just (eff, arity) -> do
          env <- currentEnv
          a <- makeEffectClosure env arity eff name
          pure (env, Val, a)

findBindingEnvMaybe :: EnvId -> Text -> Interp (Maybe (EnvId, Mutability, Address))
findBindingEnvMaybe eid name = go Set.empty eid
  where
    go visited eid' = do
      when (Set.member eid' visited) $
        rtError $ "internal error: the environment chain of " <> pretty eid' <> " is cyclic"
      env <- getEnv eid'
      case Map.lookup name env.bindings of
        Just (m,a) -> pure $ Just (eid', m, a)
        Nothing -> case env.parent of
          Just p -> go (Set.insert eid' visited) p
          Nothing -> pure Nothing

-- | An operation of an effect whose handler is currently installed.
--
--   Operations are not always lexically visible where they are used: a thunk
--   created outside a handler and forced inside it — @loop {break 1}@ — closes
--   over the caller's environment, which has no binding for @break@.  The type
--   checker admits the call because the effect is named in the expected type,
--   so the interpreter resolves the name through the handler stack, innermost
--   handler first, exactly as 'callEffect' selects the clause to run.
findStackOperation :: Text -> Interp (Maybe (ECons, Int))
findStackOperation name = do
  stack <- gets sKstack
  let matches =
        [ (h.hEffect, arity)
        | h <- stack
        , Just arity <- [Map.lookup name h.hArities]
        ]
  case matches of
    [] -> pure Nothing
    ((eff, arity) : _)
      -- The name alone does not say which effect an unbound operation belongs
      -- to.  If two handlers on the stack provide it, choosing the innermost
      -- one would silently run the wrong operation; report the ambiguity.
      | all ((== effectName eff) . effectName . fst) matches ->
          pure $ Just (eff, arity)
      | otherwise ->
          rtError $ T.concat [
              "the operation `", name, "` is provided by more than one effect on the handler stack (",
              T.intercalate ", " [ "`" <> effectName e <> "`" | e <- nub (map fst matches) ],
              "), so it cannot be resolved by name"
            ]

getCell :: Env -> Text -> Maybe (Mutability, Address)
getCell e x = Map.lookup x e.bindings

-- | The target of a boxed mutable binding, or 'Nothing' for an ordinary
--   binding whose cell holds the value itself.
varBoxTarget :: Address -> Interp (Maybe Address)
varBoxTarget addr = fmap fst <$> varBoxDetails addr

-- | The target cell and optional record-field link of a boxed binding.
varBoxDetails :: Address -> Interp (Maybe (Address, Maybe (EnvId, Text)))
varBoxDetails addr = readCell addr >>= \case
  VVarBox target link -> pure (Just (target, link))
  _ -> pure Nothing

-- | The cell a read of a binding names.  A mutable binding of an enum `var`
--   field keeps its box cell, and a read yields the cell the box names.
bindingValueAddr :: Mutability -> Address -> Interp Address
bindingValueAddr Var addr = varBoxTarget addr >>= maybe (pure addr) pure
bindingValueAddr _ addr = pure addr

getRef :: Env -> Text -> Maybe Address
getRef e x = snd <$> getCell e x

-- | Read a cell.  Reading a cell always succeeds: a cell exists exactly while
--   something can reach it, which is what moving the store to the Haskell heap
--   buys us.
--
--   A forwarding cell ('VIndirect') is followed to the cell it points at, so no
--   reader has to know that the trampoline left one behind.  The loop is in IO
--   and not in 'Interp', so a long chain costs no stack.
readCell :: Address -> Interp Value
readCell = liftIO . follow
  where
    follow a = do
      v <- readIORef (addrCell a)
      case v of
        VIndirect target -> follow target
        _ -> pure v

-- | Overwrite a cell.  Used by the evaluator when a thunk becomes its value
--   (the heap is write-once except for that) and by the copy that a snapshot
--   writes into a fresh cell.
writeCell :: Address -> Value -> Interp ()
writeCell a v = liftIO $ writeIORef (addrCell a) v

-- | A fresh cell holding @v@.
freshCell :: Value -> Interp Address
freshCell v = do
  n <- nextFrom =<< gets sNextAddr
  ref <- liftIO $ newIORef v
  pure Address {addrId = n, addrCell = ref}

-- | Код замыкания (нужен, чтобы снимок мог переписать функцию, а не только её данные)
--
--   The name is what printing has to say about a function, and it is the only
--   thing a reader can check: an address or a heap id says nothing, and two
--   different functions would print alike.  A lambda has no name, so it says
--   that it is one; @CodeNative@ is the name the library binds a value to, so
--   a builtin prints as what the program calls it.
--
--   'Partial' marks a stage of a curried application.  The name still says
--   which function it came from, which is what a reader wants, and the word
--   says that the value is not that function — it is missing arguments.
data Stage = Whole | Partial

data Code
  = CodeLam Bool IR.Lambda
  -- | The hidden type parameters still to be consumed, then the value
  --   arguments.  Keeping the two lists apart lets a snapshot rebuild the
  --   chain and lets an ordinary `apply` say why it cannot call the value.
  --   The 'Bool' is the frozen flag: a closure copied by a snapshot runs its
  --   body as snapshot code, and a value that body returns may not be an
  --   enumeration with mutable content.
  | CodeFun Bool Stage Text [Text] [Text] IR.Block
  | CodeNative Stage Text

-- | Whether a closure is snapshot code.
codeFrozen :: Code -> Bool
codeFrozen = \case
  CodeLam f _ -> f
  CodeFun f _ _ _ _ _ -> f
  CodeNative _ _ -> False

-- | How a function prints.  A value with no recorded code (a continuation, an
--   effect operation built on the fly) says only that it is a function, which
--   is true and says nothing it cannot support.
codeName :: Maybe Code -> Text
codeName = \case
  Just (CodeFun _ Whole n _ _ _) -> n
  Just (CodeFun _ Partial n _ _ _) -> partialName n
  Just (CodeLam _ _) -> "<lambda>"
  Just (CodeNative Whole n) -> n
  Just (CodeNative Partial n) -> partialName n
  Nothing -> "<function>"

partialName :: Text -> Text
partialName n = T.concat ["<partial: ", n, ">"]

-- | События мутации (теорема об эффектах): чтение var, перепривязка, создание var, чтение снимком
data Event = EvRead | EvRebind | EvCreate | EvSnapRead
  deriving (Eq, Ord, Show)

data InterpState = InterpState
  { sEnv        :: IORef EnvId           -- ^ the scope the evaluator is in
  , sKstack     :: [HandlerFrame]
  , sNextAddr   :: IORef Int
  , sNextEnv    :: IORef Int
  , sNextCont   :: IORef Int             -- ^ identifies a handler continuation
  , sUsedConts  :: IS.IntSet            -- ^ continuations already resumed
  , sContAddrs  :: IS.IntSet            -- ^ heap addresses holding a continuation
  , sNextHandler :: IORef Int            -- ^ identifies an installed handler
  , sFreezeMemo :: IntMap Address        -- было Map Address Address
  , sTrace      :: Bool
  , sEvents     :: Map Event Int
  , sNoMemo     :: Bool
  , sForcing    :: IORef IS.IntSet      -- ^ cells whose value is being computed
  , sSpan       :: IORef Span            -- ^ where the interpreter currently is
  , sCmdArgs    :: [String]              -- ^ the command line, read by `System@args`
  , sVarCtors   :: Set Text              -- ^ constructors that allocate a `var` field
  , sConstantNames :: Map Int Text       -- ^ qualified names of module constants, by cell id
  , sEnumDefs   :: Map Text EnumDef      -- ^ declarations for the run-time enum check
  , sFrozen     :: Bool                  -- ^ evaluating snapshot code right now
  , sNetHandles :: IntMap NetHandle      -- ^ open sockets and listeners, by handle
  , sNextNetHandle :: Int                -- ^ the next handle number
  , sForeignEntries :: IntMap ForeignEntry -- ^ live foreign resources, by entry
  , sNextForeignEntry :: Int              -- ^ the next entry number; never reused
  , sNextForeignGeneration :: Int         -- ^ the next generation; never reused
  , sForeignPolicy :: Maybe ForeignPolicy -- ^ allowlist and manifest for this run
  , sOpaqueDefs :: Map (Text, Text) OpaqueDef -- ^ every opaque declaration of the program
  , sForeignEffectOps :: Map (FilePath, Text) [Text] -- ^ operation names per module effect
  , sLoadedForeignLibraries :: Map Text FR.LoadedLibrary -- ^ libraries loaded once
  , sForeignSymbols :: Map (Text, Text) FR.ForeignSymbol -- ^ resolved C symbols
  , sForeignClosers :: Map (Text, Text) ForeignOpRuntime -- ^ close op per foreign type
  , sForeignOpsByLib :: Map (Text, Text) ForeignOpRuntime -- ^ foreign ops by library and name
  , sUseCleanups :: [UseCleanup]          -- ^ active using scopes, newest first
  , sNextCleanup :: Int                   -- ^ identifies a using scope
  , sContCleanups :: IntMap [Int]         -- ^ cleanup stack snapshot per continuation
  }

-- | An open TCP socket or listening socket.  The language sees only the
--   number; the interpreter keeps the real socket here.
data NetHandle
  = NetSocket NS.Socket
  | NetListener NS.Socket

type Clause = [Address] -> (Address -> Interp Address) -> Interp Address

data HandlerFrame = HandlerFrame {
  -- | Distinguishes nested handlers of the same effect, so that a captured
  --   continuation can be checked against the handler that created it.
  hId         :: Int,
  hEffect     :: ECons,
  hClauses    :: Map Text Clause,
  -- | Arity of each clause, so that a name reached through the stack can be
  --   turned into the same curried operation closure a lexical binding holds.
  hArities    :: Map Text Int,
  hThen       :: Address -> Interp Address
}

-- | A failure of the interpreter itself: a value of the wrong shape reached a
--   primitive, an address was read after it was freed, a handler went missing.
--
--   These are never consequences of a well-typed program, so reaching one is a
--   bug — but a bug should be a message with a position, not an exception that
--   unwinds through the user's screen.
data InterpError = InterpError {
    ieMessage :: Text
  , ieSpan    :: Span
  , ieCode    :: Maybe Text
  } deriving (Eq)

instance Pretty InterpError where
  pretty = ieMessage

-- | 'show' is used by the few places that print a value of this type; make it
--   print the message rather than a constructor application.
instance Show InterpError where
  show = T.unpack . ieMessage

-- | Raise a runtime error at the node currently being evaluated.
rtError :: Text -> Interp a
rtError msg = do
  sp <- currentSpan
  raise sp msg

raise :: Span -> Text -> Interp a
raise sp msg = lift $ throwError (InterpError msg sp Nothing)

-- | A mistake the program itself reports through the effect @Error@ (a
--   division by zero, an unhandled @error@).  It carries a code of its own: it
--   is not an interpreter bug, so it must not read like one.
programError :: Text -> Interp a
programError msg = do
  sp <- currentSpan
  lift $ throwError (InterpError msg sp (Just "E0020"))

-- | Evaluate an action as snapshot code.  A false flag leaves the current
--   context alone: snapshot code calling an ordinary function propagates the
--   frozen context into that call, while a frozen closure called from ordinary
--   code turns it on and restores it when the call returns.
inFrozenIf :: Bool -> Interp a -> Interp a
inFrozenIf False act = act
inFrozenIf True act = do
  was <- gets sFrozen
  if was
    then act
    else do
      modify $ \st -> st {sFrozen = True}
      result <- act
      modify $ \st -> st {sFrozen = False}
      pure result

-- | Record the enumeration declarations of a unit so the run-time backstop can
--   tell whether an enum value's content contains mutable state.
registerEnumDefs :: [EnumDef] -> Interp ()
registerEnumDefs defs =
  modify $ \st -> st {sEnumDefs = Map.union (Map.fromList [(enumName d, d) | d <- defs]) st.sEnumDefs}

-- | Refuse an enumeration built by snapshot code if its content contains
--   mutable state.  The checker catches visible types statically; a value
--   hidden behind polymorphism or a closure reaches this backstop at run time.
checkFrozenEnum :: Address -> Interp ()
checkFrozenEnum a = do
  frozen <- gets sFrozen
  when frozen $ do
    mutable <- enumValueHasMutableState a
    when mutable $
      programError "a snapshot cannot freeze an enumeration whose content contains mutable state"

-- | The diagnostic code a runtime error is reported under.  A program that is
--   well typed only reaches one of these by running out of memory; the rest are
--   interpreter bugs, which are still worth a stable identifier in a report.
errorCodeOf :: InterpError -> Maybe Text
errorCodeOf = ieCode

-- | Mонада интерпретации: CPS с IO, ошибки — отдельный канал.
--
--   'ExceptT' sits under 'ContT' so that an error aborts the whole evaluation,
--   including continuations captured by 'callCC': a runtime error is not
--   something a handler clause may resume from.
type Interp a = ContT Value (ExceptT InterpError (StateT InterpState IO)) a

-- | Run an interpretation, keeping the final state.
runInterp :: Interp Value -> InterpState -> IO (Either InterpError Value, InterpState)
runInterp action = runStateT (runExceptT (runContT action pure))

-- | Запуск интерпретации
--
--   Running out of memory is a property of the program being run, not a bug of
--   the interpreter, so it is reported as a diagnostic: with the source
--   position of @main@ and a code, like every other failure.  Without the catch
--   the RTS prints a message with no position and exits.
interpret :: IR.Chunk -> [String] -> IO (Either InterpError Value)
interpret chunk cmdArgs =
  runTop (mainSpan chunk) cmdArgs (\_ -> evalChunk chunk)

-- | Set the process streams to UTF-8.
--
--   Text files, the standard streams and process output are all UTF-8, not
--   the host locale: the language's strings are Unicode and its source is
--   read as UTF-8, so `chr 233` must print and round-trip under `LC_ALL=C`.
useUtf8Streams :: IO ()
useUtf8Streams = do
  SIO.hSetEncoding SIO.stdin SIO.utf8
  SIO.hSetEncoding SIO.stdout SIO.utf8
  SIO.hSetEncoding SIO.stderr SIO.utf8

-- | Run an action as the whole program of a fresh interpreter.
--
--   This is the harness every evaluator shares: a root environment, the
--   builtin bindings, the command line, out-of-memory reported as a
--   diagnostic at the program's span, and the network handles closed when the
--   run ends.  The action receives the root and starts with it as the current
--   scope; an evaluator that installs module scopes (the interpreter) does so
--   itself, and one that needs no modules (TROLL in beta) reads the natives
--   straight from the root.
runTop :: Span -> [String] -> (EnvId -> Interp Value) -> IO (Either InterpError Value)
runTop = runTopWithPolicy Nothing

-- | 'runTop' with the project's foreign allowlist and manifest available to
--   the runtime.
runTopWithPolicy ::
     Maybe ForeignPolicy
  -> Span
  -> [String]
  -> (EnvId -> Interp Value)
  -> IO (Either InterpError Value)
runTopWithPolicy foreignPolicy sp cmdArgs action = do
  rootRef <- newIORef (Env Map.empty Nothing Nothing)
  let root = EnvId {envId = 0, envCell = rootRef}
  initialState <- (\st -> st {sCmdArgs = cmdArgs, sForeignPolicy = foreignPolicy})
    <$> initialInterpState root
  outcome <- try $ runInterp (do
    setCurrentEnv root
    _ <- buildInitialEnv cmdArgs
    action root
    ) initialState

  case outcome of
    Right (result, finalState) -> do
      void $ runInterp (shutdownForeignHandles >> pure VNil) finalState
      closeAllNetHandles finalState
      pure result
    Left e -> case fromException e of
      Just async | async == HeapOverflow || async == StackOverflow ->
        pure (Left (heapError sp async))
      _ -> throwIO e

-- | Run a whole program.
--
--   Every module gets an environment of its own, whose parent is the root (the
--   native values).  A module's own declarations are bound there first, so a
--   recursive function closes over an environment that will hold its own name;
--   then the names the module imported are copied in under the spelling this
--   file writes.  Copying the address rather than the value keeps one instance
--   of each function per program, and two private @helper@s of two modules are
--   simply two addresses in two environments.
--
--   Only the entry module's @main@ is called: a library is a program too, and
--   running it would mean running the first module of the import graph, which
--   is not what a reader asked for.
interpretProgram :: Program IR.TopLevelStat -> [String] -> IO (Either InterpError Value)
interpretProgram = interpretProgramWithPolicy Nothing

-- | 'interpretProgram' with the project's foreign allowlist and manifest.
interpretProgramWithPolicy ::
     Maybe ForeignPolicy
  -> Program IR.TopLevelStat
  -> [String]
  -> IO (Either InterpError Value)
interpretProgramWithPolicy foreignPolicy prog cmdArgs = do
  useUtf8Streams
  runTopWithPolicy foreignPolicy (programMainSpan prog) cmdArgs $ \root -> do
    envs <- evalProgram prog root
    case Map.lookup (progEntry prog) envs of
      Nothing -> rtError $ T.concat [
          "internal error: the entry module `", T.pack (progEntry prog),
          "` is not part of the program"
        ]
      Just eid -> do
        setCurrentEnv eid
        runEntry (findMainOf prog) eid

-- | The event check @interpretProgram@ runs once @main@ returns, as a step of
--   its own.  A machine run needs the same line: the check is the interpreter's
--   theorem about the rows, and the events the interpreted declarations logged
--   are the same events, so the report has to come out byte for byte.
reportProgramEvents :: Program IR.TopLevelStat -> Interp ()
reportProgramEvents prog = case findMainOf prog of
  Just fd -> reportEvents (fst (IR.fRet fd))
  Nothing -> pure ()

-- | The body of @main@ in the entry module, as the position of a failure that
--   is not tied to a particular node.
programMainSpan :: Program IR.TopLevelStat -> Span
programMainSpan prog = case findMainOf prog of
  Just fd -> IR.blockSpan (IR.fBlock fd)
  Nothing -> noSpan

findMainOf :: Program IR.TopLevelStat -> Maybe IR.FunctDecl
findMainOf prog = listToMaybe
  [ fd
  | u <- progUnits prog
  , (p, Module _ decls) <- unitModules u
  , p == progEntry prog
  , IR.SFunctDef fd <- decls
  , IR.fName fd == "main"
  ]

-- | Give every module of the program an environment, in dependency order.
evalProgram :: Program IR.TopLevelStat -> EnvId -> Interp (Map FilePath EnvId)
evalProgram prog root = do
  envs <- foldM unitStep Map.empty (progUnits prog)
  initializeProgramConstants prog envs
  pure envs
  where
    unitStep envs (Unit _ mods) = do
      -- Every member of a unit gets its environment before any of them is
      -- filled: a cycle has no first module, and a closure only needs the
      -- environment to exist.
      fresh <- forM mods $ \(p, m) -> do
        eid <- newEnv Env {bindings = Map.empty, parent = Just root, fieldCache = Nothing}
        pure (p, eid, m)
      -- Own declarations first: a function's body may call any function of its
      -- own module, including itself.
      forM_ fresh $ \(p, eid, m) -> evalModule p (mhName (modHeader m)) eid (modDecls m)
      -- Then the imported names, copied from the module that declares them.
      -- The members of this unit are already in the map: a cycle imports from
      -- itself just like any other module, and the other member's environment
      -- exists by now even though the unit as a whole is not finished.
      let here = Map.fromList [ (p, eid) | (p, eid, _) <- fresh ]
          known = Map.union here envs
      forM_ fresh $ \(_, eid, m) -> linkImports known eid m
      pure $ Map.union here envs

    linkImports envs eid m = do
      forM_ (tableEntries (mhResolved (modHeader m))) $ \(local, imp) ->
        -- A native operation (`Op`) is a value in the root environment even
        -- though the checker calls it an effect, so a renamed one is copied
        -- like a renamed native function.  A module's own effect operations
        -- stay in the checker's scope and are resolved through the handler
        -- stack, so only its functions are copied.
        case imOrigin imp of
          -- A native declaration lives in the root environment under its
          -- module-qualified key; the module gets a local binding under the
          -- spelling it imported.
          FromNative moduleName ->
            copyFrom eid root local (nativeKey moduleName (imName imp))
          -- A foreign effect brings its operations as callable bindings: they
          -- are not a table value of their own, so the effect's declared
          -- operation names are copied from the declaring module.
          FromModule path
            | imKind imp == KindEffect -> case Map.lookup path envs of
                Nothing -> pure ()
                Just src -> do
                  ops <- gets (Map.findWithDefault [] (path, imName imp) . sForeignEffectOps)
                  forM_ ops $ \op -> copyFrom eid src op op
          FromModule _
            | imKind imp /= KindFunct && imKind imp /= KindVal -> pure ()
          FromModule path -> case Map.lookup path envs of
            Nothing -> pure ()
            Just src -> copyFrom eid src local (imName imp)
      -- A qualified spelling is a binding of its own, so a local variable of
      -- the same unqualified name cannot shadow it.  The imports are bound by
      -- now, and a constructor of the module itself is bound by 'evalModule'
      -- before this runs.
      forM_ (qualifiedAliases (modHeader m)) $ \(qualified, alias) ->
        findBindingEnvMaybe eid (qaLocal alias) >>= \case
          Just (_, mut, addr) -> do
            _ <- modifyEnv eid $ \env ->
              env {bindings = Map.insert qualified (mut, addr) env.bindings}
            pure ()
          Nothing -> pure ()

    copyFrom eid src local declared =
      findBindingEnvMaybe src declared >>= \case
        Just (_, mut, addr) -> do
          _ <- modifyEnv eid $ \env ->
            env {bindings = Map.insert local (mut, addr) env.bindings}
          pure ()
        Nothing -> pure ()

-- | Force every module constant once before the program's entry point runs.
--   The units are already in dependency order, and within a unit the modules
--   and declarations keep their source order; forcing a cell on demand during
--   another initializer reaches the same cell and reports a cycle instead of
--   looping.
initializeProgramConstants :: Program IR.TopLevelStat -> Map FilePath EnvId -> Interp ()
initializeProgramConstants prog envs =
  forM_ (progUnits prog) $ \(Unit _ mods) ->
    forM_ mods $ \(p, Module _ decls) ->
      forM_ [ cd | IR.SConstDef cd <- decls ] $ \cd ->
        case Map.lookup p envs of
          Nothing -> pure ()
          Just eid -> do
            env <- getEnv eid
            case Map.lookup (IR.tcName cd) env.bindings of
              Just (_, addr) -> void (whnfAddr addr)
              Nothing -> pure ()

-- | Bind one module's own declarations into an environment.
evalModule :: FilePath -> Text -> EnvId -> [IR.TopLevelStat] -> Interp ()
evalModule modulePath moduleName env0 chunk = do
  forM_ [d | IR.SOpaqueDef d <- chunk] $ \d ->
    modify $ \st -> st {sOpaqueDefs = Map.insert (opaqueModule d, opaqueName d) d st.sOpaqueDefs}
  forM_ [d | IR.SForeignEffectDef d <- chunk] $ \d ->
    modify $ \st -> st {sForeignEffectOps = Map.insert
      (modulePath, foreignEffectName d) [ op | (op, _, _) <- foreignEffectOps d ] st.sForeignEffectOps}
  bindForeignOperations chunk env0
  let functDefs = [fd | IR.SFunctDef fd <- chunk, IR.fName fd /= "main"]
  forM_ functDefs $ \fd -> do
    let cache = case fst (IR.fRet fd) of
          Just fxs -> if isPureClosure fxs then Just IM.empty else Nothing
          _ -> Just IM.empty
    fn <- makeTopLevelClosure env0 fd
    void $ bindValIn env0 (IR.fName fd) $ VClosure env0 cache
          (Just (CodeFun False Whole (IR.fName fd) fd.fHiddenTypes
            (map fst $ IR.fArgs fd) (IR.fBlock fd))) fn

  -- The constructors of a declared enumeration are ordinary functions of the
  -- module's scope, so a value is built by applying one: `Some 5`.
  let enumDefs = [ed | IR.SEnumDef ed <- chunk]
      allocatesCell c = any (\(m, _, _) -> m == Var) (enumCaseFields c)
      varCtors =
        Set.fromList
          [ enumCaseName c
          | def <- enumDefs
          , c <- enumCases def
          , allocatesCell c
          ]
  registerEnumDefs enumDefs
  modify $ \st -> st {sVarCtors = Set.union varCtors st.sVarCtors}
  forM_ enumDefs $ \def ->
    forM_ (enumCases def) $ \c -> do
      let muts = [m | (m, _, _) <- enumCaseFields c]
      ctor <- makeConstructor env0 (enumCaseName c) muts
      void $ bindValAddrIn env0 (enumCaseName c) ctor
  void $ bindModuleConstants moduleName env0 chunk

-- | Bind one module's @module val@ declarations as lazy cells.  The cell is
--   forced at startup by 'initializeProgramConstants' (or on demand when
--   another initializer reads it), so the initializer is evaluated once.
bindModuleConstants :: Text -> EnvId -> [IR.TopLevelStat] -> Interp [Address]
bindModuleConstants moduleName env0 chunk = forM [ cd | IR.SConstDef cd <- chunk ] $ \cd -> do
  addr <- alloc (VThunk (IR.tcExpr cd) env0)
  void $ bindValAddrIn env0 (IR.tcName cd) addr
  modify $ \st -> st {sConstantNames =
    Map.insert (addrId addr) (moduleName <> "::" <> IR.tcName cd) (sConstantNames st)}
  pure addr

-- | An out-of-memory condition as a diagnostic.  Kept separate from 'interpret'
--   so that the mapping can be tested without actually exhausting memory.
heapError :: Span -> AsyncException -> InterpError
heapError sp HeapOverflow = InterpError (outOfMemory "heap") sp (Just "E0019")
heapError sp StackOverflow = InterpError (outOfMemory "stack") sp (Just "E0019")
heapError sp _ = InterpError outOfMemoryNoRts sp (Just "E0019")

-- | The message of an out-of-memory diagnostic.  It names the resource, because
--   the two are exhausted for different reasons and a reader needs to know
--   which one to look at.
outOfMemory :: Text -> Text
outOfMemory resource = T.concat [
    "the program ran out of memory: the ", resource, " was exhausted. ",
    "A long recursion keeps a frame per call, because the interpreter delays ",
    "the rest of a block instead of returning from it, and a chain of delayed ",
    "computations is live data as well."
  ]

outOfMemoryNoRts :: Text
outOfMemoryNoRts = "the program ran out of memory"

-- | Call the entry module's @main@.
runEntry :: Maybe IR.FunctDecl -> EnvId -> Interp Value
runEntry mainDecl eid = case mainDecl of
  Nothing -> liftIO (putStrLn "Warning: No 'main' function found") >> pure VNil
  Just fd -> do
    -- `main` is `() -> ...`: the entry point is called with the unit value.
    unit <- alloc VNil
    fn <- makeTopLevelClosure eid fd
    resultAddr <- fn unit
    result <- whnfAddr resultAddr
    reportEvents (fst $ IR.fRet fd)
    readCell result
mainSpan :: IR.Chunk -> Span
mainSpan chunk = case findMain chunk of
  Just (IR.SFunctDef fd) -> IR.blockSpan fd.fBlock
  _ -> noSpan

-- | Операция эффекта: арность и клауза объявляются вместе (единственный источник арности)
data Op = Op {
  opArity  :: Int,
  opClause :: Clause
}

-- | The arity a built-in operation was declared with.  A call site cannot
--   give it: the second parameter of @trace@ is polymorphic, so @trace 'fn'
--   add1@ instantiates the type variable with a function and the instantiated
--   type grows an arrow that is not an argument.  The clause is the single
--   source of arity (schema 4.8 keeps it in the operation entry), so the
--   generator asks here.
builtinOpArity :: Text -> Maybe Int
builtinOpArity name =
  case [ opArity o | (_, ops) <- globalOps, (n, o) <- ops, n == name ] of
    (a : _) -> Just a
    [] -> Nothing

-- | Встроенные эффекты и их операции
globalOps :: [(ECons, [(Text, Op)])]
globalOps = [
    (Eff.elabel "Output", [
      ("say", Op 1 $ \case
        [addrArg] -> \_ -> do
          liftIO . putStr . T.unpack =<< stringify =<< forceDisplayValue addrArg
          alloc VNil
        args -> \_ -> arityError "say" 1 args),
      ("sayn", Op 1 $ \case
        [addrArg] -> \_ -> do
          liftIO . putStrLn . T.unpack =<< stringify =<< forceDisplayValue addrArg
          alloc VNil
        args -> \_ -> arityError "sayn" 1 args),
      ("trace", Op 2 $ \case
        [labelArg, valArg] -> \_ -> do
          -- `trace` reads `String -> `A -> {Output} `A`: the label
          -- says where the value came from, and the value is shown, not its
          -- thunk.  The cell is forced in place and the argument address is
          -- returned, so the result is the value the label described.
          label <- forceValue labelArg >>= \case
            VString s -> pure s
            other -> stringify other
          v <- forceDisplayValue valArg
          shown <- stringify v
          liftIO $ putStrLn $ T.unpack $ T.concat [label, ": ", shown]
          pure valArg
        args -> \_ -> arityError "trace" 2 args),
      ("esay", Op 1 $ \case
        [addrArg] -> \_ -> do
          text <- stringify =<< forceDisplayValue addrArg
          liftIO $ TIO.hPutStr SIO.stderr text
          alloc VNil
        args -> \_ -> arityError "esay" 1 args),
      ("esayn", Op 1 $ \case
        [addrArg] -> \_ -> do
          text <- stringify =<< forceDisplayValue addrArg
          liftIO $ TIO.hPutStrLn SIO.stderr text
          alloc VNil
        args -> \_ -> arityError "esayn" 1 args)
    ]),
    -- `error` has a clause at the bottom of the stack, so `1 / 0` is a
    -- diagnostic even when the program installs no handler of its own; a
    -- program that writes `under Error to ... handle | error e => ...` replaces
    -- it for the extent of the body.
    (Eff.elabel "Error", [
      ("error", Op 1 $ \case
        [addrArg] -> \_ -> do
          -- The message may be a computed string, so it must be forced:
          -- `readCell` would leave a thunk and `stringify` would print
          -- `!vthunk: ...!` instead of the text.
          v <- forceValue addrArg
          msg <- case v of
            VString s -> pure s
            other -> stringify other
          programError msg
        args -> \_ -> arityError "error" 1 args)
    ]),
    (Eff.elabel "Input", [
      ("read_string", Op 1 $ \_ _ -> do
        -- A line of input is text, not source: the whole line is the string,
        -- quotes and all.  Parsing it as a Mårran literal made `hello` an
        -- error and `'hello'` correct, which is the wrong way round for a
        -- program that asks a person for an answer.
        input <- readInputLine "read_string"
        alloc $ VString input),
      ("read_int", Op 1 $ \_ _ -> do
        input <- readInputLine "read_int"
        case Parser.parseFromText Parser.intLiteral input of
          Left _ -> rtError $ "`read_int` could not parse the line " <> quoted input
          Right i -> alloc $ VInt i),
      ("read_float", Op 1 $ \_ _ -> do
        input <- readInputLine "read_float"
        case Parser.parseFromText Parser.floatLiteral input of
          Left _ -> rtError $ "`read_float` could not parse the line " <> quoted input
          Right f -> alloc $ VFloat (Finite f)),
      ("read_boolean", Op 1 $ \_ _ -> do
        input <- readInputLine "read_boolean"
        case Parser.parseFromText Parser.bool input of
          Left _ -> rtError $ "`read_boolean` could not parse the line " <> quoted input
          Right b -> alloc $ VBoolean b),
      -- End of input is a value, not a diagnostic: a loop can stop at the
      -- last line without turning the last read into an error.
      ("input_eof", Op 1 $ \_ _ -> do
        -- A handle that was closed after a full read also has no more input.
        r <- liftIO $ try (SIO.hIsEOF SIO.stdin) :: Interp (Either IOException Bool)
        alloc $ VBoolean (either (const True) id r)),
      -- Everything that is left.  `Text` is strict, but the handle is read
      -- lazily; forcing the length reads the rest of the input before the
      -- value is handed back.  The text library closes the handle at end of
      -- file; `input_eof` treats a closed stdin as exhausted.
      ("read_all", Op 1 $ \_ _ -> do
        contents <- liftIO $ TIO.hGetContents SIO.stdin
        _ <- liftIO $ evaluate (T.length contents)
        alloc $ VString contents)
      , ("read_all_lines", Op 1 $ \_ _ -> do
        result <- liftIO readInputLines
        case result of
          Left e -> rtError $ "`read_all_lines` could not read the input: " <> T.pack (show e)
          Right ls -> do
            let cells acc [] = alloc (VArray (V.fromList (reverse acc)))
                cells acc (l : rest) = do
                  a <- alloc (VString l)
                  cells (a : acc) rest
            cells [] ls)
    ]),
    (Eff.elabel "Random", [
      ("random_int", Op 2 $ \case
        [minI, maxI] -> \_ -> do
          lo <- forceValue minI
          hi <- forceValue maxI
          case (lo, hi) of
            (VInt a, VInt b)
              -- A reversed range is a mistake, not a request to swap the
              -- bounds.  Generate on `Integer`, so the whole `Int` range is
              -- honoured instead of wrapping through the host `Int`.
              | a > b -> programError "`random_int`: the lower bound is greater than the upper bound"
              | otherwise -> do
                  r <- liftIO (randomRIO (a, b) :: IO Integer)
                  alloc $ VInt r
            _ -> rtError "`random_int` needs an Int as both its lower and upper bound"
        args -> \_ -> arityError "random_int" 2 args),
      ("random_float", Op 1 $ \_ _ -> do
        r <- liftIO $ fromFloatDigits <$> (randomRIO (0.0, 1.0) :: IO Double)
        alloc $ VFloat (Finite r)),
      ("random_boolean", Op 1 $ \_ _ -> alloc . VBoolean =<< randomIO),
      ("random_string", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VInt n | n <= 0 -> alloc $ VString ""
            VInt n -> do
              chars <- mapM (const $ chr <$> randomRIO (32, 126)) [1 :: Integer .. fromInteger n]
              alloc $ VString (T.pack chars)
            _ -> rtError "`random_string` needs an Int as its length"
        args -> \_ -> arityError "random_string" 1 args),
      -- Seed the process-wide generator.  Every `random_*` operation then
      -- draws from the same deliberately allocated sequence, which lets a
      -- test reproduce a run without changing the operations themselves.
      ("random_seed", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VInt n -> do
              liftIO $ setStdGen (mkStdGen (fromInteger n))
              alloc VNil
            _ -> rtError "`random_seed` needs an Int"
        args -> \_ -> arityError "random_seed" 1 args)
    ]),
    (Eff.elabel "Time", [
      ("ms", Op 1 $ \_ _ -> do
        cpuTime <- liftIO getCPUTime
        alloc $ VInt $ fromInteger $ cpuTime `div` 1_000_000_000),
      ("sleep", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VInt i -> liftIO (threadDelay $ fromInteger i) >> alloc VNil
            _ -> rtError "`sleep` needs an Int as its duration in microseconds"
        args -> \_ -> arityError "sleep" 1 args),
      -- A non-decreasing clock with an arbitrary zero, for measuring durations.
      ("monotonic_ms", Op 1 $ \_ _ -> do
        ns <- liftIO getMonotonicTimeNSec
        alloc $ VInt $ fromIntegral (ns `div` 1_000_000)),
      -- Wall-clock milliseconds since the Unix epoch.
      ("unix_ms", Op 1 $ \_ _ -> do
        t <- liftIO getPOSIXTime
        alloc $ VInt (round (t * 1000) :: Integer)),
      -- The current UTC offset, in minutes east of UTC.  It includes daylight
      -- saving, and it is the offset now, not the offset of a historical date.
      ("local_offset_minutes", Op 1 $ \_ _ -> do
        tz <- liftIO getCurrentTimeZone
        alloc $ VInt $ fromIntegral (timeZoneMinutes tz))
    ]),
    -- `Env`: the process environment.
    (Eff.elabel "Env", [
      ("get_env", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString name -> do
              -- A missing variable reads as the empty string: the row has no
              -- `Error`, so the program has to decide what a missing name
              -- means, and `length (get_env name)` is a natural test.
              found <- liftIO $ lookupEnv (T.unpack name)
              alloc $ VString (maybe "" T.pack found)
            other -> rtError $ "`get_env` expected a String, but got " <> describe other
        args -> \_ -> arityError "get_env" 1 args),
      ("set_env", Op 2 $ \case
        [nameAddr, valueAddr] -> \_ -> do
          nameV <- forceValue nameAddr
          valueV <- forceValue valueAddr
          case (nameV, valueV) of
            (VString name, VString value) -> do
              liftIO $ setEnv (T.unpack name) (T.unpack value)
              alloc VNil
            _ -> rtError "`set_env` needs a String as both the name and the value"
        args -> \_ -> arityError "set_env" 2 args),
      ("env_has", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString name -> do
              found <- liftIO $ lookupEnv (T.unpack name)
              alloc $ VBoolean (isJust found)
            other -> rtError $ "`env_has` expected a String, but got " <> describe other
        args -> \_ -> arityError "env_has" 1 args),
      ("unset_env", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString name -> do
              liftIO $ unsetEnv (T.unpack name)
              alloc VNil
            other -> rtError $ "`unset_env` expected a String, but got " <> describe other
        args -> \_ -> arityError "unset_env" 1 args),
      ("env_names", Op 1 $ \_ _ -> do
        pairs <- liftIO environmentPairs
        addrs <- mapM (alloc . VString . T.pack . fst) pairs
        alloc $ vArrayValue addrs)
    ]),
    -- `File`.  Every operation that can fail reports the
    -- failure through `Error`, the same way `/` reports a zero divisor, so a
    -- program can catch it with `try` or `under Error`.
    (Eff.elabel "File", [
      ("read_file", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString path -> do
              r <- liftIO $ try (BS.readFile (T.unpack path)) :: Interp (Either IOException BS.ByteString)
              case r of
                Left e -> fileError "read_file" path e
                Right bytes -> case TE.decodeUtf8' bytes of
                  Left e -> callError $ T.concat [
                      "`read_file` on `", path, "`: the file is not valid UTF-8: ",
                      T.pack (show e)]
                  Right contents -> alloc $ VString contents
            other -> rtError $ "`read_file` expected a String, but got " <> describe other
        args -> \_ -> arityError "read_file" 1 args),
      ("write_file", Op 2 $ \case
        [pathAddr, textAddr] -> \_ -> withFilePathAndText "write_file" pathAddr textAddr $ \path text -> do
          r <- liftIO $ try (BS.writeFile (T.unpack path) (TE.encodeUtf8 text)) :: Interp (Either IOException ())
          either (fileError "write_file" path) (const $ alloc VNil) r
        args -> \_ -> arityError "write_file" 2 args),
      ("append_file", Op 2 $ \case
        [pathAddr, textAddr] -> \_ -> withFilePathAndText "append_file" pathAddr textAddr $ \path text -> do
          r <- liftIO $ try (BS.appendFile (T.unpack path) (TE.encodeUtf8 text)) :: Interp (Either IOException ())
          either (fileError "append_file" path) (const $ alloc VNil) r
        args -> \_ -> arityError "append_file" 2 args),
      ("exists", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString path -> do
              -- The row has no `Error`, so a path the system rejects is simply
              -- not there, not a failure of the operation.
              there <- liftIO $ Dir.doesPathExist (T.unpack path)
              alloc $ VBoolean there
            other -> rtError $ "`exists` expected a String, but got " <> describe other
        args -> \_ -> arityError "exists" 1 args),
      ("is_file", Op 1 $ \case
        [addr] -> \_ -> withPath "is_file" addr $ \path -> do
          -- A path the system rejects is simply not a file.
          there <- liftIO $ Dir.doesFileExist (T.unpack path)
          alloc $ VBoolean there
        args -> \_ -> arityError "is_file" 1 args),
      ("is_dir", Op 1 $ \case
        [addr] -> \_ -> withPath "is_dir" addr $ \path -> do
          there <- liftIO $ Dir.doesDirectoryExist (T.unpack path)
          alloc $ VBoolean there
        args -> \_ -> arityError "is_dir" 1 args),
      ("walk", Op 1 $ \case
        [addr] -> \_ -> withPath "walk" addr $ \path -> do
          r <- liftIO $ try (walkFiles (T.unpack path))
            :: Interp (Either IOException [FilePath])
          case r of
            Left e -> fileError "walk" path e
            Right files -> do
              addrs <- mapM (alloc . VString . T.pack) files
              alloc $ vArrayValue addrs
        args -> \_ -> arityError "walk" 1 args),
      ("delete_file", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString path -> do
              r <- liftIO $ try (Dir.removeFile (T.unpack path)) :: Interp (Either IOException ())
              either (fileError "delete_file" path) (const $ alloc VNil) r
            other -> rtError $ "`delete_file` expected a String, but got " <> describe other
        args -> \_ -> arityError "delete_file" 1 args),
      ("list_directory", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString path -> do
              r <- liftIO $ try (Dir.listDirectory (T.unpack path)) :: Interp (Either IOException [FilePath])
              case r of
                Left e -> fileError "list_directory" path e
                Right entries -> do
                  addrs <- mapM (alloc . VString . T.pack) entries
                  alloc $ vArrayValue addrs
            other -> rtError $ "`list_directory` expected a String, but got " <> describe other
        args -> \_ -> arityError "list_directory" 1 args),
      -- Binary files.  The value is a byte string: the host buffer goes into
      -- `VBytes` and back without one cell per byte.
      ("read_bytes", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString path -> do
              r <- liftIO $ try (BS.readFile (T.unpack path)) :: Interp (Either IOException BS.ByteString)
              case r of
                Left e -> fileError "read_bytes" path e
                Right bytes -> bytesAddress bytes
            other -> rtError $ "`read_bytes` expected a String, but got " <> describe other
        args -> \_ -> arityError "read_bytes" 1 args),
      ("write_bytes", Op 2 $ \case
        [pathAddr, bytesAddr] -> \_ -> do
          pathV <- forceValue pathAddr
          case pathV of
            VString path -> do
              bytes <- forceBytes "write_bytes" bytesAddr
              r <- liftIO $ try (BS.writeFile (T.unpack path) bytes) :: Interp (Either IOException ())
              either (fileError "write_bytes" path) (const $ alloc VNil) r
            other -> rtError $ "`write_bytes` expected a String, but got " <> describe other
        args -> \_ -> arityError "write_bytes" 2 args),
      ("append_bytes", Op 2 $ \case
        [pathAddr, bytesAddr] -> \_ -> do
          pathV <- forceValue pathAddr
          case pathV of
            VString path -> do
              bytes <- forceBytes "append_bytes" bytesAddr
              r <- liftIO $ try (BS.appendFile (T.unpack path) bytes) :: Interp (Either IOException ())
              either (fileError "append_bytes" path) (const $ alloc VNil) r
            other -> rtError $ "`append_bytes` expected a String, but got " <> describe other
        args -> \_ -> arityError "append_bytes" 2 args),
      ("rename_file", Op 2 $ \case
        [fromAddr, toAddr] -> \_ -> withTwoPaths "rename_file" fromAddr toAddr $ \from to -> do
          r <- liftIO $ try (Dir.renameFile (T.unpack from) (T.unpack to))
            :: Interp (Either IOException ())
          either (fileError "rename_file" from) (const $ alloc VNil) r
        args -> \_ -> arityError "rename_file" 2 args),
      ("make_directory", Op 1 $ \case
        [addr] -> \_ -> withPath "make_directory" addr $ \path -> do
          r <- liftIO $ try (Dir.createDirectory (T.unpack path)) :: Interp (Either IOException ())
          either (fileError "make_directory" path) (const $ alloc VNil) r
        args -> \_ -> arityError "make_directory" 1 args),
      ("make_directory_all", Op 1 $ \case
        [addr] -> \_ -> withPath "make_directory_all" addr $ \path -> do
          r <- liftIO $ try (Dir.createDirectoryIfMissing True (T.unpack path))
            :: Interp (Either IOException ())
          either (fileError "make_directory_all" path) (const $ alloc VNil) r
        args -> \_ -> arityError "make_directory_all" 1 args),
      ("remove_directory", Op 1 $ \case
        [addr] -> \_ -> withPath "remove_directory" addr $ \path -> do
          r <- liftIO $ try (Dir.removeDirectory (T.unpack path)) :: Interp (Either IOException ())
          either (fileError "remove_directory" path) (const $ alloc VNil) r
        args -> \_ -> arityError "remove_directory" 1 args),
      ("size", Op 1 $ \case
        [addr] -> \_ -> withPath "size" addr $ \path -> do
          r <- liftIO $ try (Dir.getFileSize (T.unpack path)) :: Interp (Either IOException Integer)
          either (fileError "size" path) (alloc . VInt) r
        args -> \_ -> arityError "size" 1 args),
      ("modified_ms", Op 1 $ \case
        [addr] -> \_ -> withPath "modified_ms" addr $ \path -> do
          r <- liftIO $ try (Dir.getModificationTime (T.unpack path))
            :: Interp (Either IOException UTCTime)
          case r of
            Left e -> fileError "modified_ms" path e
            Right t -> alloc $ VInt (round (utcTimeToPOSIXSeconds t * 1000) :: Integer)
        args -> \_ -> arityError "modified_ms" 1 args)
    ]),
    -- `System`.
    (Eff.elabel "System", [
      -- The command line is read when the program asks for it: an `args ()`
      -- in a library is not a reason to give every program a `System` row.
      ("args", Op 1 $ \_ _ -> do
        cmdArgs' <- gets sCmdArgs
        addrs <- mapM (alloc . VString . T.pack) cmdArgs'
        alloc $ vArrayValue addrs),
      ("hostname", Op 1 $ \_ _ -> do
        -- There is no portable hostname in `base`; the environment variable the
        -- platform sets is the closest thing without a second dependency.
        name <- liftIO $ firstJustM [lookupEnv "COMPUTERNAME", lookupEnv "HOSTNAME"]
        alloc $ VString $ maybe (T.pack os) T.pack name),
      ("system", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VString command -> do
              (code, _, _) <- liftIO $ Proc.readCreateProcessWithExitCode
                (Proc.shell (T.unpack command)) ""
              alloc $ VInt $ case code of
                ExitSuccess -> 0
                ExitFailure n -> fromIntegral n
            other -> rtError $ "`system` expected a String, but got " <> describe other
        args -> \_ -> arityError "system" 1 args),
      -- `exit` never returns.  It is not a diagnostic: the program asked to
      -- stop, so the process ends with the code it gave, exactly as a shell
      -- command would.
      ("exit", Op 1 $ \case
        [addr] -> \_ -> do
          v <- forceValue addr
          case v of
            VInt n -> liftIO $ do
              -- `exit` leaves the process without running the rest of the
              -- program, so the standard streams must be flushed here; a
              -- line-buffered `sayn` inside `run_main` would otherwise be lost.
              SIO.hFlush SIO.stdout
              SIO.hFlush SIO.stderr
              exitWith $ if n == 0
                then ExitSuccess
                else ExitFailure (fromIntegral n)
            other -> rtError $ "`exit` expected an Int, but got " <> describe other
        args -> \_ -> arityError "exit" 1 args)
    ]),
    -- `Process`: run a child directly, capture its output and wait.
    (Eff.elabel "Process", [
      ("run", Op 2 $ \case
        [cmdAddr, argsAddr] -> \_ -> runProcessOp "run" cmdAddr argsAddr Nothing
        args -> \_ -> arityError "run" 2 args),
      ("run_in", Op 3 $ \case
        [cmdAddr, argsAddr, cwdAddr] -> \_ -> do
          cwd <- forceString "run_in" cwdAddr
          runProcessOp "run_in" cmdAddr argsAddr
            (if T.null cwd then Nothing else Just (T.unpack cwd))
        args -> \_ -> arityError "run_in" 3 args),
      ("run_with_stdin", Op 3 $ \case
        [cmdAddr, argsAddr, inputAddr] -> \_ -> do
          input <- forceString "run_with_stdin" inputAddr
          runProcessOpWithInput "run_with_stdin" cmdAddr argsAddr Nothing
            (Just (TE.encodeUtf8 input))
        args -> \_ -> arityError "run_with_stdin" 3 args),
      ("run_bytes", Op 2 $ \case
        [cmdAddr, argsAddr] -> \_ ->
          runProcessBytesOp "run_bytes" cmdAddr argsAddr Nothing
        args -> \_ -> arityError "run_bytes" 2 args),
      ("run_bytes_in", Op 3 $ \case
        [cmdAddr, argsAddr, cwdAddr] -> \_ -> do
          cwd <- forceString "run_bytes_in" cwdAddr
          runProcessBytesOp "run_bytes_in" cmdAddr argsAddr
            (if T.null cwd then Nothing else Just (T.unpack cwd))
        args -> \_ -> arityError "run_bytes_in" 3 args)
    ]),
    -- `Net`: blocking TCP.  A failure is `Error`; the source `net` module
    -- turns it into `Either`.  `close` is total and idempotent.
    (Eff.elabel "Net", [
      ("connect", Op 2 $ \case
        [hostAddr, portAddr] -> \_ -> do
          host <- forceString "connect" hostAddr
          port <- forceInt "connect" portAddr
          openConnection host port >>= \case
            Left msg -> callError ("`connect` " <> msg)
            Right sock -> do
              h <- registerNetHandle (NetSocket sock)
              alloc $ VInt (fromIntegral h)
        args -> \_ -> arityError "connect" 2 args),
      ("listen", Op 2 $ \case
        [hostAddr, portAddr] -> \_ -> do
          host <- forceString "listen" hostAddr
          port <- forceInt "listen" portAddr
          openListener host port >>= \case
            Left msg -> callError ("`listen` " <> msg)
            Right sock -> do
              h <- registerNetHandle (NetListener sock)
              alloc $ VInt (fromIntegral h)
        args -> \_ -> arityError "listen" 2 args),
      ("accept", Op 1 $ \case
        [listenerAddr] -> \_ -> do
          handle <- forceInt "accept" listenerAddr
          lookupNetHandle handle >>= \case
            Just (NetListener listener) -> do
              r <- liftIO $ try (NS.accept listener) :: Interp (Either IOException (NS.Socket, NS.SockAddr))
              case r of
                Left e -> callError $ "`accept`: " <> ioMessage e
                Right (client, peer) -> do
                  h <- registerNetHandle (NetSocket client)
                  let (host, port) = sockAddrHostPort peer
                  handleAddr <- alloc $ VInt (fromIntegral h)
                  hostAddr' <- alloc $ VString host
                  portAddr' <- alloc $ VInt (fromIntegral port)
                  peerAddr <- alloc $ VPair hostAddr' portAddr'
                  alloc $ VPair handleAddr peerAddr
            Just (NetSocket _) ->
              callError "`accept` received a socket, not a listener"
            Nothing -> callError "`accept`: the listener is closed"
        args -> \_ -> arityError "accept" 1 args),
      ("local_port", Op 1 $ \case
        [listenerAddr] -> \_ -> do
          handle <- forceInt "local_port" listenerAddr
          lookupNetHandle handle >>= \case
            Just (NetListener listener) -> do
              r <- liftIO $ try (NS.getSocketName listener) :: Interp (Either IOException NS.SockAddr)
              case r of
                Left e -> callError $ "`local_port`: " <> ioMessage e
                Right addr -> alloc $ VInt $ fromIntegral (sockAddrPort addr)
            Just (NetSocket _) ->
              callError "`local_port` received a socket, not a listener"
            Nothing -> callError "`local_port`: the listener is closed"
        args -> \_ -> arityError "local_port" 1 args),
      ("resolve", Op 1 $ \case
        [hostAddr] -> \_ -> do
          host <- forceString "resolve" hostAddr
          resolveHost host >>= \case
            Left msg -> callError ("`resolve` " <> msg)
            Right hosts -> do
              addrs <- mapM (alloc . VString) hosts
              alloc $ vArrayValue addrs
        args -> \_ -> arityError "resolve" 1 args),
      ("send_bytes", Op 2 $ \case
        [sockAddr, bytesAddr] -> \_ -> do
          handle <- forceInt "send_bytes" sockAddr
          bytes <- forceBytes "send_bytes" bytesAddr
          lookupNetHandle handle >>= \case
            Just (NetSocket sock) -> do
              r <- liftIO $ try (NSB.send sock bytes) :: Interp (Either IOException Int)
              case r of
                Left e -> callError $ "`send_bytes`: " <> ioMessage e
                Right n -> alloc $ VInt $ fromIntegral n
            Just (NetListener _) ->
              callError "`send_bytes` received a listener, not a socket"
            Nothing -> callError "`send_bytes`: the socket is closed"
        args -> \_ -> arityError "send_bytes" 2 args),
      ("recv_bytes", Op 2 $ \case
        [sockAddr, countAddr] -> \_ -> do
          handle <- forceInt "recv_bytes" sockAddr
          count <- forceInt "recv_bytes" countAddr
          lookupNetHandle handle >>= \case
            Just (NetSocket sock)
              | count <= 0 -> bytesAddress BS.empty
              | otherwise -> do
                  r <- liftIO $ try (NSB.recv sock count) :: Interp (Either IOException BS.ByteString)
                  case r of
                    Left e -> callError $ "`recv_bytes`: " <> ioMessage e
                    Right bytes -> bytesAddress bytes
            Just (NetListener _) ->
              callError "`recv_bytes` received a listener, not a socket"
            Nothing -> callError "`recv_bytes`: the socket is closed"
        args -> \_ -> arityError "recv_bytes" 2 args),
      ("recv_all", Op 2 $ \case
        [sockAddr, capAddr] -> \_ -> do
          handle <- forceInt "recv_all" sockAddr
          cap <- forceInt "recv_all" capAddr
          lookupNetHandle handle >>= \case
            Just (NetSocket sock) -> do
              r <- liftIO $ try (recvAll sock cap)
                :: Interp (Either IOException (Either String BS.ByteString))
              case r of
                Left e -> callError $ "`recv_all`: " <> ioMessage e
                Right (Left msg) -> callError $ "`recv_all`: " <> T.pack msg
                Right (Right bytes) -> bytesAddress bytes
            Just (NetListener _) ->
              callError "`recv_all` received a listener, not a socket"
            Nothing -> callError "`recv_all`: the socket is closed"
        args -> \_ -> arityError "recv_all" 2 args),
      ("recv_line", Op 2 $ \case
        [sockAddr, capAddr] -> \_ -> do
          handle <- forceInt "recv_line" sockAddr
          cap <- forceInt "recv_line" capAddr
          lookupNetHandle handle >>= \case
            Just (NetSocket sock) -> do
              r <- liftIO $ try (recvLine sock cap)
                :: Interp (Either IOException (Either String BS.ByteString))
              case r of
                Left e -> callError $ "`recv_line`: " <> ioMessage e
                Right (Left msg) -> callError $ "`recv_line`: " <> T.pack msg
                Right (Right bytes) -> bytesAddress bytes
            Just (NetListener _) ->
              callError "`recv_line` received a listener, not a socket"
            Nothing -> callError "`recv_line`: the socket is closed"
        args -> \_ -> arityError "recv_line" 2 args),
      ("peer_address", Op 1 $ \case
        [sockAddr] -> \_ -> do
          handle <- forceInt "peer_address" sockAddr
          lookupNetHandle handle >>= \case
            Just (NetSocket sock) -> do
              r <- liftIO $ try (NS.getPeerName sock) :: Interp (Either IOException NS.SockAddr)
              case r of
                Left e -> callError $ "`peer_address`: " <> ioMessage e
                Right addr -> do
                  let (host, port) = sockAddrHostPort addr
                  hostAddr' <- alloc $ VString host
                  portAddr' <- alloc $ VInt (fromIntegral port)
                  alloc $ VPair hostAddr' portAddr'
            Just (NetListener _) ->
              callError "`peer_address` received a listener, not a socket"
            Nothing -> callError "`peer_address`: the socket is closed"
        args -> \_ -> arityError "peer_address" 1 args),
      ("close", Op 1 $ \case
        [sockAddr] -> \_ -> closeHandle "close" sockAddr
        args -> \_ -> arityError "close" 1 args),
      ("close_listener", Op 1 $ \case
        [listenerAddr] -> \_ -> closeHandle "close_listener" listenerAddr
        args -> \_ -> arityError "close_listener" 1 args)
    ])
  ]

-- | One line of standard input.
--
--   Reading past the end of the input is a program-level mistake (a script ran
--   out of answers), not a broken interpreter, so it is reported as a runtime
--   diagnostic with a position rather than escaping as a Haskell exception
--   with a backtrace.
readInputLine :: Text -> Interp Text
readInputLine op = do
  result <- liftIO (try getLine)
  case result of
    Right line -> pure $ T.pack line
    Left e
      | isEOFError e -> rtError $ "`" <> op <> "` reached the end of the input"
      | otherwise -> rtError $ "`" <> op <> "` could not read the input: " <> T.pack (show e)

-- | Every line that is left, in order.
--
--   The loop is in `IO`, not in `Interp`: a loop in the continuation monad
--   keeps a frame per line, and a file of a hundred thousand lines turned
--   into hundreds of megabytes of live continuation chain.
--
--   The text is read once and split, rather than collected line by line.
--   Reading a line with @getLine@ builds a 'String' that is then copied into
--   'Text', and every line kept its own array; a split copies the file once
--   and each line is a slice that shares that array.  The result is the same:
--   a trailing newline does not produce an empty last line, and an empty input
--   has no lines.
readInputLines :: IO (Either IOException [Text])
readInputLines = try $ do
  contents <- TIO.hGetContents SIO.stdin
  _ <- evaluate (T.length contents)
  pure $ splitInputLines contents

splitInputLines :: Text -> [Text]
splitInputLines contents =
  let ls = T.splitOn "\n" contents
  in case reverse ls of
       [] -> []
       ("" : rest) -> reverse rest
       _ -> ls

-- | The argument list of an operation whose arity is fixed did not match.
arityError :: Text -> Int -> [Address] -> Interp a
arityError op expected args =
  rtError $ T.concat [
      "`", op, "` takes ", T.pack (show expected), " argument",
      if expected == 1 then "" else "s",
      ", but was applied to ", T.pack (show (length args))
    ]

-- | A line of input, quoted so that trailing spaces are visible in the message.
quoted :: Text -> Text
quoted t = "`" <> t <> "`"

-- | How a value is named in a runtime error.  The full 'Pretty' instance
--   prints records and closures by address, which is noise in a message that
--   only says "this was not an Int".
describe :: Value -> Text
describe = \case
  VInt _ -> "an Int"
  VFloat _ -> "a Float"
  VBoolean _ -> "a Boolean"
  VString _ -> "a String"
  VBytes _ -> "a byte string"
  VCScalar c _ -> T.concat ["a ", pretty c, " value"]
  VOpaque _ n _ -> T.concat ["a value of the opaque type `", n, "`"]
  VForeign h -> T.concat ["a handle of `", fhLibrary h, "::", fhType h, "`"]
  VNil -> "the unit value"
  VArray _ -> "an array"
  VPair _ _ -> "a pair"
  VRecord _ -> "a record"
  VEnum _ _ -> "an enum value"
  VClosure {} -> "a function"
  VPartial _ name args _ _
    | null args -> T.concat ["the function `", name, "`"]
    | otherwise -> T.concat
        [ "a partially applied `", name, "` with "
        , T.pack (show (length args)), " argument(s)" ]
  VBlockClosure bc
    | null (bcArgs bc) -> T.concat ["the function `", bcName bc, "`"]
    | otherwise -> T.concat
        [ "a partially applied `", bcName bc, "` with "
        , T.pack (show (length (bcArgs bc))), " argument(s)" ]
  VThunk _ _ -> "an unevaluated expression"
  VImmThunk _ _ -> "an unevaluated expression"
  VBThunk _ _ -> "an unevaluated expression"
  VTailCall _ _ _ _ -> "an internal tail call"
  VIndirect a -> "a forwarding cell to " <> T.pack (show a)
  VVarBox _ _ -> "a mutable binding"
  VDefer _ -> "an unevaluated call"
  VType _ -> "a type"
  VTypeApp _ _ -> "a function waiting for type arguments"
  VBottom -> "an undefined value"

globalHandlers :: [HandlerFrame]
globalHandlers = [
    HandlerFrame {
      hId = -1,
      hEffect = eff,
      hClauses = Map.fromList [(n, opClause o) | (n, o) <- ops],
      hArities = Map.fromList [(n, o.opArity) | (n, o) <- ops],
      hThen = pure
    }
  | (eff, ops) <- globalOps
  ]

-- | The initial environment: the operations of the built-in effects and the
--   native values, exactly the names 'Builtins.builtins' lists.
--
--   The arithmetic and the strings of the native modules live here as native
--   closures.  Each one forces exactly the arguments whose values it needs:
--   a language whose arguments are delayed must not force a `spin` that its
--   result never mentions, so `||` and `&&` stop at the first deciding
--   argument and every other operation forces only what it reads.
--
--   The command line is not bound here: `args` is an operation of `System`, so
--   it reads 'sCmdArgs' when the program asks for it.  A constant would make
--   every program see the name without naming the effect.
-- | The root environment key of a native declaration.  The key carries the
--   module because two native modules may offer the same unqualified name.
nativeKey :: Text -> Text -> Text
nativeKey m n = T.concat ["$native::", m, "::", n]

buildInitialEnv :: [String] -> Interp EnvId
buildInitialEnv _cmdArgs = do
  -- замыкания операций строятся из той же таблицы, что и клаузы (арность не дублируется)
  let allocEffectCall eff (op, o) = do
        env <- currentEnv
        addr <- makeEffectClosure env o.opArity eff op
        pure (op, (Val, addr))
  opBindings <- fmap concat $ forM globalOps $ \(eff, ops) -> mapM (allocEffectCall eff) ops
  let operations = Map.fromList opBindings
  rootEnv <- currentEnv

  let emptyCache = Just (IM.empty :: IntMap Address)

      -- Build a curried native function of a given arity.  The closures of the
      -- partially applied stages are allocated on every call, as they were
      -- when each operation was written out by hand.  Each stage keeps the name
      -- of the function and says whether it is the whole function or the rest
      -- of one, so `sayn (map f)` says `map` is applied, not that it is `map`.
      nativeN :: Text -> Int -> ([Address] -> Interp Address) -> Interp Address
      nativeN name n body = alloc $ VPartial rootEnv name [] n body

      native1 name f = nativeN name 1 $ \case [a] -> f a; _ -> arityError name 1 []
      native2 name f = nativeN name 2 $ \case [a, b] -> f a b; _ -> arityError name 2 []

  -- Reading an argument.  A native operation forces its argument to weak head
  -- normal form and then asks for the value it needs; a wrong shape is a bug in
  -- the checker, not in the program, so the message says what it wanted.
  let valueOfArg :: Address -> Interp Value
      valueOfArg = forceShallow

      withInt :: Text -> Address -> (Integer -> Interp a) -> Interp a
      withInt what addr k = forceIntArg what addr >>= k

      withFloat :: Text -> Address -> (FloatValue -> Interp a) -> Interp a
      withFloat what addr k = valueOfArg addr >>= \case
        VFloat f -> k f
        other -> rtError $ "`" <> what <> "` expected a Float, but got " <> describe other

      withBool :: Text -> Address -> (Bool -> Interp a) -> Interp a
      withBool what addr k = valueOfArg addr >>= \case
        VBoolean b -> k b
        other -> rtError $ "`" <> what <> "` expected a Boolean, but got " <> describe other

      withString :: Text -> Address -> (Text -> Interp a) -> Interp a
      withString what addr k = valueOfArg addr >>= \case
        VString s -> k s
        other -> rtError $ "`" <> what <> "` expected a String, but got " <> describe other

      withBytes :: Text -> Address -> (BS.ByteString -> Interp a) -> Interp a
      withBytes what addr k = valueOfArg addr >>= \case
        VBytes bs -> k bs
        other -> rtError $ "`" <> what <> "` expected a byte string, but got " <> describe other

      withArray :: Text -> Address -> (V.Vector Address -> Interp a) -> Interp a
      withArray what addr k = valueOfArg addr >>= \case
        VArray xs -> k xs
        other -> rtError $ "`" <> what <> "` expected an array, but got " <> describe other

      intOp :: Text -> (Integer -> Integer -> Integer) -> Interp Address
      intOp name f = native2 name $ \a b ->
        withInt name a $ \x -> withInt name b $ \y -> alloc $ VInt (f x y)

      intCmp :: Text -> (Integer -> Integer -> Bool) -> Interp Address
      intCmp name f = native2 name $ \a b ->
        withInt name a $ \x -> withInt name b $ \y -> alloc $ VBoolean (f x y)

      intFun :: Text -> (Integer -> Integer) -> Interp Address
      intFun name f = native1 name $ \a ->
        withInt name a $ \x -> alloc $ VInt (f x)

      -- A binary float operation.  Two finite decimals use the exact decimal
      -- operation the language had before; a special operand goes through the
      -- host double, so the IEEE result (an infinity or a NaN) is the one the
      -- host produces.
      floatOpWith :: Text
                  -> (Scientific -> Scientific -> Scientific)
                  -> (Double -> Double -> Double)
                  -> Interp Address
      floatOpWith name exact approx = native2 name $ \a b ->
        withFloat name a $ \x -> withFloat name b $ \y -> alloc $ VFloat $
          case (x, y) of
            (Finite p, Finite q) -> Finite (exact p q)
            _ -> floatFromDouble (approx (floatToDouble x) (floatToDouble y))

      -- `max.`/`min.` let a NaN win, as the host's `Math.max` does, instead
      -- of letting the order of the arguments decide.
      floatMinMax :: Text
                  -> (Scientific -> Scientific -> Scientific)
                  -> (Double -> Double -> Double)
                  -> Interp Address
      floatMinMax name exact approx = native2 name $ \a b ->
        withFloat name a $ \x -> withFloat name b $ \y -> alloc $ VFloat $
          case (x, y) of
            (NotANumber, _) -> NotANumber
            (_, NotANumber) -> NotANumber
            (Finite p, Finite q) -> Finite (exact p q)
            _ -> floatFromDouble (approx (floatToDouble x) (floatToDouble y))

      -- Relational comparison: an unordered pair (anything with NaN) answers
      -- `False`, exactly as IEEE does.
      floatCmp :: Text -> (Ordering -> Bool) -> Interp Address
      floatCmp name p = native2 name $ \a b ->
        withFloat name a $ \x -> withFloat name b $ \y ->
          alloc $ VBoolean $ case floatOrder x y of
            Nothing -> False
            Just o -> p o

      floatEqCmp :: Text -> (Bool -> Bool) -> Interp Address
      floatEqCmp name p = native2 name $ \a b ->
        withFloat name a $ \x -> withFloat name b $ \y ->
          alloc $ VBoolean (p (floatEquals x y))

      floatFun :: Text
               -> (Scientific -> Scientific)
               -> (FloatValue -> FloatValue)
               -> Interp Address
      floatFun name exact special = native1 name $ \a ->
        withFloat name a $ \x -> alloc $ VFloat $ case x of
          Finite f -> Finite (exact f)
          _ -> special x

      -- The maths of `math` is the host `Double` library.  A finite result is
      -- stored in the exact-decimal `Float` the runtime uses; a NaN or an
      -- infinity becomes the matching special.
      toDouble :: Text -> Address -> Interp Double
      toDouble name a = withFloat name a (pure . floatToDouble)

      doubleFun :: Text -> (Double -> Double) -> Interp Address
      doubleFun name f = native1 name $ \a -> do
        x <- toDouble name a
        alloc $ VFloat (floatFromDouble (f x))

      doubleOp :: Text -> (Double -> Double -> Double) -> Interp Address
      doubleOp name f = native2 name $ \a b -> do
        x <- toDouble name a
        y <- toDouble name b
        alloc $ VFloat (floatFromDouble (f x y))

      doubleToInt :: Text -> (Double -> Integer) -> Interp Address
      doubleToInt name f = native1 name $ \a -> do
        x <- toDouble name a
        if isNaN x || isInfinite x
          then programError $ "`" <> name <> "` cannot convert a non-finite Float to Int"
          else alloc $ VInt (f x)

      -- `round` is nearest with ties away from zero, unlike Haskell's
      -- `round`, which sends a tie to the even neighbour.
      roundAway :: Double -> Integer
      roundAway x
        | x >= 0 = floor (x + 0.5)
        | otherwise = ceiling (x - 0.5)

      boolOp :: Text -> (Bool -> Bool -> Bool) -> Interp Address
      boolOp name f = native2 name $ \a b ->
        withBool name a $ \x -> withBool name b $ \y -> alloc $ VBoolean (f x y)

      -- Short-circuiting boolean connectives: the second argument is only
      -- forced when the first one does not decide the result.
      shortCircuit :: Text -> Bool -> Interp Address
      shortCircuit name stopOn = native2 name $ \a b ->
        withBool name a $ \x ->
          if x == stopOn
            then alloc $ VBoolean stopOn
            else withBool name b (alloc . VBoolean)

      string2 :: Text -> (Text -> Text -> Text) -> Interp Address
      string2 name f = native2 name $ \a b ->
        withString name a $ \x -> withString name b $ \y -> alloc $ VString (f x y)

      stringFun :: Text -> (Text -> Text) -> Interp Address
      stringFun name f = native1 name $ \a ->
        withString name a $ \x -> alloc $ VString (f x)

  -- Integers.  `/` and `%` report a zero divisor through the effect `Error`,
  -- so a program can catch it (`under Error to ... handle | error e => ...`)
  -- or let it reach the bottom handler, which reports it as a diagnostic.
  plusAddr <- intOp "+" (+)
  minusAddr <- intOp "-" (-)
  timesAddr <- intOp "*" (*)
  divAddr <- native2 "/" $ \a b ->
    withInt "/" a $ \x -> withInt "/" b $ \y ->
      if y == 0
        then callError "division by zero"
        else alloc $ VInt (x `quot` y)
  remAddr <- native2 "%" $ \a b ->
    withInt "%" a $ \x -> withInt "%" b $ \y ->
      if y == 0
        -- `%` is an effectful operation, like `/`: a zero divisor is a
        -- catchable `Error`, not an uncatchable diagnostic.  The pure
        -- counterpart for a known non-zero divisor is `rem`.
        then callError "division by zero"
        else alloc $ VInt (x `rem` y)
  quotAddr <- native2 "quot" $ \a b ->
    withInt "quot" a $ \x -> withInt "quot" b $ \y ->
      if y == 0
        then programError "division by zero"
        else alloc $ VInt (x `quot` y)
  pureRemAddr <- native2 "rem" $ \a b ->
    withInt "rem" a $ \x -> withInt "rem" b $ \y ->
      if y == 0
        then programError "division by zero"
        else alloc $ VInt (x `rem` y)
  negAddr <- intFun "neg" negate
  absAddr <- intFun "abs" abs
  maxAddr <- intOp "max" max
  minAddr <- intOp "min" min
  igtAddr <- intCmp ">" (>)
  iltAddr <- intCmp "<" (<)
  ileAddr <- intCmp "<=" (<=)
  igeAddr <- intCmp ">=" (>=)

  -- Floats.  `Scientific` is exact in decimal, and dividing two finite
  -- non-zero values rounds to fifteen decimal places instead of pretending to
  -- be binary: the alternative, a `Double`, would make `0.1 +. 0.2` print
  -- `0.30000000000000004`, and the language has no notation for that.
  fplusAddr <- floatOpWith "+." (+) (+)
  fminusAddr <- floatOpWith "-." (-) (-)
  ftimesAddr <- floatOpWith "*." (*) (*)
  -- IEEE division: a zero divisor gives an infinity, and 0/0 a NaN, instead
  -- of the zero `floatDiv` would otherwise produce.
  fdivAddr <- native2 "/." $ \a b ->
    withFloat "/." a $ \x -> withFloat "/." b $ \y ->
      alloc $ VFloat $ case (x, y) of
        (Finite p, Finite q)
          | q /= 0 -> Finite (floatDiv p q)
          | p == 0 -> NotANumber
          | p > 0 -> PosInfinity
          | otherwise -> NegInfinity
        _ -> floatFromDouble (floatToDouble x / floatToDouble y)
  fremAddr <- native2 "%." $ \a b ->
    withFloat "%." a $ \x -> withFloat "%." b $ \y ->
      case (x, y) of
        (Finite p, Finite q) ->
          if q == 0
            -- A float remainder by zero is undefined; `NaN` is the total
            -- floating-point answer, matching `/.` and IEEE `fmod`, and keeps
            -- float arithmetic free of the `Error` effect.
            then alloc $ VFloat NotANumber
            -- The quotient must be computed on `Rational`, not on `Scientific`:
            -- `Scientific`'s `Fractional` instance goes through `fromRational`,
            -- which throws on a repeating decimal, so `5.7 %. 6.28` would crash
            -- the interpreter instead of returning a Float.
            else alloc $ VFloat $ Finite
              (p - q * fromInteger (truncate (toRational p / toRational q)))
        -- IEEE `fmod` of a non-finite value has no useful decimal result.
        _ -> alloc $ VFloat NotANumber
  fnegAddr <- floatFun "neg." negate $ \case
    PosInfinity -> NegInfinity
    NegInfinity -> PosInfinity
    v -> v
  fabsAddr <- floatFun "abs." abs $ \case
    NotANumber -> NotANumber
    _ -> PosInfinity
  fmaxAddr <- floatMinMax "max." max max
  fminAddr <- floatMinMax "min." min min
  fltAddr <- floatCmp "<." (== LT)
  fgtAddr <- floatCmp ">." (== GT)
  fleAddr <- floatCmp "<=." (/= GT)
  fgeAddr <- floatCmp ">=." (/= LT)
  fcompareAddr <- native2 "compare_float_total" $ \a b ->
    withFloat "compare_float_total" a $ \x -> withFloat "compare_float_total" b $ \y ->
      alloc $ VInt (orderingToInt (floatTotalOrder x y))

  toIntAddr <- native1 "to_int" $ \a ->
    withFloat "to_int" a $ \case
      Finite x -> alloc $ VInt (truncate x)
      _ -> programError "`to_int` cannot convert a non-finite Float to Int"
  toFloatAddr <- native1 "to_float" $ \a ->
    withInt "to_float" a $ \x -> alloc $ VFloat (Finite (fromInteger x))

  -- Floating-point functions.
  sqrtAddr <- doubleFun "sqrt" sqrt
  cbrtAddr <- doubleFun "cbrt" (\x -> signum x * (abs x ** (1 / 3 :: Double)))
  expAddr <- doubleFun "exp" exp
  logAddr <- doubleFun "log" log
  log2Addr <- doubleFun "log2" (logBase 2)
  log10Addr <- doubleFun "log10" (logBase 10)
  powAddr <- doubleOp "pow" (**)
  sinAddr <- doubleFun "sin" sin
  cosAddr <- doubleFun "cos" cos
  tanAddr <- doubleFun "tan" tan
  asinAddr <- doubleFun "asin" asin
  acosAddr <- doubleFun "acos" acos
  atanAddr <- doubleFun "atan" atan
  atan2Addr <- doubleOp "atan2" atan2
  floorAddr <- doubleToInt "floor" floor
  ceilAddr <- doubleToInt "ceil" ceiling
  roundAddr <- doubleToInt "round" roundAway
  truncAddr <- doubleToInt "trunc" truncate

  -- Strings.
  concatAddr <- string2 "++" (<>)
  slenAddr <- native1 "length" $ \a ->
    withString "length" a $ \s -> alloc $ VInt (fromIntegral (T.length s))
  isEmptyAddr <- native1 "is_empty" $ \a ->
    withString "is_empty" a $ \s -> alloc $ VBoolean (T.null s)
  startsWithAddr <- native2 "starts_with" $ \a b ->
    withString "starts_with" a $ \prefix -> withString "starts_with" b $ \s ->
      alloc $ VBoolean (prefix `T.isPrefixOf` s)
  endsWithAddr <- native2 "ends_with" $ \a b ->
    withString "ends_with" a $ \suffix -> withString "ends_with" b $ \s ->
      alloc $ VBoolean (suffix `T.isSuffixOf` s)
  -- `index_of needle hay` is the code-point offset of the first occurrence,
  -- or -1.  An empty needle is at 0.
  indexOfAddr <- native2 "index_of" $ \a b ->
    withString "index_of" a $ \needle -> withString "index_of" b $ \hay ->
      alloc $ VInt $ fromIntegral $
        let (prefix, found) = T.breakOn needle hay
        in if T.null needle then 0
           else if T.null found then -1
           else T.length prefix
  -- start, length, string: characters outside the string are dropped, so a
  -- slice never fails and `sub 0 n s` is a prefix of `s` of length `n`.
  subAddr <- nativeN "sub" 3 $ \case
    [startA, lenA, sA] -> do
      start <- withInt "sub" startA pure
      len <- withInt "sub" lenA pure
      withString "sub" sA $ \s ->
        alloc $ VString $ T.take (fromInteger (max 0 len)) $ T.drop (fromInteger (max 0 start)) s
    args -> arityError "sub" 3 args
  splitAddr <- native2 "split" $ \a b ->
    withString "split" a $ \sep -> withString "split" b $ \s -> do
      xs <- mapM (alloc . VString) $ if T.null sep then [s] else T.splitOn sep s
      alloc $ vArrayValue xs
  joinAddr <- native2 "join" $ \a b ->
    withString "join" a $ \sep -> withArray "join" b $ \xs -> do
      parts <- mapM (\x -> withString "join" x pure) (V.toList xs)
      alloc $ VString (T.intercalate sep parts)
  trimAddr <- stringFun "trim" T.strip
  upperAddr <- stringFun "upper" T.toUpper
  lowerAddr <- stringFun "lower" T.toLower
  containsAddr <- native2 "contains" $ \a b ->
    withString "contains" a $ \needle -> withString "contains" b $ \hay ->
      alloc $ VBoolean (needle `T.isInfixOf` hay)
  replaceAddr <- nativeN "replace" 3 $ \case
    [fromA, toA, sA] -> do
      from <- withString "replace" fromA pure
      to <- withString "replace" toA pure
      withString "replace" sA $ \s ->
        alloc $ VString (if T.null from then s else T.replace from to s)
    args -> arityError "replace" 3 args
  compareAddr <- native2 "compare" $ \a b ->
    withString "compare" a $ \x -> withString "compare" b $ \y ->
      alloc $ VInt $ case compare (T.unpack x) (T.unpack y) of
        LT -> -1
        EQ -> 0
        GT -> 1
  charsAddr <- native1 "chars" $ \a ->
    withString "chars" a $ \s -> do
      xs <- mapM (alloc . VString . T.singleton) (T.unpack s)
      alloc $ vArrayValue xs
  ordAddr <- native1 "ord" $ \a ->
    withString "ord" a $ \s -> case T.unpack s of
      [c] -> alloc $ VInt (fromIntegral (fromEnum c))
      _ -> callError $ T.concat [
          "`ord` needs a one-character string, but got ",
          T.pack (show (T.length s)), " characters"
        ]
  chrAddr <- native1 "chr" $ \a ->
    withInt "chr" a $ \n ->
      if n >= 0 && n <= 0x10FFFF && not (n >= 0xD800 && n <= 0xDFFF)
        then alloc $ VString (T.singleton (toEnum (fromIntegral n)))
        else callError $ "`chr`: " <> T.pack (show n) <> " is not a Unicode code point"

  -- Booleans.
  notAddr <- native1 "not" $ \a ->
    withBool "not" a $ \x -> alloc $ VBoolean (not x)
  orAddr <- shortCircuit "||" True
  andAddr <- shortCircuit "&&" False
  xorAddr <- boolOp "^" (/=)
  norAddr <- boolOp "nor" (\a b -> not (a || b))
  nandAddr <- boolOp "nand" (\a b -> not (a && b))

  -- `and` and `or` force both arguments left to right, unlike the
  -- short-circuiting `&&` and `||`.
  eagerAndAddr <- boolOp "and" (&&)
  eagerOrAddr <- boolOp "or" (||)

  forceAddr <- alloc $ VClosure rootEnv emptyCache (Just (CodeNative Whole "force")) force
  whnfBuiltinAddr <- alloc $ VClosure rootEnv emptyCache (Just (CodeNative Whole "whnf")) whnf
  predAddr <- intFun "pred" (subtract 1)
  assertAddr <- native2 "assert" $ \a b ->
    withBool "assert" a $ \ok ->
      if ok
        then alloc VNil
        else withString "assert" b callError

  -- The polymorphic groups of the standard library.  A record's fields are
  -- monomorphic (see `Builtins`), so these live here as plain functions; when
  -- a record field may be quantified they will move into `Functions`,
  -- `Arrays`, `Pairs` and `Conv`, and the flat names will be views of them.
  --
  -- Each one forces exactly what it needs: `id` and `const` return an argument
  -- untouched, so an argument they ignore is never evaluated, and `head` and
  -- `tail` return element addresses without forcing them -- the pending row of
  -- the array says what forcing costs, and the caller pays it.
  --
  -- `map`, `filter`, `foldl`, `foldr`, `any` and `all` apply the function they
  -- are given at once, not when the result is read.  The row is charged
  -- correctly either way; only the moment differs, and delaying the
  -- application would need a thunk over native code, which the store does not
  -- have.
  let applyTo :: Text -> Address -> Address -> Interp Address
      applyTo what fAddr argAddr = do
        fAddr' <- whnfShape fAddr
        v <- readCell fAddr'
        case v of
          VTypeApp target reps -> do
            g <- applyTypeArgs target reps
            applyValue g argAddr >>= resolveTail
          VClosure env _ code clos ->
            inFrozenIf (maybe False codeFrozen code) (runInEnv env (clos argAddr)) >>= resolveTail
          VPartial env name args arity run ->
            applyPartial env name args arity run argAddr >>= resolveTail
          VBlockClosure bc -> applyBlockClosure bc argAddr >>= resolveTail
          other -> rtError $ "`" <> what <> "` expected a function, but got " <> describe other

      -- Two addresses as a pair, for `curry` and `zip`.
      pairOf :: Address -> Address -> Interp Address
      pairOf l r = alloc (VPair l r)

      -- Apply a predicate and read the Boolean it returned.
      applyBool :: Text -> Address -> Address -> Interp Bool
      applyBool what f x = applyTo what f x >>= \v -> withBool what v pure

  idAddr <- native1 "id" pure
  constAddr <- nativeN "const" 2 $ \case
    [a, _] -> pure a
    args -> arityError "const" 2 args
  flipAddr <- nativeN "flip" 3 $ \case
    [f, b, a] -> applyTo "flip" f a >>= \g -> applyTo "flip" g b
    args -> arityError "flip" 3 args
  composeAddr <- nativeN "compose" 3 $ \case
    [g, f, x] -> applyTo "compose" f x >>= applyTo "compose" g
    args -> arityError "compose" 3 args
  applyAddr <- native2 "apply" $ \f x -> applyTo "apply" f x
  curryAddr <- nativeN "curry" 3 $ \case
    [f, a, b] -> pairOf a b >>= applyTo "curry" f
    args -> arityError "curry" 3 args
  uncurryAddr <- native2 "uncurry" $ \f p -> do
    p' <- whnfShape p
    v <- readCell p'
    case v of
      VPair l r -> applyTo "uncurry" f l >>= \g -> applyTo "uncurry" g r
      other -> rtError $ "`uncurry` expected a pair, but got " <> describe other

  -- `head`/`tail` of an empty array perform the catchable `Error` effect, so
  -- a caller can handle "empty" uniformly with `try`; `last` already does.
  headAddr <- native1 "head" $ \a -> withArray "head" a $ \xs ->
    if V.null xs
      then callError "`head` of an empty array"
      else pure (V.head xs)
  tailAddr <- native1 "tail" $ \a -> withArray "tail" a $ \xs ->
    if V.null xs
      then callError "`tail` of an empty array"
      else alloc $ VArray (V.tail xs)
  emptyAddr <- native1 "empty" $ \a -> withArray "empty" a $ \xs -> alloc $ VBoolean (V.null xs)
  alenAddr <- native1 "length" $ \a -> withArray "length" a $ \xs -> alloc $ VInt (fromIntegral (V.length xs))
  -- The loops below are written out rather than with `V.mapM`/`V.foldM`.
  --   Those build the whole chain of continuations before running it, so a
  --   native `map` over a hundred thousand elements held a frame per element
  --   and exhausted the heap.  A hand-written loop creates the continuation
  --   of one step at a time, so only the result is live.
  mapAddr <- native2 "map" $ \f a -> withArray "map" a $ \xs -> do
    let go i acc
          | i >= V.length xs = alloc (VArray (V.fromList (reverse acc)))
          | otherwise = applyTo "map" f (xs V.! i) >>= \y -> go (i + 1) (y : acc)
    go 0 []
  filterAddr <- native2 "filter" $ \f a -> withArray "filter" a $ \xs -> do
    let go i acc
          | i >= V.length xs = alloc (VArray (V.fromList (reverse acc)))
          | otherwise = do
              b <- applyBool "filter" f (xs V.! i)
              go (i + 1) (if b then xs V.! i : acc else acc)
    go 0 []
  -- `any` and `all` stop at the first decisive element, like `||`, `&&`,
  -- `List.any` and `Iter.any`; the predicate is not called after that point.
  anyAddr <- native2 "any" $ \f a -> withArray "any" a $ \xs -> do
    let go i
          | i >= V.length xs = alloc $ VBoolean False
          | otherwise = do
              b <- applyBool "any" f (xs V.! i)
              if b then alloc $ VBoolean True else go (i + 1)
    go 0
  allAddr <- native2 "all" $ \f a -> withArray "all" a $ \xs -> do
    let go i
          | i >= V.length xs = alloc $ VBoolean True
          | otherwise = do
              b <- applyBool "all" f (xs V.! i)
              if b then go (i + 1) else alloc $ VBoolean False
    go 0
  foldlAddr <- nativeN "foldl" 3 $ \case
    [f, z, a] -> withArray "foldl" a $ \xs -> do
      let go i acc
            | i >= V.length xs = pure acc
            | otherwise =
                applyTo "foldl" f acc >>= \g ->
                  applyTo "foldl" g (xs V.! i) >>= \r -> go (i + 1) r
      go 0 z
    args -> arityError "foldl" 3 args
  foldrAddr <- nativeN "foldr" 3 $ \case
    [f, z, a] -> withArray "foldr" a $ \xs -> do
      -- Folded from the right: the accumulator is the last element first.
      let go i acc
            | i < 0 = pure acc
            | otherwise =
                applyTo "foldr" f (xs V.! i) >>= \g ->
                  applyTo "foldr" g acc >>= \r -> go (i - 1) r
      go (V.length xs - 1) z
    args -> arityError "foldr" 3 args
  concatAddr' <- native1 "concat" $ \a -> withArray "concat" a $ \xs -> do
    parts <- mapM (\x -> withArray "concat" x pure) (V.toList xs)
    alloc $ VArray (V.concat parts)
  zipAddr <- native2 "zip" $ \a b -> withArray "zip" a $ \as ->
    withArray "zip" b $ \bs -> do
      let n = min (V.length as) (V.length bs)
          go i acc
            | i >= n = alloc (VArray (V.fromList (reverse acc)))
            | otherwise = pairOf (as V.! i) (bs V.! i) >>= \p -> go (i + 1) (p : acc)
      go 0 []
  atAddr <- native2 "at" $ \a i -> withArray "at" a $ \xs ->
    withInt "at" i $ \n ->
      if n >= 0 && n < fromIntegral (V.length xs)
        then pure (xs V.! fromIntegral n)
        else callError $ T.concat [
            "`at`: index ", T.pack (show n), " is out of range for an array of ",
            T.pack (show (V.length xs)), if V.length xs == 1 then " element" else " elements"
          ]
  takeAddr <- native2 "take" $ \n a -> withInt "take" n $ \k ->
    withArray "take" a $ \xs ->
      alloc $ VArray (V.take (max 0 (fromIntegral k)) xs)
  dropAddr <- native2 "drop" $ \n a -> withInt "drop" n $ \k ->
    withArray "drop" a $ \xs ->
      alloc $ VArray (V.drop (max 0 (fromIntegral k)) xs)
  prependAddr <- native2 "prepend" $ \x a ->
    withArray "prepend" a $ \xs -> alloc $ VArray (V.cons x xs)
  appendAddr <- native2 "append" $ \x a ->
    withArray "append" a $ \xs -> alloc $ VArray (V.snoc xs x)
  rangeAddr <- nativeN "range" 3 $ \case
    [a, b, c] -> rangeIntValue a b c
    args -> arityError "range" 3 args
  fRangeAddr <- nativeN "range." 3 $ \case
    [a, b, c] -> rangeFloatValue a b c
    args -> arityError "range." 3 args

  -- Byte strings.  The buffer stays contiguous: `slice` shares it,
  -- `concat` and `repeat` copy, and only `to_array` builds
  -- one cell per byte.
  bytesEmptyAddr <- alloc (VBytes BS.empty)
  bytesLengthAddr <- native1 "length" $ \a ->
    withBytes "length" a $ \bs ->
      alloc $ VInt (fromIntegral (BS.length bs))
  bytesAtAddr <- native2 "at" $ \a i ->
    withBytes "at" a $ \bs -> withInt "at" i $ \n ->
      if n >= 0 && n < fromIntegral (BS.length bs)
        then alloc $ VInt (fromIntegral (BS.index bs (fromIntegral n)))
        else callError $ T.concat [
            "`at`: index ", T.pack (show n),
            " is out of range for a byte string of ",
            T.pack (show (BS.length bs)),
            if BS.length bs == 1 then " byte" else " bytes"
          ]
  bytesSliceAddr <- nativeN "slice" 3 $ \case
    [startAddr, lenAddr, a] ->
      withInt "slice" startAddr $ \s ->
        withInt "slice" lenAddr $ \k ->
          withBytes "slice" a $ \bs -> do
            let size = fromIntegral (BS.length bs) :: Integer
                start = if s <= 0 then 0
                        else if s >= size then size
                        else s
                len = if k <= 0 then 0
                      else if k >= size - start then size - start
                      else k
            alloc $ VBytes (BS.take (fromIntegral len) (BS.drop (fromIntegral start) bs))
    args -> arityError "slice" 3 args
  bytesConcatAddr <- native1 "concat" $ \a ->
    withArray "concat" a $ \xs -> do
      parts <- mapM (\x -> withBytes "concat" x pure) (V.toList xs)
      alloc $ VBytes (BS.concat parts)
  bytesRepeatAddr <- native2 "repeat" $ \n a ->
    withInt "repeat" n $ \k ->
      withBytes "repeat" a $ \bs ->
        alloc $ VBytes (BS.concat (replicate (max 0 (fromIntegral k)) bs))
  bytesOfArrayAddr <- native1 "of_array" $ \a ->
    withArray "of_array" a $ \xs -> do
      ws <- forM (V.toList xs) $ \x -> valueOfArg x >>= \case
        VInt n
          | n >= 0 && n <= 255 -> pure (fromIntegral n :: Word8)
          | otherwise -> callError (T.concat [
              "`of_array` byte ", T.pack (show n), " is not in 0..255"
            ]) >>= \_ -> pure 0
        other -> rtError $ T.concat [
            "`of_array` expected an array of Int, but an element is ",
            describe other
          ]
      alloc $ VBytes (BS.pack ws)
  bytesToArrayAddr <- native1 "to_array" $ \a ->
    withBytes "to_array" a $ \bs -> do
      addrs <- mapM (alloc . VInt . fromIntegral) (BS.unpack bs)
      alloc $ vArrayValue addrs
  bytesCompareAddr <- native2 "compare" $ \a b ->
    withBytes "compare" a $ \x ->
      withBytes "compare" b $ \y ->
        alloc $ VInt (orderingToInt (compare x y))
  bytesAppendAddr <- native2 "append" $ \a b ->
    withBytes "append" a $ \x ->
      withBytes "append" b $ \y ->
        alloc $ VBytes (x <> y)
  bytesFindAddr <- native2 "find" $ \a b ->
    withBytes "find" a $ \needle ->
      withBytes "find" b $ \hay ->
        alloc $ VInt $ fromIntegral $
          if BS.null needle then 0
          else
            let (prefix, found) = BS.breakSubstring needle hay
            in if BS.null found then -1 else BS.length prefix
  bytesSplitAddr <- native2 "split" $ \a b ->
    withBytes "split" a $ \sep ->
      withBytes "split" b $ \hay -> do
        xs <- mapM (alloc . VBytes) (splitBytesOn sep hay)
        alloc $ vArrayValue xs
  bytesStartsWithAddr <- native2 "starts_with" $ \a b ->
    withBytes "starts_with" a $ \prefix ->
      withBytes "starts_with" b $ \hay ->
        alloc $ VBoolean (prefix `BS.isPrefixOf` hay)

  -- C scalar conversions.  The integer targets check the range and report an
  -- out-of-range value through `Error`; the floating targets keep IEEE values,
  -- with `CFloat` rounded to single precision.
  cScalarAddrs <- fmap concat $ forM [minBound .. maxBound :: CScalar] $ \c -> do
    let (toName, fromName) = cScalarConversionNames c
    toAddr <-
      if cScalarIsFloat c
        then native1 toName $ \a ->
          withFloat toName a $ \fv -> do
            let d = floatToDouble fv
                d' = if c == CFloat then float2Double (double2Float d) else d
            alloc $ VCScalar c (CScalarFloating d')
        else native1 toName $ \a ->
          withInt toName a $ \n ->
            case cScalarRange c of
              Just (lo, hi)
                | n >= lo && n <= hi -> alloc $ VCScalar c (CScalarInteger n)
                | otherwise -> callError $ T.concat [
                    "`", toName, "`: ", T.pack (show n), " is out of range for ",
                    pretty c
                  ]
              Nothing -> rtError $ "`" <> toName <> "` has no integer range"
    fromAddr <- native1 fromName $ \a ->
      valueOfArg a >>= \case
        VCScalar c' v
          | c' == c -> case v of
              CScalarInteger n -> alloc $ VInt n
              CScalarFloating d -> alloc $ VFloat (floatFromDouble d)
        other -> rtError $ T.concat [
            "`", fromName, "` expected ", pretty c, ", but got ", describe other
          ]
    pure [("FFI", toName, toAddr), ("FFI", fromName, fromAddr)]

  fstAddr <- native1 "fst" $ \p -> do
    p' <- whnfShape p
    v <- readCell p'
    case v of
      VPair l _ -> pure l
      other -> rtError $ "`fst` expected a pair, but got " <> describe other
  sndAddr <- native1 "snd" $ \p -> do
    p' <- whnfShape p
    v <- readCell p'
    case v of
      VPair _ r -> pure r
      other -> rtError $ "`snd` expected a pair, but got " <> describe other

  -- `show` is `say` without the line: the value is forced, because a printed
  -- value is its text, not a reference to a cell.
  showAddr <- native1 "show" $ \a -> do
    s <- force a >>= stringify
    alloc $ VString s

  -- `parse with [T] s`: the checker made the type argument a hidden first
  -- argument, so the native receives the representation and builds values of
  -- that type.  A type that cannot be built is reported through `Error`, like
  -- malformed input.
  parseAddr <- nativeN "parse" 2 $ \case
    [typeA, textA] -> do
      rep <- valueOfArg typeA >>= \case
        VType r -> pure r
        other -> rtError $ "`parse` expected a type, but got " <> describe other
      withString "parse" textA $ \s -> parseTextAs rep s
    args -> arityError "parse" 2 args

  -- `==` and `!=` compare two values of one type structurally; `===` and
  -- `!==` compare the values themselves, so `1 === 1` is false: the two 1s are
  -- two values.  The structural comparison forces both sides, because a value
  -- is what is compared, not a reference to a cell.
  eqAddr <- native2 "==" $ \a b -> do
    same <- equalValues Set.empty a b
    alloc $ VBoolean same
  neqAddr <- native2 "!=" $ \a b -> do
    same <- equalValues Set.empty a b
    alloc $ VBoolean (not same)
  refEqAddr <- native2 "===" $ \a b -> do
    a' <- whnfShape a
    b' <- whnfShape b
    alloc $ VBoolean (addrId a' == addrId b')
  refNeqAddr <- native2 "!==" $ \a b -> do
    a' <- whnfShape a
    b' <- whnfShape b
    alloc $ VBoolean (addrId a' /= addrId b')

  -- `try body on_error` runs `body` with a handler for `Error` installed: a
  -- caught message goes to `on_error`, and a body that finishes normally keeps
  -- its value.  The handler is pushed and popped here rather than built by
  -- `TEHandle`, because the body is a value the program passes, not a block the
  -- checker saw: nothing about it is known until it runs.
  tryAddr <- native2 "try" $ \body onError -> do
    env <- currentEnv
    kstack0 <- gets sKstack
    snapshot <- map ucId <$> gets sUseCleanups
    handlerId <- nextFrom =<< gets sNextHandler
    callCC $ \finish -> do
      let finishWithThen result = do
            modify $ \s -> s {sKstack = kstack0}
            setCurrentEnv env
            _ <- unwindToIds snapshot
            finish result
          catchClause args _ = case args of
            [msgAddr] -> do
              modify $ \s -> s {sKstack = kstack0}
              setCurrentEnv env
              applyTo "try" onError msgAddr >>= (whnf >=> finishWithThen)
            _ -> arityError "error" 1 args
          handler = HandlerFrame
            handlerId
            (Eff.elabel "Error")
            (Map.singleton "error" catchClause)
            (Map.singleton "error" 1)
            finishWithThen
      modify $ \s -> s {sKstack = handler : s.sKstack}
      unit <- alloc VNil
      result <- applyTo "try" body unit >>= whnf
      finishWithThen result

  let natives = [
          ("Numbers", "+", plusAddr),
          ("Numbers", "-", minusAddr),
          ("Numbers", "*", timesAddr),
          ("Numbers", "/", divAddr),
          ("Numbers", "%", remAddr),
          ("Numbers", "quot", quotAddr),
          ("Numbers", "rem", pureRemAddr),
          ("Numbers", "neg", negAddr),
          ("Numbers", "abs", absAddr),
          ("Numbers", "max", maxAddr),
          ("Numbers", "min", minAddr),
          ("Numbers", ">", igtAddr),
          ("Numbers", "<", iltAddr),
          ("Numbers", "<=", ileAddr),
          ("Numbers", ">=", igeAddr),
          ("Numbers", "+.", fplusAddr),
          ("Numbers", "-.", fminusAddr),
          ("Numbers", "*.", ftimesAddr),
          ("Numbers", "/.", fdivAddr),
          ("Numbers", "%.", fremAddr),
          ("Numbers", "neg.", fnegAddr),
          ("Numbers", "abs.", fabsAddr),
          ("Numbers", "max.", fmaxAddr),
          ("Numbers", "min.", fminAddr),
          ("Numbers", "<.", fltAddr),
          ("Numbers", ">.", fgtAddr),
          ("Numbers", "<=.", fleAddr),
          ("Numbers", ">=.", fgeAddr),
          ("Numbers", "to_int", toIntAddr),
          ("Numbers", "to_float", toFloatAddr),
          ("Numbers", "compare_float_total", fcompareAddr),
          ("Numbers", "sqrt", sqrtAddr),
          ("Numbers", "cbrt", cbrtAddr),
          ("Numbers", "pow", powAddr),
          ("Numbers", "exp", expAddr),
          ("Numbers", "log", logAddr),
          ("Numbers", "log2", log2Addr),
          ("Numbers", "log10", log10Addr),
          ("Numbers", "sin", sinAddr),
          ("Numbers", "cos", cosAddr),
          ("Numbers", "tan", tanAddr),
          ("Numbers", "asin", asinAddr),
          ("Numbers", "acos", acosAddr),
          ("Numbers", "atan", atanAddr),
          ("Numbers", "atan2", atan2Addr),
          ("Numbers", "floor", floorAddr),
          ("Numbers", "ceil", ceilAddr),
          ("Numbers", "round", roundAddr),
          ("Numbers", "trunc", truncAddr),
          ("Strings", "++", concatAddr),
          ("Strings", "length", slenAddr),
          ("Strings", "is_empty", isEmptyAddr),
          ("Strings", "starts_with", startsWithAddr),
          ("Strings", "ends_with", endsWithAddr),
          ("Strings", "index_of", indexOfAddr),
          ("Strings", "sub", subAddr),
          ("Strings", "split", splitAddr),
          ("Strings", "join", joinAddr),
          ("Strings", "trim", trimAddr),
          ("Strings", "upper", upperAddr),
          ("Strings", "lower", lowerAddr),
          ("Strings", "contains", containsAddr),
          ("Strings", "replace", replaceAddr),
          ("Strings", "compare", compareAddr),
          ("Strings", "chars", charsAddr),
          ("Strings", "ord", ordAddr),
          ("Strings", "chr", chrAddr),
          ("Booleans", "not", notAddr),
          ("Booleans", "||", orAddr),
          ("Booleans", "&&", andAddr),
          ("Booleans", "^", xorAddr),
          ("Booleans", "nor", norAddr),
          ("Booleans", "nand", nandAddr),
          ("Booleans", "and", eagerAndAddr),
          ("Booleans", "or", eagerOrAddr),
          ("Memory", "force", forceAddr),
          ("Memory", "whnf", whnfBuiltinAddr),
          ("Numbers", "pred", predAddr),
          ("Error", "assert", assertAddr),
          ("Functions", "id", idAddr),
          ("Functions", "const", constAddr),
          ("Functions", "flip", flipAddr),
          ("Functions", "compose", composeAddr),
          ("Functions", "apply", applyAddr),
          ("Functions", "curry", curryAddr),
          ("Functions", "uncurry", uncurryAddr),
          ("Arrays", "head", headAddr),
          ("Arrays", "tail", tailAddr),
          ("Arrays", "empty", emptyAddr),
          ("Arrays", "length", alenAddr),
          ("Arrays", "map", mapAddr),
          ("Arrays", "filter", filterAddr),
          ("Arrays", "any", anyAddr),
          ("Arrays", "all", allAddr),
          ("Arrays", "foldl", foldlAddr),
          ("Arrays", "foldr", foldrAddr),
          ("Arrays", "concat", concatAddr'),
          ("Arrays", "zip", zipAddr),
          ("Arrays", "at", atAddr),
          ("Arrays", "take", takeAddr),
          ("Arrays", "drop", dropAddr),
          ("Arrays", "prepend", prependAddr),
          ("Arrays", "append", appendAddr),
          ("Arrays", "range", rangeAddr),
          ("Arrays", "range.", fRangeAddr),
          ("Bytes", "empty", bytesEmptyAddr),
          ("Bytes", "length", bytesLengthAddr),
          ("Bytes", "at", bytesAtAddr),
          ("Bytes", "slice", bytesSliceAddr),
          ("Bytes", "concat", bytesConcatAddr),
          ("Bytes", "repeat", bytesRepeatAddr),
          ("Bytes", "of_array", bytesOfArrayAddr),
          ("Bytes", "to_array", bytesToArrayAddr),
          ("Bytes", "compare", bytesCompareAddr),
          ("Bytes", "append", bytesAppendAddr),
          ("Bytes", "find", bytesFindAddr),
          ("Bytes", "split", bytesSplitAddr),
          ("Bytes", "starts_with", bytesStartsWithAddr),
          ("Pairs", "fst", fstAddr),
          ("Pairs", "snd", sndAddr),
          ("Conv", "show", showAddr),
          ("Conv", "parse", parseAddr),
          ("Conv", "==", eqAddr),
          ("Conv", "!=", neqAddr),
          ("Conv", "===", refEqAddr),
          ("Conv", "!==", refNeqAddr),
          ("Error", "try", tryAddr)        ] <> cScalarAddrs

  let nativeBindings = Map.fromList
        [ (nativeKey m n, (Val, a))
        | (m, n, a) <- natives
        ]
      operationBindings = Map.fromList
        [ (nativeKey m op, binding)
        | Builtins.Builtin m op (Builtins.Op _) <- Builtins.builtins
        , Just binding <- [Map.lookup op operations]
        ]
      justNatives = nativeBindings <> operationBindings

      allBindings = operations <> justNatives

      -- The checker and the interpreter must offer the same declarations.
      -- Native values and operations are keyed by their module too, because
      -- two modules may offer the same unqualified name with different types.
      missing =
        [ m <> "::" <> n
        | Builtins.Builtin m n _ <- Builtins.builtins
        , not (Map.member (nativeKey m n) allBindings)
        ]
      extra =
        [ k
        | k <- Map.keys allBindings
        , not (Map.member k operationBindings)
        , not (Map.member k nativeBindings)
        , not (Map.member k operations)
        ]

  unless (null missing && null extra) $
    rtError $ T.concat [
        "internal error: the interpreter and the builtin table disagree",
        if null missing then "" else "; missing: " <> T.intercalate ", " missing,
        if null extra then "" else "; unexpected: " <> T.intercalate ", " extra
      ]

  modifyCurrentEnv $ \e -> e {bindings = allBindings <> e.bindings}

forceFloatArg :: Text -> Address -> Interp FloatValue
forceFloatArg what addr = forceShallow addr >>= \case
  VFloat f -> pure f
  other -> rtError $ "`" <> what <> "` expected a Float, but got " <> describe other

rangeIntValue :: Address -> Address -> Address -> Interp Address
rangeIntValue startAddr stepAddr boundAddr = do
  start <- forceIntArg "range" startAddr
  step <- forceIntArg "range" stepAddr
  bound <- forceIntArg "range" boundAddr
  if step == 0
    then callError "`range`: step must not be zero"
    else do
      let values =
            if step > 0
              then takeWhile (<= bound) (iterate (+ step) start)
              else takeWhile (>= bound) (iterate (+ step) start)
      addrs <- mapM (alloc . VInt) values
      alloc $ VArray (V.fromList addrs)

rangeFloatValue :: Address -> Address -> Address -> Interp Address
rangeFloatValue startAddr stepAddr boundAddr = do
  start <- forceFloatArg "range." startAddr
  step <- forceFloatArg "range." stepAddr
  bound <- forceFloatArg "range." boundAddr
  case (start, step, bound) of
    (Finite s, Finite st, Finite bnd)
      | st == 0 -> callError "`range.`: step must not be zero"
      | otherwise -> do
          let values =
                if st > 0
                  then takeWhile (<= bnd) (iterate (+ st) s)
                  else takeWhile (>= bnd) (iterate (+ st) s)
          addrs <- mapM (alloc . VFloat . Finite) values
          alloc $ VArray (V.fromList addrs)
    _ -> callError "`range.`: start, step and bound must be finite"

-- | Raise an error through the effect @Error@, so that a handler installed by
--   the program sees it and the bottom handler turns it into a diagnostic when
--   no handler does.
callError :: Text -> Interp Address
callError msg = do
  addr <- alloc (VString msg)
  callEffect (Eff.elabel "Error") "error" [addr]

-- | A failure of a `File` operation, reported through `Error` with the
--   operation and the path in the message: the OS message alone ("does not
--   exist") leaves a reader guessing which file.
-- | Every regular file below a directory, recursively, in a stable order.
--   Symbolic links are reported as files and are never descended into, so a
--   link cycle cannot hang the walk.
walkFiles :: FilePath -> IO [FilePath]
walkFiles root = go root
  where
    go path = do
      isLink <- Dir.pathIsSymbolicLink path
      isDir <- Dir.doesDirectoryExist path
      if isDir && not isLink
        then do
          entries <- sort <$> Dir.listDirectory path
          concat <$> mapM (go . (path </>)) entries
        else do
          isFile <- Dir.doesFileExist path
          pure [path | isFile]

fileError :: Text -> Text -> IOException -> Interp Address
fileError op path e = callError $ T.concat [
    "`", op, "` on `", path, "`: ", T.pack (show e)
  ]

-- | Read the path and the text of a two-argument file operation.
withFilePathAndText :: Text -> Address -> Address -> (Text -> Text -> Interp Address) -> Interp Address
withFilePathAndText op pathAddr textAddr k = do
  pathV <- forceValue pathAddr
  textV <- forceValue textAddr
  case (pathV, textV) of
    (VString path, VString text) -> k path text
    _ -> rtError $ "`" <> op <> "` needs a String as both the path and the text"

-- | Force a value that must be a String.
forceString :: Text -> Address -> Interp Text
forceString op addr = do
  v <- forceValue addr
  case v of
    VString s -> pure s
    other -> rtError $ "`" <> op <> "` expected a String, but got " <> describe other

-- | Force a value that must be a path and hand it to the continuation.
withPath :: Text -> Address -> (Text -> Interp Address) -> Interp Address
withPath op pathAddr k = forceString op pathAddr >>= k

-- | Force two paths, in order.
withTwoPaths :: Text -> Address -> Address -> (Text -> Text -> Interp Address) -> Interp Address
withTwoPaths op fromAddr toAddr k = do
  from <- forceString op fromAddr
  to <- forceString op toAddr
  k from to

-- | Wrap a strict byte string as the opaque value the language sees.
bytesAddress :: BS.ByteString -> Interp Address
bytesAddress = alloc . VBytes

-- | Force a value that must be a byte string.  The checker guarantees the
--   type, so a wrong shape is an internal error, not a program error.
forceBytes :: Text -> Address -> Interp BS.ByteString
forceBytes op addr = forceValue addr >>= \case
  VBytes bytes -> pure bytes
  other -> rtError $ "`" <> op <> "` expected a byte string, but got " <> describe other

-- | Force a value that must be an Int.
forceInt :: Text -> Address -> Interp Int
forceInt op addr = do
  v <- forceValue addr
  case v of
    VInt n -> pure (fromIntegral n)
    other -> rtError $ "`" <> op <> "` expected an Int, but got " <> describe other

-- | The text of a host exception, without the Haskell constructor noise that
--   `show` sometimes adds around it.
ioMessage :: IOException -> Text
ioMessage = T.pack . show

-- | Register an open socket and return the number the language sees.
registerNetHandle :: NetHandle -> Interp Int
registerNetHandle handle = do
  n <- gets sNextNetHandle
  modify $ \s -> s {
      sNextNetHandle = n + 1
    , sNetHandles = IM.insert n handle (sNetHandles s)
    }
  pure n

-- | The handle a program passed, if it is still open.
lookupNetHandle :: Int -> Interp (Maybe NetHandle)
lookupNetHandle h = IM.lookup h <$> gets sNetHandles

-- | Close a handle if it is open; the second close is a no-op.
closeHandle :: Text -> Address -> Interp Address
closeHandle op addr = do
  h <- forceInt op addr
  handles <- gets sNetHandles
  case IM.lookup h handles of
    Nothing -> alloc VNil
    Just handle -> do
      modify $ \s -> s {sNetHandles = IM.delete h (sNetHandles s)}
      liftIO $ closeQuietly (netSocketOf handle)
      alloc VNil

-- | Close every socket still open when the program ends.  A program that
--   forgets `close` must not leak the host descriptor past the interpreter.
closeAllNetHandles :: InterpState -> IO ()
closeAllNetHandles st =
  mapM_ (closeQuietly . netSocketOf) (IM.elems (sNetHandles st))

netSocketOf :: NetHandle -> NS.Socket
netSocketOf = \case
  NetSocket s -> s
  NetListener s -> s

closeQuietly :: NS.Socket -> IO ()
closeQuietly s = void (try (NS.close s) :: IO (Either IOException ()))

-- | The numeric host and port of a socket address.
sockAddrHostPort :: NS.SockAddr -> (Text, Int)
sockAddrHostPort = \case
  NS.SockAddrInet p h ->
    let (a, b, c, d) = NS.hostAddressToTuple h
    in (T.intercalate "." (map (T.pack . show) [a, b, c, d]), fromIntegral p)
  NS.SockAddrInet6 p _ h _ ->
    let (a, b, c, d, e, f, g, h') = NS.hostAddress6ToTuple h
    in ( T.intercalate ":" (map (T.pack . printf "%x") [a, b, c, d, e, f, g, h'])
       , fromIntegral p
       )
  NS.SockAddrUnix path -> (T.pack path, 0)

sockAddrPort :: NS.SockAddr -> Int
sockAddrPort = \case
  NS.SockAddrInet p _ -> fromIntegral p
  NS.SockAddrInet6 p _ _ _ -> fromIntegral p
  NS.SockAddrUnix _ -> 0

-- | Read until the peer closes, with a hard cap.  Crossing the cap is an
--   error rather than a silent truncation: a caller that wanted a prefix can
--   ask for one with `recv_bytes`.
recvAll :: NS.Socket -> Int -> IO (Either String BS.ByteString)
recvAll sock cap
  | cap < 0 = pure (Left "the limit is negative")
  | otherwise = go 0 []
  where
    go n acc
      | n > cap = pure (Left "the stream exceeds the limit")
      | n == cap = do
          probe <- NSB.recv sock 1
          if BS.null probe
            then pure (Right (BS.concat (reverse acc)))
            else pure (Left "the stream exceeds the limit")
      | otherwise = do
          chunk <- NSB.recv sock (min 4096 (cap - n))
          if BS.null chunk
            then pure (Right (BS.concat (reverse acc)))
            else go (n + BS.length chunk) (chunk : acc)

-- | Read one line, without its terminating LF.  A CR immediately before the
--   LF is dropped, so both LF and CRLF framing work.  Reading one byte at a
--   time keeps the bytes after the line in the socket; that is the price of
--   not hiding a buffer in the handle.
recvLine :: NS.Socket -> Int -> IO (Either String BS.ByteString)
recvLine sock cap
  | cap < 0 = pure (Left "the limit is negative")
  | otherwise = go 0 []
  where
    go n acc
      | n > cap = pure (Left "the line exceeds the limit")
      | n == cap = do
          probe <- NSB.recv sock 1
          if BS.null probe
            then pure (Right (finish acc))
            else pure (Left "the line exceeds the limit")
      | otherwise = do
          chunk <- NSB.recv sock 1
          if BS.null chunk
            then pure (Right (finish acc))
            else if chunk == "\n"
              then pure (Right (finish acc))
              else go (n + 1) (chunk : acc)
    finish acc =
      let bytes = BS.concat (reverse acc)
      in if BS.isSuffixOf "\r" bytes
           then BS.init bytes
           else bytes

-- | Resolve a host to its numeric addresses, in the order the resolver
--   returned them.
resolveHost :: Text -> Interp (Either Text [Text])
resolveHost host = liftIO $ NS.withSocketsDo $ do
  r <- try (NS.getAddrInfo (Just hints) (Just (T.unpack host)) Nothing)
    :: IO (Either IOException [NS.AddrInfo])
  pure $ case r of
    Left e -> Left (ioMessage e)
    Right infos ->
      Right (nub [fst (sockAddrHostPort (NS.addrAddress ai)) | ai <- infos])
  where
    hints = NS.defaultHints {NS.addrSocketType = NS.Stream}

-- | Open a TCP connection, trying the addresses the resolver returned in
--   order.
openConnection :: Text -> Int -> Interp (Either Text NS.Socket)
openConnection host port = liftIO $ NS.withSocketsDo $ do
  r <- try $ do
    infos <- NS.getAddrInfo (Just hints) (Just (T.unpack host)) (Just (show port))
    tryAddresses [] infos
  pure $ either (Left . ioMessage) Right r
  where
    hints = NS.defaultHints {NS.addrSocketType = NS.Stream}
    tryAddresses errors [] = ioError $ userError $ case reverse errors of
      (e : _) -> e
      [] -> "no addresses"
    tryAddresses errors (ai : rest) = do
      s <- NS.socket (NS.addrFamily ai) (NS.addrSocketType ai) (NS.addrProtocol ai)
      r <- try (NS.connect s (NS.addrAddress ai)) :: IO (Either IOException ())
      case r of
        Right () -> pure s
        Left e -> do
          closeQuietly s
          tryAddresses (show e : errors) rest

-- | Bind and listen.  An empty host means every interface.
openListener :: Text -> Int -> Interp (Either Text NS.Socket)
openListener host port = liftIO $ NS.withSocketsDo $ do
  r <- try $ do
    infos <- NS.getAddrInfo (Just hints)
      (if T.null host then Nothing else Just (T.unpack host))
      (Just (show port))
    tryListen infos
  pure $ either (Left . ioMessage) Right r
  where
    hints = NS.defaultHints {
        NS.addrSocketType = NS.Stream
      , NS.addrFlags = [NS.AI_PASSIVE]
      }
    tryListen [] = ioError $ userError "no addresses"
    tryListen (ai : rest) = do
      s <- NS.socket (NS.addrFamily ai) (NS.addrSocketType ai) (NS.addrProtocol ai)
      r <- try (do
        NS.setSocketOption s NS.ReuseAddr 1
        NS.bind s (NS.addrAddress ai)
        NS.listen s 128) :: IO (Either IOException ())
      case r of
        Right () -> pure s
        Left _ -> do
          closeQuietly s
          tryListen rest

-- | Force an array that must contain Strings.
readStringArray :: Text -> Address -> Interp [String]
readStringArray op addr = do
  v <- forceValue addr
  case v of
    VArray xs -> mapM (fmap T.unpack . forceString op) (V.toList xs)
    other -> rtError $ "`" <> op <> "` expected an array of Strings, but got " <> describe other

-- | Run a child directly (no shell), capture both streams and wait for it.
--   The result is @(code, (stdout, stderr))@; a non-zero code is ordinary data.
--
--   The streams are read as bytes, not through the host locale, and decoded
--   explicitly.  `run_bytes` exposes the raw bytes; `run` reports invalid
--   UTF-8 as `Error` instead of letting the runtime decode it differently.
runProcessBytes :: Text -> FilePath -> [String] -> Maybe FilePath
    -> Maybe BS.ByteString -> IO (ExitCode, BS.ByteString, BS.ByteString)
runProcessBytes _op cmd args cwd input = do
  (Just hin, Just hout, Just herr, ph) <- Proc.createProcess
    (Proc.proc cmd args) {
      Proc.cwd = cwd
    , Proc.std_in = Proc.CreatePipe
    , Proc.std_out = Proc.CreatePipe
    , Proc.std_err = Proc.CreatePipe
    }
  case input of
    Nothing -> pure ()
    Just bytes -> BS.hPut hin bytes
  SIO.hClose hin
  outVar <- newEmptyMVar
  errVar <- newEmptyMVar
  _ <- forkIO (BS.hGetContents hout >>= putMVar outVar)
  _ <- forkIO (BS.hGetContents herr >>= putMVar errVar)
  code <- Proc.waitForProcess ph
  out <- takeMVar outVar
  err <- takeMVar errVar
  pure (code, out, err)

runProcessOp :: Text -> Address -> Address -> Maybe FilePath -> Interp Address
runProcessOp op cmdAddr argsAddr cwd =
  runProcessOpWithInput op cmdAddr argsAddr cwd Nothing

runProcessOpWithInput :: Text -> Address -> Address -> Maybe FilePath
    -> Maybe BS.ByteString -> Interp Address
runProcessOpWithInput op cmdAddr argsAddr cwd input = do
  cmd <- forceString op cmdAddr
  args <- readStringArray op argsAddr
  r <- liftIO $ try (runProcessBytes op (T.unpack cmd) args cwd input)
    :: Interp (Either IOException (ExitCode, BS.ByteString, BS.ByteString))
  case r of
    Left e -> callError $ T.concat ["`", op, "` on `", cmd, "`: ", T.pack (show e)]
    Right (code, outBytes, errBytes) ->
      let invalidStream which e = callError $ T.concat [
            "`", op, "` on `", cmd, "`: ", which,
            " is not valid UTF-8: ", T.pack (show e)]
      in case (TE.decodeUtf8' outBytes, TE.decodeUtf8' errBytes) of
        (Left e, _) -> invalidStream "stdout" e
        (_, Left e) -> invalidStream "stderr" e
        (Right out, Right err) -> do
          codeAddr <- alloc $ VInt $ case code of
            ExitSuccess -> 0
            ExitFailure n -> fromIntegral n
          outAddr <- alloc $ VString out
          errAddr <- alloc $ VString err
          streams <- alloc (VPair outAddr errAddr)
          alloc (VPair codeAddr streams)

runProcessBytesOp :: Text -> Address -> Address -> Maybe FilePath -> Interp Address
runProcessBytesOp op cmdAddr argsAddr cwd = do
  cmd <- forceString op cmdAddr
  args <- readStringArray op argsAddr
  r <- liftIO $ try (runProcessBytes op (T.unpack cmd) args cwd Nothing)
    :: Interp (Either IOException (ExitCode, BS.ByteString, BS.ByteString))
  case r of
    Left e -> callError $ T.concat ["`", op, "` on `", cmd, "`: ", T.pack (show e)]
    Right (code, outBytes, errBytes) -> do
      codeAddr <- alloc $ VInt $ case code of
        ExitSuccess -> 0
        ExitFailure n -> fromIntegral n
      outAddr <- alloc $ VBytes outBytes
      errAddr <- alloc $ VBytes errBytes
      streams <- alloc (VPair outAddr errAddr)
      alloc (VPair codeAddr streams)

-- | The process environment.
--
--   'getEnvironment' normally reads the whole environment, but a statically
--   linked runtime can report an empty list while 'lookupEnv' still works
--   (the C stub that enumerates @environ@ may not see the host's list).  On
--   Linux the kernel's copy is the fallback; a genuinely empty environment
--   reads as empty either way.
environmentPairs :: IO [(String, String)]
environmentPairs = do
  pairs <- getEnvironment
  if null pairs then readProcEnvironment else pure pairs
  where
    readProcEnvironment = do
      r <- try (BS.readFile "/proc/self/environ")
        :: IO (Either IOException BS.ByteString)
      case r of
        Left _ -> pure []
        Right raw -> pure
          [ (decode key, decode (if BS.null rest then rest else BS.tail rest))
          | entry <- filter (not . BS.null) (BS.split 0 raw)
          , let (key, rest) = BS.break (== 61) entry
          ]
    decode = T.unpack . TE.decodeUtf8With TEE.lenientDecode

-- | The first of the actions that answers.
firstJustM :: [IO (Maybe a)] -> IO (Maybe a)
firstJustM [] = pure Nothing
firstJustM (a:rest) = a >>= \case
  Just x -> pure (Just x)
  Nothing -> firstJustM rest

-- | Division of decimals, rounded to fifteen places.
--
--   `Scientific` has no division of its own: the quotient of two decimals is
--   not necessarily a decimal.  The rounding is explicit so that the result is
--   a value of the same type as its operands, and a reader sees the precision
--   the language promises rather than the one a `Double` happens to have.
floatDiv :: Scientific -> Scientific -> Scientific
floatDiv _ 0 = 0 -- unreachable: the caller reports a zero divisor first
floatDiv x y = normalize (scientific n (-15))
  where
    n = round (toRational x / toRational y * 10 ^ (15 :: Int)) :: Integer


-- | Выполнение чанка (игнорируем декларации, просто идём дальше)
evalChunk :: IR.Chunk -> Interp Value
evalChunk mod'@(Module header chunk) = do
  env0 <- currentEnv
  forM_ [d | IR.SOpaqueDef d <- chunk] $ \d ->
    modify $ \st -> st {sOpaqueDefs = Map.insert (opaqueModule d, opaqueName d) d st.sOpaqueDefs}
  bindForeignOperations chunk env0

  let functDefs = [fd | IR.SFunctDef fd <- chunk, fd.fName /= "main"]
  forM_ functDefs $ \fd -> do
    let cache = case fst fd.fRet of
          Just fxs -> if isPureClosure fxs then Just IM.empty else Nothing
          _ -> Just IM.empty
    fn <- makeTopLevelClosure env0 fd
    void $ bindValIn env0 fd.fName $ VClosure env0 cache
          (Just (CodeFun False Whole fd.fName fd.fHiddenTypes
            (map fst $ IR.fArgs fd) (IR.fBlock fd))) fn

  -- The constructors of a declared enumeration are ordinary functions of the
  -- program's scope, so a value is built by applying one: `Some 5`.
  let enumDefs = [ed | IR.SEnumDef ed <- chunk]
  registerEnumDefs enumDefs
  forM_ enumDefs $ \def ->
    forM_ (enumCases def) $ \c -> do
      let muts = [m | (m, _, _) <- enumCaseFields c]
      ctor <- makeConstructor env0 (enumCaseName c) muts
      void $ bindValAddrIn env0 (enumCaseName c) ctor
  constAddrs <- bindModuleConstants (mhName header) env0 chunk
  forM_ constAddrs (void . whnfAddr)

  let mainDecl = findMain mod'
  case mainDecl of
    Nothing -> liftIO (putStrLn "Warning: No 'main' function found") >> pure VNil
    Just (IR.SFunctDef mainFunct) -> do
      resultAddr0 <- evalBlockTail (IR.fBlock mainFunct)
      -- результат main доводится до значения: иначе отложенный хвост (ветка if) не выполнится
      resultAddr <- whnfAddr resultAddr0
      reportEvents (fst $ IR.fRet mainFunct)
      traceEval $ T.unpack $ "evalChunk resultAddr: " <> pretty resultAddr
      readCell resultAddr
    Just _ -> rtError "'main' is not a function definition"

findMain :: IR.Chunk -> Maybe IR.TopLevelStat
findMain (Module _ decls) = find isMain decls
  where
    isMain = \case
      (IR.SFunctDef fd) -> fd.fName == "main"
      _ -> False

makeTopLevelClosure :: EnvId -> IR.FunctDecl -> Interp (Address -> Interp Address)
makeTopLevelClosure env fd =
  makeClosureChain env False fd.fName fd.fHiddenTypes (map fst $ IR.fArgs fd) (IR.fBlock fd)

-- | A curried function, as nested lambdas: each argument extends the scope of
--   the previous one, and the first extends the scope where the function is
--   defined (E-App).  The chain must not be built from the caller's scope: a
--   call sees only its lexical parents, and a tail call would otherwise append
--   the caller's environment to the callee's, which made a long loop grow
--   without bound.
--
--   A type-directed function first consumes one `VType` per hidden type
--   parameter, binding the parameter's name in its environment.  The body's
--   `with [T]` then resolves `T` through that binding.  A value that reaches
--   this stage through an ordinary application (there is no type to bind) is
--   reported instead of being silently treated as an argument.
makeClosureChain :: EnvId -> Bool -> Text -> [Text] -> [Text] -> IR.Block -> Interp (Address -> Interp Address)
makeClosureChain _ _ _ _ [] _ =
  rtError "internal error: a top-level function was declared with no arguments"
makeClosureChain env frozen name hidden args block = pure $ \argAddr -> inFrozenIf frozen $ do
  let (isTypeArg, argName, hidden', args') = nextParam hidden args
  when isTypeArg $ do
    v <- whnf argAddr >>= readCell
    case v of
      VType _ -> pure ()
      _ -> rtError $ T.concat [
          "`", name, "` is type-directed: apply it with `", name,
          " with [T] ...`, because its body needs the type argument at run time"
        ]
  outer <- currentEnv
  eid <- newEnv Env {
      bindings = Map.singleton argName (Val, argAddr),
      parent = Just env,
      fieldCache = Nothing
    }
  setCurrentEnv eid
  if null hidden' && null args'
    then do
      result <- evalBlockTail block
      setCurrentEnv outer
      pure result
    else do
      -- The rest of the function closes over this argument's scope.
      restClosure <- makeClosureChain eid frozen name hidden' args' block
      -- The closure this stage returns is the rest of the function, not the
      -- function: it is missing an argument, and printing says so.
      frozenNow <- gets sFrozen
      result <- allocClosure eid (Just IM.empty)
        (CodeFun frozenNow Partial name hidden' args' block) restClosure
      setCurrentEnv outer
      pure result
  where
    nextParam (h:hs) as = (True, h, hs, as)
    nextParam [] (a:as) = (False, a, [], as)
    nextParam [] [] =
      error "makeClosureChain: no parameter to bind"

-- | Замыкание с кодом: код нужен снимку, чтобы переписать функцию (модель: freezeV на замыканиях)
allocClosure :: EnvId -> Maybe (IntMap Address) -> Code -> (Address -> Interp Address) -> Interp Address
allocClosure env cache code fn = alloc (VClosure env cache (Just code) fn)

-- | Apply the type arguments of a @with@ to a function, one `VType` at a
--   time.  A type-directed native is a curried function whose first hidden
--   argument is a `VType`, so ordinary application does the rest.
applyTypeArgs :: Address -> [TypeRep] -> Interp Address
applyTypeArgs f = foldM step f
  where
    step g rep = do
      typeAddr <- alloc (VType rep)
      applyValue g typeAddr

-- | Resolve the type variables a `with` carries.
--
--   Inside a type-directed function, the representation written in the body
--   is a 'ShapeVar' for the function's own parameter.  The closure that
--   consumes the type argument binds the parameter's name to a 'VType', so the
--   value is found by an ordinary environment lookup.  An unbound variable is
--   left as it is: the `parse` native reports it, which is the same diagnostic
--   the reader got before type-directed functions existed.
resolveTypeRep :: TypeRep -> Interp TypeRep
resolveTypeRep rep = case trShape rep of
  ShapeVar v -> do
    env <- currentEnv
    findBindingEnvMaybe env v >>= \case
      Just (_, _, addr) -> do
        addr' <- whnf addr
        v' <- readCell addr'
        case v' of
          VType r -> resolveTypeRep r
          _ -> rtError $ T.concat [
              "`", v, "` is used as a type here, but the binding of that name ",
              "is a value; apply the enclosing function with `with` to supply it"
            ]
      Nothing -> pure rep
  ShapeArray t -> do
    t' <- resolveTypeRep t
    pure (TypeRep (ShapeArray t') (trEnums rep <> trEnums t'))
  ShapePair a b -> do
    a' <- resolveTypeRep a
    b' <- resolveTypeRep b
    pure (TypeRep (ShapePair a' b') (trEnums rep <> trEnums a' <> trEnums b'))
  ShapeRecord props -> do
    props' <- mapM (\p -> (\t -> p {trpTyp = t}) <$> resolveTypeRep (trpTyp p)) props
    pure (TypeRep (ShapeRecord props') (Map.unions (trEnums rep : map (trEnums . trpTyp) props')))
  ShapeEnum n args -> do
    resolved <- mapM resolveTypeArg args
    pure (TypeRep (ShapeEnum n (map fst resolved))
      (Map.unions (trEnums rep : map snd resolved)))
  ShapeOpaque m n args -> do
    resolved <- mapM resolveTypeArg args
    pure (TypeRep (ShapeOpaque m n (map fst resolved))
      (Map.unions (trEnums rep : map snd resolved)))
  ShapeForeign {} -> pure rep
  _ -> pure rep
  where
    resolveTypeArg :: TypeArg -> Interp (TypeArg, Map Text IR.EnumDef)
    resolveTypeArg = \case
      TAVar v -> do
        env <- currentEnv
        findBindingEnvMaybe env (tasteName v) >>= \case
          Just (_, _, addr) -> do
            addr' <- whnf addr
            v' <- readCell addr'
            case v' of
              VType r -> do
                r' <- resolveTypeRep r
                pure (typeArgOfRep r', trEnums r')
              _ -> pure (TAVar v, Map.empty)
          Nothing -> pure (TAVar v, Map.empty)
      TAArray t -> do
        (t', envs) <- resolveTypeArg t
        pure (TAArray t', envs)
      TAPair a b -> do
        (a', ea) <- resolveTypeArg a
        (b', eb) <- resolveTypeArg b
        pure (TAPair a' b', Map.union ea eb)
      TAFunct a b -> do
        (a', ea) <- resolveTypeArg a
        (b', eb) <- resolveTypeArg b
        pure (TAFunct a' b', Map.union ea eb)
      TARecord ps -> do
        ps' <- mapM
          (\(TARecordProp m n t) -> do
            (t', envs) <- resolveTypeArg t
            pure (TARecordProp m n t', envs)) ps
        pure (TARecord (map fst ps'), Map.unions (map snd ps'))
      TAEnum n ts -> do
        ts' <- mapM resolveTypeArg ts
        pure (TAEnum n (map fst ts'), Map.unions (map snd ts'))
      TAOpaque m n ts -> do
        ts' <- mapM resolveTypeArg ts
        pure (TAOpaque m n (map fst ts'), Map.unions (map snd ts'))
      TAForeign l n -> pure (TAForeign l n, Map.empty)
      other -> pure (other, Map.empty)

    typeArgOfRep = \case
      TypeRep (ShapeInt) _ -> TAInt
      TypeRep (ShapeFloat) _ -> TAFloat
      TypeRep (ShapeBoolean) _ -> TABoolean
      TypeRep (ShapeString) _ -> TAString
      TypeRep (ShapeBytes) _ -> TABytes
      TypeRep (ShapeNil) _ -> TANil
      TypeRep (ShapeArray t) _ -> TAArray (typeArgOfRep t)
      TypeRep (ShapePair a b) _ -> TAPair (typeArgOfRep a) (typeArgOfRep b)
      TypeRep (ShapeRecord ps) _ -> TARecord
        [TARecordProp (trpMut p) (trpName p) (typeArgOfRep (trpTyp p)) | p <- ps]
      TypeRep (ShapeEnum n ts) _ -> TAEnum n ts
      TypeRep (ShapeCScalar c) _ -> TACScalar c
      TypeRep (ShapeOpaque m n args) _ -> TAOpaque m n args
      TypeRep (ShapeForeign l n) _ -> TAForeign l n
      TypeRep (ShapeUnsupported what) _ -> TAFlat what
      TypeRep (ShapeVar v) _ -> TAFlat v

-- | Apply a value to an argument, unwrapping pending type arguments first.
--   Used where the callee may be the result of `with`, which the ordinary
--   closure dispatch of 'TEApply' would otherwise reject.
applyValue :: Address -> Address -> Interp Address
applyValue fAddr argAddr = do
  fAddr' <- whnfShape fAddr
  v <- readCell fAddr'
  case v of
    VTypeApp target reps -> do
      g <- applyTypeArgs target reps
      applyValue g argAddr
    VClosure env _ code clos ->
      inFrozenIf (maybe False codeFrozen code) (runInEnv env (clos argAddr))
    VPartial env name args arity run ->
      applyPartial env name args arity run argAddr
    VBlockClosure bc -> applyBlockClosure bc argAddr
    other ->
      rtError $ "the left side of an application is not a function: it is " <> describe other

-- | Feed one argument to a partially applied native.  The arguments are kept
--   as addresses so that a snapshot can copy them; the Haskell code that
--   consumes them is pure and captures no bindings of the program.
applyPartial ::
  EnvId -> Text -> [Address] -> Int -> ([Address] -> Interp Address)
  -> Address -> Interp Address
applyPartial env name args arity run argAddr
  | length args + 1 >= arity = runInEnv env (run (args <> [argAddr]))
  | otherwise = alloc (VPartial env name (args <> [argAddr]) arity run)

runInEnv :: EnvId -> Interp a -> Interp a
runInEnv env action = do
  oldEnv <- currentEnv
  setCurrentEnv env
  result <- action
  setCurrentEnv oldEnv
  pure result

-- | Run an action as if the interpreter stood at this node, so that a runtime
--   error raised inside it points at the right place.  The previous position is
--   restored afterwards: the caller is still evaluating its own node.
atSpan :: Span -> Interp a -> Interp a
atSpan sp action = do
  ref <- gets sSpan
  old <- liftIO $ readIORef ref
  liftIO $ writeIORef ref sp
  result <- action
  liftIO $ writeIORef ref old
  pure result

-- | Выполнение выражения
evalExpr :: TypedExpr -> (Address -> Interp Address) -> Interp Address
evalExpr expr cont = atSpan (teSpan expr) $ case expr of
    TEInt i -> do
      traceEval $ "evalExpr [TEInt] | " <> show i
      cont =<< alloc (VInt i)
    TEFloat f -> do
      traceEval $ "evalExpr [TEFloat] | " <> show f
      cont =<< alloc (VFloat (Finite f))
    TEBoolean b -> do
      traceEval $ "evalExpr [TEBoolean] | " <> show b
      cont =<< alloc (VBoolean b)
    TEString s -> do
      traceEval $ "evalExpr [TEString] | " <> T.unpack s
      cont =<< alloc (VString s)
    TENil -> do
      traceEval "evalExpr [TENil]"
      cont =<< alloc VNil
    TEXVar n _ -> do
      traceEval $ "evalExpr [TEXVar] | " <> T.unpack n
      env <- currentEnv
      (_, m, a) <- findBindingEnv env n
      when (m == Var) $ logEvent EvRead
      a' <- bindingValueAddr m a
      cont a'
    TEArray _ _ xs -> do
      traceEval $ "evalExpr [TEArray] | [" <> T.unpack (T.intercalate ", " $ map pretty xs) <> "]"
      env <- currentEnv
      xs' <- mapM (\x -> alloc $ VThunk x env) xs
      cont =<< alloc (vArrayValue xs')
    TERange elemT start step bound -> do
      traceEval $ "evalExpr [TERange] | elem: " <> show elemT
      env <- currentEnv
      s <- alloc $ VThunk start env
      st <- alloc $ VThunk step env
      b <- alloc $ VThunk bound env
      addr <- case elemT of
        TFloat -> rangeFloatValue s st b
        _ -> rangeIntValue s st b
      cont addr
    TEArraySpread _ _ entries -> do
      traceEval "evalExpr [TEArraySpread]"
      env <- currentEnv
      cells <- fmap concat $ forM entries $ \case
        TAEElem e -> (:[]) <$> alloc (VThunk e env)
        TAESpread e -> do
          srcAddr <- evalExpr e pure
          forceShallow srcAddr >>= \case
            VArray xs -> pure (V.toList xs)
            other -> rtError $ "a spread source must be an array, but got " <> describe other
      cont =<< alloc (vArrayValue cells)
    TEComprehension gens element _ -> do
      traceEval "evalExpr [TEComprehension]"
      outer <- currentEnv
      let evalGens :: EnvId -> [TComprehensionGenerator] -> [Address] -> Interp [Address]
          evalGens baseEnv [] acc = pure acc
          evalGens baseEnv (TComprehensionGenerator pat source guard : rest) acc = do
            setCurrentEnv baseEnv
            srcAddr <- evalExpr source pure
            forceShallow srcAddr >>= \case
              VArray xs -> do
                let loop acc' [] = pure acc'
                    loop acc' (cell : cells') = do
                      setCurrentEnv baseEnv
                      addr <- if needsValue pat then whnf cell else pure cell
                      bindings' <- matchPattern pat addr
                      letEnv <- newEnv Env {
                        bindings = Map.fromList [(n, (m, a)) | (n, m, a) <- bindings'],
                        parent = Just baseEnv,
                        fieldCache = Nothing
                      }
                      setCurrentEnv letEnv
                      guardOk <- case guard of
                        Nothing -> pure True
                        Just g -> do
                          gAddr <- whnf =<< evalExpr g pure
                          readCell gAddr >>= \case
                            VBoolean b -> pure b
                            _ -> rtError "the guard of an array comprehension is not a Boolean"
                      if guardOk
                        then do
                          acc'' <- if null rest
                            then do
                              result <- whnf =<< evalExpr element pure
                              setCurrentEnv baseEnv
                              pure (result : acc')
                            else do
                              inner <- evalGens letEnv rest acc'
                              setCurrentEnv baseEnv
                              pure inner
                          setCurrentEnv baseEnv
                          loop acc'' cells'
                        else do
                          setCurrentEnv baseEnv
                          loop acc' cells'
                loop acc (V.toList xs)
              other -> rtError $ "an array comprehension source must be an array, but got " <> describe other
      results <- evalGens outer gens []
      cont =<< alloc (vArrayValue (reverse results))
    TEPair _ l r -> do
      env <- currentEnv
      traceEval $ "evalExpr [TEPair] | l: " <> T.unpack (pretty l) <> ", r: " <> T.unpack (pretty r)
      l' <- alloc $ VThunk l env
      r' <- alloc $ VThunk r env
      cont =<< alloc (VPair l' r')
    TEXLambda lam -> do
      env <- currentEnv
      traceEval $ "evalExpr [TEXLambda] | " <> T.unpack (pretty lam)
      body <- evalLambda env lam
      frozenNow <- gets sFrozen
      let cache = if isPureClosure lam.lFxs then Just IM.empty else Nothing
      cont =<< allocClosure env cache (CodeLam frozenNow lam) body
    -- A native name in value position is not a node the interpreter ever
    -- evaluates: `Scope.valueOf` puts a `TENLambda` into the binding for the
    -- checker to name the type, and the interpreter finds the value in the
    -- native scope, above the program's.  A program that stores such a name
    -- (`val f = +; f 1 2`) keeps the variable, which resolves to that same
    -- native address.  So this branch is unreachable, and saying so is more
    -- useful than pretending to implement a second kind of closure.
    TENLambda _ -> rtError "internal error: a native signature reached the interpreter as a value"
    TEApply f x -> do
      traceEval $ "evalExpr [TEApply] | f: " <> T.unpack (pretty f) <> ", x: " <> T.unpack (pretty x)
      fAddr <- whnfShape =<< force =<< evalExpr f pure
      xAddr <- delayArg x
      v <- readCell fAddr
      case v of
        -- `parse with [Int] s`: the type argument is applied first, then the
        -- real argument.  `applyTypeArgs` builds one `VType` per argument.
        VTypeApp target reps -> do
          g <- applyTypeArgs target reps
          applyValue g xAddr >>= resolveTail
        VClosure env' (Just cache) code clos -> do
          noMemo <- gets sNoMemo
          case (if noMemo then Nothing else IM.lookup (addrToInt xAddr) cache) of
            Just cached -> do
              traceEval $ concat [
                  "evalExpr [TEApply] | fAddr: ",
                  T.unpack $ pretty fAddr,
                  ", xAddr: ",
                  T.unpack $ pretty xAddr,
                  ", don't need to eval: xAddr is cached"
                ]
              pure cached
            _ -> do
              result <- inFrozenIf (maybe False codeFrozen code) $ do
                oldEnv <- currentEnv
                setCurrentEnv env'
                r <- clos xAddr >>= resolveTail
                setCurrentEnv oldEnv
                pure r
              -- Memoisation keeps one entry, not a growing table: an argument
              -- is a fresh cell on every call of a function written as a
              -- recursion, so a table keyed by argument address would only
              -- grow.  One entry still catches the case memoisation is for --
              -- the same cell applied to the same function repeatedly -- and
              -- dropping an entry is transparent for a pure closure: it only
              -- costs a recomputation.
              writeCell fAddr (VClosure env' (Just (IM.singleton (addrToInt xAddr) result)) code clos)
              pure result
        VClosure env' _ code clos ->
          inFrozenIf (maybe False codeFrozen code) (runInEnv env' (clos xAddr)) >>= resolveTail
        VPartial {} -> applyValue fAddr xAddr >>= resolveTail
        VBlockClosure {} -> applyValue fAddr xAddr >>= resolveTail
        _ -> rtError $ "the left side of an application is not a function: it is " <> describe v
    TERecord _ ps _ -> do
      when (any (\p -> p.terMut == Var) ps) $ logEvent EvCreate
      env <- currentEnv
      triples <- mapM (\p -> (p.terMut, p.terName, ) <$> alloc (VThunk p.terExpr env)) ps
      eid <- newEnv Env {
        bindings = Map.fromList [(n, (m, a)) | (m, n, a) <- triples],
        parent = Nothing,
        fieldCache = Nothing
      }
      cont =<< alloc (VRecord eid)
    TEPropAccess r x _ -> do
      rAddr <- whnfShape =<< evalExpr r pure
      v <- readCell rAddr
      case v of
        VRecord eid -> do
          env <- getEnv eid
          case getCell env x of
            Just (m, a) -> do
              when (m == Var) $ logEvent EvRead
              cont a
            Nothing -> rtError $ "this record has no field `" <> x <> "`"
        _ -> rtError $ "cannot read the field `" <> x <> "` of " <> describe v <> "; only records have fields"
    TEHandle (IR.Handler fx b clauses thenLam) _ -> do
      env <- currentEnv
      thenFn <- evalLambda env thenLam
      kstack0 <- gets sKstack
      snapshot <- map ucId <$> gets sUseCleanups
      handlerId <- nextFrom =<< gets sNextHandler
      callCC $ \finish -> do
        let finishWithThen result = do
              traceEval "running then"
              -- обработчик снимается до then: эффекты в then обрабатывает внешний обработчик
              modify $ \s -> s {sKstack = kstack0}
              _ <- unwindToIds snapshot
              thenResult <- thenFn result
              setCurrentEnv env
              finish thenResult
        -- операции эффекта живут в собственном окружении, а не в текущем
        opsEnv <- newEnv Env {bindings = Map.empty, parent = Just env, fieldCache = Nothing}
        forM_ clauses $ \(name, _, _, arity) -> do
          a <- makeEffectClosure opsEnv arity fx name
          void $ bindValAddrIn opsEnv name a
        -- A clause belongs to the handler expression, so it is typed and
        -- evaluated in the handler's lexical environment: it may mention the
        -- handler's parameters and the names around it.  The environment at
        -- the operation call site is the *caller's* environment and must not
        -- become the clause's parent -- otherwise `run_state` cannot see its
        -- own `s` when the operation is performed by a helper function.
        let clausesMap = Map.fromList $
              map (makeClause handlerId finishWithThen opsEnv) clauses
            handler = HandlerFrame handlerId fx clausesMap
              (Map.fromList [(name, arity) | (name, _, _, arity) <- clauses])
              finishWithThen
        setCurrentEnv opsEnv
        modify $ \s -> s {sKstack = handler : s.sKstack}
        -- The body is evaluated to weak head normal form while the handler is
        -- still installed: a thunk returned by the body must not escape and
        -- perform its effects after the handler has been popped.  The model
        -- forces to WHNF, so fields of a returned record or pair stay lazy.
        result <- evalBlockTail b
        result' <- whnf result
        finishWithThen result'
    p@(TEParen _) -> do
      env <- currentEnv
      cont =<< alloc (VThunk p env)
    TEResume t _ -> do
      -- resume живёт в окружении клаузы, а вызов идёт в его потомке: ищем по цепочке
      env <- currentEnv
      rAddr <- lookupRef env "resume"
      rVal <- readCell rAddr
      case rVal of
        VClosure _ _ _ clos -> do
          tAddr <- evalExpr t pure
          clos tAddr
        _ -> rtError "`resume` is not a continuation here; it may only be used inside a handler clause"
    TELet pat bound body -> case pat of
      -- A recursive `let` whose name occurs free in the right-hand side gets
      -- a thunk over an environment that already contains the name, so
      -- forcing it can call itself.  `let rec x = e` without that occurrence
      -- is an ordinary alias, handled by the pattern path below.
      LPRec (LambdaParam name _)
        | Set.member name (freeVars bound) -> do
            outer <- currentEnv
            letEnv <- newEnv Env {bindings = Map.empty, parent = Just outer, fieldCache = Nothing}
            setCurrentEnv letEnv
            thunk <- alloc (VThunk bound letEnv)
            void $ modifyEnv letEnv $ \env ->
              env {bindings = Map.insert name (Val, thunk) env.bindings}
            result <- evalExpr body pure
            setCurrentEnv outer
            cont result
      _ -> do
        -- A destructuring pattern inspects the *value* of the right-hand side, so
        -- it has to be forced first: `let (a, b) = p` must work when `p` is a
        -- thunk, not only when the right-hand side is a literal pair.  A plain
        -- name pattern binds the address itself, and forcing there would make
        -- `let` strict, which it is not.
        addr0 <- evalExpr bound pure
        addr <- if needsValue pat then whnf addr0 else pure addr0
        bindings' <- matchPattern pat addr
        -- модель: let открывает область; привязки паттерна не выходят за тело
        outer <- currentEnv
        letEnv <- newEnv Env {
          bindings = Map.fromList [(n, (m, a)) | (n, m, a) <- bindings'],
          parent = Just outer,
          fieldCache = Nothing
        }
        setCurrentEnv letEnv
        result <- evalExpr body pure
        setCurrentEnv outer
        cont result
    TEIfElse cond thenExpr elseExpr -> do
      condVal <- forceValue =<< evalExpr cond pure
      env <- currentEnv
      case condVal of
        VBoolean True -> cont =<< alloc (VThunk thenExpr env)
        VBoolean False -> cont =<< alloc (VThunk elseExpr env)
        _ -> rtError $ "the condition of an `if` must be a Boolean, but this one is " <> describe condVal
    -- `match e to clauses`: the first clause whose patterns all accept the
    -- subject and whose guard holds runs, and its block is the value.  A
    -- missing clause is a mistake the checker proves away ('NonExhaustiveMatch'),
    -- so reaching the end here means the program did not follow its own types.
    TEMatch subject _ clauses -> do
      traceEval "evalExpr [TEMatch]"
      subjectAddr <- whnf =<< evalExpr subject pure
      subjectEnv <- currentEnv
      -- The patterns of one clause are alternatives of the same value: the
      -- first one that accepts it supplies the names the block sees.
      let tryPatterns [] = pure Nothing
          tryPatterns (p : ps) =
            matchTPattern p subjectAddr >>= \case
              Nothing -> tryPatterns ps
              Just matched -> pure $ Just [(n, (m, a)) | (n, m, a) <- matched]
          runClauses [] =
            rtError "no clause of this `match` accepts the value, although the checker proved one must"
          runClauses (TMatchClause ps guard block : rest) = do
            tryPatterns ps >>= \case
              Nothing -> runClauses rest
              Just matched -> do
                clauseEnv <- newEnv Env {bindings = Map.fromList matched, parent = Just subjectEnv, fieldCache = Nothing}
                oldEnv <- currentEnv
                setCurrentEnv clauseEnv
                guardOk <- case guard of
                  Nothing -> pure True
                  Just g -> do
                    gAddr <- whnf =<< evalExpr g pure
                    readCell gAddr >>= \case
                      VBoolean b -> pure b
                      _ -> rtError "the guard of a `match` clause is not a Boolean"
                if guardOk
                  then do
                    result <- evalBlock block pure
                    setCurrentEnv oldEnv
                    cont result
                  else do
                    setCurrentEnv oldEnv
                    runClauses rest
      runClauses clauses
    TEAnnot e _ -> evalExpr e cont
    TEUsing name acquire body release -> do
      acqAddr <- evalExpr acquire pure
      acqVal <- forceValue acqAddr
      handle <- case acqVal of
        VForeign h -> pure h
        other -> rtError $ "`using` expected a foreign handle, but got " <> describe other
      outer <- currentEnv
      outerIds <- map ucId <$> gets sUseCleanups
      cid <- newCleanupId
      modify $ \st -> st {sUseCleanups = UseCleanup cid handle (usingReleaseRuntime release) : sUseCleanups st}
      letEnv <- newEnv Env
        { bindings = Map.singleton name (Val, acqAddr)
        , parent = Just outer
        , fieldCache = Nothing
        }
      setCurrentEnv letEnv
      result0 <- evalExpr body pure
      result <- whnf result0
      setCurrentEnv outer
      closeOutcome <- unwindToIds outerIds
      case closeOutcome of
        Just err -> callError (ieMessage err) >>= cont
        Nothing -> cont result
    TECoerce e _ rep -> do
      target <- evalExpr e pure
      coerced <- coerceAddress rep target
      cont coerced
    TEWith e reps passed -> do
      traceEval $ "evalExpr [TEWith] | types: " <> T.unpack (T.intercalate ", " (map pretty reps))
      a <- evalExpr e pure
      -- An ordinary polymorphic name erases its type arguments; a
      -- type-directed value is applied to them first.  A representation may
      -- mention one of the enclosing function's type parameters, which the
      -- runtime binds as a hidden argument; resolve it here, where the
      -- environment is still the caller's.
      if passed
        then do
          reps' <- mapM resolveTypeRep reps
          cont =<< alloc (VTypeApp a reps')
        else cont a

-- | Evaluate an expression that is in tail position.
--
--   The only difference from 'evalExpr' is a call: instead of applying the
--   function inside this Haskell stack frame, it returns a 'VTailCall' cell.
--   'chaseValue' applies it in a loop, so the caller's frame is released
--   before the callee runs.  Everything else keeps the ordinary evaluator;
--   an `if` branch is still a thunk, and forcing it later goes through this
--   function again.
evalExprTail :: TypedExpr -> Interp Address
evalExprTail expr = atSpan (teSpan expr) $ case expr of
  TEApply f x -> do
    traceEval $ "evalExprTail [TEApply] | f: " <> T.unpack (pretty f) <> ", x: " <> T.unpack (pretty x)
    fAddr <- whnfShape =<< force =<< evalExpr f pure
    xAddr <- delayArg x
    frozenNow <- gets sFrozen
    alloc (VTailCall frozenNow (teSpan expr) fAddr xAddr)
  TEAnnot e _ -> evalExprTail e
  TECoerce e _ rep -> do
    target <- evalExpr e pure
    coerceAddress rep target
  TEWith e reps passed ->
    if passed
      then do
        a <- evalExpr e pure
        reps' <- mapM resolveTypeRep reps
        alloc (VTypeApp a reps')
      else evalExprTail e
  _ -> evalExpr expr pure

-- | Mark a cell whose value is being computed, and report a cycle when the
--   same cell is reached again before it has a value.
--
--   The cell is not overwritten until its thunk has been evaluated (that is
--   what call-by-need caches), so a thunk that needs itself -- directly or
--   through a rebinding, as in @val y = + x 1; x := + y 1@ -- would chase its
--   own address forever.  The model has no rule for that term: it diverges.
--   An interpreter can do better than spinning, and a diagnostic with a
--   position is what a reader can act on.
withForcing :: Address -> Interp a -> Interp a
withForcing a action = do
  cell <- gets sForcing
  forcing <- liftIO $ readIORef cell
  when (IS.member (addrId a) forcing) $ blackholeError a
  liftIO $ writeIORef cell (IS.insert (addrId a) forcing)
  result <- action
  liftIO $ modifyIORef' cell (IS.delete (addrId a))
  pure result

-- | A value that needs itself.  The position is the delayed expression that
--   formed the cycle, because that is the line a reader has to change.
blackholeError :: Address -> Interp a
blackholeError a = do
  v <- readCell a
  current <- currentSpan
  constName <- Map.lookup (addrId a) <$> gets sConstantNames
  let sp = case v of
        VThunk e _ -> teSpan e
        VImmThunk e _ -> teSpan e
        VDefer d -> deferSpan d
        _ -> current
      message = case constName of
        Just n -> T.concat [
            "the constant `", n, "` is initialized through a cycle: ",
            "its initializer depends on itself, directly or through a pure function"
          ]
        Nothing -> T.concat [
            "the value of this binding depends on itself: computing it needs the ",
            "same cell again, so it never gets a value. A delayed computation ",
            "reads a mutable binding as it is when it is forced, so ",
            "`val y = + x 1; x := + y 1` makes `y` and `x` wait for each other."
          ]
  lift $ throwError (InterpError message sp (Just "E0020"))

-- | Приводит VThunk к значению и возвращает его адрес
--
--   A chain of thunks is chased with 'chaseValue', a loop, not a recursion:
--   a tail-recursive loop is one thunk per iteration, so a recursive chase
--   would keep a stack frame -- and the forcing set entry that goes with it --
--   for every iteration, and a 300000-step loop would hold the whole chain
--   alive.  Once the value is reached its components are forced too, as in
--   the model's deep force: a block that is shown or compared must not keep a
--   thunk inside it.
force :: Address -> Interp Address
force addr = withForcing addr $ do
  valueAddr <- chaseValue addr
  forceDeep valueAddr
  pure addr

-- | Force the components of a value that is already in weak head normal form.
forceDeep :: Address -> Interp ()
forceDeep a = readCell a >>= \case
  VArray es -> mapM_ force es
  VPair l r -> do
    _ <- force l
    _ <- force r
    pure ()
  VRecord eid -> go eid
    where
      go :: EnvId -> Interp ()
      go eid' = do
        env <- getEnv eid'
        forM_ (Map.elems env.bindings) $ force . snd
        case env.parent of
          Just p -> go p
          _ -> pure ()
  VEnum _ fs -> mapM_ (\(m, a) -> enumFieldTarget m a >>= force) fs
  _ -> pure ()

-- | Resolve a 'VTailCall' outside the trampoline driver.
--
--   Function bodies return a tail-call cell instead of calling the next
--   function in Haskell.  The driver ('chaseValue') consumes it, but a call
--   made from ordinary code -- a native such as `map`, or a non-tail
--   application -- has to perform it, because before the trampoline the
--   application happened at that point.  Only tail calls are followed: a
--   plain thunk is returned as it is, so an `if` branch stays delayed exactly
--   as before.  ('whnf' would also force that thunk and make applications
--   strict, which is not the language.)
resolveTail :: Address -> Interp Address
resolveTail addr = ContT $ \k ->
  let go a = liftIO (readIORef (addrCell a)) >>= \case
        VTailCall frozen sp f x ->
          runContT (atSpan sp (inFrozenIf frozen (applyValue f x))) go
        _ -> k a
  in go addr

-- | Слабая головная нормальная форма (модель: S-Expr, E-Prop): thunk вычисляется до
--   значения, компоненты записей, массивов и пар остаются ленивыми (в отличие от force)
whnf :: Address -> Interp Address
whnf addr = chaseValue addr >> pure addr

-- | Chase a chain of thunks to the cell that holds its value.
--
--   Only the first cells of the chain are remembered for writeback.  A tail
--   loop is one thunk per iteration, and keeping every cell of a 300000-step
--   loop would make the loop's live data proportional to its length; the
--   chains that benefit from writeback (a shared accumulator reached through
--   a record field) are a handful of steps.  Forgetting the rest costs only
--   a re-walk if something still refers to them, and a loop does not.
chaseValue :: Address -> Interp Address
chaseValue addr = ContT $ \k -> do
  -- The chase is driven in the underlying monad, not in 'ContT'.  A tail call
  -- returns a 'VTailCall' cell; running the next call through 'runContT' with
  -- the same loop as its continuation means the previous call's continuation
  -- chain is gone before the next one starts.  A recursive @Interp@ loop would
  -- rebuild that chain one iteration at a time.
  seenRef <- liftIO $ newIORef IS.empty
  let chainMemoBudget = 512 :: Int
      go budget pending a = do
        v <- liftIO $ readIORef (addrCell a)
        case v of
          VThunk expr env' -> do
            -- A chain of thunks that comes back to a cell it already visited
            -- never reaches a value: the cell is only overwritten after the
            -- chase ends, so the same expression would be entered again.
            visited <- liftIO $ readIORef seenRef
            when (IS.member (addrId a) visited) $
              void $ runContT (blackholeError a) k
            liftIO $ writeIORef seenRef (IS.insert (addrId a) visited)
            let action = do
                  oldEnv <- currentEnv
                  setCurrentEnv env'
                  resultAddr <- case expr of
                    TEParen b -> evalBlockTail b
                    _ -> evalExprTail expr
                  setCurrentEnv oldEnv
                  pure resultAddr
            runContT action $ \resultAddr ->
              go (budget - 1)
                 (if budget > 0 then a : pending else pending)
                 resultAddr
          VImmThunk expr env' -> do
            -- The delayed right-hand side of a snapshot is itself snapshot
            -- code: a hidden polymorphic or closure value it builds is refused
            -- by the checks in the enum constructor and the copy.
            visited <- liftIO $ readIORef seenRef
            when (IS.member (addrId a) visited) $
              void $ runContT (blackholeError a) k
            liftIO $ writeIORef seenRef (IS.insert (addrId a) visited)
            let action = inFrozenIf True $ do
                  oldEnv <- currentEnv
                  setCurrentEnv env'
                  resultAddr <- case expr of
                    TEParen b -> evalBlockTail b
                    _ -> evalExprTail expr
                  setCurrentEnv oldEnv
                  pure resultAddr
            runContT action $ \resultAddr ->
              go (budget - 1)
                 (if budget > 0 then a : pending else pending)
                 resultAddr
          -- A forwarding cell left by an earlier tail call: follow the target
          -- and remember this cell too, so the value is put here when the
          -- chase reaches it.
          VIndirect target -> do
            visited <- liftIO $ readIORef seenRef
            when (IS.member (addrId a) visited) $
              void $ runContT (blackholeError a) k
            liftIO $ writeIORef seenRef (IS.insert (addrId a) visited)
            go (budget - 1)
               (if budget > 0 then a : pending else pending)
               target
          -- A delayed call: run it now, then chase the cell it answered.
          -- The cell that held the call is memoised by the ordinary chain
          -- writeback, so a second reader sees the value, not the call.
          VDefer d -> do
            visited <- liftIO $ readIORef seenRef
            when (IS.member (addrId a) visited) $
              void $ runContT (blackholeError a) k
            liftIO $ writeIORef seenRef (IS.insert (addrId a) visited)
            runContT (deferRun d) $ \resultAddr ->
              go (budget - 1)
                 (if budget > 0 then a : pending else pending)
                 resultAddr
          -- A function body in tail position returns one of these instead of
          -- calling the next function in Haskell.  Apply it here, in the chase
          -- loop, so the previous call's frame is gone before the next one
          -- starts.
          --
          -- The cells of the chain that reached this call are pointed at the
          -- cell the call returned.  That both memoises them (a later reader
          -- follows the pointer instead of walking the chain again, which is
          -- what keeps a shared accumulator shared) and releases them at once
          -- (the list of their addresses does not grow with the loop).  The
          -- cell holding the call itself is forwarded too: applying a tail
          -- call twice would run its effects twice.
          --
          -- Every link is checked before the first one is written.  A call
          -- that returns a cell already on the chain is a value that needs
          -- itself (`val x : Int = f x` with `f x = x`); pointing the chain
          -- back at it would build a loop that 'readCell' follows forever.
          -- It is reported as the blackhole it is instead.
          VTailCall frozen sp f x -> do
            liftIO $ writeIORef seenRef IS.empty
            runContT (atSpan sp (inFrozenIf frozen (applyValue f x))) $ \resultAddr -> do
              let cells = addr : a : pending
              offender <- liftIO $ firstClosedLoop resultAddr cells
              case offender of
                Just cell -> runContT (blackholeError cell) k
                Nothing -> do
                  liftIO $ mapM_ (forward resultAddr) cells
                  go chainMemoBudget [] resultAddr
          _ -> do
            -- Every cell on the chain held a thunk that evaluates to exactly
            -- this value, so memoise all of them, not only the cell the caller
            -- named.  A chain step is often a shared accumulator (`dirs`,
            -- `b@cmp`) reached again from another field: if only the last cell
            -- were overwritten, the next reader would re-walk the same `step`
            -- and build the same records again, which made a threaded `Set`
            -- exponential in the number of inserts.
            --
            -- The address handed back is still the one the caller named: `===`
            -- compares cell identity, so answering with the cell the chase
            -- ended in would make `b === b` false as soon as `b` had been
            -- forced once.
            mapM_ (\p -> liftIO $ writeIORef (addrCell p) v) pending
            -- A chase can start before a tail call and end many activations
            -- later, so the cell the caller named is not in 'pending' any
            -- more.  It still has to become its value: `force` returns it and
            -- `stringify` reads it directly, and a thunk there would print as
            -- one.  Writing one cell here does not keep the loop alive -- the
            -- argument cells were memoised when their own chase ended -- so
            -- the space stays constant.
            liftIO $ writeIORef (addrCell addr) v
            k a
      -- Point one cell at another.  'firstClosedLoop' has already ruled out
      -- a pointer that would make 'readCell' loop.
      forward to from = writeIORef (addrCell from) (VIndirect to)
      -- The first cell of the chain that 'target' already is or forwards to.
      -- The chase reports it as a blackhole instead of writing a pointer that
      -- would make 'readCell' loop.
      firstClosedLoop _ [] = pure Nothing
      firstClosedLoop target (cell : rest)
        | addrId cell == addrId target = pure (Just cell)
        | otherwise = do
            closed <- reaches cell target
            if closed then pure (Just cell) else firstClosedLoop target rest
      reaches target a = do
        v <- readIORef (addrCell a)
        case v of
          VIndirect next -> reaches target next
          _ -> pure (addrId a == addrId target)
  go chainMemoBudget [] addr

-- | Follow thunks and peel opaque wrappers to the cell that holds the value's
--   representation.  An opaque wrapper is transparent to every operation; only
--   rendering outside the defining module looks at the tag.
shapeAddr :: Address -> Interp Address
shapeAddr a = do
  a' <- chaseValue a
  readCell a' >>= \case
    VOpaque _ _ inner -> shapeAddr inner
    _ -> pure a'

-- | Like 'whnf', but peel any opaque wrapper around the result.  The
--   identity of the caller's cell is preserved when the value is not
--   opaque, so @===@ still sees @b === b@ after one side has been forced.
whnfShape :: Address -> Interp Address
whnfShape addr = withForcing addr $ do
  a' <- chaseValue addr
  readCell a' >>= \case
    VOpaque _ _ inner -> shapeAddr inner
    _ -> pure addr

stripOpaques :: Address -> Interp Address
stripOpaques = whnfShape

-- | Follow direct opaque wrappers without forcing a thunk.  A structural
--   coercion removes a wrapper that is already visible immediately and leaves
--   an unresolved thunk to a deferred coercion cell below.
peelOpaqueDirect :: Address -> Interp Address
peelOpaqueDirect a = do
  v <- readCell a
  case v of
    VOpaque _ _ inner -> peelOpaqueDirect inner
    _ -> pure a

-- | A deferred coercion runs the coercion once the source has reached weak
--   head normal form.  It keeps laziness at a boundary, and its snapshot copy
--   freezes the source the same way a delayed call does.
deferCoerce :: IR.TypeRep -> Address -> Interp Address
deferCoerce rep src = do
  sp <- currentSpan
  frozenNow <- gets sFrozen
  let runWith frozen s = inFrozenIf frozen $ do
        r <- whnf s
        coerceAddress rep r
      copy sp' = do
        src' <- freezeArgument src
        pure (Defer (runWith True src') (copy sp') sp')
  alloc (VDefer (Defer (runWith frozenNow src) (copy sp) sp))

-- | Apply the static type boundary carried by a @TECoerce@ node.  Opaque
--   seals allocate a wrapper around the value without forcing it; structural
--   coercions strip wrappers transparently and rebuild an aggregate only when
--   one of its components actually changed.
coerceAddress :: IR.TypeRep -> Address -> Interp Address
coerceAddress rep addr = case IR.trShape rep of
  IR.ShapeVar _ -> pure addr
  IR.ShapeOpaque m n _ -> coerceOpaque m n addr
  IR.ShapeForeign l n -> structural rep addr $ \a v -> case v of
    VForeign h | fhLibrary h == l && fhType h == n -> pure a
    _ -> pure a
  IR.ShapeInt -> structural rep addr (\a _ -> pure a)
  IR.ShapeFloat -> structural rep addr (\a _ -> pure a)
  IR.ShapeBoolean -> structural rep addr (\a _ -> pure a)
  IR.ShapeString -> structural rep addr (\a _ -> pure a)
  IR.ShapeBytes -> structural rep addr (\a _ -> pure a)
  IR.ShapeCScalar _ -> structural rep addr (\a _ -> pure a)
  IR.ShapeNil -> structural rep addr (\a _ -> pure a)
  IR.ShapeUnsupported _ -> structural rep addr (\a _ -> pure a)
  IR.ShapeArray elemRep -> structural rep addr $ \a v -> case v of
    VArray as -> do
      as' <- V.mapM (coerceAddress elemRep) as
      if as' == as then pure a else alloc (VArray as')
    _ -> pure a
  IR.ShapePair lRep rRep -> structural rep addr $ \a v -> case v of
    VPair l r -> do
      l' <- coerceAddress lRep l
      r' <- coerceAddress rRep r
      if l' == l && r' == r then pure a else alloc (VPair l' r')
    _ -> pure a
  IR.ShapeRecord props -> structural rep addr $ \a v -> case v of
    VRecord eid -> do
      env <- getEnv eid
      let planFor name = case find ((== name) . IR.trpName) props of
            Just p -> Just (IR.trpTyp p)
            Nothing -> Nothing
      bs <- forM (Map.toList env.bindings) $ \(name, (m, fa)) ->
        case planFor name of
          Just fieldRep -> do
            fa' <- coerceAddress fieldRep fa
            pure (name, (m, fa'))
          Nothing -> pure (name, (m, fa))
      if bs == Map.toList env.bindings
        then pure a
        else do
          eid' <- newEnv Env {
              bindings = Map.fromList bs
            , parent = env.parent
            , fieldCache = Nothing
            }
          alloc (VRecord eid')
    _ -> pure a
  IR.ShapeEnum _ _ -> structural rep addr $ \a v -> case v of
    VEnum name fs ->
      case lookup name [(c, reps) | (c, reps) <- IR.enumCaseReps rep] of
        Just fieldReps | length fieldReps == length fs -> do
          fs' <- zipWithM
            (\(m, fa) (_, fieldRep) -> case m of
                Var -> do
                  target <- enumFieldTarget Var fa
                  target' <- coerceAddress fieldRep target
                  if target' == target
                    then pure (m, fa)
                    else do
                      f' <- alloc (VVarBox target' Nothing)
                      pure (Var, f')
                _ -> do
                  fa' <- coerceAddress fieldRep fa
                  pure (m, fa'))
            fs fieldReps
          if map snd fs' == map snd fs
            then pure a
            else alloc (VEnum name fs')
        _ -> pure a
    _ -> pure a
  where
    structural r a k = do
      a' <- peelOpaqueDirect a
      v <- readCell a'
      case v of
        VThunk {} -> deferCoerce r a'
        VImmThunk {} -> deferCoerce r a'
        VTailCall {} -> deferCoerce r a'
        VDefer {} -> deferCoerce r a'
        VOpaque {} -> deferCoerce r a'
        _ -> k a' v

coerceOpaque :: Text -> Text -> Address -> Interp Address
coerceOpaque m n addr = do
  v <- readCell addr
  case v of
    VOpaque m' n' _ | m' == m && n' == n -> pure addr
    _ -> alloc (VOpaque m n addr)

-- | Bring a cell to weak head normal form without touching its components.
--
--   A native operation reads the shape it was given: `length` needs the length
--   of an array, not its elements, and `concat` copies addresses rather than
--   evaluating them.  Forcing the components here made every native call on
--   an array walk the whole array, which turned `array_concat` in a loop into
--   quadratic work in element evaluations, not in pointer copies.
forceShallow :: Address -> Interp Value
forceShallow addr = withForcing addr $ readCell =<< shapeAddr addr

-- | Force one argument of an integer native and read its value.  The message
--   on a wrong shape is the one every integer native reports, and the
--   machine's fused integer instructions share this function so that they
--   cannot invent a second wording.
forceIntArg :: Text -> Address -> Interp Integer
forceIntArg what addr = forceShallow addr >>= \case
  VInt i -> pure i
  other -> rtError $ "`" <> what <> "` expected an Int, but got " <> describe other

-- | Bring a cell to a fully evaluated value.
--
--   Used where the program would otherwise show an unevaluated element:
--   printing (`sayn`, `format`, `show`) and structural equality.  The walk is
--   deep on purpose: an argument to a native is read through 'whnf', which is
--   shallow, so only printing has to descend.
forceValue :: Address -> Interp Value
forceValue addr = withForcing addr $ go addr
  where
    go a = do
      a' <- chaseValue a
      v0 <- readCell a'
      case v0 of
        -- The representation of an opaque value is what operations see.
        VOpaque _ _ inner -> go inner
        VArray _ -> deepen a'
        VPair _ _ -> deepen a'
        VRecord _ -> deepen a'
        VEnum _ _ -> deepen a'
        _ -> pure v0
    deepen a = do
      traceEval $ "forceValue | Deep-forcing " <> T.unpack (pretty addr)
      forceDeep a
      readCell a

-- | Like 'forceValue' but keeps an outermost opaque wrapper, so printing can
--   decide between the placeholder and the representation.
forceDisplayValue :: Address -> Interp Value
forceDisplayValue addr = withForcing addr $ do
  a <- chaseValue addr
  v <- readCell a
  case v of
    VOpaque {} -> pure v
    VArray _ -> forceDeep a >> readCell a
    VPair _ _ -> forceDeep a >> readCell a
    VRecord _ -> forceDeep a >> readCell a
    VEnum _ _ -> forceDeep a >> readCell a
    _ -> pure v

-- | Allocate a Mårran handle for a raw token returned by C.  A live entry of
--   the same library and type that already owns the token is reused, so the
--   same C resource keeps one identity; otherwise a fresh entry and a fresh
--   generation are created.  Entry numbers and generations are never reused,
--   so a stale handle cannot alias a later resource.
allocForeignHandle :: Text -> Text -> Word64 -> Interp Address
allocForeignHandle lib typ token = do
  entries <- gets sForeignEntries
  let matches =
        [ ForeignHandle lib typ i (feGeneration e)
        | (i, e) <- IM.toList entries
        , feLive e
        , feLibrary e == lib
        , feType e == typ
        , feToken e == token
        ]
  h <- case matches of
    (h0 : _) -> pure h0
    [] -> do
      entryNo <- gets sNextForeignEntry
      generation <- gets sNextForeignGeneration
      modify $ \s -> s
        { sNextForeignEntry = entryNo + 1
        , sNextForeignGeneration = generation + 1
        , sForeignEntries = IM.insert entryNo ForeignEntry
            { feLibrary = lib
            , feType = typ
            , feToken = token
            , feGeneration = generation
            , feLive = True
            } s.sForeignEntries
        }
      pure ForeignHandle { fhLibrary = lib, fhType = typ, fhEntry = entryNo, fhGeneration = generation }
  alloc (VForeign h)

-- | The live entry a handle names, if it has not been released and its
--   generation and nominal identity still agree with the table.
foreignHandleLive :: ForeignHandle -> Interp (Maybe ForeignEntry)
foreignHandleLive h = case h of
  ForeignHandle lib typ i gen -> do
    entries <- gets sForeignEntries
    pure $ case IM.lookup i entries of
      Just e
        | feLive e
        , feGeneration e == gen
        , feLibrary e == lib
        , feType e == typ -> Just e
      _ -> Nothing

-- | Release the entry a handle names and return the raw token the C side
--   stored in it.  Releasing a stale or already released handle returns
--   'Nothing' and changes nothing.
releaseForeignHandle :: ForeignHandle -> Interp (Maybe Word64)
releaseForeignHandle h = do
  live <- foreignHandleLive h
  case live of
    Nothing -> pure Nothing
    Just e -> do
      modify $ \s -> s { sForeignEntries = IM.delete (fhEntry h) s.sForeignEntries }
      pure (Just (feToken e))

-- | The runtime description of a @using@ release operation, taken from the
--   declaration the checker selected.
usingReleaseRuntime :: UsingRelease -> ForeignOpRuntime
usingReleaseRuntime rel = case usingReleaseCloseType rel of
  Funct argTyp resTyp _ -> ForeignOpRuntime
    { forEffect = usingReleaseEffect rel
    , forOperation = usingReleaseOperation rel
    , forLibrary = usingReleaseLibrary rel
    , forSymbol = usingReleaseSymbol rel
    , forArgType = argTyp
    , forResultType = resTyp
    , forReleaseType = Just (usingReleaseLibrary rel, usingReleaseType rel)
    }

-- | Catch an uncatchable interpreter error so a cleanup can run before the
--   error continues to unwind.
tryInterp :: Interp a -> Interp (Either InterpError a)
tryInterp action = ContT $ \k ->
  runContT action (\a -> k (Right a))
    `catchError` \e -> k (Left e)

currentCleanupIds :: Interp [Int]
currentCleanupIds = map ucId <$> gets sUseCleanups

newCleanupId :: Interp Int
newCleanupId = do
  cid <- gets sNextCleanup
  modify $ \st -> st {sNextCleanup = cid + 1}
  pure cid

-- | Invoke one foreign release operation on a handle.  The foreign runtime
--   marks the table entry released after the C call; the result is discarded.
invokeRelease :: ForeignOpRuntime -> ForeignHandle -> Interp ()
invokeRelease info handle = do
  argAddr <- alloc (VForeign handle)
  void (runForeignOperation (forOperation info) info argAddr)

-- | Close every active cleanup pushed after the snapshot, innermost first.
--   The records are removed from the active stack before their close calls, so
--   a close that itself raises an error cannot cause a second close.  Every
--   remaining close still runs; the first failure is returned to the caller.
unwindToIds :: [Int] -> Interp (Maybe InterpError)
unwindToIds targetIds = do
  current <- gets sUseCleanups
  let targetSet = Set.fromList targetIds
      (toClose, rest) = break (\c -> Set.member (ucId c) targetSet) current
  modify $ \st -> st {sUseCleanups = rest}
  closeAll toClose
  where
    closeAll [] = pure Nothing
    closeAll (c : cs) = do
      outcome <- tryInterp (invokeRelease (ucRelease c) (ucHandle c))
      later <- closeAll cs
      pure $ case outcome of
        Left e -> Just e
        Right () -> later

-- | Shut down a finished run: close active @using@ scopes and then all still
--   live foreign handles as the finalizer safety net.  Errors from finalizers
--   are ignored because the run is already ending; a handle that was already
--   closed explicitly is no longer in the table and is not closed twice.
shutdownForeignHandles :: Interp ()
shutdownForeignHandles = do
  _ <- unwindToIds []
  entries <- gets sForeignEntries
  forM_ (IM.toList entries) $ \(entryNo, entry) ->
    when (feLive entry) $ do
      closers <- gets sForeignClosers
      case Map.lookup (feLibrary entry, feType entry) closers of
        Nothing -> pure ()
        Just info -> do
          let handle = ForeignHandle
                { fhLibrary = feLibrary entry
                , fhType = feType entry
                , fhEntry = entryNo
                , fhGeneration = feGeneration entry
                }
          _ <- tryInterp (invokeRelease info handle)
          pure ()
  modify $ \st -> st {sUseCleanups = [], sForeignEntries = IM.empty}

-- | Bind the operations a module's own @foreign effect@ blocks declare.
--   They are native closures in the module environment, not stack handlers:
--   a foreign effect has no Mårran handler and is callable as an ordinary
--   function name.
bindForeignOperations :: [IR.TopLevelStat] -> EnvId -> Interp ()
bindForeignOperations chunk env0 = do
  let releaseDefs =
        [ (foreignLibrary d, foreignName d, foreignClose d)
        | IR.SForeignTypeDef d <- chunk
        ]
  forM_
    [ (def, op, sym, funct)
    | IR.SForeignEffectDef def <- chunk
    , (op, sym, funct) <- foreignEffectOps def
    ] $ \(def, op, sym, Funct argTyp resTyp _) -> do
      let lib = foreignEffectLibrary def
          release = listToMaybe
            [ (l, tname)
            | (l, tname, close) <- releaseDefs
            , l == lib
            , close == op
            , case argTyp of
                TForeign l' n -> l' == lib && n == tname
                _ -> False
            ]
      let info = ForeignOpRuntime
            { forEffect = foreignEffectName def
            , forOperation = op
            , forLibrary = lib
            , forSymbol = sym
            , forArgType = argTyp
            , forResultType = resTyp
            , forReleaseType = release
            }
      modify $ \st -> st {sForeignOpsByLib = Map.insert (lib, op) info st.sForeignOpsByLib}
      case release of
        Just key -> modify $ \st -> st {sForeignClosers = Map.insert key info st.sForeignClosers}
        Nothing -> pure ()
      addr <- makeForeignOperation env0 op info
      void $ bindValAddrIn env0 op addr
  forM_ [d | IR.SForeignTypeDef d <- chunk] $ \d -> do
    ops <- gets sForeignOpsByLib
    case Map.lookup (foreignLibrary d, foreignClose d) ops of
      Nothing -> pure ()
      Just info -> modify $ \st -> st
        { sForeignClosers = Map.insert
            (foreignLibrary d, foreignName d)
            info { forReleaseType = Just (foreignLibrary d, foreignName d) }
            st.sForeignClosers }

makeForeignOperation :: EnvId -> Text -> ForeignOpRuntime -> Interp Address
makeForeignOperation env name info =
  alloc $ VPartial env name [] 1 $ \case
    [argAddr] -> runForeignOperation name info argAddr
    args -> arityError name 1 args

runForeignOperation :: Text -> ForeignOpRuntime -> Address -> Interp Address
runForeignOperation opName info argAddr = do
  st0 <- get
  stateRef <- liftIO (newIORef st0)
  leaves <- flattenForeignArgument opName (forArgType info) argAddr
  marshalled <- forM leaves $ \(typ, addr) -> do
    bt <- boundaryOfTyp typ
    arg <- marshalForeignArgument stateRef opName typ bt addr
    pure (bt, arg)
  retType <- boundaryOfTyp (forResultType info)
  releaseType <- effectiveReleaseType info
  releaseHandle <- case releaseType of
    Nothing -> pure Nothing
    Just (l, n) -> case leaves of
      [(_, addr)] -> do
        v <- forceValue addr
        case v of
          VForeign h | fhLibrary h == l && fhType h == n -> pure (Just h)
          _ -> pure Nothing
      _ -> pure Nothing
  sym <- resolveForeignSymbol info
  stNow <- get
  liftIO (writeIORef stateRef stNow)
  outcome <- liftIO $ FR.callForeign sym
    (map fst marshalled) (map snd marshalled) retType
  stAfter <- liftIO (readIORef stateRef)
  put stAfter
  case outcome of
    Left msg -> rtError msg
    Right result -> do
      case releaseHandle of
        Just h -> void (releaseForeignHandle h)
        Nothing -> pure ()
      convertForeignResult opName retType result

-- | Flatten the operation's single tuple argument recursively into the C
--   argument list fixed by the ABI.
flattenForeignArgument :: Text -> Typ -> Address -> Interp [(Typ, Address)]
flattenForeignArgument opName typ addr = case typ of
  TPair l r row -> case row of
    RClosed [] -> do
      v <- forceValue addr
      case v of
        VPair la ra -> do
          ls <- flattenForeignArgument opName l la
          rs <- flattenForeignArgument opName r ra
          pure (ls <> rs)
        _ -> rtError $ T.concat [
            "`", opName, "` expected a pair argument, but got ", describe v
          ]
    _ -> rtError $ T.concat ["`", opName, "` has a pending row on its tuple argument"]
  _ -> pure [(typ, addr)]

-- | Expand an opaque alias to the boundary type of its representation.
boundaryOfTyp :: Typ -> Interp FR.BoundaryType
boundaryOfTyp = go Set.empty
  where
    go seen = \case
      TCScalar c -> pure $ case c of
        CInt8 -> FR.BI8
        CInt16 -> FR.BI16
        CInt32 -> FR.BI32
        CInt64 -> FR.BI64
        CUInt8 -> FR.BU8
        CUInt16 -> FR.BU16
        CUInt32 -> FR.BU32
        CUInt64 -> FR.BU64
        CSize -> FR.BSize
        CFloat -> FR.BFloat
        CDouble -> FR.BDouble
      TBoolean -> pure FR.BBoolean
      TString -> pure FR.BString
      TBytes -> pure FR.BBytes
      TForeign l n -> pure (FR.BHandle l n)
      TOpaque m n args -> do
        defs <- gets sOpaqueDefs
        if Set.member (m, n) seen
          then rtError $ T.concat ["the foreign boundary reaches the recursive opaque type `", n, "`"]
          else case Map.lookup (m, n) defs of
            Nothing -> rtError $ T.concat ["internal FFI error: opaque type `", n, "` is not registered"]
            Just def -> do
              let repr = substTypeArgsInTyp (zip (opaqueParams def) args) (opaqueRepr def)
              go (Set.insert (m, n) seen) repr
      TFunct (Funct a b _) -> do
        args <- mapM (go seen) (callbackArgTypes a)
        FR.BCallback args <$> go seen b
      other -> rtError $ T.concat [
          "internal FFI error: type ", pretty other, " cannot cross the foreign boundary"
        ]
    callbackArgTypes = \case
      TPair l r (RClosed []) -> callbackArgTypes l <> callbackArgTypes r
      t -> [t]

marshalForeignArgument ::
     IORef InterpState -> Text -> Typ -> FR.BoundaryType -> Address
  -> Interp FR.FFIArg
marshalForeignArgument stateRef opName typ bt addr = do
  v <- forceValue addr
  case bt of
    FR.BI8 -> signedInt CInt8 v
    FR.BI16 -> signedInt CInt16 v
    FR.BI32 -> signedInt CInt32 v
    FR.BI64 -> signedInt CInt64 v
    FR.BU8 -> unsignedInt CUInt8 v
    FR.BU16 -> unsignedInt CUInt16 v
    FR.BU32 -> unsignedInt CUInt32 v
    FR.BU64 -> unsignedInt CUInt64 v
    FR.BSize -> unsignedInt CSize v
    FR.BFloat -> floating CFloat v
    FR.BDouble -> floating CDouble v
    FR.BBoolean -> case v of
      VBoolean b -> pure (FR.FFIBool b)
      other -> mismatch "a Boolean" other
    FR.BString -> case v of
      VString s -> pure (FR.FFIBytes (TE.encodeUtf8 s))
      other -> mismatch "a String" other
    FR.BBytes -> case v of
      VBytes b -> pure (FR.FFIBytes b)
      other -> mismatch "a byte string" other
    FR.BHandle lib handleTyp -> case v of
      VForeign h
        | fhLibrary h == lib && fhType h == handleTyp -> do
            live <- foreignHandleLive h
            case live of
              Just e -> pure (FR.FFIWord (feToken e))
              Nothing -> rtError $ T.concat [
                  "the foreign handle ", pretty (VForeign h),
                  " is stale: it was released or its generation no longer matches"
                ]
        | otherwise -> rtError $ T.concat [
            "the foreign handle ", pretty (VForeign h),
            " does not match the operation's handle type `", lib, "::", handleTyp, "`"
          ]
      other -> mismatch (T.concat ["a handle of `", lib, "::", handleTyp, "`"]) other
    FR.BCallback argTypes retType -> case typ of
      TFunct (Funct argTyp resultTyp _) ->
        makeForeignCallback stateRef opName addr argTyp resultTyp argTypes retType
      _ -> rtError "internal FFI error: callback boundary without a function type"
  where
    mismatch expected other = rtError $ T.concat [
        "`", opName, "` expected a foreign argument of type ", expected,
        ", but got ", describe other
      ]
    signedInt c value = case value of
      VCScalar c' (CScalarInteger n) | c' == c ->
        pure (FR.FFIInt (fromIntegral n))
      other -> mismatch (pretty c) other
    unsignedInt c value = case value of
      VCScalar c' (CScalarInteger n) | c' == c ->
        pure (FR.FFIWord (fromIntegral n))
      other -> mismatch (pretty c) other
    floating c value = case value of
      VCScalar c' (CScalarFloating d) | c' == c ->
        pure (FR.FFIDouble d)
      other -> mismatch (pretty c) other

convertForeignResult :: Text -> FR.BoundaryType -> FR.FFIResult -> Interp Address
convertForeignResult opName bt result = case (bt, result) of
  (FR.BI8, FR.ResultInt i) -> scalarInteger CInt8 (toInteger i)
  (FR.BI16, FR.ResultInt i) -> scalarInteger CInt16 (toInteger i)
  (FR.BI32, FR.ResultInt i) -> scalarInteger CInt32 (toInteger i)
  (FR.BI64, FR.ResultInt i) -> scalarInteger CInt64 (toInteger i)
  (FR.BU8, FR.ResultWord w) -> scalarInteger CUInt8 (toInteger w)
  (FR.BU16, FR.ResultWord w) -> scalarInteger CUInt16 (toInteger w)
  (FR.BU32, FR.ResultWord w) -> scalarInteger CUInt32 (toInteger w)
  (FR.BU64, FR.ResultWord w) -> scalarInteger CUInt64 (toInteger w)
  (FR.BSize, FR.ResultWord w) -> scalarInteger CSize (toInteger w)
  (FR.BFloat, FR.ResultDouble d) -> alloc (VCScalar CFloat (CScalarFloating d))
  (FR.BDouble, FR.ResultDouble d) -> alloc (VCScalar CDouble (CScalarFloating d))
  (FR.BBoolean, FR.ResultWord w) -> alloc (VBoolean (w /= 0))
  (FR.BString, FR.ResultBytes bs) -> case TE.decodeUtf8' bs of
    Left _ -> rtError $ T.concat [
        "`", opName, "` returned bytes that are not valid UTF-8 for a String result"
      ]
    Right text -> alloc (VString text)
  (FR.BBytes, FR.ResultBytes bs) -> alloc (VBytes bs)
  (FR.BHandle lib typ, FR.ResultWord token) -> allocForeignHandle lib typ token
  (FR.BCallback _ _, _) ->
    rtError "a C callback result is not supported yet"
  _ -> rtError $ T.concat [
      "internal FFI error: the result of `", opName, "` does not match its boundary type"
    ]
  where
    scalarInteger :: CScalar -> Integer -> Interp Address
    scalarInteger c i = alloc (VCScalar c (CScalarInteger i))

-- | A pure Mårran callback passed to C for the duration of one foreign call.
--   When C calls it, the closure re-enters the interpreter with the state
--   captured for the call; errors are returned to the FFI layer instead of
--   unwinding through C.
makeForeignCallback ::
     IORef InterpState -> Text -> Address -> Typ -> Typ
  -> [FR.BoundaryType] -> FR.BoundaryType
  -> Interp FR.FFIArg
makeForeignCallback stateRef opName fnAddr argTyp resultTyp argTypes retType =
  pure $ FR.FFICallback FR.Callback
    { FR.cbArgTypes = argTypes
    , FR.cbResultType = retType
    , FR.cbRun = runCallback
    }
  where
    runCallback ffiArgs = do
      st0 <- readIORef stateRef
      resultRef <- newIORef (Nothing :: Maybe (Either Text FR.FFIResult))
      let action = do
            (argAddr, rest) <- buildCallbackArgument opName argTyp ffiArgs
            unless (null rest) $
              rtError $ T.concat ["internal FFI error: too many arguments for callback of `", opName, "`"]
            resAddr <- applyValue fnAddr argAddr >>= whnf
            retBt <- boundaryOfTyp resultTyp
            arg <- marshalForeignArgument stateRef opName resultTyp retBt resAddr
            case ffiArgToResult opName arg of
              Left msg -> rtError msg
              Right result -> pure result
          record r = liftIO (writeIORef resultRef (Just (Right r))) >> pure VNil
      (outcome, st1) <- runInterp (action >>= record) st0
      writeIORef stateRef st1
      case outcome of
        Left err -> pure (Left (ieMessage err))
        Right _ -> do
          r <- readIORef resultRef
          pure $ case r of
            Just (Right res) -> Right res
            _ -> Left "internal FFI error: callback produced no result"

buildCallbackArgument :: Text -> Typ -> [FR.FFIArg] -> Interp (Address, [FR.FFIArg])
buildCallbackArgument opName typ args = case typ of
  TPair l r (RClosed []) -> do
    (lAddr, rest1) <- buildCallbackArgument opName l args
    (rAddr, rest2) <- buildCallbackArgument opName r rest1
    pair <- alloc (VPair lAddr rAddr)
    pure (pair, rest2)
  TPair _ _ _ -> rtError $ T.concat ["`", opName, "` has a pending row on a callback tuple argument"]
  _ -> case args of
    [] -> rtError $ T.concat ["internal FFI error: too few arguments for callback of `", opName, "`"]
    (arg : rest) -> do
      addr <- callbackArgToAddress opName typ arg
      pure (addr, rest)

callbackArgToAddress :: Text -> Typ -> FR.FFIArg -> Interp Address
callbackArgToAddress opName typ arg = do
  bt <- boundaryOfTyp typ
  case (bt, arg) of
    (FR.BI8, FR.FFIInt i) -> scalar CInt8 (toInteger i)
    (FR.BI16, FR.FFIInt i) -> scalar CInt16 (toInteger i)
    (FR.BI32, FR.FFIInt i) -> scalar CInt32 (toInteger i)
    (FR.BI64, FR.FFIInt i) -> scalar CInt64 (toInteger i)
    (FR.BU8, FR.FFIWord w) -> scalar CUInt8 (toInteger w)
    (FR.BU16, FR.FFIWord w) -> scalar CUInt16 (toInteger w)
    (FR.BU32, FR.FFIWord w) -> scalar CUInt32 (toInteger w)
    (FR.BU64, FR.FFIWord w) -> scalar CUInt64 (toInteger w)
    (FR.BSize, FR.FFIWord w) -> scalar CSize (toInteger w)
    (FR.BFloat, FR.FFIDouble d) -> alloc (VCScalar CFloat (CScalarFloating d))
    (FR.BDouble, FR.FFIDouble d) -> alloc (VCScalar CDouble (CScalarFloating d))
    (FR.BBoolean, FR.FFIBool b) -> alloc (VBoolean b)
    (FR.BString, FR.FFIBytes bs) -> case TE.decodeUtf8' bs of
      Left _ -> rtError $ T.concat ["callback of `", opName, "` received invalid UTF-8 for String"]
      Right text -> alloc (VString text)
    (FR.BBytes, FR.FFIBytes bs) -> alloc (VBytes bs)
    (FR.BHandle lib n, FR.FFIWord token) -> allocForeignHandle lib n token
    (FR.BCallback _ _, _) ->
      rtError "nested foreign callbacks are not supported"
    _ -> rtError $ T.concat ["internal FFI error: callback argument mismatch for `", opName, "`"]
  where
    scalar :: CScalar -> Integer -> Interp Address
    scalar c i = alloc (VCScalar c (CScalarInteger i))

ffiArgToResult :: Text -> FR.FFIArg -> Either Text FR.FFIResult
ffiArgToResult _ = \case
  FR.FFIInt i -> Right (FR.ResultInt i)
  FR.FFIWord w -> Right (FR.ResultWord w)
  FR.FFIDouble d -> Right (FR.ResultDouble d)
  FR.FFIBool b -> Right (FR.ResultWord (if b then 1 else 0))
  FR.FFIBytes bs -> Right (FR.ResultBytes bs)
  FR.FFICallback _ -> Left "returning a foreign callback is not supported"

effectiveReleaseType :: ForeignOpRuntime -> Interp (Maybe (Text, Text))
effectiveReleaseType info = case forReleaseType info of
  Just key -> pure (Just key)
  Nothing -> do
    closers <- gets sForeignClosers
    pure $ listToMaybe
      [ key
      | (key, closer) <- Map.toList closers
      , forLibrary closer == forLibrary info
      , forOperation closer == forOperation info
      , forSymbol closer == forSymbol info
      ]

resolveForeignSymbol :: ForeignOpRuntime -> Interp FR.ForeignSymbol
resolveForeignSymbol info = do
  let lib = forLibrary info
  policy <- gets sForeignPolicy
  entry <- case policy of
    Nothing -> missingManifest lib
    Just p
      | not (Set.member lib (fpAllowed p)) -> rtError $ T.concat [
          "the foreign library `", lib, "` is denied: it is not in `foreign.allow` ",
          "in marr.av and was not passed with `--allow-foreign=", lib, "`"
        ]
      | otherwise -> case Map.lookup lib (fpLibraries p) of
          Nothing -> missingManifest lib
          Just e -> pure e
  loaded <- gets sLoadedForeignLibraries
  handle <- case Map.lookup lib loaded of
    Just h -> pure h
    Nothing -> do
      path <- liftIO $ Dir.makeAbsolute (flFile entry)
      r <- liftIO $ FR.loadLibrary path
      case r of
        Left msg -> rtError $ T.concat ["foreign library `", lib, "`: ", msg]
        Right h -> do
          modify $ \st -> st {sLoadedForeignLibraries = Map.insert lib h st.sLoadedForeignLibraries}
          pure h
  syms <- gets sForeignSymbols
  case Map.lookup (lib, forSymbol info) syms of
    Just s -> pure s
    Nothing -> do
      r <- liftIO $ FR.lookupSymbol handle (T.unpack (forSymbol info))
      case r of
        Left msg -> rtError $ T.concat ["foreign library `", lib, "`: ", msg]
        Right s -> do
          modify $ \st -> st {sForeignSymbols = Map.insert (lib, forSymbol info) s st.sForeignSymbols}
          pure s
  where
    missingManifest lib = rtError $ T.concat [
        "the foreign library `", lib, "` is missing from the manifest ",
        "(`foreign.libs` in marr.av)"
      ]

callEffect :: ECons -> Text -> [Address] -> Interp Address
callEffect eff opName args = do
  callCC $ \k -> do
    traceEval $ concat [
        "callEffect: ", show eff, " ", show opName, " with args [", intercalate ", " $ map show args, "]"
      ]
    st <- get
    case find ((== eff) . hEffect) st.sKstack of
      Just handler -> do
        case Map.lookup opName handler.hClauses of
          Just clauseFn -> clauseFn args k
          Nothing -> rtError $ T.concat [
              "the handler for `", effectName eff, "` does not handle `", opName, "`"
            ]
      Nothing -> rtError $ T.concat [
          "there is no handler for the effect `", effectName eff, "` in scope"
        ]

-- | The name of an effect, without its type arguments.
effectName :: ECons -> Text
effectName (ECons n _) = n

evalLambda :: EnvId -> IR.Lambda -> Interp (Address -> Interp Address)
evalLambda eid lam
  -- A type-directed lambda consumes its type parameters first, exactly like a
  -- type-directed function; the body then sees them as bindings of its
  -- environment.
  | lam.lTypeDirected && not (null lam.lTvars) = do
      frozenNow <- gets sFrozen
      makeClosureChain eid frozenNow "<lambda>"
        (map tasteName lam.lTvars)
        [lam.lArg]
        lam.lBlock
  | otherwise =
      pure $ \addr -> do
        -- модель (E-App): каждый вызов получает собственное окружение с параметром;
        -- окружение замыкания не меняется
        outer <- currentEnv
        callEnv <- newEnv Env {
            bindings = Map.singleton lam.lArg (Val, addr),
            parent = Just eid,
            fieldCache = Nothing
          }
        setCurrentEnv callEnv
        result <- evalBlockTail lam.lBlock
        setCurrentEnv outer
        pure result

makeEffectClosure ::
  EnvId
  -> Int
  -> ECons
  -> Text
  -> Interp Address
makeEffectClosure env arity eff op =
  alloc $ VPartial env op [] arity $ \args -> callEffect eff op args

-- | The @resume@ value a clause binds.  It continues the handled computation
--   at the operation call site, and both engines have to agree on every check:
--   the handler that owns it must still be installed, and it may be used once.
--   A continuation is one-shot because resuming it again would replay the rest
--   of the handled computation against the current heap and duplicate
--   mutations; it dies with its handler because a continuation invoked after
--   the handler returned would re-enter the handled code with the wrong stack.
makeResumeCont ::
  Int                             -- ^ the handler that owns the clause
  -> EnvId                        -- ^ the closure's environment
  -> EnvId                        -- ^ the environment of the operation call site
  -> (Address -> Interp Address)  -- ^ the operation's continuation
  -> Interp (Int, Address)        -- ^ the one-shot id and the value to bind
makeResumeCont handlerId closEnv callEnv k = do
  contId <- nextFrom =<< gets sNextCont
  snapshot <- map ucId <$> gets sUseCleanups
  modify $ \s -> s {sContCleanups = IM.insert contId snapshot s.sContCleanups}
  resumeAddr <- alloc $ VClosure closEnv (Just IM.empty) Nothing $ \tAddr -> do
    alive <- gets (any ((== handlerId) . hId) . sKstack)
    unless alive $
      rtError "`resume` was called after its handler returned; the continuation is no longer installed"
    used <- gets sUsedConts
    when (IS.member contId used) $
      rtError "`resume` was called more than once; a handler continuation is one-shot"
    modify $ \s -> s {sUsedConts = IS.insert contId s.sUsedConts}
    -- Leaving the clause abandons its @using@ scopes, but the scopes of the
    -- handled computation at the operation call site stay alive.
    closeOutcome <- unwindToIds snapshot
    case closeOutcome of
      Just err -> void (callError (ieMessage err))
      Nothing -> pure ()
    -- The clause runs in its own environment, but the handled computation
    -- must continue in the environment of the operation call site.  The
    -- handler stack is deliberately left alone: a `store` clause resumes
    -- under the fresh handler it just installed.
    setCurrentEnv callEnv
    k tAddr
  modify $ \s -> s {sContAddrs = IS.insert (addrToInt resumeAddr) s.sContAddrs}
  pure (contId, resumeAddr)

-- | The path a clause takes when it returns instead of resuming: the return is
--   the one resumption.  The handled computation continues in the environment
--   of the operation call site, exactly as the binding of @resume@ does.
--   Reaching it after the continuation was already used is an interpreter bug,
--   not a program one.
finishResume ::
  Int                             -- ^ the one-shot id
  -> EnvId                        -- ^ the environment of the operation call site
  -> Address                      -- ^ the clause's value
  -> (Address -> Interp Address)  -- ^ the operation's continuation
  -> Interp Address
finishResume contId callEnv value k = do
  used <- gets sUsedConts
  when (IS.member contId used) $
    rtError "internal error: a handler clause returned after resuming its continuation"
  -- `resume` transfers control instead of producing a value, so a clause that
  -- returns has to compute its value before the return becomes the one
  -- resumption.  A `resume` anywhere in that value takes control here, and
  -- this path is never reached; a value without one is what the handled
  -- computation continues with.  The one-shot check runs first: a clause that
  -- already resumed must not force its value a second time.
  value' <- force value
  modify $ \s -> s {sUsedConts = IS.insert contId s.sUsedConts}
  snapshot <- gets (IM.findWithDefault [] contId . sContCleanups)
  closeOutcome <- unwindToIds snapshot
  case closeOutcome of
    Just err -> void (callError (ieMessage err))
    Nothing -> pure ()
  setCurrentEnv callEnv
  k value'

makeClause ::
  Int                             -- the handler that owns the clauses
  -> (Address -> Interp Address)  -- finishWithThen
  -> EnvId                        -- the handler's lexical environment
  -> IR.HandlerClause
  -> (Text, Clause)
makeClause handlerId finishWithThen handlerEnv
  (name, lam, hasResume, _) =
    (name, runClause)
  where
    runClause args k = do
      traceEval $ "makeClause: " <> show name <> " called with args " <> show args
      cur <- currentEnv
      (contId, resumeAddr) <- makeResumeCont handlerId handlerEnv cur k

      -- resume живёт в собственном окружении клаузы
      eid <- newEnv Env {
        bindings = Map.singleton "resume" (Val, resumeAddr),
        parent = Just handlerEnv,
        fieldCache = Nothing
      }

      clos <- evalLambda eid lam
      result <- applyMany clos eid IM.empty args
      setCurrentEnv cur

      case hasResume of
        NoResume -> finishWithThen result
        -- Returning from a clause that contains `resume` is the one
        -- resumption when the clause did not take the `resume` branch.
        _ -> finishResume contId cur result k

applyMany :: (Address -> Interp Address) -> EnvId -> IntMap Address -> [Address] -> Interp Address
applyMany clos eid cache args = do
  traceEval $ "applyMany: args = " <> show args
  case args of
    [] -> rtError "internal error: a handler clause was applied to no arguments"
    [x] -> applyClos x clos eid cache
    (x:xs) -> do
      addr <- clos x
      v <- readCell addr
      case v of
        VClosure eid' (Just cache') _ next -> applyMany next eid' cache' xs
        VClosure eid' _ _ next -> applyMany next eid' IM.empty xs
        _ -> rtError $ "a handler clause returned " <> describe v <> " instead of a function"
  where
    applyClos :: Address -> (Address -> Interp Address) -> EnvId -> IntMap Address -> Interp Address
    applyClos xAddr cl eid' cache' =
      case IM.lookup (addrToInt xAddr) cache' of
        Just cached -> do
          traceEval $ T.unpack $ "Don't have to apply many closure: " <> pretty xAddr <> " is cached"
          pure cached
        _ -> do
          traceEval $ T.unpack $ "Apply many closure to " <> pretty xAddr
          oldEnv <- currentEnv
          setCurrentEnv eid'
          result <- cl xAddr
          traceEval $ T.unpack $ "Apply many result address: " <> pretty result
          setCurrentEnv oldEnv
          pure result

evalBlock :: Block -> (Address -> Interp Address) -> Interp Address
evalBlock (sts, expr) cont = do
  -- модель (E-Block): привязки блока видны только внутри него
  outer <- currentEnv
  forM_ sts evalStat
  result <- evalExpr expr pure
  setCurrentEnv outer
  cont result

-- | Evaluate a block whose result is the function's result.  The environment
--   is restored before returning: a 'VTailCall' carries its function and
--   argument as addresses, so it does not need the caller's scope to stay
--   alive.
evalBlockTail :: Block -> Interp Address
evalBlockTail (sts, expr) = do
  outer <- currentEnv
  forM_ sts evalStat
  result <- evalExprTail expr
  setCurrentEnv outer
  pure result

-- | Новое окружение для остатка блока: одна привязка поверх текущего
--  (модель: S-Val/Var/Imm). Ранее созданные замыкания и thunk'и остаются
--  в прежнем окружении и поэтому не видят новую привязку.
extendEnv :: Text -> Mutability -> Address -> Interp EnvId
extendEnv n m a = do
  cur <- currentEnv
  eid' <- newEnv Env {
      bindings = Map.singleton n (m, a),
      parent = Just cur,
      fieldCache = Nothing
    }
  setCurrentEnv eid'
  pure eid'

-- | Аргумент применения откладывается (E-App): атомарные выражения вычисляются
--  сразу, остальные становятся thunk'ом над текущим окружением.
delayArg :: TypedExpr -> Interp Address
delayArg x = case x of
  TEXVar _ _ -> evalExpr x pure
  TEInt _ -> evalExpr x pure
  TEFloat _ -> evalExpr x pure
  TEBoolean _ -> evalExpr x pure
  TEString _ -> evalExpr x pure
  TENil -> evalExpr x pure
  TEXLambda _ -> evalExpr x pure
  _ -> do
    env <- currentEnv
    alloc (VThunk x env)

-- | Довести отложенное вычисление по адресу до значения (без глубокого форсирования
--  уже вычисленных структур)
whnfAddr :: Address -> Interp Address
whnfAddr = whnf

evalStat :: IR.Stat -> Interp ()
evalStat stat = atSpan (IR.tStatSpan stat) $ case stat of
  IR.Bind isRec m n t -> do
    eid <- currentEnv
    case m of
      Imm -> void $ bindImm n t
      Val
        | isRec && Set.member n (freeVars t) -> do
            -- A recursive `val` whose right-hand side names itself: the
            -- thunk has to see its own cell, so the environment is created
            -- first, the thunk closes over it, and the binding is written
            -- into the environment afterwards.  A `val rec` that does not
            -- mention itself is an ordinary `val` and takes the plain path.
            recEnv <- newEnv Env {bindings = Map.empty, parent = Just eid, fieldCache = Nothing}
            setCurrentEnv recEnv
            thunk <- alloc (VThunk t recEnv)
            void $ modifyEnv recEnv $ \env ->
              env {bindings = Map.insert n (Val, thunk) env.bindings}
      _ -> do
        -- An ordinary `val` closes its thunk over the outer environment, so a
        -- mention of the same spelling in the right-hand side reads the outer
        -- binding.  `var` is not recursive either.
        a <- alloc $ VThunk t eid
        when (m == Var) $ logEvent EvCreate
        void $ extendEnv n m a
  IR.Rebind n path t -> case path of
    [] -> do
      env <- currentEnv
      m <- lookupMut env n
      case m of
        Var -> void $ rebind n t
        _ -> rtError $ T.concat [
            "cannot assign to `", n, "`: it is bound with `", pretty m, "`"
          ]
    _ -> void $ rebindPath n path t
  IR.Expr t -> do
    -- модель (S-Expr): оператор-выражение вычисляется до слабой головной нормальной формы;
    -- иначе эффекты в отложенных ветках if и в скобках (...) никогда не выполнятся
    a <- evalExpr t pure
    void $ whnfAddr a

-- | Поиск привязки без ошибки (по цепочке родителей)
findBindingMaybe :: EnvId -> Text -> Interp (Maybe (Mutability, Address))
findBindingMaybe eid0 name = go Set.empty eid0
  where
    go visited eid
      | Set.member eid visited = pure Nothing
      | otherwise = do
          env <- getEnv eid
          case Map.lookup name env.bindings of
            Just ma -> pure (Just ma)
            Nothing -> maybe (pure Nothing) (go (Set.insert eid visited)) env.parent

-- | Корневое (глобальное) окружение: функции верхнего уровня и встроенные операции
rootEnvOf :: EnvId -> Interp EnvId
rootEnvOf eid = do
  env <- getEnv eid
  maybe (pure eid) rootEnvOf env.parent

-- | Окружение снимка (модель: snapshot): свободные переменные ищутся по всей цепочке
--  окружений, каждая привязка заменяется замороженной копией ячейки; живого родителя нет,
--  кроме глобального окружения.
snapshotEnv :: Bool -> EnvId -> Set Text -> Interp EnvId
snapshotEnv countReads scope names = do
  root <- rootEnvOf scope
  env <- newEnv Env {
    bindings = Map.empty,
    parent = Just root,
    fieldCache = Nothing
  }
  forM_ (Set.toList names) $ \name -> do
    found <- findBindingMaybe scope name
    case found of
      -- имя связано внутри самого выражения
      Nothing -> pure ()
      Just (m, addr) -> do
        -- Only the boundary of an `imm` reads a var for the snapshot.  The
        -- environments `freezeCell` copies for a thunk or a closure are an
        -- internal part of copying one value: the machine freezes their cells
        -- with the shared memo and does not count those encounters again.
        when (countReads && m == Var) $ logEvent EvSnapRead
        addr' <- case m of
          Var -> varBoxTarget addr >>= maybe (freezeCell addr) freezeCell
          _ -> freezeCell addr
        void $ modifyEnv env $ \env' -> env' {
          bindings = Map.insert name (freezeMutability m, addr') env'.bindings
        }
  pure env

-- | Свободные переменные кода замыкания
codeFreeVars :: Code -> Set Text
codeFreeVars = \case
  CodeLam _ lam ->
    foldr Set.delete (Set.delete lam.lArg (freeVarsBlock lam.lBlock))
      (map tasteName lam.lTvars)
  CodeFun _ _ _ hidden args block ->
    foldr Set.delete (freeVarsBlock block) (hidden <> args)
  -- A native function's code is Haskell, not a block: it closes over nothing
  -- the snapshot has to rewrite.
  CodeNative _ _ -> Set.empty

-- | Переписанный код и функция, собранная из него в окружении env'
freezeCode :: EnvId -> Code -> Interp (Code, Address -> Interp Address)
freezeCode env' = \case
  CodeLam _ lam -> do
    let lam' = freezeLambda lam
    fn <- inFrozenIf True (evalLambda env' lam')
    pure (CodeLam True lam', fn)
  CodeFun _ stage name hidden args block -> do
    let block' = freezeBlock block
    fn <- makeClosureChain env' True name hidden args block'
    pure (CodeFun True stage name hidden args block', fn)
  CodeNative _ name -> do
    -- Unreachable: 'freezeCell' keeps a native function as the atom it is,
    -- because it captures no bindings for a snapshot to copy.
    rtError $ "internal error: a snapshot tried to copy the native function `" <> name <> "`"

-- | Замороженная копия ячейки (модель: freezeV). Копирование транзитивно: данные,
--  thunk'и и код замыканий, достижимые по свободным переменным. Общая таблица
--  sFreezeMemo сохраняет разделение и обрывает циклы (рекурсия функций).
-- | Run a copy with a fresh memo, then put the outer one back.  The copy a
--   snapshot makes has a table of its own: two occurrences of one cell in the
--   snapshot share the copy, a cycle terminates, and a snapshot taken while
--   another copy runs starts fresh.
withFreshFreezeMemo :: Interp a -> Interp a
withFreshFreezeMemo act = do
  saved <- gets sFreezeMemo
  modify $ \st -> st {sFreezeMemo = IM.empty}
  result <- act
  modify $ \st -> st {sFreezeMemo = saved}
  pure result

-- | Does an enumeration type (after substituting its type arguments) contain
--   mutable state?  This is the run-time counterpart of the checker's
--   predicate, using the declarations registered for the unit.
enumContentHasMutableStateAt :: Map Text EnumDef -> Set Text -> Typ -> Bool
enumContentHasMutableStateAt defs = go
  where
    go seen = \case
      TEnum n args
        | any (argMutable seen) args -> True
        | Set.member n seen -> False
        | otherwise -> case Map.lookup n defs of
            Nothing -> False
            Just def ->
              let su = zip (enumParams def) args
                  fields =
                    [ (m, substTypeArgsInTyp su ft)
                    | c <- enumCases def
                    , (m, _, ft) <- enumCaseFields c
                    ]
              in any (\(m, t) -> m == Var || go (Set.insert n seen) t) fields
      TRecord props _ ->
        any (\(TRecordProp m _ t _ _) -> m == Var || go seen t) props
      TArray t _ -> go seen t
      TPair l r _ -> go seen l || go seen r
      TFunct (Funct i o fxs) -> go seen i || go seen o || rowMutable fxs
      TForall _ _ _ _ _ t -> go seen t
      TVar _ -> True
      _ -> False

    argMutable seen = \case
      TAVar _ -> True
      ta -> go seen (typeArgToTyp ta)

    rowMutable = \case
      RClosed cs -> any isMutation cs
      ROpen cs _ -> any isMutation cs
      RVar _ -> False
      where
        isMutation = \case
          EffCons (ECons n _) -> n `elem` ["Var", "Read", "Rebind", "Cell"]
          EVar _ -> False

-- | Does a type contain an enumeration that cannot be frozen?  Plain records,
--   arrays and functions are freezable; only an enumeration inside them makes
--   the type unrepresentable after freezing.
typeContainsMutableEnumAt :: Map Text EnumDef -> Typ -> Bool
typeContainsMutableEnumAt defs = go
  where
    go = \case
      t@(TEnum _ _) -> enumContentHasMutableStateAt defs Set.empty t
      TRecord props _ -> any (\(TRecordProp _ _ t _ _) -> go t) props
      TArray t _ -> go t
      TPair l r _ -> go l || go r
      TFunct (Funct i o _) -> go i || go o
      TForall _ _ _ _ _ t -> go t
      _ -> False

-- | Could the expression's value be mutable state when it is the content of an
--   enumeration?  The type is enough for literals, records, functions and
--   enumerations; a thunk whose expression type is an abstract variable is
--   treated as possibly mutable, as the checker's rule does.
exprContentHasMutableState :: Map Text EnumDef -> TypedExpr -> Bool
exprContentHasMutableState defs expr = case typeOfTypedExpr expr of
  Right t -> enumContentHasMutableStateAt defs Set.empty t
  Left _ -> False

-- | Does the declaration of an enumeration contain mutable state that does
--   not depend on its type arguments?  A parameter's own type is checked on
--   the actual field value instead, because a parameterized enum with freezable
--   arguments may still be snapshotted.
enumDeclHasMutableStateAt :: Map Text EnumDef -> Typ -> Bool
enumDeclHasMutableStateAt defs = go Set.empty
  where
    go seen = \case
      TEnum n args
        | Set.member n seen -> False
        | otherwise -> case Map.lookup n defs of
            Nothing -> False
            Just def ->
              let su = zip (enumParams def) args
                  fields =
                    [ (m, substTypeArgsInTyp su ft)
                    | c <- enumCases def
                    , (m, _, ft) <- enumCaseFields c
                    ]
              in any (\(m, t) -> m == Var || go (Set.insert n seen) t) fields
      TRecord props _ ->
        any (\(TRecordProp m _ t _ _) -> m == Var || go seen t) props
      TArray t _ -> go seen t
      TPair l r _ -> go seen l || go seen r
      TFunct (Funct i o fxs) -> go seen i || go seen o || rowMutable fxs
      TForall _ _ _ _ _ t -> go seen t
      TVar _ -> False
      _ -> False
    rowMutable = \case
      RClosed cs -> any isMutation cs
      ROpen cs _ -> any isMutation cs
      RVar _ -> False
      where
        isMutation = \case
          EffCons (ECons n _) -> n `elem` ["Var", "Read", "Rebind", "Cell"]
          EVar _ -> False

-- | Does a value contain mutable state anywhere in its data?  Used when a
--   snapshot copies or a frozen computation builds an enumeration: its
--   declaration fixes the field types, so the copy could not expose a frozen
--   representation.  Lazy fields are inspected through their expression type
--   instead of being forced, preserving the snapshot's laziness.
valueHasMutableState :: Map Text EnumDef -> IS.IntSet -> Address -> Interp Bool
valueHasMutableState defs = go
  where
    go seen a
      | IS.member (addrId a) seen = pure False
      | otherwise = do
          let seen' = IS.insert (addrId a) seen
          readCell a >>= \case
            VOpaque _ _ inner -> go seen' inner
            VEnum n fs ->
              let decl = case find (any ((== n) . enumCaseName) . enumCases)
                              (Map.elems defs) of
                    Nothing -> False
                    Just def -> enumDeclHasMutableStateAt defs
                      (TEnum (enumName def) (map TAVar (enumParams def)))
              in if decl
                   then pure True
                   else or <$> mapM (\(m, x) ->
                     if m == Var then pure True else go seen' x) fs
            VRecord eid -> do
              env <- getEnv eid
              or <$> mapM (\(m, x) -> if m == Var then pure True else go seen' x)
                (Map.elems env.bindings)
            VArray as -> or <$> mapM (go seen') (V.toList as)
            VPair l r -> (||) <$> go seen' l <*> go seen' r
            VThunk expr _ -> pure (exprContentHasMutableState defs expr)
            VImmThunk expr _ -> pure (exprContentHasMutableState defs expr)
            VVarBox _ _ -> pure True
            VIndirect target -> go seen' target
            VClosure env _ mcode _ -> case mcode of
              Nothing -> pure False
              Just code -> do
                or <$> mapM (bindingMutable seen' env) (Set.toList (codeFreeVars code))
            VBlockClosure bc ->
              or <$> mapM (go seen') (bcCaps bc <> bcArgs bc)
            VPartial _ _ args _ _ -> or <$> mapM (go seen') args
            _ -> pure False
    bindingMutable seen' env name = do
      found <- findBindingMaybe env name
      case found of
        Nothing -> pure False
        Just (m, addr) -> if m == Var then pure True else go seen' addr

-- | Does an enumeration value contain a mutable cell anywhere in its data?
enumValueHasMutableState :: Address -> Interp Bool
enumValueHasMutableState a = do
  defs <- gets sEnumDefs
  valueHasMutableState defs IS.empty a

freezeCell :: Address -> Interp Address
freezeCell a = do
  memo <- gets sFreezeMemo
  case IM.lookup (addrId a) memo of
    Just a' -> pure a'
    Nothing -> do
      v <- readCell a
      case v of
        VClosure env cache code _ -> do
          conts <- gets sContAddrs
          when (IS.member (addrId a) conts) $
            programError "a snapshot cannot capture `resume`: a handler continuation is one-shot and cannot be frozen"
          case code of
            -- A closure without recorded code is a builtin or an effect
            -- operation.  Such closures are stateless atoms: the operation
            -- names its effect in its captured Haskell function, and the
            -- interpreter never reads the bindings of their env to apply them.
            Nothing -> share a
            -- A native function is an atom for the same reason: its code is
            -- Haskell and it captures no bindings, so a snapshot can keep the
            -- very value instead of rebuilding it.
            Just (CodeNative _ _) -> share a
            Just code0 -> do
              a' <- placeholder
              -- A closure carries its captures: freezing it copies each `var`
              -- the machine's `freezeCapture` would count for the same copy.
              env' <- snapshotEnv True env (codeFreeVars code0)
              (code', fn') <- freezeCode env' code0
              setCell a' (VClosure env' (fmap (const IM.empty) cache) (Just code') fn')
              pure a'
        VThunk expr env -> freezeThunk expr env
        VImmThunk expr env -> freezeThunk expr env
        VOpaque m n inner -> do
          a' <- placeholder
          inner' <- freezeCell inner
          setCell a' (VOpaque m n inner')
          pure a'
        -- A handle is a reference to a resource; a snapshot copies the reference,
        -- not the resource, and the identity stays the same (M-1).
        VForeign _ -> share a
        VVarBox target _ -> do
          a' <- placeholder
          target' <- freezeCell target
          setCell a' (VVarBox target' Nothing)
          pure a'
        VArray as -> do
          a' <- placeholder
          as' <- V.mapM freezeCell as
          setCell a' (VArray as')
          pure a'
        VPair l r -> do
          a' <- placeholder
          l' <- freezeCell l
          r' <- freezeCell r
          setCell a' (VPair l' r')
          pure a'
        VRecord eid -> do
          a' <- placeholder
          env <- getEnv eid
          bs <- forM (Map.toList env.bindings) $ \(n, (m, x)) -> do
            when (m == Var) $ logEvent EvSnapRead
            x' <- freezeCell x
            pure (n, (freezeMutability m, x'))
          eid' <- newEnv Env {bindings = Map.fromList bs, parent = Nothing, fieldCache = Nothing}
          setCell a' (VRecord eid')
          pure a'
        VEnum n fs -> do
          mutable <- enumValueHasMutableState a
          when mutable $
            programError "a snapshot cannot freeze an enumeration whose content contains mutable state"
          a' <- placeholder
          fs' <- forM fs $ \(m, x) -> do
            when (m == Var) $ logEvent EvSnapRead
            x' <- freezeCell x
            pure (freezeMutability m, x')
          setCell a' (VEnum n fs')
          pure a'
        -- A partially applied native keeps its arguments as addresses, so a
        -- snapshot can copy them.  The Haskell code stays: it consumes the
        -- arguments and captures no binding of the program.
        VPartial env name args arity run -> do
          -- A constructor with a `var` field is the one native whose code the
          -- snapshot cannot rewrite: applying it allocates a fresh cell for
          -- the field, after the frozen type has promised the caller that it
          -- creates nothing.  Refusing the snapshot is the honest answer.
          varCtors <- gets sVarCtors
          when (name `Set.member` varCtors) $
            programError $ T.concat [
                "cannot take a snapshot of `", name, "`: a constructor with a ",
                "`var` field allocates storage each time it is applied"
              ]
          a' <- placeholder
          args' <- mapM freezeCell args
          setCell a' (VPartial env name args' arity run)
          pure a'
        -- A compiled closure keeps its block, but the argument prefix and the
        -- captured cells are values of the snapshot, so each is frozen and the
        -- copy runs the same block with the copies.  A captured `var` binding
        -- is a box in the machine; a snapshot binds the name as a `val`, so
        -- the box is counted once and replaced by the frozen cell it names.
        -- The copy carries the frozen bit so the block's stores and creations
        -- become the reads and drops the interpreter's frozen code performs.
        VBlockClosure bc -> do
          a' <- placeholder
          args' <- mapM freezeArgument (bcArgs bc)
          caps' <- mapM freezeCapture (bcCaps bc)
          setCell a' (VBlockClosure bc {
            bcArgs = args', bcCaps = caps', bcFrozen = True })
          pure a'
        -- @f with [T]@ is a function waiting for its type arguments; the
        -- target is a real value the snapshot has to copy.
        VTypeApp target reps -> do
          a' <- placeholder
          target' <- freezeCell target
          setCell a' (VTypeApp target' reps)
          pure a'
        -- A tail call is a transient control marker, not a value the program
        -- can hold.  If it reaches a snapshot, the evaluator failed to chase
        -- it, which is an interpreter bug rather than a program one.
        VTailCall _ _ _ _ ->
          rtError "internal error: a snapshot tried to copy an unevaluated tail call"
        -- A delayed call is copied the way a thunk is: the callee and its
        -- arguments are frozen, and the copy runs the call again.  Sharing the
        -- action instead would force the original's arguments once for both
        -- readers, while the interpreter's copy runs them separately.
        VDefer d -> do
          a' <- placeholder
          d' <- deferCopy d
          setCell a' (VDefer d')
          pure a'
        _ -> share a
  where
    remember x y = modify $ \s -> s {sFreezeMemo = IM.insert (addrId x) y s.sFreezeMemo}
    share x = remember x x >> pure x
    placeholder = do
      a' <- freshCell VBottom
      remember a a'
      pure a'
    setCell x val = writeCell x val
    freezeThunk expr env = do
      -- A hidden enum value can sit behind a polymorphic thunk whose static
      -- type was an abstract variable.  Its expression type still names the
      -- enum, so the copy refuses it before freezing would rewrite the
      -- mutable content into an immutable-looking value.
      defs <- gets sEnumDefs
      when (either (const False) (typeContainsMutableEnumAt defs) (typeOfTypedExpr expr)) $
        programError "a snapshot cannot freeze an enumeration whose content contains mutable state"
      -- A thunk that mentions a constructor with a `var` field cannot be
      -- frozen lazily: forcing it later would allocate a cell, after the
      -- snapshot has already been given a type that creates nothing.  The
      -- expression is a *value* the user is snapshotting, so evaluate it
      -- here -- the `imm` charges the row of its right-hand side, `Cell`
      -- included -- and freeze the value it makes.
      varCtors <- gets sVarCtors
      if Set.null (Set.intersection varCtors (freeVars expr))
        then do
          a' <- placeholder
          env' <- snapshotEnv False env (freeVars expr)
          -- The copied thunk is snapshot code: forcing it later runs the
          -- frozen rules and refuses a hidden enum built through a native.
          setCell a' (VImmThunk (freeze expr) env')
          pure a'
        else do
          valueAddr <- whnf a
          a' <- freezeCell valueAddr
          -- Keep sharing: another occurrence of this thunk in the snapshot
          -- must see this very copy, not force the expression again.
          modify $ \st ->
            st {sFreezeMemo = IM.insert (addrId a) a' st.sFreezeMemo}
          pure a'

-- | Freeze a value a snapshot reached as a value rather than as a binding.
--   The machine wraps a @val@ binding in a forwarding cell of its own; the
--   interpreter's binding holds the value directly, so a snapshot copies what
--   the cell forwards to.
freezeArgument :: Address -> Interp Address
freezeArgument a = readCell a >>= \case
  VIndirect target -> freezeCell target
  VVarBox target _ -> freezeCell target
  _ -> freezeCell a

-- | Freeze one free variable of a snapshot.  This is the machine's form of
--   'snapshotEnv': a `var` binding is a box, and the interpreter counts one
--   snapshot read for it and then copies the cell the box names.  The copy is
--   a plain cell, because the frozen environment binds the name as a `val`.
freezeCapture :: Address -> Interp Address
freezeCapture a = readCell a >>= \case
  VVarBox target _ -> do
    logEvent EvSnapRead
    freezeArgument target
  -- A `val` binding's cell is a forwarding cell in the machine; the value the
  -- interpreter's environment binds is what a snapshot copies, so the copy
  -- follows the forwarding rather than freezing the forwarder.
  _ -> freezeArgument a

-- | Модель (S-Rebind): привязка перенаправляется в том окружении, где она
--  объявлена, на новую ленивую ячейку; правая часть видит старую привязку.
rebind :: Text -> TypedExpr -> Interp Address
rebind x t = do
  e <- currentEnv
  (ex, m, addr) <- findBindingEnv e x
  case m of
    Var -> do
      boxed <- varBoxDetails addr
      case boxed of
        -- A pattern binder of a `var` field is a box in front of the field's
        -- current cell.  Moving the box updates the field; a record field
        -- also has its entry in the record environment updated.  The right-
        -- hand side still sees the old cell.  The pattern's binding keeps
        -- naming the same box.
        Just (old, link) -> do
          rhsEnv <- newEnv Env {
            bindings = Map.singleton x (Var, old),
            parent = Just e,
            fieldCache = Nothing
          }
          addr' <- alloc $ VThunk t rhsEnv
          writeCell addr (VVarBox addr' link)
          forM_ link $ \(eid, field) ->
            void $ modifyEnv eid $ \env ->
              env {bindings = Map.insert field (Var, addr') env.bindings}
          logEvent EvRebind
          pure addr'
        Nothing -> do
          rhsEnv <- newEnv Env {
            bindings = Map.singleton x (Var, addr),
            parent = Just e,
            fieldCache = Nothing
          }
          addr' <- alloc $ VThunk t rhsEnv
          _ <- modifyEnv ex $ \env -> env {bindings = Map.insert x (Var, addr') env.bindings}
          logEvent EvRebind
          pure addr'
    _ -> rtError $ T.concat [
        "cannot assign to `", x, "`: it is bound with `", pretty m, "`"
      ]

-- | @r@a := t@ and @r@a@b := t@.
--
--   The right-hand side is delayed, as it is for a plain rebinding, and it sees
--   the value the assigned field had before the write.  A field is not a
--   binding of the current environment, so the old state is presented to the
--   right-hand side as a shallow copy of every record along the path: the copy
--   keeps the fields as they are now, and the assigned field of the innermost
--   copy is the cell that is about to be replaced.  A write to any field of
--   these records from inside the right-hand side lands in the copy and is not
--   visible afterwards; that is the price of reading the old state without a
--   snapshot of the whole store.
rebindPath :: Text -> [Text] -> TypedExpr -> Interp Address
rebindPath name names t = do
  e <- currentEnv
  (_, m, rawAddr) <- findBindingEnv e name
  -- The name is read to reach the record, so a `var` one costs `Read`; the
  -- assigned field is not read, just as `x := e` does not read `x`.
  when (m == Var) $ logEvent EvRead
  addr <- bindingValueAddr m rawAddr
  levels <- walk addr names
  -- The static check is the primary guard: only a `var` field is assignable.
  -- A snapshot froze every field it copied, so a write that reaches a `val`
  -- field here would silently mutate an `imm` value.  Refusing it keeps the
  -- promise even when the type of the value could not express the frozen
  -- form (an enum whose type argument is a record).
  case levels of
    [] -> pure ()
    _ ->
      let (_, target, targetMut, _) = last levels
      in when (targetMut /= Var) $
           rtError $ T.concat [
               "cannot assign to `", lhs, "`: the field `", target,
               "` is bound with `", pretty targetMut, "`, not `var`"
             ]
  -- The copies are built from the inside out: the innermost copy keeps its
  -- bindings, so the right-hand side reads the assigned field's old value, and
  -- every outer copy points its own path field at the copy below it.
  outerAddr <- buildCopies Nothing (reverse levels)
  rhsEnv <- newEnv Env {
    bindings = Map.singleton name (m, outerAddr),
    parent = Just e,
    fieldCache = Nothing
  }
  (targetEnv, targetField) <- case reverse levels of
    ((targetEid, fieldName, _, _) : _) -> pure (targetEid, fieldName)
    [] -> rtError "internal error: an assignment path is empty"
  addr' <- alloc $ VThunk t rhsEnv
  _ <- modifyEnv targetEnv $ \env ->
    env {bindings = Map.insert targetField (Var, addr') env.bindings}
  logEvent EvRebind
  pure addr'
  where
    lhs = T.concat [name, T.concat (map (T.append "@") names)]

    -- Every record along the path, from the outermost to the innermost, with
    -- the field the path takes, that field's mutability and the cell it
    -- currently holds.
    walk :: Address -> [Text] -> Interp [(EnvId, Text, Mutability, Address)]
    walk recAddr path = case path of
      [] -> rtError $ "internal error: an empty assignment path at `" <> lhs <> "`"
      (field : rest) -> do
        recAddr' <- whnfShape recAddr
        v <- readCell recAddr'
        case v of
          VRecord eid -> do
            env <- getEnv eid
            case getCell env field of
              Nothing -> rtError $ T.concat [
                  "the record at `", name, "` has no field `", field,
                  "`, so `", lhs, "` cannot be assigned"
                ]
              Just (fm, fa) -> case rest of
                [] -> pure [(eid, field, fm, fa)]
                _ -> do
                  when (fm == Var) $ logEvent EvRead
                  ((eid, field, fm, fa) :) <$> walk fa rest
          other -> rtError $ T.concat [
              "cannot assign to `", lhs, "`: ",
              describe other, " is not a record, so it has no field `", field, "`"
            ]

    -- Shallow copies, innermost first, each one's path field pointing at the
    -- copy below it.  Returns the address of the outermost copy.
    buildCopies :: Maybe Address -> [(EnvId, Text, Mutability, Address)] -> Interp Address
    buildCopies _ [] = rtError "internal error: an assignment path is empty"
    buildCopies inner ((eid, field, fm, _) : rest) = do
      env <- getEnv eid
      let bindings' = case inner of
            -- The innermost copy is not rewritten: its assigned field is the
            -- old cell the right-hand side must see.
            Nothing -> env.bindings
            Just a -> Map.insert field (fm, a) env.bindings
      eid' <- newEnv Env {bindings = bindings', parent = Nothing, fieldCache = Nothing}
      addr' <- alloc (VRecord eid')
      case rest of
        [] -> pure addr'
        _ -> buildCopies (Just addr') rest

-- | Трассировка вычислений: включается переменной окружения MARRAN_TRACE
traceEval :: String -> Interp ()
traceEval msg = do
  on <- gets sTrace
  when on $ liftIO $ putStrLn msg

-- | Запись события мутации (счётчики по видам событий)
logEvent :: Event -> Interp ()
logEvent ev = modify $ \s -> s {sEvents = Map.insertWith (+) ev 1 s.sEvents}

-- | Проверка теоремы об эффектах на выполнении: каждое событие мутации должно быть разрешено
--   объявленным рядом main. Включается переменной MARRAN_CHECK_EVENTS. Открытый ряд не проверяется.
reportEvents :: Maybe EffRow -> Interp ()
reportEvents declared = do
  chk <- liftIO $ isJust <$> lookupEnv "MARRAN_CHECK_EVENTS"
  when chk $ do
    evs <- gets sEvents
    let count e = Map.findWithDefault 0 e evs
        reads' = count EvRead + count EvSnapRead
    liftIO $ putStrLn $ concat [
        "EVENTS: read=", show (count EvRead),
        " snapshot-read=", show (count EvSnapRead),
        " rebind=", show (count EvRebind),
        " create=", show (count EvCreate)
      ]
    case declared of
      Just (RClosed cs) -> do
        let has n = EffCons (Eff.elabel n) `elem` cs
            bad = [ "Read" | reads' > 0, not (has "Read") ]
              <> [ "Rebind" | count EvRebind > 0, not (has "Rebind") ]
              <> [ "Var/Cell" | count EvCreate > 0, not (has "Var" || has "Cell") ]
        liftIO $ putStrLn $
          if null bad then "EVENTS: licensed"
          else "EVENT-VIOLATION: not in the declared row: " <> intercalate ", " bad
      _ -> liftIO $ putStrLn "EVENTS: declared row is open or missing, not checked"

alloc :: Value -> Interp Address
alloc = freshCell

bindValIn :: EnvId -> Text -> Value -> Interp Address
bindValIn e x v = bindValAddrIn e x =<< alloc v

bindValAddrIn :: EnvId -> Text -> Address -> Interp Address
bindValAddrIn e x a = do
  _ <- modifyEnv e $ \env ->
    env {bindings = Map.insert x (Val, a) env.bindings}
  pure a

bindImm :: Text -> TypedExpr -> Interp Address
bindImm name expr = do
  varCtors <- gets sVarCtors
  -- общая таблица копий на один снимок: сохраняет разделение и обрывает циклы (рекурсивные функции)
  saved <- gets sFreezeMemo
  modify $ \s -> s {sFreezeMemo = IM.empty}
  if Set.null (Set.intersection varCtors (freeVars expr))
    then do
      env <- currentEnv
      frozenEnv <- snapshotEnv True env (freeVars expr)
      modify $ \s -> s {sFreezeMemo = saved}
      addr <- alloc $ VImmThunk expr frozenEnv
      _ <- extendEnv name Imm addr
      pure addr
    else do
      -- The expression applies a constructor with a `var` field.  The
      -- constructor is a native whose code freezing cannot rewrite, so a
      -- snapshot of the *thunk* would allocate a cell when it is forced later,
      -- behind a type that creates nothing.  The value itself, however, is
      -- plain data: build it now -- the `imm` already charges the row of its
      -- right-hand side, `Cell` included -- and snapshot the value.
      a <- evalExpr expr pure
      a' <- freezeCell a
      modify $ \s -> s {sFreezeMemo = saved}
      _ <- extendEnv name Imm a'
      pure a'

lookupRef :: EnvId -> Text -> Interp Address
lookupRef eid name = do
  (_, _, a) <- findBindingEnv eid name
  pure a

lookupMut :: EnvId -> Text -> Interp Mutability
lookupMut e name = do
  (_, m, _) <- findBindingEnv e name
  pure m

-- | The type variables a representation mentions.  They are ordinary names of
--   the environment (each type-directed binder stores its `VType` there), so a
--   snapshot has to treat them as free variables of the code.
typeRepVars :: TypeRep -> Set Text
typeRepVars rep = case trShape rep of
  ShapeVar v -> Set.singleton v
  ShapeArray t -> typeRepVars t
  ShapePair a b -> Set.union (typeRepVars a) (typeRepVars b)
  ShapeRecord props -> Set.unions (map (typeRepVars . trpTyp) props)
  ShapeEnum _ args -> Set.unions (map typeArgVars args)
  ShapeOpaque _ _ args -> Set.unions (map typeArgVars args)
  ShapeForeign _ _ -> Set.empty
  _ -> Set.empty
  where
    typeArgVars = \case
      TAVar v -> Set.singleton (tasteName v)
      TAArray t -> typeArgVars t
      TAPair a b -> Set.union (typeArgVars a) (typeArgVars b)
      TAFunct a b -> Set.union (typeArgVars a) (typeArgVars b)
      TARecord ps -> Set.unions [typeArgVars t | TARecordProp _ _ t <- ps]
      TAEnum _ ts -> Set.unions (map typeArgVars ts)
      TAOpaque _ _ ts -> Set.unions (map typeArgVars ts)
      TAForeign _ _ -> Set.empty
      _ -> Set.empty

freeVars :: TypedExpr -> Set Text
freeVars = \case
  TEXVar n _ -> Set.singleton n
  TEArray _ _ es -> Set.unions (map freeVars es)
  TERange _ s st b -> Set.unions [freeVars s, freeVars st, freeVars b]
  TEArraySpread _ _ es -> Set.unions (map entryVars es)
    where
      entryVars (TAEElem e) = freeVars e
      entryVars (TAESpread e) = freeVars e
  TEComprehension gens element _ ->
    let allNames = Set.unions
          [ letPatternVars pat | TComprehensionGenerator pat _ _ <- gens ]
        go _ [] = Set.empty
        go bound (TComprehensionGenerator pat source guard : rest) =
          let nextBound = Set.union bound (letPatternVars pat)
          in Set.difference (freeVars source) bound
            <> maybe Set.empty (\g -> Set.difference (freeVars g) nextBound) guard
            <> go nextBound rest
    in go Set.empty gens <> Set.difference (freeVars element) allNames
  TEPair _ l r -> Set.union (freeVars l) (freeVars r)
  TEXLambda lam ->
    -- The argument and the lambda's own type parameters are bound by the
    -- closure itself; a type parameter of an enclosing function is not bound
    -- here and stays in the set, so a snapshot copies its `VType`.
    let bodyFV = freeVarsBlock lam.lBlock
    in foldr Set.delete (Set.delete lam.lArg bodyFV)
         (map tasteName lam.lTvars)
  TEApply f x -> Set.union (freeVars f) (freeVars x)
  TERecord _ props _ -> Set.unions [freeVars (terExpr p) | p <- props]
  TEHandle handler _ -> freeVarsHandler handler
  TEParen b -> freeVarsBlock b
  -- `resume` is syntax, not an ordinary name, but the continuation it denotes
  -- is a value in the clause environment: a snapshot that reaches it must see
  -- the name and refuse to freeze the continuation.
  TEResume e _ -> Set.insert "resume" (freeVars e)
  TELet pat bound body ->
    let boundFV0 = freeVars bound
        bodyFV = freeVars body
        patVars = letPatternVars pat
        boundFV = case pat of
          LPRec _ -> Set.difference boundFV0 patVars
          _ -> boundFV0
    in Set.union boundFV (Set.difference bodyFV patVars)
  TEUsing name acquire body _ ->
    Set.union (freeVars acquire) (Set.delete name (freeVars body))
  TEPropAccess e _ _ -> freeVars e
  TEIfElse p t f -> Set.unions [freeVars p, freeVars t, freeVars f]
  TEAnnot e _ -> freeVars e
  TECoerce e _ _ -> freeVars e
  TEMatch e _ cs ->
    Set.unions $ freeVars e : map clauseVars cs
  -- The type variables a `with` names are values of the environment at run
  -- time: a snapshot that captures the expression must copy them too.
  TEWith e reps _ ->
    Set.union (freeVars e) (Set.unions (map typeRepVars reps))
  _ -> Set.empty
  where
    clauseVars (TMatchClause ps g b) =
      Set.unions $
        map patternVars ps
          <> maybe [] (pure . freeVars) g
          <> [freeVarsBlock b]

    patternVars (MkTPattern _ node) = case node of
      TPValue e -> freeVars e
      TPArray ps t -> Set.unions (map patternVars ps <> maybe [] (pure . patternVars) t)
      TPTuple ps -> Set.unions (map patternVars ps)
      TPCon _ ps -> Set.unions (map patternVars ps)
      TPRecord fs _ -> Set.unions [patternVars p | (_, _, _, p) <- fs]
      TPAs p _ _ _ -> patternVars p
      TPCast p _ -> patternVars p
      TPStarts l r -> Set.union (patternVars l) (patternVars r)
      TPEnds l r -> Set.union (patternVars l) (patternVars r)
      _ -> Set.empty

-- | Свободные переменные блока: имена, связанные его операторами, исключаются
--  (привязки последовательны и не рекурсивны).
freeVarsBlock :: IR.Block -> Set.Set Text
freeVarsBlock (stats, expr) = go Set.empty stats
  where
    go bound [] = Set.difference (freeVars expr) bound
    go bound (s : ss) =
      let (fvS, bound') = statFree bound s
      in Set.union fvS (go bound' ss)
    statFree bound = \case
      IR.Bind isRec _ n e ->
        let rhsBound = if isRec then Set.insert n bound else bound
        in (Set.difference (freeVars e) rhsBound, Set.insert n bound)
      IR.Rebind n _ e -> (Set.difference (Set.insert n (freeVars e)) bound, bound)
      IR.Expr e -> (Set.difference (freeVars e) bound, bound)

freeVarsHandler :: IR.Handler -> Set.Set Text
freeVarsHandler = \case
  IR.Handler _ block clauses thenLam ->
    Set.unions $ [freeVarsBlock block]
    <> map (\(_, l, _, _) -> freeVarsLambda l) clauses
    <> [freeVarsLambda thenLam]

freeVarsLambda :: IR.Lambda -> Set.Set Text
freeVarsLambda lam = freeVarsBlock lam.lBlock

letPatternVars :: LetPattern -> Set.Set Text
letPatternVars = \case
  LPATom alp -> atomLetPatternVars alp
  LPParam (LambdaParam n _) -> Set.singleton n
  LPRec (LambdaParam n _) -> Set.singleton n

atomLetPatternVars :: AtomLetPattern -> Set.Set Text
atomLetPatternVars = \case
  ALPPair l r -> Set.union (letPatternVars l) (letPatternVars r)
  ALPRecord props -> Set.unions [maybe Set.empty atomLetPatternVars alp | LetPatternRecordProp _ _ alp <- props]
  _ -> Set.empty

-- | Does matching this pattern need the value of the right-hand side?
--
--   A pair and a record pattern destructure, so the address must be forced to
--   weak head normal form first.  A name, `_` and the nil literal bind the
--   address as it is, which keeps @let x = e@ non-strict.
needsValue :: LetPattern -> Bool
needsValue = \case
  LPParam _ -> False
  LPRec _ -> False
  LPATom a -> case a of
    ALPPair {} -> True
    ALPRecord {} -> True
    ALPNil -> False
    ALPUnderscore -> False

-- | A value read from text, before it is placed in the store.
data ParsedValue
  = ParsedInt Integer
  | ParsedFloat Scientific
  | ParsedBoolean Bool
  | ParsedString Text
  | ParsedUnit
  | ParsedArray [ParsedValue]
  | ParsedPair ParsedValue ParsedValue
  | ParsedRecord [(Text, ParsedValue)]
  | ParsedEnum Text [ParsedValue]

-- | `parse with [T] s`: read @s@ as a value of the type described by @rep@.
--
--   A top-level `String` is the text itself, so `parse with [String] s` is the
--   identity; a string inside an array, pair or record is quoted, with either
--   quote character.  Aggregates use the same spelling as a value literal:
--   @[1, 2]@, @(1, 2)@, @#{x = 1; y = 2}@, and an enum is @Con@ or
--   @Con v1 v2@.
parseTextAs :: TypeRep -> Text -> Interp Address
parseTextAs rep text =
  case trShape rep of
    ShapeBytes -> parseBytesText text
    ShapeString | not (startsQuoted (T.unpack text)) ->
      alloc (VString (T.strip text))
    _ -> case parseValueText (T.unpack text) of
      Left msg -> callError ("`parse`: " <> msg)
      Right (value, rest) -> case skipSpaces rest of
        [] -> buildParsedValue rep value
        _ -> callError $ T.concat [
            "`parse`: unexpected text after the value: `",
            T.strip (T.pack rest), "`"
          ]
  where
    startsQuoted s = case skipSpaces s of
      (c:_) -> c == '"' || c == '\''
      [] -> False

-- | Read the canonical `show` form of a byte string: a bracketed, comma-
--   separated list of lowercase two-digit `0x` literals.  The form is
--   deliberately narrower than the general value syntax, so `show` and
--   `parse` round-trip without changing `parse with [Int]`.
parseBytesText :: Text -> Interp Address
parseBytesText text = case parseBytesValue (T.unpack text) of
  Left msg -> callError ("`parse`: " <> msg)
  Right bytes -> alloc (VBytes bytes)

parseBytesValue :: String -> Either Text BS.ByteString
parseBytesValue s0 = do
  (bytes, rest) <- array (skipSpaces s0)
  case skipSpaces rest of
    [] -> pure (BS.pack bytes)
    _ -> Left $ T.concat [
        "unexpected text after the value: `", T.strip (T.pack rest), "`"
      ]
  where
    array ('[' : rest) = case skipSpaces rest of
      (']' : r) -> Right ([], r)
      t -> elements [] t
    array _ = Left "a byte string is written as `[0x00, 0x0a, ...]`"

    elements acc t = do
      (w, r) <- byte t
      case skipSpaces r of
        (',' : r') -> elements (w : acc) (skipSpaces r')
        (']' : r') -> Right (reverse (w : acc), r')
        _ -> Left "expected `,` or `]` after a byte"

    byte ('0' : 'x' : a : b : r)
      | isLowerHex a && isLowerHex b =
          Right (fromIntegral (value a * 16 + value b), r)
    byte _ = Left "expected a two-digit lowercase hex byte such as `0x0a`"

    isLowerHex c = c `elem` ("0123456789abcdef" :: String)

    value c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | otherwise = fromEnum c - fromEnum 'a' + 10

-- | A small recursive-descent reader for the value syntax.  It is separated
--   from the store so that a malformed input is reported as a diagnostic
--   before any cell is allocated.
parseValueText :: String -> Either Text (ParsedValue, String)
parseValueText s0 =
  case skipSpaces s0 of
    [] -> Left "the value is empty"
    (c:cs)
      | c == '[' -> parseArray cs
      | c == '(' -> parseParen cs
      | c == '"' || c == '\'' -> parseQuoted c cs
      | c == '#' -> case cs of
        ('{':rest) -> parseRecord rest
        _ -> Left "expected `{` after `#`"
      | c == '-' || isDigit c -> parseNumber (c:cs)
      | isAlpha c || c == '_' -> parseName (c:cs)
      | otherwise -> Left ("unexpected character `" <> T.singleton c <> "`")

parseArray :: String -> Either Text (ParsedValue, String)
parseArray s =
  case skipSpaces s of
    (']':rest) -> Right (ParsedArray [], rest)
    t -> go [] t
  where
    go acc t = do
      (v, rest) <- parseValueText t
      case skipSpaces rest of
        (',':r) -> go (v:acc) r
        (';':r) -> go (v:acc) r
        (']':r) -> Right (ParsedArray (reverse (v:acc)), r)
        _ -> Left "expected `,` or `]` in an array"

parseParen :: String -> Either Text (ParsedValue, String)
parseParen s =
  case skipSpaces s of
    (')':rest) -> Right (ParsedUnit, rest)
    t -> do
      (a, rest) <- parseValueText t
      case skipSpaces rest of
        (',':r) -> do
          (b, rest') <- parseValueText r
          case skipSpaces rest' of
            (')':rest'') -> Right (ParsedPair a b, rest'')
            _ -> Left "expected `)` after the second component of a pair"
        _ -> Left "expected `,` in a pair"

parseQuoted :: Char -> String -> Either Text (ParsedValue, String)
parseQuoted quote = go []
  where
    go acc = \case
      [] -> Left "unterminated string"
      (c:rest)
        | c == quote -> Right (ParsedString (T.pack (reverse acc)), rest)
      ('\\':'n':rest) -> go ('\n':acc) rest
      ('\\':'t':rest) -> go ('\t':acc) rest
      ('\\':c:rest) -> go (c:acc) rest
      (c:rest) -> go (c:acc) rest

parseNumber :: String -> Either Text (ParsedValue, String)
parseNumber s =
  let (tok, rest) = span (\c -> isDigit c || c `elem` ("+-.eE" :: String)) s
  in if any (`elem` (".eE" :: String)) tok
    then case readMaybe tok :: Maybe Scientific of
      Just f -> Right (ParsedFloat f, rest)
      Nothing -> Left ("`" <> T.pack tok <> "` is not a number")
    else case readMaybe tok :: Maybe Integer of
      Just i -> Right (ParsedInt i, rest)
      Nothing -> Left ("`" <> T.pack tok <> "` is not a number")

parseName :: String -> Either Text (ParsedValue, String)
parseName s =
  let (name, rest) = span (\c -> isAlphaNum c || c == '_' || c == '.') s
  in case name of
    "true" -> Right (ParsedBoolean True, rest)
    "false" -> Right (ParsedBoolean False, rest)
    _ -> do
      (args, rest') <- parseArgs [] rest
      Right (ParsedEnum (T.pack name) args, rest')
  where
    parseArgs acc t =
      case skipSpaces t of
        [] -> Right (reverse acc, [])
        (c:_) | c `elem` (",]);}" :: String) -> Right (reverse acc, t)
        _ -> do
          (v, rest) <- parseValueText t
          parseArgs (v:acc) rest

parseRecord :: String -> Either Text (ParsedValue, String)
parseRecord s = go [] (skipSpaces s)
  where
    go acc t = case t of
      ('}':rest) -> Right (ParsedRecord (reverse acc), rest)
      _ -> do
        let (word, afterWord) = span (\c -> isAlphaNum c || c == '_') t
        -- A field may carry the mutability word of a record type; it is not
        -- part of the value's syntax, so it is skipped.
        let (name, afterName) =
              if word `elem` ["val", "var", "imm"]
                then span (\c -> isAlphaNum c || c == '_') (skipSpaces afterWord)
                else (word, afterWord)
        if null name
          then Left "expected a record field name"
          else case skipSpaces afterName of
            ('=':r) -> do
              (v, rest) <- parseValueText r
              case skipSpaces rest of
                (';':r') -> go ((T.pack name, v):acc) (skipSpaces r')
                (',':r') -> go ((T.pack name, v):acc) (skipSpaces r')
                ('}':r') -> Right (ParsedRecord (reverse ((T.pack name, v):acc)), r')
                _ -> Left "expected `;` or `}` after a record field"
            _ -> Left "expected `=` after a record field name"

skipSpaces :: String -> String
skipSpaces = dropWhile isSpace

-- | Put a parsed value in the store, checking it against the type.
buildParsedValue :: TypeRep -> ParsedValue -> Interp Address
buildParsedValue rep value =
  case (trShape rep, value) of
    (ShapeInt, ParsedInt i) -> alloc (VInt i)
    (ShapeFloat, ParsedInt i) -> alloc (VFloat (Finite (fromInteger i)))
    (ShapeFloat, ParsedFloat f) -> alloc (VFloat (Finite f))
    (ShapeBoolean, ParsedBoolean b) -> alloc (VBoolean b)
    (ShapeString, ParsedString s) -> alloc (VString s)
    (ShapeNil, ParsedUnit) -> alloc VNil
    (ShapeArray el, ParsedArray xs) ->
      alloc . vArrayValue =<< mapM (buildParsedValue el) xs
    (ShapePair a b, ParsedPair x y) -> do
      x' <- buildParsedValue a x
      y' <- buildParsedValue b y
      alloc (VPair x' y')
    (ShapeRecord props, ParsedRecord fields) -> buildRecord props fields
    (ShapeEnum _ _, ParsedEnum n args) ->
      case lookup n (enumCaseReps rep) of
        Nothing -> callError $ "`parse`: `" <> n <> "` is not a constructor of " <> pretty rep
        Just fieldReps
          | length fieldReps /= length args ->
            callError $ T.concat [
                "`parse`: `", n, "` takes ", T.pack (show (length fieldReps)),
                " field(s), but the text supplies ", T.pack (show (length args))
              ]
          | otherwise -> do
            addrs <- zipWithM (\(_, t) v -> buildParsedValue t v) fieldReps args
            fields <- mkEnumFields (map fst fieldReps) addrs
            a <- alloc (VEnum n fields)
            checkFrozenEnum a
            pure a
    (ShapeVar v, _) ->
      callError $ T.concat [
          "`parse`: the type variable `", v,
          "` is not known at run time, so no value can be built"
        ]
    (ShapeUnsupported what, _) ->
      callError $ "`parse`: cannot build a value of " <> what
    _ -> callError $ "`parse`: the text is not a value of type " <> pretty rep

buildRecord :: [TypeRepProp] -> [(Text, ParsedValue)] -> Interp Address
buildRecord props fields = do
  let wanted = Set.fromList (map trpName props)
      given = Set.fromList (map fst fields)
      fieldMap = Map.fromList fields
  when (length fieldMap /= length fields) $
    void $ callError "`parse`: a record field is given twice"
  when (wanted /= given) $
    void $ callError $ T.concat [
        "`parse`: the record fields do not match the type; expected ",
        T.intercalate ", " (Set.toList wanted),
        ", got ", T.intercalate ", " (Set.toList given)
      ]
  triples <- forM props $ \p -> do
    let fieldValue = fromMaybe ParsedUnit (Map.lookup (trpName p) fieldMap)
    addr <- buildParsedValue (trpTyp p) fieldValue
    pure (trpMut p, trpName p, addr)
  eid <- newEnv Env {
      bindings = Map.fromList [(n, (m, a)) | (m, n, a) <- triples],
      parent = Nothing,
      fieldCache = Nothing
    }
  alloc (VRecord eid)

-- | A constructor of a declared enumeration, as a curried function.
--
--   `Some 5` is an ordinary application: the checker binds every constructor
--   as a function in the program's scope, and the interpreter builds the value
--   the same way.  A `var` field is a cell the constructor creates, so the
--   mutability travels with the field and reading it later costs `Read`,
--   exactly as a `var` field of a record does.
makeConstructor :: EnvId -> Text -> [Mutability] -> Interp Address
makeConstructor env name muts = case muts of
  -- A constructor without fields is the value itself, not a function.
  [] -> alloc (VEnum name [])
  _ ->
    alloc $ VPartial env name [] (length muts) $ \args -> do
      fields <- mkEnumFields muts args
      a <- alloc (VEnum name fields)
      checkFrozenEnum a
      pure a

-- | Decide whether a value is the one a pattern accepts, and return the names
--   the pattern binds.
--
--   The pattern inspects the subject, so it forces what it has to look at; a
--   name, `_` and an alias of them bind the address as it is, which keeps the
--   components of a matched value as lazy as the value itself.
matchTPattern :: TPattern -> Address -> Interp (Maybe [(Text, Mutability, Address)])
matchTPattern (MkTPattern _ node) addr = go node
  where
    go = \case
      TPWildcard -> pure $ Just []
      TPName n _ m -> pure $ Just [(n, m, addr)]
      TPInt i -> literal $ \case VInt i' -> i == i'; _ -> False
      TPFloat f -> literal $ \case VFloat (Finite f') -> f == f'; _ -> False
      TPString s -> literal $ \case VString s' -> s == s'; _ -> False
      TPBoolean b -> literal $ \case VBoolean b' -> b == b'; _ -> False
      TPNil -> literal $ \case VNil -> True; _ -> False
      -- @val x@: the value must equal the one the path holds, compared with
      -- `==`, so two records with the same fields are the same value here.
      TPValue e -> do
        other <- evalExpr e pure
        equal <- equalValues Set.empty addr other
        pure $ if equal then Just [] else Nothing
      -- @[a b]@ is exactly two elements, @[a; rest]@ is a head and a tail and
      -- @[a b; rest]@ is at least two; the parser records which of the three
      -- was written, and the shapes agree on inspection.
      TPArray ps tailP -> do
        v <- readCell =<< whnfShape addr
        case v of
          VArray xs -> do
            let n = V.length xs
                np = length ps
                heads = [matchTPattern p (xs V.! i) | (i, p) <- zip [0 ..] ps]
            case tailP of
              Nothing
                | np /= n -> pure Nothing
                | otherwise -> allBinds heads
              Just tailPat
                | n < np -> pure Nothing
                | otherwise -> do
                    headsB <- allBinds heads
                    case headsB of
                      Nothing -> pure Nothing
                      Just bs -> do
                        rest <- alloc $ VArray (V.drop np xs)
                        tailB <- matchTPattern tailPat rest
                        pure $ (bs <>) <$> tailB
          _ -> pure Nothing
      TPTuple [l, r] -> do
        v <- readCell =<< whnfShape addr
        case v of
          VPair addrL addrR -> do
            lb <- matchTPattern l addrL
            rb <- matchTPattern r addrR
            pure $ (<>) <$> lb <*> rb
          _ -> pure Nothing
      TPTuple _ -> pure Nothing
      TPCon n ps -> do
        v <- readCell =<< whnfShape addr
        case v of
          VEnum n' fs
            | n == n' && length ps == length fs ->
                allBinds
                  [ case m of
                      Var -> matchVarField p x
                      _ -> matchTPattern p x
                  | (p, (m, x)) <- zip ps fs
                  ]
          _ -> pure Nothing
      TPRecord fs _ -> do
        v <- readCell =<< whnfShape addr
        case v of
          VRecord eid -> do
            env <- getEnv eid
            allBinds
              [ case getCell env name of
                  Just (_, fieldAddr) -> case m of
                    Var -> matchRecordVarField eid name p fieldAddr
                    _ -> matchTPattern p fieldAddr
                  Nothing -> pure Nothing
              | (_, name, m, p) <- fs
              ]
          _ -> pure Nothing
      TPAs p n _ m -> do
        bs <- matchTPattern p addr
        pure $ (\bs' -> bs' <> [(n, m, addr)]) <$> bs
      TPCast p _ -> matchTPattern p addr
      -- @front |-> rest@: the value starts with @front@ and @rest@ is the
      -- remainder.  The split is the first one that satisfies both patterns,
      -- which for a literal prefix is the only one there is.
      TPStarts l r -> do
        v <- readCell =<< whnfShape addr
        case v of
          VString s -> firstMatch
            [ do
                prefix <- alloc $ VString (T.take k s)
                suffix <- alloc $ VString (T.drop k s)
                lb <- matchTPattern l prefix
                rb <- matchTPattern r suffix
                pure $ (<>) <$> lb <*> rb
            | k <- [0 .. T.length s]
            ]
          _ -> pure Nothing
      -- @rest <-| back@: the value ends with @back@, @rest@ is what comes
      -- before it.
      TPEnds l r -> do
        v <- readCell =<< whnfShape addr
        case v of
          VString s -> firstMatch
            [ do
                rest <- alloc $ VString (T.take (T.length s - k) s)
                back <- alloc $ VString (T.drop (T.length s - k) s)
                lb <- matchTPattern l rest
                rb <- matchTPattern r back
                pure $ (<>) <$> lb <*> rb
            | k <- [0 .. T.length s]
            ]
          _ -> pure Nothing

    -- A `var` field's box names the field's current cell.  A binder that only
    -- names the field takes the box itself, so assigning the name moves the
    -- field; a pattern that inspects or destructures the field reads it first
    -- and then matches against the target cell.  An alias written around a
    -- destructuring keeps the box, while the destructuring sees the target.
    matchVarField pat box = do
      target <- enumFieldTarget Var box
      let (aliases, core) = peel pat
          aliasBindings = [(n, m, if m == Var then box else target) | (n, _, m) <- aliases]
      case core of
        MkTPattern _ (TPName n _ m) -> do
          let addr' = if m == Var then box else target
          pure $ Just ((n, m, addr') : aliasBindings)
        MkTPattern _ TPWildcard ->
          pure $ Just aliasBindings
        MkTPattern sp node -> do
          logEvent EvRead
          bs <- matchTPattern (MkTPattern sp node) target
          pure $ (\bs' -> bs' <> aliasBindings) <$> bs

    matchRecordVarField eid name pat target = do
      let (aliases, core) = peel pat
          needBox = any (\(_, _, m) -> m == Var) aliases
            || case core of
                 MkTPattern _ (TPName _ _ m) -> m == Var
                 _ -> False
      box <- if needBox
        then Just <$> alloc (VVarBox target (Just (eid, name)))
        else pure Nothing
      let aliasBindings = [(n, m, if m == Var then maybe target id box else target)
                          | (n, _, m) <- aliases]
      case core of
        MkTPattern _ (TPName n _ m) -> do
          let addr' = if m == Var then maybe target id box else target
          pure $ Just ((n, m, addr') : aliasBindings)
        MkTPattern _ TPWildcard ->
          pure $ Just aliasBindings
        MkTPattern sp node -> do
          logEvent EvRead
          bs <- matchTPattern (MkTPattern sp node) target
          pure $ (\bs' -> bs' <> aliasBindings) <$> bs

    peel (MkTPattern _ (TPAs inner n t m)) = let (as, core) = peel inner in ((n, t, m) : as, core)
    peel (MkTPattern _ (TPCast inner _)) = peel inner
    peel p = ([], p)

    literal accepts = do
      v <- forceValue addr
      pure $ if accepts v then Just [] else Nothing

    -- Every sub-pattern has to accept the component it is given; one refusal
    -- refuses the whole pattern.
    allBinds [] = pure $ Just []
    allBinds (m : ms) = do
      r <- m
      case r of
        Nothing -> pure Nothing
        Just bs -> do
          rest <- allBinds ms
          pure $ (bs <>) <$> rest

    firstMatch [] = pure Nothing
    firstMatch (m : ms) = do
      r <- m
      case r of
        Nothing -> firstMatch ms
        Just x -> pure $ Just x

-- | Structural equality of two values: what `==` prints as one value.
--
--   The set of pairs already being compared breaks cycles, so a record that
--   contains itself is equal to a copy of itself rather than a loop.
equalValues :: Set (Int, Int) -> Address -> Address -> Interp Bool
equalValues seen a b
  | addrId a == addrId b = pure True
  | Set.member (addrId a, addrId b) seen = pure True
  | otherwise = do
      va <- forceValue a
      vb <- forceValue b
      let seen' = Set.insert (addrId a, addrId b) seen
      case (va, vb) of
        (VInt x, VInt y) -> pure $ x == y
        (VFloat x, VFloat y) -> pure $ floatEquals x y
        (VBoolean x, VBoolean y) -> pure $ x == y
        (VString x, VString y) -> pure $ x == y
        (VBytes x, VBytes y) -> pure $ x == y
        (VCScalar cx x, VCScalar cy y) -> pure $ cx == cy && cScalarValuesEqual x y
        (VForeign x, VForeign y) -> pure $ x == y
        (VNil, VNil) -> pure True
        (VType x, VType y) -> pure (x == y)
        (VArray xs, VArray ys)
          | V.length xs == V.length ys -> and <$> V.zipWithM (equalValues seen') xs ys
          | otherwise -> pure False
        (VPair l1 r1, VPair l2 r2) ->
          (&&) <$> equalValues seen' l1 l2 <*> equalValues seen' r1 r2
        -- An enum is equal when it is the same case with equal fields; the
        -- mutability of a field is how it is reached, not what it holds.
        (VEnum n1 fs1, VEnum n2 fs2)
          | n1 == n2 && length fs1 == length fs2 -> do
              xs1 <- mapM (uncurry enumFieldTarget) fs1
              xs2 <- mapM (uncurry enumFieldTarget) fs2
              and <$> zipWithM (equalValues seen') xs1 xs2
          | otherwise -> pure False
        (VRecord e1, VRecord e2) -> do
          env1 <- getEnv e1
          env2 <- getEnv e2
          let keys1 = Map.keys env1.bindings
              keys2 = Map.keys env2.bindings
          if keys1 /= keys2
            then pure False
            else and <$> forM keys1 (\k -> case (getRef env1 k, getRef env2 k) of
                    (Just x, Just y) -> equalValues seen' x y
                    _ -> pure False)
        -- Two functions are the same value only when they are the same cell,
        -- which the check above already settled.
        _ -> pure False

matchPattern :: LetPattern -> Address -> Interp [(Text, Mutability, Address)]
matchPattern pat addr = case pat of
  LPATom (ALPUnderscore; ALPNil) -> pure []
  LPParam (LambdaParam n _) -> pure [(n, Val, addr)]
  LPRec (LambdaParam n _) -> pure [(n, Val, addr)]
  LPATom (ALPPair l r) -> do
    v <- readCell =<< whnfShape addr
    case v of
      VPair addrL addrR -> do
        -- A component is a cell of its own and may still be a thunk.  It is
        -- forced only when the nested pattern has to inspect it, so
        -- `let (a, b) = p` with two names stays as lazy as `let a = ...`.
        bindL <- matchPattern l =<< valueIfNeeded l addrL
        bindR <- matchPattern r =<< valueIfNeeded r addrR
        pure (bindL <> bindR)
      _ -> rtError $ "this pattern expects a pair, but the value is " <> describe v
  LPATom (ALPRecord props) -> do
    v <- readCell =<< whnfShape addr
    case v of
      VRecord eid -> do
        env <- getEnv eid
        foldM (\acc (LetPatternRecordProp m (LambdaParam n _) mPat) -> do
            case getRef env n of
              Just fieldAddr -> do
                case mPat of
                  Nothing -> pure $ (n, m, fieldAddr) : acc
                  Just subPat -> do
                    let nested = LPATom subPat
                    subBindings <- matchPattern nested =<< valueIfNeeded nested fieldAddr
                    pure $ acc <> subBindings
              Nothing -> rtError $ "this pattern names the field `" <> n <> "`, which the record does not have"
          ) [] props
      _ -> rtError $ "this pattern expects a record, but the value is " <> describe v

-- | Force a cell only if the pattern about to match it destructures.
valueIfNeeded :: LetPattern -> Address -> Interp Address
valueIfNeeded pat addr = if needsValue pat then whnf addr else pure addr

isPureClosure :: EffRow -> Bool
isPureClosure (RClosed []) = True
isPureClosure (ROpen [] _) = True  -- открытый ряд без эффектов
isPureClosure _ = False

initialInterpState :: EnvId -> IO InterpState
initialInterpState root = do
  forcing <- newIORef IS.empty
  envRef <- newIORef root
  spanRef <- newIORef noSpan
  addrRef <- newIORef 0
  envCountRef <- newIORef 1
  contRef <- newIORef 0
  handlerRef <- newIORef 0
  pure InterpState {
  sEnv        = envRef,
  sKstack     = globalHandlers,
  sNextAddr   = addrRef,
  sNextEnv    = envCountRef,
  sNextCont   = contRef,
  sUsedConts  = IS.empty,
  sContAddrs  = IS.empty,
  sNextHandler = handlerRef,
  sFreezeMemo = IM.empty,
  sTrace      = False,
  sEvents     = Map.empty,
  sNoMemo     = False,
  sForcing    = forcing,
  sSpan       = spanRef,
  sCmdArgs    = [],
  sVarCtors   = Set.empty,
  sConstantNames = Map.empty,
  sEnumDefs   = Map.empty,
  sFrozen     = False,
  sNetHandles = IM.empty,
  sNextNetHandle = 0,
  sForeignEntries = IM.empty,
  sNextForeignEntry = 1,
  sNextForeignGeneration = 1,
  sForeignPolicy = Nothing,
  sOpaqueDefs = Map.empty,
  sForeignEffectOps = Map.empty,
  sLoadedForeignLibraries = Map.empty,
  sForeignSymbols = Map.empty,
  sForeignClosers = Map.empty,
  sForeignOpsByLib = Map.empty,
  sUseCleanups = [],
  sNextCleanup = 1,
  sContCleanups = IM.empty
  }

prepareSnapshotBenchmark :: Int -> [(Int, Int)] -> IO (IO (Int, Int, Int))
prepareSnapshotBenchmark rootNode graphEdges = do
  when (rootNode < 0) $
    ioError $ userError "Snapshot graph: negative root node"

  when (any (\(from, to) -> from < 0 || to < 0) graphEdges) $
    ioError $ userError "Snapshot graph: negative node index"

  let allNodes = rootNode : concatMap (\(from, to) -> [from, to]) graphEdges
      nodeCount = maximum allNodes + 1
      adjacency = Map.fromListWith (<>) [(from, [to]) | (from, to) <- graphEdges]

  -- Build the graph exactly once.  Building it cannot legitimately fail, so a
  -- runtime error here is a bug in the interpreter and is raised as an
  -- exception rather than turned into a benchmark result.
  rootRef <- newIORef (Env Map.empty Nothing Nothing)
  let root = EnvId {envId = 0, envCell = rootRef}
  (built, initialState) <-
    runInterp
      (do
        setCurrentEnv root

        -- Allocate all vertices before connecting them.
        -- This allows arbitrary sharing and forward references.
        addresses <- mapM (const $ alloc VBottom) [0 .. nodeCount - 1]
        let addressMap = Map.fromList (zip [0 ..] addresses)

        -- Fill every vertex with its outgoing references.
        forM_ [0 .. nodeCount - 1] $ \node -> do
          let children = Map.findWithDefault [] node adjacency
              childAddresses = map (addressMap Map.!) children
              nodeAddress = addressMap Map.! node
          writeCell nodeAddress (vArrayValue childAddresses)

        -- Expose the selected root through the root environment.
        let rootAddress = addressMap Map.! rootNode
        _ <- modifyEnv root $ \env -> env {
          bindings = Map.insert "root" (Val, rootAddress) env.bindings
        }
        pure VNil
      )
      =<< initialInterpState root

  case built of
    Left err -> ioError $ userError $ T.unpack $ "Snapshot graph: " <> pretty err
    Right _ -> pure ()

  rootEnv <- readIORef (initialState.sEnv)
  initialAddr <- readIORef (initialState.sNextAddr)
  initialEnv <- readIORef (initialState.sNextEnv)

  -- This action always starts from the same pristine state.
  let runSnapshot = do
        (res, finalState) <-
          runInterp (snapshotEnv True rootEnv (Set.singleton "root") >> pure VNil) initialState

        case res of
          Left err -> ioError $ userError $ T.unpack $ "Snapshot traversal: " <> pretty err
          Right _ -> pure ()

        let visited = IM.size finalState.sFreezeMemo
        allocated <- subtract initialAddr <$> readIORef (finalState.sNextAddr)
        allocatedEnvs <- subtract initialEnv <$> readIORef (finalState.sNextEnv)

        -- Force all statistics before returning.
        _ <- evaluate (visited + allocated + allocatedEnvs)

        pure (visited, allocated, allocatedEnvs)

  pure runSnapshot