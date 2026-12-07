{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | TROLL: the BAMSE evaluator.
--
--   The machine is deliberately small.  A unit holds one instruction stream;
--   a block names a range of it and a frame holds that block's slots and
--   operand stack.  @CALL@ pushes a frame, @RETURN@ pops one and resumes the
--   caller at the continuation operand, and @TAILCALL@ replaces the current
--   frame so a self-call does not grow the stack (Q7 c).
--
--   TROLL owns no store of its own.  Blocks run inside the interpreter's
--   @Interp@ monad: constants, calls and natives allocate and apply the same
--   @Address@ cells the interpreter uses (Q52 i), so a value that crosses the
--   boundary needs no conversion.  Natives and effect operations are not
--   re-implemented either: they are the bindings 'buildInitialEnv' put in the
--   root environment, looked up by name.
--
--   The beta subset has no first-class functions, so the only callable a
--   block can see is the one @CLOSURE@ pushes immediately before @CALL@.  It
--   lives on the operand stack as a block reference and never reaches the
--   heap; a value call is still handled, because a future subset will emit
--   one.
module Troll
  ( runArchive
  , runArchiveWith
  ) where

import Control.Monad (foldM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Bits ((.&.))
import qualified Data.IntMap.Strict as IntMap
import Data.IntMap.Strict (IntMap)
import qualified Data.Map.Strict as Map
import Data.Scientific (scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word32)
import System.IO (hPutStrLn, stderr)

import Bamse
  ( Archive(..), Block(..), Constant(..), EffectEntry(..), EffectOp(..)
  , FloatConst(..), Instruction(..), Meta(..), NativeEntry(..), Opcode(..)
  , noEntry
  )
import Interpreter
  ( Address, Env(..), EnvId, FloatValue(..), Interp, Value(..)
  , alloc, applyValue, forceValue, getEnv, readCell, rtError, whnfAddr
  )

-- ---------------------------------------------------------------------------
-- The machine
-- ---------------------------------------------------------------------------

-- | An operand.  A block reference is not a heap value: it is pushed by
--   @CLOSURE@ and consumed by the @CALL@ that follows, so it never needs a
--   cell (Q52 i keeps the store for values the interpreter can reach).
data Item
  = IValue Address
  | IBlock Int
  deriving (Eq, Show)

data Frame = Frame
  { frBlock :: Int
    -- | An absolute instruction index into the unit's stream.
  , frPc    :: Int
  , frSlots :: IntMap Address
    -- | Reversed: the head is the top of the stack.
  , frStack :: [Item]
    -- | Where the caller resumes; 'Nothing' for the outermost frame.
  , frRet   :: Maybe Int
  }

data Runtime = Runtime
  { rtRoot    :: EnvId
  , rtTrace   :: Bool
  , rtCode    :: V.Vector Instruction
  , rtBlocks  :: V.Vector Block
  , rtStrings :: V.Vector Text
  , rtConsts  :: V.Vector Constant
  , rtNatives :: V.Vector NativeEntry
  , rtEffects :: V.Vector (EffectEntry, EffectOp)
  }

-- ---------------------------------------------------------------------------
-- Entry
-- ---------------------------------------------------------------------------

runArchive :: EnvId -> Archive -> Interp Value
runArchive = runArchiveWith False

-- | 'runArchive' with the optional instruction trace of @--vm-trace@.  The
--   trace goes to standard error, so a program's own output is untouched; it
--   is off unless the flag was given, and an ordinary run stays silent.
runArchiveWith :: Bool -> EnvId -> Archive -> Interp Value
runArchiveWith traced root arc = do
  entry <- case metaEntryBlock (arcMeta arc) of
    b | b == noEntry -> vmError "the archive has no entry block"
      | otherwise -> pure (fromIntegral b)
  block <- blockAt rt entry
  nil <- alloc VNil
  let slots = if blockArity block >= 1 then IntMap.singleton 0 nil else IntMap.empty
      frame = Frame
        { frBlock = entry
        , frPc = fromIntegral (blockCodeOffset block)
        , frSlots = slots
        , frStack = []
        , frRet = Nothing
        }
  exec rt [frame]
  where
    rt = Runtime
      { rtRoot = root
      , rtTrace = traced
      , rtCode = V.fromList (arcInstructions arc)
      , rtBlocks = V.fromList (arcBlocks arc)
      , rtStrings = V.fromList (arcStrings arc)
      , rtConsts = V.fromList (arcConstants arc)
      , rtNatives = V.fromList (arcNatives arc)
      , rtEffects = V.fromList
          [ (e, op) | e <- arcEffects arc, op <- effectOps e ]
      }

-- ---------------------------------------------------------------------------
-- The instruction loop
-- ---------------------------------------------------------------------------

exec :: Runtime -> [Frame] -> Interp Value
exec rt (fr : rest) = do
  insn <- codeAt rt (frPc fr)
  when (rtTrace rt) $ traceInstruction (frPc fr) insn
  let ops = instrOperands insn
      op i = ops !! i
      advance fr' = exec rt (fr' { frPc = frPc fr + 1 } : rest)
      advanceTo pc fr' = exec rt (fr' { frPc = fromIntegral pc } : rest)
  case instrOpcode insn of
    OpNop -> advance fr

    OpConst -> do
      v <- constantAt rt (op 0)
      advance (push (IValue v) fr)

    OpLoadLocal ->
      case IntMap.lookup (fromIntegral (op 0)) (frSlots fr) of
        Just a -> advance (push (IValue a) fr)
        Nothing -> vmError "LOADLOCAL read a slot that has no value"

    OpStoreLocal -> do
      (a, fr') <- popValue fr
      advance fr' { frSlots = IntMap.insert (fromIntegral (op 0)) a (frSlots fr') }

    OpPop -> do
      (_, fr') <- popItem fr
      advance fr'

    OpDup -> case frStack fr of
      (item : _) -> advance (push item fr)
      [] -> vmError "DUP on an empty stack"

    OpSwap -> case frStack fr of
      (x : y : more) -> advance fr { frStack = y : x : more }
      _ -> vmError "SWAP needs two operands"

    OpJump -> advanceTo (op 0) fr

    OpJumpIf -> do
      (a, fr') <- popValue fr
      forceBoolean a >>= \case
        True -> advanceTo (op 0) fr'
        False -> advance fr'

    OpJumpIfNot -> do
      (a, fr') <- popValue fr
      forceBoolean a >>= \case
        True -> advance fr'
        False -> advanceTo (op 0) fr'

    OpClosure -> do
      let blk = op 0
      when (op 1 /= 0) $
        vmError "a closure with captures is outside the beta subset"
      when (blk .&. 0x80000000 /= 0) $
        vmError "an imported block is outside the beta subset"
      advance (push (IBlock (fromIntegral blk)) fr)

    OpCall -> do
      let argc = fromIntegral (op 0)
          cont = fromIntegral (clearBits (op 1))
      when (op 1 .&. 0x40000000 /= 0) $
        vmError "a computed continuation is outside the beta subset"
      (args, fr1) <- popValues argc fr
      (callee, fr2) <- popItem fr1
      case callee of
        IBlock blk -> do
          calleeFrame <- newFrame rt blk args (Just cont)
          exec rt (calleeFrame : fr2 : rest)
        IValue fun -> do
          result <- foldM applyValue fun args
          exec rt (push (IValue result) fr2 { frPc = cont } : rest)

    OpTailCall -> do
      let argc = fromIntegral (op 0)
      (args, fr1) <- popValues argc fr
      (callee, fr2) <- popItem fr1
      case callee of
        IBlock blk -> do
          -- A tail call replaces the current frame: the callee returns to
          -- this frame's caller, so keeping this frame would make it resume
          -- the caller's continuation with its own slots and stack.
          calleeFrame <- newFrame rt blk args (frRet fr)
          exec rt (calleeFrame : rest)
        IValue fun -> do
          result <- foldM applyValue fun args
          retire rt rest result (frRet fr)

    OpReturn -> do
      (result, _) <- popValue fr
      retire rt rest result (frRet fr)

    OpNative -> do
      let argc = fromIntegral (op 1)
      fun <- nativeAt rt (op 0)
      (args, fr') <- popValues argc fr
      result <- foldM applyValue fun args
      exec rt (push (IValue result) fr' { frPc = frPc fr + 1 } : rest)

    OpPerform -> do
      let argc = fromIntegral (op 1)
      fun <- operationAt rt (op 0)
      (args, fr') <- popValues argc fr
      result <- foldM applyValue fun args
      exec rt (push (IValue result) fr' { frPc = frPc fr + 1 } : rest)

    other -> vmError ("the beta subset does not run " <> opcodeName other)

-- | Build the frame for a compiled block.  The argument count is the block's
--   arity; a disagreement means the generator and the block table do not
--   describe the same function.
newFrame :: Runtime -> Int -> [Address] -> Maybe Int -> Interp Frame
newFrame rt blk args ret = do
  block <- blockAt rt blk
  unless (length args == fromIntegral (blockArity block)) $
    vmError "a call does not match the block's arity"
  pure Frame
    { frBlock = blk
    , frPc = fromIntegral (blockCodeOffset block)
    , frSlots = IntMap.fromList (zip [0 ..] args)
    , frStack = []
    , frRet = ret
    }

-- | Leave a frame with a result.  The outermost frame's result is the
--   program's; it is brought to weak head normal form and read the way
--   'runEntry' does, even though the harness then discards it.
retire :: Runtime -> [Frame] -> Address -> Maybe Int -> Interp Value
retire rt (caller : rest) result (Just pc) =
  exec rt (push (IValue result) caller { frPc = pc } : rest)
retire _ [] result Nothing = whnfAddr result >>= readCell
retire _ [] _ (Just _) = vmError "RETURN found no caller frame"

-- ---------------------------------------------------------------------------
-- Operands
-- ---------------------------------------------------------------------------

push :: Item -> Frame -> Frame
push item fr = fr { frStack = item : frStack fr }

popItem :: Frame -> Interp (Item, Frame)
popItem fr = case frStack fr of
  (item : more) -> pure (item, fr { frStack = more })
  [] -> vmError "the operand stack is empty"

popValue :: Frame -> Interp (Address, Frame)
popValue fr = do
  (item, fr') <- popItem fr
  case item of
    IValue a -> pure (a, fr')
    IBlock _ -> vmError "a block reference where a value was expected"

-- | Pop @n@ arguments.  The stack holds them last-argument-first, so the
--   popped list is reversed to call order.
popValues :: Int -> Frame -> Interp ([Address], Frame)
popValues n fr =
  let (taken, more) = splitAt n (frStack fr)
  in if length taken < n
       then vmError "the operand stack is too short for the call"
       else do
         args <- traverse asValue taken
         pure (reverse args, fr { frStack = more })
  where
    asValue = \case
      IValue a -> pure a
      IBlock _ -> vmError "a block reference used as an argument"

-- ---------------------------------------------------------------------------
-- Tables
-- ---------------------------------------------------------------------------

codeAt :: Runtime -> Int -> Interp Instruction
codeAt rt pc
  | pc < 0 || pc >= V.length (rtCode rt) =
      vmError "the program counter left CODE"
  | otherwise = pure (rtCode rt V.! pc)

blockAt :: Runtime -> Int -> Interp Block
blockAt rt i
  | i < 0 || i >= V.length (rtBlocks rt) = vmError "a block index is out of range"
  | otherwise = pure (rtBlocks rt V.! i)

stringAt :: Runtime -> Word32 -> Interp Text
stringAt rt i
  | fromIntegral i >= V.length (rtStrings rt) = vmError "a string index is out of range"
  | otherwise = pure (rtStrings rt V.! fromIntegral i)

constantAt :: Runtime -> Word32 -> Interp Address
constantAt rt i
  | fromIntegral i >= V.length (rtConsts rt) = vmError "a constant index is out of range"
  | otherwise = constantValue rt (rtConsts rt V.! fromIntegral i)

constantValue :: Runtime -> Constant -> Interp Address
constantValue rt = \case
  CInt i -> alloc (VInt i)
  CFloat f -> alloc (VFloat (floatOf f))
  CString s -> stringAt rt s >>= alloc . VString
  CBoolean b -> alloc (VBoolean b)
  CNil -> alloc VNil
  other -> vmError ("the beta subset does not run the constant " <> T.pack (show other))

floatOf :: FloatConst -> FloatValue
floatOf = \case
  FloatFinite c e -> Finite (scientific c e)
  FloatPosInf -> PosInfinity
  FloatNegInf -> NegInfinity
  FloatNaN -> NotANumber

-- | A native is the root binding of its name.  The archive stores the module
--   and the name; the root environment is keyed by the name the program
--   writes, which is the same table 'Builtins' lists.
nativeAt :: Runtime -> Word32 -> Interp Address
nativeAt rt i
  | fromIntegral i >= V.length (rtNatives rt) = vmError "a native index is out of range"
  | otherwise = do
      let entry = rtNatives rt V.! fromIntegral i
      name <- stringAt rt (nativeName entry)
      rootBinding rt name

operationAt :: Runtime -> Word32 -> Interp Address
operationAt rt i
  | fromIntegral i >= V.length (rtEffects rt) =
      vmError "an effect operation index is out of range"
  | otherwise = do
      let (_, entry) = rtEffects rt V.! fromIntegral i
      name <- stringAt rt (effectOpName entry)
      rootBinding rt name

rootBinding :: Runtime -> Text -> Interp Address
rootBinding rt name = do
  env <- getEnv (rtRoot rt)
  case Map.lookup name env.bindings of
    Just (_, a) -> pure a
    Nothing -> vmError ("the root environment has no binding for " <> name)

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | One trace line: the absolute instruction index, the mnemonic and the
--   operands.  It is deliberately the disassembler's spelling so a trace and
--   @dump bamse@ can be read side by side.
traceInstruction :: Int -> Instruction -> Interp ()
traceInstruction pc insn = liftIO $ hPutStrLn stderr $
  "troll " <> pad <> " " <> T.unpack (opcodeName (instrOpcode insn))
    <> concat [ " " <> show w | w <- instrOperands insn ]
  where
    pad = let s = show pc in replicate (5 - length s) ' ' <> s

forceBoolean :: Address -> Interp Bool
forceBoolean a = forceValue a >>= \case
  VBoolean b -> pure b
  other -> vmError ("a condition is not a Boolean but " <> describe other)

describe :: Value -> Text
describe = \case
  VInt _ -> "an Int"
  VFloat _ -> "a Float"
  VBoolean _ -> "a Boolean"
  VString _ -> "a String"
  VBytes _ -> "a Bytes"
  VNil -> "()"
  VArray _ -> "an Array"
  VPair _ _ -> "a Pair"
  VRecord _ -> "a Record"
  VEnum n _ -> "the enum case " <> n
  _ -> "an internal value"

clearBits :: Word32 -> Word32
clearBits w = w .&. 0x3fffffff

opcodeName :: Opcode -> Text
opcodeName = \case
  OpNop -> "NOP"
  OpConst -> "CONST"
  OpLoadLocal -> "LOADLOCAL"
  OpStoreLocal -> "STORELOCAL"
  OpLoadCap -> "LOADCAP"
  OpLoadGlobal -> "LOADGLOBAL"
  OpStoreGlobal -> "STOREGLOBAL"
  OpPop -> "POP"
  OpDup -> "DUP"
  OpSwap -> "SWAP"
  OpJump -> "JUMP"
  OpJumpIf -> "JUMPIF"
  OpJumpIfNot -> "JUMPIFNOT"
  OpClosure -> "CLOSURE"
  OpCall -> "CALL"
  OpTailCall -> "TAILCALL"
  OpReturn -> "RETURN"
  OpConstruct -> "CONSTRUCT"
  OpFieldGet -> "FIELDGET"
  OpFieldSet -> "FIELDSET"
  OpMatch -> "MATCH"
  OpRaise -> "RAISE"
  OpPerform -> "PERFORM"
  OpHandle -> "HANDLE"
  OpResume -> "RESUME"
  OpNative -> "NATIVE"
  OpForce -> "FORCE"
  OpTypeApp -> "TYPEAPP"

vmError :: Text -> Interp a
vmError message = rtError ("internal error in the BAMSE run: " <> message)
