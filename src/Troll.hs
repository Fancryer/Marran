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
--   A callable is whatever the block pushed: a block reference or a closure
--   with its captures, a value applying itself to the rest of its arguments,
--   or an imported or interpreted callee as an @Address@ the linker bound
--   through AB8.  A call in a delayed position becomes a 'VDefer' cell, so the
--   boundary keeps the interpreter's call-by-need rule.
module Troll
  ( runArchive
  , runArchiveWith
  ) where

import Control.Monad (foldM, forM, forM_, unless, void, when)
import Control.Monad.Cont (callCC)
import Control.Monad.IO.Class (liftIO)
import Data.Bits ((.&.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.IntMap.Strict (IntMap)
import qualified Data.Map.Strict as Map
import Data.Scientific (scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word32, Word8)
import System.IO (hPutStrLn, stderr)

import Bamse
  ( Archive(..), ArgTuple(..), Block(..), Constant(..), EffectEntry(..)
  , EffectOp(..), EnumCase(..), EnumEntry(..), EnumField(..)
  , FileEntry(..), FloatConst(..), Global(..), HandlerCapture(..), HandlerClause(..)
  , HandlerEntry(..), Instruction(..), Meta(..), NativeEntry(..), Opcode(..)
  , SpanEntry(..), TypeEntry(..), noEntry
  )
import Interpreter
  ( Address, BlockClosure(..), Defer(..), Env(..), EnvId, FloatValue(..), Interp
  , Value(..), alloc, applyValue, deferApply, findBindingEnv, findStackOperation
  , forceValue, forceIntArg, freezeArgument, freezeCapture, freshHandlerId, getEnv
  , makeEffectClosure, nativeKey, withFreshFreezeMemo, recordFields
  , currentEnv, setCurrentEnv, setCurrentSpan, newEnv, modifyEnv, readCell, rtError
  , atSpan, currentSpan, vArrayValue, mkEnumFields, whnfShape, writeCell
  , inFrozenIf, checkFrozenEnum, registerEnumDefs
  , HandlerFrame(..), getHandlerStack, setHandlerStack
  , makeResumeCont, finishResume
  , currentCleanupIds, unwindToIds
  -- | The mutation counters are the interpreter's own, so a value touched by
  --   both engines is counted in one place (AB4).
  , Event(..), logEvent
  )
import qualified Span as S
import TypeText (decodeTypeText, decodeTypeTypWith)
import Span (noSpan)
import Types (ECons(..), Mutability(..))
import qualified Types as Ty
import TypedIR (TypeRep(..), TypeRepProp(..), TypeShape(..))

-- ---------------------------------------------------------------------------
-- The machine
-- ---------------------------------------------------------------------------

-- | An operand.  A block reference is not a heap value: it is pushed by
--   @CLOSURE@ and consumed by the @CALL@ that follows, so it never needs a
--   cell (Q52 i keeps the store for values the interpreter can reach).
data Item
  = IValue Address
  | IBlock Int
  -- | A block together with the values its closure captured.  It is still an
  --   operand, not a heap value: a call that consumes it runs the block
  --   directly, and only a value that leaves the operand stack is boxed into
  --   a 'VBlockClosure'.
  | IClosure Int [Address]
  deriving (Eq, Show)

-- | Where a returning frame goes.  A compiled block normally resumes its
--   caller; a block entered through 'runBlock' returns to its host instead,
--   which is how a deferred call or a thunk hands a value back to the
--   interpreter.
data Ret
  = RetFrame Int
  | RetHost
  deriving (Eq, Show)

data Frame = Frame
  { frBlock :: Int
    -- | An absolute instruction index into the unit's stream.
  , frPc    :: Int
  , frSlots :: IntMap Address
    -- | Reversed: the head is the top of the stack.
  , frStack :: [Item]
    -- | Where the callee resumes; 'Nothing' for the outermost frame.
  , frRet   :: Maybe Ret
    -- | Whether this frame runs the code of a snapshot.  The interpreter
    --   freezes a snapshot by rewriting the code it copied: a store becomes an
    --   expression whose right-hand side is evaluated and dropped, and a `var`
    --   binding becomes a `val` one.  The machine keeps one plan per block, so
    --   the copy carries this bit and the instructions below read it.
  , frFrozen :: Bool
  }

data Runtime = Runtime
  { rtRoot      :: EnvId
  , rtTrace     :: Bool
  , rtCode      :: V.Vector Instruction
  , rtBlocks    :: V.Vector Block
  , rtStrings   :: V.Vector Text
  , rtConsts    :: V.Vector Constant
    -- | The @TYPE@ table, decoded once at load.  A constructor names its
    --   record layout by index; a decode that fails is reported when the
    --   layout is first asked for, never as a Haskell exception.
  , rtTypes     :: V.Vector (Either Text TypeRep)
    -- | The @TYPE@ table's argument tuples (the arguments of @with@), each a
    --   list of type indices into 'rtTypes'.
  , rtTuples    :: V.Vector [Word32]
  , rtNatives   :: V.Vector NativeEntry
  , rtEffects   :: V.Vector (EffectEntry, EffectOp)
    -- | The @EFF@ table as entries, because a handler names an effect, and
    --   the operation table, because a handler clause names one operation
    --   inside its effect.
  , rtEffectEntries :: V.Vector EffectEntry
    -- | The @HAND@ table: one entry per handler the compiled code installs.
  , rtHandlers  :: V.Vector HandlerEntry
    -- | One entry per @SYM @ import: the interpreter declaration the linker
    --   bound to it, or 'Nothing' when the import names a type or an effect.
  , rtFallbacks :: V.Vector (Maybe Address)
    -- | The @GLOB@ table: one cell per top-level constant, and the status
    --   that says whether its initializer has run.
  , rtGlobalEntries :: V.Vector Global
  , rtGlobals :: V.Vector Address
  , rtGlobalStatus :: V.Vector (IORef GlobalStatus)
    -- | The @SPAN@ table: the source position of each instruction.  The
    --   machine moves the diagnostic position to it before executing the
    --   instruction, so an error a native raises names the call it came from
    --   exactly as the interpreter does.
  , rtSpans     :: V.Vector SpanEntry
    -- | The @FILE@ table's paths, resolved from the string table.
  , rtFiles     :: V.Vector (Maybe Text)
  }

-- | How an instruction loop stops.  The outermost frame answers the program;
--   a frame entered by 'runBlock' answers its host.
data Outcome
  = ExecTop Value
  | ExecHost Address

data GlobalStatus = GlobalUninit | GlobalInitializing | GlobalReady

-- ---------------------------------------------------------------------------
-- Entry
-- ---------------------------------------------------------------------------

runArchive :: EnvId -> Archive -> Interp Value
runArchive root arc = runArchiveWith False root V.empty arc

-- | 'runArchive' with the optional instruction trace of @--vm-trace@.  The
--   trace goes to standard error, so a program's own output is untouched; it
--   is off unless the flag was given, and an ordinary run stays silent.
runArchiveWith :: Bool -> EnvId -> V.Vector (Maybe Address) -> Archive -> Interp Value
runArchiveWith traced root fallbacks arc = do
  enums <- case [ reason | Left reason <- map snd decodedEnums ] of
    (reason : _) ->
      vmError ("the enum table entry cannot be read: " <> reason)
    [] -> pure (Map.fromList [ (n, d) | (n, Right d) <- decodedEnums ])
  registerEnumDefs (Map.elems enums)
  globalCells <- forM (arcGlobals arc) $ \_ -> alloc VBottom
  globalStatus <- forM (arcGlobals arc) $ \_ -> liftIO (newIORef GlobalUninit)
  let rt = runtime enums globalCells globalStatus
  forM_ [0 .. length (arcGlobals arc) - 1] (void . ensureGlobal rt)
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
        , frFrozen = False
        }
  exec rt [frame] >>= \case
    ExecTop value -> pure value
    ExecHost _ -> vmError "the entry block returned to a host that is not there"
  where
    strings = V.fromList (arcStrings arc)
    typeTexts = V.fromList (map typeText (arcTypes arc))
    decodedEnums =
      [ ( entryName, enumTableEntry strings typeTexts e )
      | e <- arcEnums arc
      , Just entryName <- [strings V.!? fromIntegral (enumName e)] ]
    runtime enums globalCells globalStatus = Runtime
      { rtRoot = root
      , rtTrace = traced
      , rtCode = V.fromList (arcInstructions arc)
      , rtBlocks = V.fromList (arcBlocks arc)
      , rtStrings = strings
      , rtConsts = V.fromList (arcConstants arc)
      , rtTypes = V.fromList
          [ fmap (attachEnums enums) (decodeTypeText (typeText t))
          | t <- arcTypes arc ]
      , rtTuples = V.fromList (map argTupleTypes (arcArgTuples arc))
      , rtNatives = V.fromList (arcNatives arc)
      , rtEffects = V.fromList
          [ (e, op) | e <- arcEffects arc, op <- effectOps e ]
      , rtEffectEntries = V.fromList (arcEffects arc)
      , rtHandlers = V.fromList (arcHandlers arc)
      , rtFallbacks = fallbacks
      , rtGlobalEntries = V.fromList (arcGlobals arc)
      , rtGlobals = V.fromList globalCells
      , rtGlobalStatus = V.fromList globalStatus
      , rtSpans = V.fromList (arcSpans arc)
      , rtFiles = V.fromList
          [ strings V.!? fromIntegral (filePath f)
          | f <- arcFiles arc ]
      }

-- | Run one constant's initializer, if it has not run yet.  A read of another
--   constant during initialization enters the same check, so a cycle is
--   reported instead of looping.
ensureGlobal :: Runtime -> Int -> Interp Address
ensureGlobal rt i
  | i < 0 || i >= V.length (rtGlobals rt) =
      vmError "a global index is out of range"
  | otherwise = do
      let ref = rtGlobalStatus rt V.! i
          cell = rtGlobals rt V.! i
          entry = rtGlobalEntries rt V.! i
      status <- liftIO (readIORef ref)
      case status of
        GlobalReady -> pure cell
        GlobalInitializing -> do
          name <- stringAt rt (globalName entry)
          rtError $ T.concat [
              "the constant `", name, "` is initialized through a cycle: ",
              "its initializer depends on itself, directly or through a pure function"
            ]
        GlobalUninit -> do
          liftIO (writeIORef ref GlobalInitializing)
          if globalInitBlock entry == noEntry
            then do
              liftIO (writeIORef ref GlobalReady)
              pure cell
            else do
              value <- runBlockWith rt False (fromIntegral (globalInitBlock entry)) [] []
              value' <- whnfShape value
              v <- readCell value'
              writeCell cell v
              liftIO (writeIORef ref GlobalReady)
              pure cell

-- | 'runBlock' with the captures of a compiled closure.  The frame's slots are
--   the arguments, then the captured cells, which is the layout @LOADCAP@
--   addresses.  The flag says whether the block is the code of a snapshot; a
--   host call ('runBlock') never is, while a frozen closure or a frozen
--   deferred call runs its block with it set.
runBlockWith :: Runtime -> Bool -> Int -> [Address] -> [Address] -> Interp Address
runBlockWith rt frozen blk args caps = do
  block <- blockAt rt blk
  unless (length args == fromIntegral (blockArity block)) $
    vmError "a thunk does not match the block's arity"
  unless (length caps == fromIntegral (blockFreeVars block)) $
    vmError "a closure does not match the block's captures"
  let frame = Frame
        { frBlock = blk
        , frPc = fromIntegral (blockCodeOffset block)
        , frSlots = IntMap.fromList
            (zip [0 ..] args <> zip [fromIntegral (blockArity block) ..] caps)
        , frStack = []
        , frRet = Just RetHost
        , frFrozen = frozen
        }
  exec rt [frame] >>= \case
    ExecHost result -> pure result
    ExecTop _ -> vmError "a thunk block returned to the program"

-- ---------------------------------------------------------------------------
-- The instruction loop
-- ---------------------------------------------------------------------------

-- | The dispatcher.  Every instruction used to pay for a monadic bind before
--   it did anything: @codeAt@, @setSpanAt@ and the trace hook are @Interp@
--   actions taken out of the transformer tower, and a bind there allocates a
--   closure and a state pair.  The instructions that cannot allocate, raise or
--   enter the interpreter -- a local load or store, a jump, a closure of a
--   block that captures nothing -- do not need any of that, so they run in
--   'fast' and re-enter the monad only when they reach one that does.  A
--   traced run keeps the old path so that the trace still lists every
--   instruction.
--
--   The loop carries the running frame's program counter and operand stack as
--   arguments of its own.  They used to live in the frame, so every
--   instruction copied a six-field record before it did anything; a frame now
--   gets those fields written only when it is suspended, which is what a call,
--   a return and a host entry do.  A frame in the rest of the stack therefore
--   always has both, and the running frame's own copy of them is stale.
exec :: Runtime -> [Frame] -> Interp Outcome
exec rt (fr : rest) = execAt rt (frPc fr) fr (frStack fr) rest
exec _ [] = vmError "the machine stopped with no frame"

-- | One instruction, with the running frame unpacked into @pc@ and @stack@.
execAt :: Runtime -> Int -> Frame -> [Item] -> [Frame] -> Interp Outcome
execAt rt = fast
  where
    fast pc fr stack rest
      | rtTrace rt = execSlow rt pc fr stack rest
      | pc < 0 || pc >= V.length code = execSlow rt pc fr stack rest
      | otherwise =
          let insn = code V.! pc
              ops = instrOperands insn
              pushItem item = fast (pc + 1) fr (item : stack) rest
          in case instrOpcode insn of
            OpNop -> fast (pc + 1) fr stack rest
            OpMatch -> fast (pc + 1) fr stack rest
            OpDup -> case stack of
              (item : _) -> pushItem item
              [] -> execSlow rt pc fr stack rest
            OpSwap -> case stack of
              (x : y : more) -> fast (pc + 1) fr (y : x : more) rest
              _ -> execSlow rt pc fr stack rest
            OpJump -> case ops of
              (target : _) ->
                fast (fromIntegral target) fr stack rest
              [] -> execSlow rt pc fr stack rest
            OpLoadLocal -> case ops of
              (slot : _) ->
                case IntMap.lookup (fromIntegral slot) (frSlots fr) of
                  Just a -> pushItem (IValue a)
                  Nothing -> execSlow rt pc fr stack rest
              [] -> execSlow rt pc fr stack rest
            OpStoreLocal -> case (ops, stack) of
              ((slot : _), IValue a : more) ->
                fast (pc + 1)
                     fr { frSlots = IntMap.insert (fromIntegral slot) a (frSlots fr) }
                     more
                     rest
              _ -> execSlow rt pc fr stack rest
            -- A capture sits after the arguments, so its slot is the block's
            -- arity plus the index the instruction names.  A depth the subset
            -- does not compile, or a block that is not there, is left to the
            -- slow path, which reports it exactly as before.
            OpLoadCap -> case ops of
              (0 : index : _) ->
                case rtBlocks rt V.!? frBlock fr of
                  Just block ->
                    case IntMap.lookup
                           (fromIntegral (blockArity block) + fromIntegral index)
                           (frSlots fr) of
                      Just a -> pushItem (IValue a)
                      Nothing -> execSlow rt pc fr stack rest
                  Nothing -> execSlow rt pc fr stack rest
              _ -> execSlow rt pc fr stack rest
            -- A closure that captures nothing is a block index or, for an
            -- imported function, the one interpreted binding the linker made,
            -- and both are already in the image: no cell is allocated.
            OpClosure -> case ops of
              (blk : 0 : _)
                | blk .&. 0x80000000 /= 0 ->
                    let i = fromIntegral (blk .&. 0x7fffffff)
                    in case rtFallbacks rt V.!? i of
                         Just (Just a) -> pushItem (IValue a)
                         _ -> execSlow rt pc fr stack rest
                | otherwise ->
                    let idx = fromIntegral blk
                    in case rtBlocks rt V.!? idx of
                         Just block | blockFreeVars block == 0 ->
                           pushItem (IBlock idx)
                         _ -> execSlow rt pc fr stack rest
              _ -> execSlow rt pc fr stack rest
            -- A call whose callee is a block and whose arguments are already
            -- addresses builds the callee's frame and enters it here.  The
            -- arity check, the boxing of a compiled callee and the
            -- over-application all belong to the evaluator, so they stay in
            -- the slow path.
            OpCall -> case ops of
              (argcW : contW : _)
                | not delayed
                , contW .&. 0x40000000 == 0
                , Just (args, more1) <- valuesOf (fromIntegral argcW) stack
                , (callee : more2) <- more1
                , Just (blk, caps) <- calleeOf callee
                , let cont = fromIntegral (clearBits contW)
                , Just calleeFrame <-
                    frameFor frozen blk caps args (Just (RetFrame cont))
                -> fast (frPc calleeFrame)
                        calleeFrame
                        []
                        (fr { frPc = cont, frStack = more2 } : rest)
              _ -> execSlow rt pc fr stack rest
            OpTailCall -> case ops of
              (argcW : _)
                | not delayed
                , Just (args, more1) <- valuesOf (fromIntegral argcW) stack
                , (callee : _) <- more1
                , Just (blk, caps) <- calleeOf callee
                , Just calleeFrame <- frameFor frozen blk caps args (frRet fr)
                -> fast (frPc calleeFrame) calleeFrame [] rest
              _ -> execSlow rt pc fr stack rest
            -- A return to the host or to a caller frame needs no monadic work
            -- either; the entry frame's result is forced, so that one is left
            -- to the slow path.
            OpReturn -> case stack of
              (IValue a : _) -> case frRet fr of
                Just RetHost -> pure (ExecHost a)
                Just (RetFrame back) -> case rest of
                  (caller : more) ->
                    fast back caller (IValue a : frStack caller) more
                  [] -> execSlow rt pc fr stack rest
                Nothing -> execSlow rt pc fr stack rest
              _ -> execSlow rt pc fr stack rest
            _ -> execSlow rt pc fr stack rest
      where
        code = rtCode rt
        delayed = instrFlags (code V.! pc) .&. 1 /= 0
        frozen = frFrozen fr

    calleeOf :: Item -> Maybe (Int, [Address])
    calleeOf (IBlock blk) = Just (blk, [])
    calleeOf (IClosure blk caps) = Just (blk, caps)
    calleeOf _ = Nothing

    valuesOf :: Int -> [Item] -> Maybe ([Address], [Item])
    valuesOf n items =
      let (taken, more) = splitAt n items
      in if length taken == n
           then case traverse itemValue taken of
                  Just as -> Just (reverse as, more)
                  Nothing -> Nothing
           else Nothing
      where
        itemValue (IValue a) = Just a
        itemValue _ = Nothing

    frameFor :: Bool -> Int -> [Address] -> [Address] -> Maybe Ret -> Maybe Frame
    frameFor frz blk caps args ret =
      case rtBlocks rt V.!? blk of
        Nothing -> Nothing
        Just block ->
          let arity = fromIntegral (blockArity block)
              free = fromIntegral (blockFreeVars block)
          in if length args == arity && length caps == free
               then Just Frame
                 { frBlock = blk
                 , frPc = fromIntegral (blockCodeOffset block)
                 , frSlots = IntMap.fromList
                     (zip [0 ..] args <> zip [arity ..] caps)
                 , frStack = []
                 , frRet = ret
                 , frFrozen = frz
                 }
               else Nothing

-- | The monadic form: every instruction, with its position set, its trace
--   line and the full set of operations.
execSlow :: Runtime -> Int -> Frame -> [Item] -> [Frame] -> Interp Outcome
execSlow rt pc fr stack rest = do
  insn <- codeAt rt pc
  setSpanAt rt pc
  when (rtTrace rt) $ traceInstruction pc insn
  let ops = instrOperands insn
      op i = ops !! i
      delayed = instrFlags insn .&. 1 /= 0
      lexical = instrFlags insn .&. 2 /= 0
      frozen = frFrozen fr
      advance fr' stack' = execAt rt (pc + 1) fr' stack' rest
      advanceTo target fr' stack' = execAt rt (fromIntegral target) fr' stack' rest
      -- The fused integer primitives.  'forceIntArg' is the native's own
      -- argument reader: same left-to-right forcing, same blackhole, same
      -- message.  The result is a fresh cell, exactly as `alloc` in the
      -- native body makes it.
      intPrim :: Text -> (Integer -> Integer -> Value) -> Interp Outcome
      intPrim name f = do
        (args, stack') <- popValuesAt rt 2 fr stack
        case args of
          [a, b] -> do
            x <- forceIntArg name a
            y <- forceIntArg name b
            result <- alloc (f x y)
            advance fr (IValue result : stack')
          _ -> vmError "an integer instruction popped the wrong number of arguments"
  case instrOpcode insn of
    OpNop -> advance fr stack

    OpConst -> do
      v <- constantAt rt (op 0)
      advance fr (IValue v : stack)

    OpLoadCap -> do
      let depth = op 0
          index = op 1
      if depth /= 0
        then vmError "a capture depth above zero is outside the compiled subset"
        else do
          block <- blockAt rt (frBlock fr)
          let slot = fromIntegral (blockArity block) + fromIntegral index
          case IntMap.lookup slot (frSlots fr) of
            Just a -> advance fr (IValue a : stack)
            Nothing -> vmError "LOADCAP read a capture that has no value"

    OpLoadLocal ->
      case IntMap.lookup (fromIntegral (op 0)) (frSlots fr) of
        Just a -> advance fr (IValue a : stack)
        Nothing -> vmError "LOADLOCAL read a slot that has no value"

    OpStoreLocal -> do
      (a, stack') <- popValueAt rt fr stack
      advance fr { frSlots = IntMap.insert (fromIntegral (op 0)) a (frSlots fr) } stack'

    OpPop -> do
      (a, stack') <- popValueAt rt fr stack
      -- A statement is evaluated to weak head normal form in the interpreter
      -- (S-Expr).  Dropping the value unforced would lose the effect of a
      -- delayed call that the statement was written for, and the two engines
      -- would print different things.
      _ <- whnfShape a
      advance fr stack'

    OpDup -> case stack of
      (item : _) -> advance fr (item : stack)
      [] -> vmError "DUP on an empty stack"

    OpSwap -> case stack of
      (x : y : more) -> advance fr (y : x : more)
      _ -> vmError "SWAP needs two operands"

    OpJump -> advanceTo (op 0) fr stack

    OpJumpIf -> do
      (a, stack') <- popValueAt rt fr stack
      forceBoolean a >>= \case
        True -> advanceTo (op 0) fr stack'
        False -> advance fr stack'

    OpJumpIfNot -> do
      (a, stack') <- popValueAt rt fr stack
      forceBoolean a >>= \case
        True -> advance fr stack'
        False -> advanceTo (op 0) fr stack'

    OpClosure -> do
      let blk = op 0
          n = fromIntegral (op 1)
      (captures, stack') <- popValuesAt rt n fr stack
      if blk .&. 0x80000000 /= 0
        then do
          when (n /= 0) $
            vmError "an imported closure cannot carry captures"
          let i = fromIntegral (blk .&. 0x7fffffff)
          case rtFallbacks rt V.!? i of
            Just (Just a) -> advance fr (IValue a : stack')
            Just Nothing -> vmError "the imported block is not a function"
            Nothing -> vmError "an import index is out of range"
        else do
          let idx = fromIntegral blk
          block <- blockAt rt idx
          unless (n == fromIntegral (blockFreeVars block)) $
            vmError "a closure does not match the block's captures"
          if n == 0
            then advance fr (IBlock idx : stack')
            else advance fr (IClosure idx captures : stack')

    OpCall -> do
      let argc = fromIntegral (op 0)
          cont = fromIntegral (clearBits (op 1))
      when (op 1 .&. 0x40000000 /= 0) $
        vmError "a computed continuation is outside the compiled subset"
      (args, stack1) <- popValuesAt rt argc fr stack
      (callee, stack2) <- popItemAt stack1
      if delayed
        then do
          cell <- deferCall rt frozen callee args
          execAt rt cont fr (IValue cell : stack2) rest
        else case callee of
          IBlock blk ->
            enterBlockCall rt frozen blk [] args argc cont fr stack2 rest
          IClosure blk caps ->
            enterBlockCall rt frozen blk caps args argc cont fr stack2 rest
          IValue fun -> do
            result <- inFrozenIf frozen (foldM applyValue fun args)
            execAt rt cont fr (IValue result : stack2) rest

    OpTailCall -> do
      let argc = fromIntegral (op 0)
      (args, stack1) <- popValuesAt rt argc fr stack
      (callee, _stack2) <- popItemAt stack1
      if delayed
        then do
          cell <- deferCall rt frozen callee args
          retire rt rest cell (frRet fr)
        else case callee of
          IBlock blk -> leaveBlockCall rt frozen blk [] args argc (frRet fr) rest
          IClosure blk caps ->
            leaveBlockCall rt frozen blk caps args argc (frRet fr) rest
          IValue fun -> do
            result <- inFrozenIf frozen (foldM applyValue fun args)
            retire rt rest result (frRet fr)

    OpReturn -> do
      (result, _) <- popValueAt rt fr stack
      retire rt rest result (frRet fr)

    OpNative -> do
      let argc = fromIntegral (op 1)
      (args, stack') <- popValuesAt rt argc fr stack
      if delayed
        then do
          fun <- nativeAt rt (op 0)
          cell <- deferApplyValue frozen fun args
          execAt rt (pc + 1) fr (IValue cell : stack') rest
        else do
          fun <- nativeAt rt (op 0)
          result <- inFrozenIf frozen (foldM applyValue fun args)
          execAt rt (pc + 1) fr (IValue result : stack') rest

    -- One step where @NATIVE@ does a root lookup, allocates a partial
    -- application and then runs it.  The instruction is only emitted for a
    -- saturated, non-delayed call, so there is no partial cell and no deferred
    -- value for a program to observe.
    OpIntAdd -> intPrim "+" (\x y -> VInt (x + y))
    OpIntSub -> intPrim "-" (\x y -> VInt (x - y))
    OpIntMul -> intPrim "*" (\x y -> VInt (x * y))
    OpIntEq -> intPrim "==" (\x y -> VBoolean (x == y))
    OpIntNeq -> intPrim "!=" (\x y -> VBoolean (x /= y))
    OpIntLt -> intPrim "<" (\x y -> VBoolean (x < y))
    OpIntGt -> intPrim ">" (\x y -> VBoolean (x > y))
    OpIntLe -> intPrim "<=" (\x y -> VBoolean (x <= y))
    OpIntGe -> intPrim ">=" (\x y -> VBoolean (x >= y))

    OpFresh -> do
      -- A fresh cell in front of the value: the interpreter makes one per
      -- @val@ binding, and `===` sees the cell, not the value inside it.
      (a, stack') <- popValueAt rt fr stack
      cell <- alloc (VIndirect a)
      advance fr (IValue cell : stack')

    OpFreshVar -> do
      -- A `var` binding: the cell the interpreter allocates for it is the one
      -- the binding's box names, and creating it is the event the interpreter
      -- counts.  The slot keeps the box, so an assignment can give the binding
      -- a new cell without moving the binding.  A record pattern binds a name
      -- to a cell that already exists, and the interpreter counts no creation
      -- there, so its box carries the quiet flag.
      (a, stack') <- popValueAt rt fr stack
      if frozen
        then do
          -- A frozen block's `var` statement is a `val` in the interpreter:
          -- there is no box to assign through and no `EvCreate`, and a read
          -- finds a plain cell, which is why it logs nothing.  A `let`
          -- pattern is not rewritten by `freeze`, so its name keeps the
          -- mutable binding and the quiet box.
          if instrFlags insn .&. 2 == 0
            then do
              cell <- alloc (VIndirect a)
              advance fr (IValue cell : stack')
            else do
              box <- alloc (VVarBox a Nothing)
              advance fr (IValue box : stack')
        else do
          box <- alloc (VVarBox a Nothing)
          when (instrFlags insn .&. 2 == 0) $ logEvent EvCreate
          advance fr (IValue box : stack')

    OpLoadVar -> do
      cell <- bindingBox "LOADVAR" (frSlots fr) (op 0)
      item <- readMutable cell
      advance fr (item : stack)

    OpLoadCapVar -> do
      cell <- captureBox "LOADCAPVAR" rt fr (op 0) (op 1)
      item <- readMutable cell
      advance fr (item : stack)

    OpStoreVar -> do
      (a, stack') <- popValueAt rt fr stack
      box <- bindingBox "STOREVAR" (frSlots fr) (op 0)
      if frozen
        then discardStore a
        else do
          setBoxTarget box a
          logEvent EvRebind
      advance fr stack'

    OpStoreCapVar -> do
      (a, stack') <- popValueAt rt fr stack
      box <- captureBox "STORECAPVAR" rt fr (op 0) (op 1)
      if frozen
        then discardStore a
        else do
          setBoxTarget box a
          logEvent EvRebind
      advance fr stack'

    OpForkVar -> do
      cell <- bindingBox "FORKVAR" (frSlots fr) (op 0)
      item <- readFork cell
      advance fr (item : stack)

    OpForkCapVar -> do
      cell <- captureBox "FORKCAPVAR" rt fr (op 0) (op 1)
      item <- readFork cell
      advance fr (item : stack)

    OpSelfClosure -> do
      -- The recursive binding's own cell is allocated before the block, so the
      -- block can capture it: a self-reference then reads the very cell the
      -- binding names, as the interpreter's recursive `let` does.  The cell is
      -- filled in immediately, so no reader can see the placeholder.
      let blk = fromIntegral (op 0)
          n = fromIntegral (op 1)
          self = fromIntegral (op 2)
          deferred = instrFlags insn .&. 2 /= 0
      (captures, stack') <- popValuesAt rt n fr stack
      cell <- alloc VBottom
      -- @n@ is the number of captures besides the self cell; the block's
      -- capture vector is the popped ones with the cell inserted where it
      -- reads its own name.
      let caps = take self captures <> [cell] <> drop self captures
      case deferred of
        -- A recursive `val` that is not a lambda: the cell holds the delayed
        -- call of a zero-argument block, so the first force runs the
        -- right-hand side and a self-read inside it reaches the cell that is
        -- still being forced -- the interpreter's blackhole.
        True -> do
          thunk <- deferBlockCall rt frozen blk caps []
          writeCell cell (VIndirect thunk)
        False -> do
          closure <- mkBlockClosure rt frozen blk caps []
          writeCell cell (VIndirect closure)
      advance fr (IValue cell : stack')

    OpNativeValue -> do
      -- A native used as a value is the root binding the interpreter made
      -- for its name, so every mention is the same cell and `===` sees what
      -- an interpreted run sees.  Nothing is applied here.
      fun <- nativeAt rt (op 0)
      advance fr (IValue fun : stack)

    OpTypeApp -> do
      reps <- tupleAt rt (op 0)
      (callee, stack') <- popValueAt rt fr stack
      value <- alloc (VTypeApp callee reps)
      execAt rt (pc + 1) fr (IValue value : stack') rest

    OpOperationValue -> do
      let entry = op 0
      name <- operationNameAt rt entry
      -- A name written inside a handler is that handler's own binding, made in
      -- an environment of its own.  Any other name is looked up where the
      -- interpreter looks it up: the program's environment chain, which a
      -- handler's environment is not a part of.  The machine reads the name
      -- and lets the interpreter's lookup decide, so a built-in operation is
      -- the root binding and an ambiguity on the handler stack is reported
      -- exactly as an interpreted run reports it.
      env <- if lexical then currentEnv else pure (rtRoot rt)
      (_, _, value) <- findBindingEnv env name
      advance fr (IValue value : stack)

    OpFreeze -> do
      if instrFlags insn .&. 2 /= 0
        then do
          -- The eager form: the interpreter builds the value where the `imm`
          -- stands and snapshots what it built, so the snapshot log is per
          -- copied `var` field and the right-hand side's own reads happened
          -- in the live frame.  The value may be reached through the
          -- forwarding cell a `val` binding keeps.
          (a, stack') <- popValueAt rt fr stack
          a' <- withFreshFreezeMemo (freezeArgument a)
          advance fr (IValue a' : stack')
        else do
          -- The lazy form: freeze the captured cells exactly as `snapshotEnv`
          -- does -- one table for the whole copy, a mutable binding's box
          -- counted and replaced by the frozen cell it names -- then make the
          -- deferred call that runs the block in a frozen frame.
          let blk = fromIntegral (op 0)
              n = fromIntegral (op 1)
          (captures, stack') <- popValuesAt rt n fr stack
          caps <- withFreshFreezeMemo (mapM freezeCapture captures)
          cell <- deferBlockCall rt True blk caps []
          advance fr (IValue cell : stack')

    OpLoadGlobal -> do
      let ref = op 0
      if ref .&. 0x80000000 /= 0
        then do
          let i = fromIntegral (ref .&. 0x7fffffff)
          case rtFallbacks rt V.!? i of
            Just (Just a) -> advance fr (IValue a : stack)
            Just Nothing -> vmError "the imported constant is not a value"
            Nothing -> vmError "an import index is out of range"
        else do
          cell <- ensureGlobal rt (fromIntegral ref)
          advance fr (IValue cell : stack)

    OpStoreGlobal ->
      vmError "STOREGLOBAL is not allowed: module constants are immutable"

    OpPerform -> do
      let argc = fromIntegral (op 1)
      (args, stack') <- popValuesAt rt argc fr stack
      if delayed
        then do
          fun <- operationAt rt (op 0)
          cell <- deferApplyValue frozen fun args
          execAt rt (pc + 1) fr (IValue cell : stack') rest
        else do
          fun <- operationAt rt (op 0)
          result <- inFrozenIf frozen (foldM applyValue fun args)
          execAt rt (pc + 1) fr (IValue result : stack') rest

    OpHandle -> do
      let bodyBlk = fromIntegral (op 1)
          cont = fromIntegral (op 2)
      h <- handlerAt rt (op 0)
      effect <- effectEntryAt rt (handlerEffect h)
      effName <- effectNameAt rt effect
      -- The captures are cells of the frame that installs the handler, in the
      -- same order for the body, every clause and the then block.  The
      -- schema's address of a frame slot is the slot index at depth zero.
      caps <- mapM (captureOf fr) (handlerCaptures h)
      clauseDefs <- mapM (clauseOf rt effect) (handlerClauses h)
      let thenBlk = fromIntegral (handlerThen h)
          -- The frame the handler is installed over: an aborting clause
          -- restores exactly this stack, dropping the handler and anything
          -- installed inside its body.  It is read when the handler runs,
          -- because a deferred handler installs over the stack it is forced
          -- under, exactly as the interpreter's thunk does.
          eff = ECons effName []
          runHandler handlerFrozen cs = do
            kstack0 <- getHandlerStack
            snapshot <- currentCleanupIds
            handlerId <- freshHandlerId
            -- The body and the clauses run with the handler's operations bound
            -- around the environment the handler was installed in, exactly as
            -- the interpreter's `opsEnv` does.  A name evaluated there then
            -- finds this handler's operation instead of searching the whole
            -- stack, which is what an operation used as a value resolves.
            outer <- currentEnv
            opsEnv <- newEnv Env { bindings = Map.empty, parent = Just outer, fieldCache = Nothing }
            forM_ clauseDefs $ \(name, arity, _, _) -> do
              a <- makeEffectClosure opsEnv arity eff name
              void $ modifyEnv opsEnv $ \e ->
                e { bindings = Map.insert name (Val, a) e.bindings }
            callCC $ \finish -> do
              let finishWithThen value = do
                    setHandlerStack kstack0
                    _ <- unwindToIds snapshot
                    -- `then` runs after the handler is gone, so it must not
                    -- see the operations this handler was providing.
                    setCurrentEnv outer
                    addr <- runBlockWith rt handlerFrozen thenBlk [value] cs
                    addr' <- whnfShape addr
                    finish addr'
                  runClause arity blk resumes args k = do
                    unless (length args == arity) $
                      vmError
                        "a handler clause does not match the operation's arity"
                    -- A clause that mentions `resume` takes the continuation
                    -- as its last parameter; the value is the shared one-shot
                    -- continuation, so both engines check the same set.
                    env <- currentEnv
                    (contId, extra) <- if resumes
                      then do
                        (cid, addr) <- makeResumeCont handlerId opsEnv env k
                        pure (Just cid, [addr])
                      else pure (Nothing, [])
                    setCurrentEnv opsEnv
                    addr <- runBlockWith rt handlerFrozen blk (args <> extra) cs
                    addr' <- whnfShape addr
                    -- A clause returns into the environment of the operation
                    -- call site, as `makeClause` does before it finishes.
                    setCurrentEnv env
                    case contId of
                      -- The clause did not take its `resume` branch, so its
                      -- return is the one resumption with the clause's value.
                      -- The handled computation continues in the environment
                      -- of the operation call site, where the procedure that
                      -- contained the call was running.
                      Just cid -> finishResume cid env addr' k
                      -- Without `resume`, reaching the end aborts the handled
                      -- block: the value runs `then` and the body is never
                      -- continued.
                      Nothing -> finishWithThen addr'
                  handler = HandlerFrame
                    { hId = handlerId
                    , hEffect = eff
                    , hClauses = Map.fromList
                        [ (name, runClause arity blk resumes)
                        | (name, arity, blk, resumes) <- clauseDefs ]
                    , hArities = Map.fromList
                        [ (name, arity) | (name, arity, _, _) <- clauseDefs ]
                    , hThen = finishWithThen
                    }
              setHandlerStack (handler : kstack0)
              -- The body is forced while the handler is installed, so a thunk
              -- that escapes it cannot perform its effects after the handler
              -- is gone.  Its names are the handler's operations over the
              -- environment the handler was installed in.
              setCurrentEnv opsEnv
              bodyAddr <- runBlockWith rt handlerFrozen bodyBlk [] cs
              bodyAddr' <- whnfShape bodyAddr
              _ <- finishWithThen bodyAddr'
              pure bodyAddr'
      result <- if delayed
        then do
          -- A handler installed from a delayed position is a thunk in the
          -- interpreter, and a snapshot of that thunk freezes the handler's
          -- captures and makes the body run the frozen rules.  The copy
          -- therefore carries the frozen bit itself instead of reusing the
          -- action, which is what @deferApply@ does for a native.
          sp <- currentSpan
          let copy = do
                caps' <- mapM freezeArgument caps
                pure (Defer (runHandler True caps') copy sp)
          cell <- alloc (VDefer (Defer (runHandler frozen caps) copy sp))
          pure cell
        else runHandler frozen caps
      execAt rt cont fr (IValue result : stack) rest

    OpArray -> do
      let n = fromIntegral (op 0)
      (elements, stack') <- popValuesAt rt n fr stack
      a <- alloc (vArrayValue elements)
      advance fr (IValue a : stack')

    -- The components are popped right then left, so the value pairs them in
    -- the order the source wrote them.
    OpPair -> do
      (right, stack1) <- popValueAt rt fr stack
      (left, stack2) <- popValueAt rt fr stack1
      a <- alloc (VPair left right)
      advance fr (IValue a : stack2)

    -- A record literal or an enum case: the fields are already cells, so the
    -- instruction only builds the value the constructor constant describes.
    -- A record opens the environment its @TYPE@ entry lays out, with the
    -- names and mutabilities in the canonical sorted order the fields were
    -- pushed in; an enum carries its case name and the mutability of each
    -- field, exactly as the interpreter's constructor value does.
    OpConstruct -> do
      let fields = fromIntegral (op 1)
      (values, stack') <- popValuesAt rt fields fr stack
      layout <- layoutAt rt (op 0)
      case layout of
        CtorRecord props -> do
          -- `freeze` rewrites a record literal's `var` fields to `val`, so a
          -- literal built by frozen code creates nothing, and a read of a
          -- field is not counted.  A literal built by ordinary code keeps the
          -- mutabilities the source wrote, and one `EvCreate` per literal.
          let mutOf p = if frozen then freezeMutability (trpMut p) else trpMut p
          eid <- newEnv Env
            { bindings = Map.fromList
                [ (trpName p, (mutOf p, a)) | (p, a) <- zip props values ]
            , parent = Nothing
            -- The cache is the name order `Map.elems` produces, which the
            -- layout need not share, so the first compiled read builds it.
            , fieldCache = Nothing
            }
          when (not frozen && any ((== Var) . trpMut) props) $ logEvent EvCreate
          a <- alloc (VRecord eid)
          advance fr (IValue a : stack')
        CtorEnum name muts -> do
          -- A constructor is a native whose code `freeze` cannot rewrite: the
          -- fields keep the mutability the declaration gives them, even in
          -- frozen code.  (The interpreter's constructor allocates nothing,
          -- so this is the same value in both frames; a `var` field a frozen
          -- value still holds is why the type of a frozen value keeps the
          -- field's cell.)
          when (length muts /= fields) $
            vmError "an enum case does not match its layout"
          fields' <- mkEnumFields muts values
          a <- alloc (VEnum name fields')
          inFrozenIf frozen (checkFrozenEnum a)
          advance fr (IValue a : stack')

    -- A field read: the receiver is forced to weak head normal form, then the
    -- field's cell is handed on unforced, exactly as the interpreter's
    -- @PropAccess@ does.  The operands are the canonical sorted index, which
    -- is also the order of the environment's map, and the field's mutability:
    -- reading a `var` field logs the interpreter's @EvRead@, while a `let`
    -- pattern reading a field logs nothing and passes 0.
    OpFieldGet -> do
      let index = fromIntegral (op 0)
      (receiver, stack') <- popValueAt rt fr stack
      v <- whnfShape receiver >>= readCell
      case v of
        VRecord eid -> do
          fields <- recordFields eid
          case fields V.!? index of
            Just (fieldMut, a)
              | instrFlags insn .&. 2 /= 0 && fieldMut == Var -> do
                  env <- getEnv eid
                  case drop index (Map.keys env.bindings) of
                    (fieldName : _) -> do
                      box <- alloc (VVarBox a (Just (eid, fieldName)))
                      advance fr (IValue box : stack')
                    [] -> vmError "FIELDGET read a field the record does not have"
              | otherwise -> do
                  -- The read is counted where the interpreter counts it: after
                  -- the receiver is forced and the field is found, and only
                  -- when the field the record holds right now is `var`.  The
                  -- operand says whether the source read is one that may count
                  -- at all; a frozen copy turned the field into a `val`, and the
                  -- interpreter's read is not counted then, so the value's own
                  -- mutability decides.
                  when (op 1 /= 0 && fieldMut == Var) $ logEvent EvRead
                  advance fr (IValue a : stack')
            Nothing -> vmError "FIELDGET read a field the record does not have"
        _ -> vmError "FIELDGET read a field of a value that is not a record"

    -- @r@a@b := e@.  The operands are the path length and whether the base
    -- name is mutable; the stack carries the receiver, the base name and the
    -- path as string cells, and the right-hand side as a block.  The walk is
    -- the interpreter's: every record is forced, an intermediate `var` field
    -- is a read, and the assigned field must be `var`.
    OpFieldSet -> do
      let n = fromIntegral (op 0)
          baseVar = op 1 /= 0
      (callee, stack1) <- popItemAt stack
      (pathCells, stack2) <- popValuesAt rt n fr stack1
      (baseCell, stack3) <- popValueAt rt fr stack2
      (recv, stack4) <- popValueAt rt fr stack3
      base <- textOfCell baseCell
      path <- mapM textOfCell pathCells
      let lhs = T.concat (base : map ("@" <>) path)
      -- The receiver is the binding's cell: an immutable binding's slot holds
      -- its value, a mutable one's holds its box.  Naming the record counts
      -- one read exactly when that cell is a box -- the interpreter's
      -- @rebindPath@ does the same with the binding's mutability -- and the
      -- read belongs to the statement.  A snapshot drops the statement
      -- altogether, so it does not count that read; it only runs the
      -- right-hand side in a frozen frame and forgets the result.
      v <- readCell recv
      let (target, boxed) = case v of
            VVarBox t _ | baseVar -> (t, True)
            _ -> (recv, False)
      when (boxed && not frozen) $ logEvent EvRead
      let argFor outer =
            if boxed then alloc (VVarBox outer Nothing) else pure outer
      if frozen
        then do
          -- An assignment in a snapshot is the interpreter's frozen
          -- `Expr (freeze t)`: the path is not walked, the field is not
          -- written, and the right-hand side is evaluated in the frozen frame
          -- and dropped.  The base keeps the value it had, so the block gets
          -- the receiver itself rather than a copy of the spine.
          arg <- argFor target
          cell <- deferCall rt True callee [arg]
          _ <- whnfShape cell
          advance fr stack4
        else do
          levels <- walkPath lhs base target path
          case reverse levels of
            [] -> rtError "internal error: an assignment path is empty"
            (targetEnv, targetField, targetMut, _) : _ -> do
              when (targetMut /= Var) $
                rtError $ T.concat [
                    "cannot assign to `", lhs, "`: the field `", targetField,
                    "` is bound with `", T.pack (show targetMut), "`, not `var`"
                  ]
              -- The new cell is built before the write, over the spine as it
              -- was: the right-hand side reads the old values through the
              -- copies.
              outer <- buildSpine Nothing (reverse levels)
              arg <- argFor outer
              cell <- deferCall rt False callee [arg]
              _ <- modifyEnv targetEnv $ \env ->
                env {bindings = Map.insert targetField (Var, cell) env.bindings}
              logEvent EvRebind
              -- An assignment is a statement: its value is dropped unforced,
              -- as the interpreter's rebind is, so a right-hand side that
              -- nothing forces never runs.
              advance fr stack4

    -- Forcing the top is what a `match` does to its subject before it looks
    -- at any clause: the interpreter normalises the subject where the match
    -- stands, so the cell is forced once even when the accepting clause is a
    -- wildcard that inspects nothing.
    OpForce -> do
      (a, stack') <- popValueAt rt fr stack
      a' <- whnfShape a
      advance fr (IValue a' : stack')

    -- The pattern id of the clause whose tests follow.  The checker proves a
    -- match total, so the machine has no failure path for the id to describe;
    -- it is carried so the disassembler can name the clause beside its tests.
    OpMatch -> advance fr stack

    -- A clause's tests jump to its failure label instead of allocating a
    -- Boolean, so a subject is compared where it stands.  CASE fixes both the
    -- constructor and its arity, exactly as the interpreter's pattern does;
    -- TESTCONST compares a literal by the constant's own kind.
    OpCase -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      name <- caseNameAt rt (op 0)
      case v of
        VEnum n fs
          | n == name && length fs == fromIntegral (op 1) -> advance fr stack'
        _ -> advanceTo (op 2) fr stack'

    OpTestConst -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      wanted <- constantOf rt (op 0)
      fits <- literalFits rt wanted v
      if fits then advance fr stack' else advanceTo (op 1) fr stack'

    -- A field of a case and a component of a pair are cells: the nested
    -- pattern tests the cell itself, so the receiver is forced and the cell
    -- handed on unforced, as FIELDGET does for a record.
    OpCaseField -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      case v of
        VEnum _ fs -> case drop (fromIntegral (op 0)) fs of
          ((_, a) : _) -> do
            -- A `var` field entry is the field's box cell; the generated
            -- pattern keeps it for a binder or reads it with LOADVAR before
            -- inspecting the target.  No read is counted here.
            advance fr (IValue a : stack')
          [] -> vmError "CASEFIELD read a field the case does not have"
        _ -> vmError "CASEFIELD read a field of a value that is not an enum"

    OpPairGet -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      case v of
        VPair l r ->
          advance fr (IValue (if op 0 == 0 then l else r) : stack')
        _ -> vmError "PAIRGET read a component of a value that is not a pair"

    -- An array pattern: the length test, then the elements and the tail.  A
    -- pattern with a tail accepts at least as many elements as it names and
    -- slices the remainder out, exactly as the interpreter does; the payload
    -- of an array is immutable, so the slice shares the cells.
    OpArrayTest -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      let n = fromIntegral (op 0)
          hasTail = op 1 /= 0
      case v of
        VArray xs
          | (hasTail && V.length xs >= n)
              || (not hasTail && V.length xs == n) -> advance fr stack'
        _ -> advanceTo (op 2) fr stack'

    OpArrayField -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      case v of
        VArray xs -> case xs V.!? fromIntegral (op 0) of
          Just a -> advance fr (IValue a : stack')
          Nothing -> vmError "ARRAYFIELD read an element the array does not have"
        _ -> vmError "ARRAYFIELD read an element of a value that is not an array"

    OpArrayRest -> do
      (subject, stack') <- popValueAt rt fr stack
      v <- whnfShape subject >>= readCell
      case v of
        VArray xs -> do
          a <- alloc (VArray (V.drop (fromIntegral (op 0)) xs))
          advance fr (IValue a : stack')
        _ -> vmError "ARRAYREST read the rest of a value that is not an array"

    other -> vmError ("the compiled subset does not run " <> opcodeName other)

-- | A call in a delayed position.  The callee and its arguments are already
--   on hand; the cell runs the call when something forces it, and memoises
--   the result exactly like a thunk.  A snapshot copies the cell -- the callee
--   and every argument are frozen -- so the copy runs the call on its own, as
--   the interpreter's copy of a thunk does.
deferCall :: Runtime -> Bool -> Item -> [Address] -> Interp Address
deferCall rt frozen callee args = case callee of
  IBlock blk -> deferBlockCall rt frozen blk [] args
  IClosure blk caps -> deferBlockCall rt frozen blk caps args
  IValue fun -> deferApplyValue frozen fun args

-- | The delayed form of a compiled call.  A full argument list runs the block
--   when forced; a shorter or longer one builds the closure then and applies
--   what it received.  The captures are part of the delayed computation, so a
--   snapshot freezes them as well as the arguments and runs the copy on the
--   copies: a captured deferred cell is then a new cell per reader, exactly as
--   the interpreter's copied environment is.
deferBlockCall :: Runtime -> Bool -> Int -> [Address] -> [Address] -> Interp Address
deferBlockCall rt frozen blk caps args = do
  -- The cell remembers the call's position, so a failure raised when the
  -- value is forced names the call, not whatever instruction happened to
  -- force it.
  sp <- currentSpan
  block <- blockAt rt blk
  let arity = fromIntegral (blockArity block)
      run frz as cs
        | length as == arity = atSpan sp (runBlockWith rt frz blk as cs)
        | otherwise = atSpan sp $ do
            cell <- mkBlockClosure rt frz blk cs []
            foldM applyValue cell as
      -- A snapshot copies the delayed call: the arguments and the captures are
      -- frozen, and the copy runs with the frozen bit, as the interpreter's
      -- copy of a thunk runs the frozen expression.  The interpreter freezes a
      -- thunk's environment with @snapshotEnv False@, so a mutable capture is
      -- copied without counting an @EvSnapRead@; only a closure's captures
      -- count one.
      copy = do
        as <- mapM freezeArgument args
        cs <- mapM freezeArgument caps
        pure (Defer (run True as cs) copy sp)
  alloc (VDefer (Defer (run frozen args caps) copy sp))

-- | The same for a callee the machine holds as an address: a native, an
--   operation, or a closure the linker bound across the boundary.
deferApplyValue :: Bool -> Address -> [Address] -> Interp Address
deferApplyValue frozen fun args = do
  sp <- currentSpan
  deferApply frozen (fun : args) $ \case
    f : rest -> atSpan sp (foldM applyValue f rest)
    [] -> vmError "a deferred call lost its callee"

-- | Build the frame for a compiled block.  The argument count is the block's
--   arity; a disagreement means the generator and the block table do not
--   describe the same function.  The captures fill the slots after the
--   arguments, which is the layout @LOADCAP@ addresses.
newFrame :: Runtime -> Bool -> Int -> [Address] -> [Address] -> Maybe Ret -> Interp Frame
newFrame rt frozen blk args caps ret = do
  block <- blockAt rt blk
  let arity = fromIntegral (blockArity block)
  unless (length args == arity) $
    vmError "a call does not match the block's arity"
  unless (length caps == fromIntegral (blockFreeVars block)) $
    vmError "a closure does not match the block's captures"
  pure Frame
    { frBlock = blk
    , frPc = fromIntegral (blockCodeOffset block)
    , frSlots = IntMap.fromList
        (zip [0 ..] args <> zip [arity ..] caps)
    , frStack = []
    , frRet = ret
    , frFrozen = frozen
    }

-- | Box a compiled callee that is leaving the operand stack.  Captures and
--   the arguments of a partial application are addresses, so a snapshot can
--   freeze them, exactly as it freezes the arguments of a native partial.
mkBlockClosure :: Runtime -> Bool -> Int -> [Address] -> [Address] -> Interp Address
mkBlockClosure rt frozen blk caps args = do
  block <- blockAt rt blk
  name <- stringAt rt (blockName block)
  alloc (VBlockClosure BlockClosure
    { bcName = name
    , bcArity = fromIntegral (blockArity block)
    , bcArgs = args
    , bcCaps = caps
    , bcFrozen = frozen
    , bcRun = \frz allArgs caps' -> runBlockWith rt frz blk allArgs caps'
    })

-- | Enter a compiled callee in a non-tail position.  Filling its arity runs
--   the block; fewer arguments build a partial value, which is what the
--   interpreter's curried application leaves behind.
enterBlockCall ::
     Runtime -> Bool -> Int -> [Address] -> [Address] -> Int -> Int -> Frame
  -> [Item] -> [Frame] -> Interp Outcome
enterBlockCall rt frozen blk caps args argc cont caller callerStack rest = do
  block <- blockAt rt blk
  let arity = fromIntegral (blockArity block)
  if argc == arity
    then do
      calleeFrame <- newFrame rt frozen blk args caps (Just (RetFrame cont))
      execAt rt (frPc calleeFrame)
                calleeFrame
                []
                (caller { frPc = cont, frStack = callerStack } : rest)
    else if argc < arity
      then do
        cell <- mkBlockClosure rt frozen blk caps args
        execAt rt cont caller (IValue cell : callerStack) rest
      else do
        -- Over-application: the block returns a function value, and the
        -- arguments beyond its arity are applied to that value, one at a time,
        -- as the interpreter's curried application does.
        cell <- mkBlockClosure rt frozen blk caps []
        result <- inFrozenIf frozen (foldM applyValue cell args)
        execAt rt cont caller (IValue result : callerStack) rest

-- | The tail position: the callee replaces the current frame, so a self tail
--   call does not grow the stack.  A partial has no call to make and is the
--   result.
leaveBlockCall ::
     Runtime -> Bool -> Int -> [Address] -> [Address] -> Int -> Maybe Ret
  -> [Frame] -> Interp Outcome
leaveBlockCall rt frozen blk caps args argc ret rest = do
  block <- blockAt rt blk
  let arity = fromIntegral (blockArity block)
  if argc == arity
    then do
      calleeFrame <- newFrame rt frozen blk args caps ret
      execAt rt (frPc calleeFrame) calleeFrame [] rest
    else if argc < arity
      then do
        cell <- mkBlockClosure rt frozen blk caps args
        retire rt rest cell ret
      else do
        cell <- mkBlockClosure rt frozen blk caps []
        result <- inFrozenIf frozen (foldM applyValue cell args)
        retire rt rest result ret

-- | Leave a frame with a result.  A host frame answers 'runBlock'; a caller
--   frame resumes at its continuation.  The outermost frame's result is the
--   program's; it is brought to weak head normal form and read the way
--   'runEntry' does, even though the harness then discards it.
retire :: Runtime -> [Frame] -> Address -> Maybe Ret -> Interp Outcome
retire _ _ result (Just RetHost) = pure (ExecHost result)
retire rt (caller : rest) result (Just (RetFrame pc)) =
  execAt rt pc caller (IValue result : frStack caller) rest
retire _ [] _ (Just (RetFrame _)) = vmError "RETURN found no caller frame"
retire _ [] result Nothing = ExecTop <$> (whnfShape result >>= readCell)
retire _ (_ : _) _ Nothing = vmError "RETURN found a frame with no return target"

-- ---------------------------------------------------------------------------
-- Operands
-- ---------------------------------------------------------------------------

popItemAt :: [Item] -> Interp (Item, [Item])
popItemAt stack = case stack of
  (item : more) -> pure (item, more)
  [] -> vmError "the operand stack is empty"

popValueAt :: Runtime -> Frame -> [Item] -> Interp (Address, [Item])
popValueAt rt fr stack = do
  (item, stack') <- popItemAt stack
  a <- boxItem rt (frFrozen fr) item
  pure (a, stack')

-- | A compiled callee that leaves the operand stack becomes a heap value.  A
--   value the program stores, passes or returns is a closure like any other,
--   while a call that consumes the operand keeps the unboxed form.  The
--   closure carries the frame's frozen bit: a lambda built by frozen code is
--   part of the snapshot, so applying it later runs the frozen rules.
boxItem :: Runtime -> Bool -> Item -> Interp Address
boxItem _ _ (IValue a) = pure a
boxItem rt frozen (IBlock blk) = mkBlockClosure rt frozen blk [] []
boxItem rt frozen (IClosure blk caps) = mkBlockClosure rt frozen blk caps []

-- | Pop @n@ arguments.  The stack holds them last-argument-first, so the
--   popped list is reversed to call order.
popValuesAt :: Runtime -> Int -> Frame -> [Item] -> Interp ([Address], [Item])
popValuesAt rt n fr stack =
  let (taken, more) = splitAt n stack
  in if length taken < n
       then vmError "the operand stack is too short for the call"
       else do
         args <- traverse (boxItem rt (frFrozen fr)) taken
         pure (reverse args, more)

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

-- | The type a @TYPE@ index names, decoded once at load.
typeAt :: Runtime -> Word32 -> Interp TypeRep
typeAt rt ty
  | fromIntegral ty >= V.length (rtTypes rt) =
      vmError "a type index is out of range"
  | otherwise = case rtTypes rt V.! fromIntegral ty of
      Left reason -> vmError ("the type table entry cannot be read: " <> reason)
      Right rep -> pure rep

-- | The types of one argument tuple of a @TYPEAPP@.  The tuple names its
--   entries by index, so a broken archive is reported here rather than
--   turning into a wrong value.
tupleAt :: Runtime -> Word32 -> Interp [TypeRep]
tupleAt rt i
  | fromIntegral i >= V.length (rtTuples rt) =
      vmError "a tuple index is out of range"
  | otherwise = mapM (typeAt rt) (rtTuples rt V.! fromIntegral i)

-- | Put the declarations a @TYPE@ entry only names by name into the
--   representation.  A value built from an enum needs the fields of its
--   declaration, and the declaration lives in the @ENUM@ table, not in the
--   type text.  The table is the image's, so the walk only has to carry it
--   into the nested shapes.
attachEnums :: Map.Map Text Ty.EnumDef -> TypeRep -> TypeRep
attachEnums enums (TypeRep shape _) = TypeRep (go shape) enums
  where
    go = \case
      ShapeArray t -> ShapeArray (attachEnums enums t)
      ShapePair a b -> ShapePair (attachEnums enums a) (attachEnums enums b)
      ShapeRecord props ->
        ShapeRecord [ p { trpTyp = attachEnums enums (trpTyp p) } | p <- props ]
      other -> other

-- | Decode one @ENUM@ entry into the declaration a type-directed native
--   needs.  The field texts were written with the declaration's parameters
--   seeded as @a0@, @a1@, …, so the same seeding recovers one variable for a
--   parameter and its uses.
enumTableEntry ::
     V.Vector Text -> V.Vector Text -> EnumEntry
  -> Either Text Ty.EnumDef
enumTableEntry strings typeTexts e = do
  name <- stringOf (enumName e)
  paramNames <- mapM stringOf (enumParams e)
  let params = zipWith (\i n -> Ty.Meta n (negate (i + 1)) 0)
                       [0 :: Int ..] paramNames
      seed = Map.fromList (zip paramNames params)
  cases <- forM (enumCases e) $ \c -> do
    cname <- stringOf (caseName c)
    fields <- forM (caseFields c) $ \f -> do
      fname <- stringOf (fieldName f)
      text <- case typeTexts V.!? fromIntegral (fieldType f) of
        Just t -> pure t
        Nothing -> Left "an enum field names a type outside TYPE"
      typ <- decodeTypeTypWith seed text
      pure (mutabilityOf (fieldMutability f), fname, typ)
    pure (Ty.EnumCase noSpan cname fields Nothing)
  pure (Ty.EnumDef name params cases Nothing)
  where
    stringOf i = case strings V.!? fromIntegral i of
      Just s -> pure s
      Nothing -> Left "an enum name is outside STR "

mutabilityOf :: Word8 -> Mutability
mutabilityOf 0 = Val
mutabilityOf 1 = Var
mutabilityOf _ = Imm

-- | The shape a constructor constant describes.
data CtorLayout
  = CtorRecord [TypeRepProp]
  | CtorEnum Text [Mutability]

-- | The layout a constructor constant names.  The operand is the constant's
--   index; the constant names an entry of the @TYPE@ table, which holds the
--   type as canonical @ilyn@ text.  A record's decoded shape is the order and
--   mutability of the cells the literal pushes; an enum case carries its name
--   and field mutabilities in the constant itself.
layoutAt :: Runtime -> Word32 -> Interp CtorLayout
layoutAt rt i
  | fromIntegral i >= V.length (rtConsts rt) =
      vmError "a constant index is out of range"
  | otherwise = case rtConsts rt V.! fromIntegral i of
      CCtor nameIndex ty arity muts -> do
        let mutabilities = map mutOf muts
        when (fromIntegral arity /= length muts) $
          vmError "a constructor constant does not match its arity"
        rep <- typeAt rt ty
        case trShape rep of
          ShapeRecord props
            | fromIntegral arity == length props
            , map trpMut props == mutabilities ->
                pure (CtorRecord props)
            | otherwise ->
                vmError "a record constructor does not match its type entry"
          ShapeEnum _ _ -> do
            name <- stringAt rt nameIndex
            pure (CtorEnum name mutabilities)
          _ -> vmError "a constructor names a type that is not an aggregate"
      other -> vmError ("a constructor instruction names the constant "
                        <> T.pack (show other))
  where
    mutOf = mutabilityOf

constantValue :: Runtime -> Constant -> Interp Address
constantValue rt = \case
  CInt i -> alloc (VInt i)
  CFloat f -> alloc (VFloat (floatOf f))
  CString s -> stringAt rt s >>= alloc . VString
  CBytes b -> alloc (VBytes b)
  CBoolean b -> alloc (VBoolean b)
  CNil -> alloc VNil
  other -> vmError ("the compiled subset does not run the constant " <> T.pack (show other))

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
      moduleName <- stringAt rt (nativeModule entry)
      name <- stringAt rt (nativeName entry)
      rootBinding rt (nativeKey moduleName name)

-- | The name of an operation in the flattened effect table.  @PERFORM@ and
--   @OPVALUE@ both name the operation this way: only the name is read, because
--   the handler stack answers which effect an unbound name belongs to.
operationNameAt :: Runtime -> Word32 -> Interp Text
operationNameAt rt i
  | fromIntegral i >= V.length (rtEffects rt) =
      vmError "an effect operation index is out of range"
  | otherwise = do
      let (_, op) = rtEffects rt V.! fromIntegral i
      stringAt rt (effectOpName op)

operationAt :: Runtime -> Word32 -> Interp Address
operationAt rt i
  | fromIntegral i >= V.length (rtEffects rt) =
      vmError "an effect operation index is out of range"
  | otherwise = do
      let (entry, op) = rtEffects rt V.! fromIntegral i
      name <- stringAt rt (effectOpName op)
      -- An operation is not a lexical value of compiled code: the name
      -- reaches the closest installed handler, exactly as the interpreter's
      -- own lookup of an operation that no binding names.  The closure
      -- searches the stack again when it is applied, so a delayed perform
      -- keeps the interpreter's call-by-need time.
      findStackOperation name >>= \case
        Just (eff, arity) -> do
          env <- currentEnv
          makeEffectClosure env arity eff name
        Nothing -> do
          effect <- effectNameAt rt entry
          rtError $ T.concat [
              "there is no handler for the effect `", effect, "` in scope"
            ]

-- | The @HAND@ entry a @HANDLE@ names.
handlerAt :: Runtime -> Word32 -> Interp HandlerEntry
handlerAt rt i
  | fromIntegral i >= V.length (rtHandlers rt) =
      vmError "a handler index is out of range"
  | otherwise = pure (rtHandlers rt V.! fromIntegral i)

-- | An @EFF@ entry by its index.
effectEntryAt :: Runtime -> Word32 -> Interp EffectEntry
effectEntryAt rt i
  | fromIntegral i >= V.length (rtEffectEntries rt) =
      vmError "an effect index is out of range"
  | otherwise = pure (rtEffectEntries rt V.! fromIntegral i)

-- | The effect name a handler entry names.
effectNameAt :: Runtime -> EffectEntry -> Interp Text
effectNameAt rt entry = stringAt rt (effectName entry)

-- | The name of an operation inside its effect.  A handler clause names the
--   operation by its position in the effect, not by its position in the
--   flattened table @PERFORM@ uses.
clauseOperationName :: Runtime -> EffectEntry -> Word32 -> Interp Text
clauseOperationName rt entry i =
  case drop (fromIntegral i) (effectOps entry) of
    (o : _) -> stringAt rt (effectOpName o)
    [] -> vmError "a handler clause names an operation outside its effect"

-- | The cell a handler capture names.  The schema describes a capture as a
--   depth and a slot: depth zero is a slot of the installing frame, which is
--   the only depth the generator emits, because the shared capture vector
--   carries every outer name to every component.
captureOf :: Frame -> HandlerCapture -> Interp Address
captureOf fr (HandlerCapture depth index)
  | depth /= 0 =
      vmError "a handler capture depth above zero is outside the compiled subset"
  | otherwise = case IntMap.lookup (fromIntegral index) (frSlots fr) of
      Just a -> pure a
      Nothing -> vmError "a handler capture names a slot that has no value"

-- | The operation name, arity, block and resumption of one handler clause.
--   The flag says the clause mentions @resume@, so its block takes the
--   continuation as one more argument and returning is a resumption.
clauseOf :: Runtime -> EffectEntry -> HandlerClause -> Interp (Text, Int, Int, Bool)
clauseOf rt effect c = do
  name <- clauseOperationName rt effect (clauseOperation c)
  pure ( name
       , fromIntegral (clauseArity c)
       , fromIntegral (clauseBlock c)
       , clauseFlags c .&. 1 /= 0 )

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
-- | Move the diagnostic position to the instruction's source span.  An
--   instruction without one keeps the last position set, which is the
--   innermost call the machine was in the middle of, the way the interpreter
--   leaves its own position.
setSpanAt :: Runtime -> Int -> Interp ()
setSpanAt rt pc = case rt.rtSpans V.!? pc of
  Nothing -> pure ()
  Just entry
    | spanFile entry == noEntry -> pure ()
    | otherwise -> case rt.rtFiles V.!? fromIntegral (spanFile entry) of
        Just (Just path) -> setCurrentSpan
          (S.Span path (fromIntegral (spanStartLine entry))
                    (fromIntegral (spanStartColumn entry))
                    (fromIntegral (spanEndLine entry))
                    (fromIntegral (spanEndColumn entry)))
        _ -> pure ()

traceInstruction :: Int -> Instruction -> Interp ()
traceInstruction pc insn = liftIO $ hPutStrLn stderr $
  "troll " <> pad <> " " <> T.unpack (opcodeName (instrOpcode insn))
    <> (if instrFlags insn .&. 1 /= 0 then ".delayed" else "")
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
  VCScalar _ _ -> "a C scalar"
  VNil -> "()"
  VArray _ -> "an Array"
  VPair _ _ -> "a Pair"
  VRecord _ -> "a Record"
  VEnum n _ -> "the enum case " <> n
  _ -> "an internal value"

-- | The text a @FIELDSET@ walked: a base name or one path segment.
textOfCell :: Address -> Interp Text
textOfCell a = readCell a >>= \case
  VString s -> pure s
  other -> vmError ("FIELDSET expected a field name; it got " <> describe other)

-- | The records a path walks, outermost first, with the field each level
--   takes, that field's mutability and its current cell.  This is the
--   interpreter's walk, including its messages: every record is forced, an
--   intermediate `var` field is a read, and the assigned field is not.
walkPath ::
     Text -> Text -> Address -> [Text]
  -> Interp [(EnvId, Text, Mutability, Address)]
walkPath lhs base = go
  where
    go recv path = case path of
      [] -> vmError "internal error: an empty assignment path"
      (field : rest) -> do
        recv' <- whnfShape recv
        v <- readCell recv'
        case v of
          VRecord eid -> do
            env <- getEnv eid
            case Map.lookup field env.bindings of
              Nothing -> rtError $ T.concat [
                  "the record at `", base, "` has no field `", field,
                  "`, so `", lhs, "` cannot be assigned"
                ]
              Just (fm, fa) -> case rest of
                [] -> pure [(eid, field, fm, fa)]
                _ -> do
                  when (fm == Var) $ logEvent EvRead
                  ((eid, field, fm, fa) :) <$> go fa rest
          other -> rtError $ T.concat [
              "cannot assign to `", lhs, "`: ",
              describe other, " is not a record, so it has no field `",
              field, "`"
            ]

-- | Shallow copies of the spine, innermost first, each one's path field
--   pointing at the copy below it.  The innermost keeps the assigned field's
--   old cell, which is what the right-hand side must read.
buildSpine :: Maybe Address -> [(EnvId, Text, Mutability, Address)] -> Interp Address
buildSpine _ [] = vmError "internal error: an assignment path is empty"
buildSpine inner ((eid, field, fm, _) : rest) = do
  env <- getEnv eid
  let bindings' = case inner of
        -- The innermost copy keeps the assigned field's old cell.
        Nothing -> env.bindings
        Just a -> Map.insert field (fm, a) env.bindings
  eid' <- newEnv Env {bindings = bindings', parent = Nothing, fieldCache = Nothing}
  addr <- alloc (VRecord eid')
  case rest of
    [] -> pure addr
    _ -> buildSpine (Just addr) rest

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
  OpOperationValue -> "OPVALUE"
  OpFreeze -> "FREEZE"
  OpHandle -> "HANDLE"
  OpResume -> "RESUME"
  OpNative -> "NATIVE"
  OpForce -> "FORCE"
  OpTypeApp -> "TYPEAPP"
  OpArray -> "ARRAY"
  OpPair -> "PAIR"
  OpCase -> "CASE"
  OpTestConst -> "TESTCONST"
  OpCaseField -> "CASEFIELD"
  OpPairGet -> "PAIRGET"
  OpArrayTest -> "ARRAYTEST"
  OpArrayField -> "ARRAYFIELD"
  OpArrayRest -> "ARRAYREST"
  OpNativeValue -> "NATIVEVAL"
  OpFresh -> "FRESH"
  OpSelfClosure -> "SELFCLOSURE"
  OpLoadVar -> "LOADVAR"
  OpLoadCapVar -> "LOADCAPVAR"
  OpStoreVar -> "STOREVAR"
  OpFreshVar -> "FRESHVAR"
  OpStoreCapVar -> "STORECAPVAR"
  OpForkVar -> "FORKVAR"
  OpForkCapVar -> "FORKCAPVAR"
  OpIntAdd -> "IADD"
  OpIntSub -> "ISUB"
  OpIntMul -> "IMUL"
  OpIntEq -> "IEQ"
  OpIntNeq -> "INEQ"
  OpIntLt -> "ILT"
  OpIntGt -> "IGT"
  OpIntLe -> "ILE"
  OpIntGe -> "IGE"

-- | The box a frame slot holds.  A mutable binding's slot keeps the box, not
--   the value, so a read and an assignment both go through it.
bindingBox :: Text -> IntMap Address -> Word32 -> Interp Address
bindingBox who slots i = case IntMap.lookup (fromIntegral i) slots of
  Just box -> pure box
  Nothing -> vmError (who <> " names a slot that has no value")

-- | The same for a capture: the capture vector follows the block's parameters,
--   which is the layout @LOADCAP@ addresses.
captureBox :: Text -> Runtime -> Frame -> Word32 -> Word32 -> Interp Address
captureBox who rt fr depth index
  | depth /= 0 =
      vmError (who <> ": a capture depth above zero is outside the compiled subset")
  | otherwise = do
      block <- blockAt rt (frBlock fr)
      let slot :: Word32
          slot = blockArity block + index
      bindingBox who (frSlots fr) slot

-- | Give the binding a new cell, leaving the box where it is so that every
--   holder of it sees the assignment, as the interpreter's environment does.
setBoxTarget :: Address -> Address -> Interp ()
setBoxTarget box target = readCell box >>= \case
  VVarBox _ link -> do
    writeCell box (VVarBox target link)
    forM_ link $ \(eid, field) ->
      void $ modifyEnv eid $ \env ->
        env {bindings = Map.insert field (Var, target) env.bindings}
  _ -> writeCell box (VVarBox target Nothing)

-- | The mutability a snapshot gives a field: a `var` one becomes a `val`,
--   which is what `freezeMutability` does to the interpreter's types and
--   values.
freezeMutability :: Mutability -> Mutability
freezeMutability = \case Var -> Val; m -> m

-- | Read a name the code compiled as mutable.  The static mutability is the
--   source's; a frozen copy bound the name as a `val`, so the slot (or the
--   capture) holds a plain cell and the read is not counted.  A `let`
--   pattern's name is not rewritten by `freeze`, so it keeps its box and its
--   read is the one the interpreter logs.
readMutable :: Address -> Interp Item
readMutable cell = readCell cell >>= \case
  VVarBox target _ -> do
    logEvent EvRead
    pure (IValue target)
  _ -> pure (IValue cell)

-- | An assignment inside frozen code: the interpreter's frozen code turns the
--   store into an expression, so the right-hand side is evaluated and brought
--   to weak head normal form, and the binding keeps its value.  The cell is
--   not a box in that case, and a box that a `let` pattern keeps is never
--   written either.
discardStore :: Address -> Interp ()
discardStore a = () <$ whnfShape a

-- | The pin a rebinding right-hand side reads: a copy of the binding's box so
--   that the right-hand side still names the cell the binding had before the
--   assignment.  Frozen code has no binding to pin, so a plain cell is handed
--   on as it is and the read is not counted.
readFork :: Address -> Interp Item
readFork cell = readCell cell >>= \case
  VVarBox target link -> IValue <$> alloc (VVarBox target link)
  _ -> pure (IValue cell)

-- | The case name a @CASE@ test compares against.  The operand is a constant
--   whose string is the name the source wrote.
caseNameAt :: Runtime -> Word32 -> Interp Text
caseNameAt rt i = do
  c <- constantOf rt i
  case c of
    CString s -> stringAt rt s
    other -> vmError ("a case test names the constant "
                        <> T.pack (show other) <> ", not a name")

-- | The constant a test names, with the index checked the way @CONST@ checks
--   it.
constantOf :: Runtime -> Word32 -> Interp Constant
constantOf rt i
  | fromIntegral i >= V.length (rtConsts rt) =
      vmError "a constant index is out of range"
  | otherwise = pure (rtConsts rt V.! fromIntegral i)

-- | Whether a value is the literal a constant holds.  The comparison is the
--   interpreter's pattern rule: an integer, a string, a Boolean and the unit
--   compare by equality, and a float only matches a finite float, so a NaN
--   pattern matches nothing, not even itself.
literalFits :: Runtime -> Constant -> Value -> Interp Bool
literalFits rt c v = case c of
  CInt i -> pure $ case v of
    VInt i' -> i == i'
    _ -> False
  CFloat f -> pure $ case (floatOf f, v) of
    (Finite f', VFloat (Finite g)) -> f' == g
    _ -> False
  CString s -> do
    text <- stringAt rt s
    pure $ case v of
      VString t -> t == text
      _ -> False
  CBoolean b -> pure $ case v of
    VBoolean b' -> b == b'
    _ -> False
  CNil -> pure $ case v of
    VNil -> True
    _ -> False
  _ -> vmError ("a match test names the constant " <> T.pack (show c))

vmError :: Text -> Interp a
vmError message = rtError ("internal error in the BAMSE run: " <> message)
