{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The BAMSE archive: the in-memory model, the canonical writer and the
--   validating reader.  The format is fixed by @design/bamse-schema.md@.
--
--   The writer assumes a canonical 'Archive': tables are already sorted and
--   deduplicated, and indices point into them.  'parseArchive' is the
--   security boundary: it validates the preamble, every section range, every
--   cross-table index and every instruction before returning an archive.
module Bamse
  ( -- * The archive
    Archive(..)
  , Meta(..)
  , FileEntry(..)
  , Constant(..)
  , FloatConst(..)
  , TypeEntry(..)
  , EnumEntry(..)
  , EnumCase(..)
  , EnumField(..)
  , ArgTuple(..)
  , PatternEntry(..)
  , PatternKind(..)
  , HandlerEntry(..)
  , HandlerCapture(..)
  , HandlerClause(..)
  , Block(..)
  , Instruction(..)
  , Opcode(..)
  , Export(..)
  , Import(..)
  , Global(..)
  , EffectEntry(..)
  , EffectOp(..)
  , NativeEntry(..)
  , SpanEntry(..)
  , NameEntry(..)
  , NameBinding(..)
    -- * Constants
  , magic
  , formatVersion
  , maxSections
  , noEntry
  , mutVal
  , mutVar
  , mutImm
    -- * Opcodes
  , opcodeCode
  , opcodeName
  , opcodeOperands
  , opcodeOfCode
    -- * Errors
  , BamseError(..)
  , renderBamseError
  , bamseDiagnostic
    -- * Codec
  , renderArchive
  , parseArchive
    -- * Disassembly
  , disassemble
  ) where

import Control.Monad (foldM, forM_, replicateM, unless, when)
import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word16, Word32, Word64, Word8)

import ErrorContext (Diagnostic, Severity(SevError), diagnostic, renderDiagnostic)
import qualified ErrorContext as EC

-- ---------------------------------------------------------------------------
-- The model
-- ---------------------------------------------------------------------------

-- | @BAMSE\\0\\0\\0@.
magic :: ByteString
magic = BS.pack [0x42, 0x41, 0x4d, 0x53, 0x45, 0x00, 0x00, 0x00]

formatVersion :: Word32
formatVersion = 4

maxSections :: Int
maxSections = 64

-- | The value of an absent block or entry reference.
noEntry :: Word32
noEntry = 0xffffffff

mutVal, mutVar, mutImm :: Word8
mutVal = 0
mutVar = 1
mutImm = 2

data Archive = Archive
  { arcMeta         :: Meta
  , arcFiles        :: [FileEntry]
  , arcStrings      :: [Text]
  , arcConstants    :: [Constant]
  , arcTypes        :: [TypeEntry]
  , arcEnums        :: [EnumEntry]
  , arcArgTuples    :: [ArgTuple]
  , arcPatterns     :: [PatternEntry]
  , arcHandlers     :: [HandlerEntry]
  , arcBlocks       :: [Block]
  , arcInstructions :: [Instruction]
  , arcExports      :: [Export]
  , arcImports      :: [Import]
  , arcGlobals      :: [Global]
  , arcEffects      :: [EffectEntry]
  , arcNatives      :: [NativeEntry]
  , arcSpans        :: [SpanEntry]
  , arcNames        :: [NameEntry]
  , arcSource       :: ByteString
  , arcDebug        :: Maybe ByteString
  } deriving (Eq, Show)

data Meta = Meta
  { metaFlags           :: Word32
  , metaBuiltinVersion  :: Word32
  , metaEntryBlock      :: Word32
  , metaFileCount       :: Word32
  , metaInterfaceHash   :: ByteString
  , metaCompilerVersion :: Text
  , metaUnitKey         :: Text
  } deriving (Eq, Show)

data FileEntry = FileEntry
  { filePath       :: Word32
  , fileSourceHash :: ByteString
  , fileSourceOffset :: Word64
  , fileSourceLength :: Word64
  , fileFlags      :: Word32
  } deriving (Eq, Show)

data Constant
  = CInt Integer
  | CFloat FloatConst
  | CString Word32
  | CBytes ByteString
  | CCtor Word32 Word32 Word32 [Word8]
  -- | A Boolean literal.  The beta code generator needs one because a
  --   @JUMPIF@ consumes a Boolean and a program may write @true@ directly.
  | CBoolean Bool
  -- | The unit value.  It is the argument of @main@ and the result of every
  --   statement and of @sayn@.
  | CNil
  deriving (Eq, Show)

data FloatConst
  = FloatFinite Integer Int
  | FloatPosInf
  | FloatNegInf
  | FloatNaN
  deriving (Eq, Show)

newtype TypeEntry = TypeEntry { typeText :: Text }
  deriving (Eq, Show)

data EnumEntry = EnumEntry
  { enumName   :: Word32
  , enumParams :: [Word32]
  , enumCases  :: [EnumCase]
  } deriving (Eq, Show)

data EnumCase = EnumCase
  { caseName   :: Word32
  , caseFields :: [EnumField]
  } deriving (Eq, Show)

data EnumField = EnumField
  { fieldMutability :: Word8
  , fieldName       :: Word32
  , fieldType       :: Word32
  } deriving (Eq, Show)

newtype ArgTuple = ArgTuple { argTupleTypes :: [Word32] }
  deriving (Eq, Show)

data PatternEntry = PatternEntry
  { patternKind :: PatternKind
  , patternText :: Text
  } deriving (Eq, Show)

data PatternKind
  = PatternLiteral
  | PatternBind
  | PatternAs
  | PatternCast
  | PatternWildcard
  | PatternArray
  | PatternTuple
  | PatternConstructor
  | PatternVal
  | PatternStarts
  | PatternEnds
  | PatternRecord
  deriving (Eq, Ord, Show, Enum, Bounded)

data HandlerEntry = HandlerEntry
  { handlerEffect  :: Word32
  , handlerThen    :: Word32
  , handlerCaptures :: [HandlerCapture]
  , handlerClauses :: [HandlerClause]
  } deriving (Eq, Show)

data HandlerCapture = HandlerCapture
  { captureDepth :: Word32
  , captureIndex :: Word32
  } deriving (Eq, Show)

data HandlerClause = HandlerClause
  { clauseOperation :: Word32
  , clauseArity     :: Word32
  , clauseBlock     :: Word32
  , clauseFlags     :: Word32
  } deriving (Eq, Show)

data Block = Block
  { blockName       :: Word32
  , blockArity      :: Word32
  , blockFreeVars   :: Word32
  , blockFrameSlots :: Word32
  , blockCodeOffset :: Word32
  , blockCodeLength :: Word32
  , blockFlags      :: Word32
  } deriving (Eq, Show)

data Instruction = Instruction
  { instrOpcode   :: Opcode
  , instrFlags    :: Word16
  , instrOperands :: [Word32]
  } deriving (Eq, Show)

data Opcode
  = OpNop
  | OpConst
  | OpLoadLocal
  | OpStoreLocal
  | OpLoadCap
  | OpLoadGlobal
  | OpStoreGlobal
  | OpPop
  | OpDup
  | OpSwap
  | OpJump
  | OpJumpIf
  | OpJumpIfNot
  | OpClosure
  | OpCall
  | OpTailCall
  | OpReturn
  | OpConstruct
  | OpFieldGet
  | OpFieldSet
  | OpMatch
  | OpRaise
  | OpPerform
  | OpHandle
  | OpResume
  | OpNative
  | OpForce
  | OpTypeApp
  -- | Gamma appends the aggregate forms.  The interpreter allocates a thunk
  --   per element and per pair component, so the operand cells are what it
  --   would have stored, and the two engines hold the same graph.
  | OpArray
  | OpPair
  -- | The match tests.  A test names the label it jumps to when the subject
  --   does not fit, so a clause is a chain of tests and no Boolean value is
  --   allocated on the way.  @CASE@ also fixes the constructor's arity, and
  --   @CASEFIELD@ and @PAIRGET@ hand on the cell a nested pattern tests next.
  | OpCase
  | OpTestConst
  | OpCaseField
  | OpPairGet
  -- | The array tests, for a pattern that destructures an array.  @ARRAYTEST@
  --   checks the length (exactly, or at least for a pattern with a tail),
  --   @ARRAYFIELD@ hands on one element's cell, and @ARRAYREST@ builds the
  --   array of the elements after the matched prefix.
  | OpArrayTest
  | OpArrayField
  | OpArrayRest
  -- | Push the interpreter's binding of a native, without applying it.  A
  --   native mentioned as a value is the cell the interpreter bound once, so
  --   `===` and a partial application see the same object as a fully
  --   interpreted run.
  | OpNativeValue
  -- | Pop a value and push a fresh cell that forwards to it.  The interpreter
  --   gives every @val@ binding a cell of its own, and `===` compares cells,
  --   so a binding must not reuse the cell of its right-hand side.
  | OpFresh
  -- | Build the closure of a recursive binding.  The captures are the ones a
  --   lambda closes over except the name it binds; the machine allocates the
  --   binding's cell, makes the closure capture that cell at the given index
  --   and pushes the cell.  A self-call then reads the same cell a call
  --   through the binding reads, as the interpreter's recursive `let` does.
  | OpSelfClosure
  -- | The mutable-binding forms of @LOADLOCAL@, @LOADCAP@, @STORELOCAL@ and
  --   @FRESH@.  A `var` binding is the one a program can assign to, and the
  --   interpreter counts every read of it, every assignment and its creation.
  --   These do what their plain forms do and log the same event, so a
  --   compiled program reports the interpreter's counters.
  --
  --   The cell a slot or a capture holds is the binding's box: a box names the
  --   cell that holds the binding's current value, so a read yields that cell
  --   and an assignment replaces the name without moving the box.  A closure
  --   that captured the box therefore sees the assignment, which is what the
  --   interpreter's shared environment gives it.
  | OpLoadVar
  | OpLoadCapVar
  | OpStoreVar
  | OpFreshVar
  | OpStoreCapVar
  -- | A copy of a binding's box that names the same cell.  The right-hand side
  --   of an assignment is a thunk over the environment *before* the
  --   assignment, so it must keep naming the old cell even after the box is
  --   pointed at the new one; the copy is that pin.  It logs nothing, because
  --   the interpreter's rebinding reads no name.
  | OpForkVar
  | OpForkCapVar
  -- | Push the interpreter's value for an effect operation named where a value
  --   stands.  The operand is the operation's index in the flattened effect
  --   table, and the machine reads the name: the lookup is the one the
  --   interpreter makes for a name no binding names -- the environment chain
  --   first, then the handler stack.  A name two installed effects provide is
  --   the same ambiguity, reported where the interpreter reports it.
  | OpOperationValue
  -- | Make the frozen call the interpreter's @imm@ thunk is, or its snapshot
  --   of an already-built value.
  --
  --   Without flag bit 1 the first operand is the block the call runs and the
  --   second the number of captures; the @n@ cells are frozen the way the
  --   interpreter's @snapshotEnv@ freezes them, so a mutable binding's box is
  --   counted as one snapshot read and replaced by the frozen cell it names.
  --   All the copies of one instruction share one memo, which is how a
  --   snapshot keeps sharing and terminates on a cycle.  The resulting cell is
  --   a deferred call: the block runs when the value is forced, with its frame
  --   frozen.
  --
  --   With flag bit 1 (@.value@) the operands are zero and the top value is
  --   replaced by its snapshot.  This is the eager form: a right-hand side
  --   that builds a constructor with a @var@ field is built where the @imm@
  --   stands and the value itself is copied, so a later force cannot allocate
  --   behind the frozen type.  The copies share one memo, as in the other
  --   form.
  | OpFreeze
  -- | The fused integer primitives, one instruction for a saturated call of
  --   the matching `Numbers` native.  The interpreter's `+`, `-`, `*` and
  --   comparisons are natives: a call looks the native up in the root scope,
  --   allocates a partial application for the first argument and only then
  --   forces both arguments and allocates the result.  These instructions do
  --   the same work in one step -- same left-to-right forcing, same shape
  --   check, same message and same fresh result cell -- so nothing observable
  --   changes; only the lookup and the intermediate cell go away.  A partial
  --   or delayed application is not fused: its cell and its deferral are
  --   values a program can see.
  | OpIntAdd
  | OpIntSub
  | OpIntMul
  | OpIntEq
  | OpIntNeq
  | OpIntLt
  | OpIntGt
  | OpIntLe
  | OpIntGe
  deriving (Eq, Ord, Show, Enum, Bounded)

opcodeCode :: Opcode -> Word8
opcodeCode = fromIntegral . fromEnum

opcodeOfCode :: Word8 -> Maybe Opcode
opcodeOfCode c
  | c > opcodeCode (maxBound :: Opcode) = Nothing
  | otherwise = Just (toEnum (fromIntegral c))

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
  OpOperationValue -> "OPVALUE"
  OpFreeze -> "FREEZE"
  OpIntAdd -> "IADD"
  OpIntSub -> "ISUB"
  OpIntMul -> "IMUL"
  OpIntEq -> "IEQ"
  OpIntNeq -> "INEQ"
  OpIntLt -> "ILT"
  OpIntGt -> "IGT"
  OpIntLe -> "ILE"
  OpIntGe -> "IGE"

opcodeOperands :: Opcode -> Int
opcodeOperands = \case
  OpNop -> 0
  OpConst -> 1
  OpLoadLocal -> 1
  OpStoreLocal -> 1
  OpLoadCap -> 2
  OpLoadGlobal -> 1
  OpStoreGlobal -> 1
  OpPop -> 0
  OpDup -> 0
  OpSwap -> 0
  OpJump -> 1
  OpJumpIf -> 1
  OpJumpIfNot -> 1
  OpClosure -> 2
  OpCall -> 2
  OpTailCall -> 1
  OpReturn -> 0
  OpConstruct -> 2
  OpFieldGet -> 2
  OpFieldSet -> 2
  OpMatch -> 1
  OpRaise -> 0
  OpPerform -> 2
  OpHandle -> 3
  OpResume -> 0
  OpNative -> 2
  OpForce -> 0
  OpTypeApp -> 1
  OpArray -> 1
  OpPair -> 0
  OpCase -> 3
  OpTestConst -> 2
  OpCaseField -> 1
  OpPairGet -> 1
  OpArrayTest -> 3
  OpArrayField -> 1
  OpArrayRest -> 1
  OpNativeValue -> 1
  OpFresh -> 0
  OpSelfClosure -> 3
  OpLoadVar -> 1
  OpLoadCapVar -> 2
  OpStoreVar -> 1
  OpFreshVar -> 0
  OpStoreCapVar -> 2
  OpForkVar -> 1
  OpForkCapVar -> 2
  OpOperationValue -> 1
  OpFreeze -> 2
  OpIntAdd -> 0
  OpIntSub -> 0
  OpIntMul -> 0
  OpIntEq -> 0
  OpIntNeq -> 0
  OpIntLt -> 0
  OpIntGt -> 0
  OpIntLe -> 0
  OpIntGe -> 0

data Export = Export
  { exportKind   :: Word8
  , exportModule :: Word32
  , exportName   :: Word32
  , exportTarget :: Word32
  , exportFlags  :: Word32
  } deriving (Eq, Show)

data Import = Import
  { importUnit   :: Word32
  , importKind   :: Word8
  , importModule :: Word32
  , importName   :: Word32
  } deriving (Eq, Show)

data Global = Global
  { globalName      :: Word32
  , globalInitBlock :: Word32
  , globalFlags     :: Word32
  } deriving (Eq, Show)

data EffectEntry = EffectEntry
  { effectName :: Word32
  , effectOps  :: [EffectOp]
  } deriving (Eq, Show)

data EffectOp = EffectOp
  { effectOpName  :: Word32
  , effectOpArity :: Word32
  } deriving (Eq, Show)

data NativeEntry = NativeEntry
  { nativeModule :: Word32
  , nativeName   :: Word32
  , nativeArity  :: Word32
  , nativeFlags  :: Word32
  } deriving (Eq, Show)

data SpanEntry = SpanEntry
  { spanFile   :: Word32
  , spanStartLine :: Word32
  , spanStartColumn :: Word32
  , spanEndLine :: Word32
  , spanEndColumn :: Word32
  } deriving (Eq, Show)

data NameEntry = NameEntry
  { nameBlock    :: Word32
  , nameBindings :: [NameBinding]
  } deriving (Eq, Show)

data NameBinding = NameBinding
  { nameString     :: Word32
  , nameMutability :: Word8
  , nameDepth      :: Word32
  , nameIndex      :: Word32
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Errors
-- ---------------------------------------------------------------------------

data BamseError = BamseError
  { bamseOffset  :: Maybe Int
  , bamseMessage :: Text
  } deriving (Eq, Show)

renderBamseError :: FilePath -> BamseError -> Text
renderBamseError path err =
  renderDiagnostic EC.emptySourceMap
    ((diagnostic SevError (Just "E0024") message) { EC.diagLabels = [] })
  where
    message = T.pack path <> ": " <> bamseMessage err <> offsetText
    offsetText = case bamseOffset err of
      Nothing -> ""
      Just off -> " (at byte " <> T.pack (show off) <> ")"

bamseDiagnostic :: FilePath -> BamseError -> Diagnostic
bamseDiagnostic path err =
  (diagnostic SevError (Just "E0024") (T.pack path <> ": " <> bamseMessage err))
    { EC.diagLabels = [] }

-- ---------------------------------------------------------------------------
-- Writer
-- ---------------------------------------------------------------------------

renderArchive :: Archive -> Either BamseError ByteString
renderArchive arc = do
  validateForWrite arc
  let sections = archiveSections arc
      headerSize = 16 + 24 * length sections
      placed = placeSections headerSize sections
  pure $ BS.concat
    [ magic
    , builderBytes (BB.word32LE formatVersion <> BB.word32LE (fromIntegral (length sections)))
    , builderBytes (mconcat [sectionHeader s off | (s, off, _) <- placed])
    , builderBytes (mconcat [BB.byteString (padTo8 (sectionBody s)) | (s, _, _) <- placed])
    ]
  where
    sectionHeader section offset =
      BB.byteString (sectionTag section)
        <> BB.word32LE 0
        <> BB.word64LE (fromIntegral offset)
        <> BB.word64LE (fromIntegral (BS.length (sectionBody section)))

data Section = Section
  { sectionTag  :: ByteString
  , sectionBody :: ByteString
  }

archiveSections :: Archive -> [Section]
archiveSections arc =
  [ Section "META" (bytes (putMeta (arcMeta arc)))
  , Section "FILE" (bytes (putFiles (arcFiles arc)))
  , Section "STR " (bytes (putStrings (arcStrings arc)))
  , Section "CST " (bytes (putConstants (arcConstants arc)))
  , Section "TYPE" (bytes (putTypes (arcTypes arc) (arcEnums arc) (arcArgTuples arc)))
  , Section "PAT " (bytes (putPatterns (arcPatterns arc)))
  , Section "HAND" (bytes (putHandlers (arcHandlers arc)))
  , Section "CODE" (bytes (putCode (arcBlocks arc) (arcInstructions arc)))
  , Section "SYM " (bytes (putSymbols (arcExports arc) (arcImports arc)))
  , Section "GLOB" (bytes (putGlobals (arcGlobals arc)))
  , Section "EFF " (bytes (putEffects (arcEffects arc)))
  , Section "NAT " (bytes (putNatives (arcNatives arc)))
  , Section "SPAN" (bytes (putSpans (arcSpans arc)))
  , Section "NAME" (bytes (putNames (arcNames arc)))
  , Section "SRC " (arcSource arc)
  ] <> maybe [] (\d -> [Section "DBG " d]) (arcDebug arc)

bytes :: BB.Builder -> ByteString
bytes = builderBytes

builderBytes :: BB.Builder -> ByteString
builderBytes = BL.toStrict . BB.toLazyByteString

placeSections :: Int -> [Section] -> [(Section, Int, Int)]
placeSections start = go start
  where
    go _ [] = []
    go offset (s:rest) =
      let padded = align8 (BS.length (sectionBody s))
      in (s, offset, padded) : go (offset + padded) rest

padTo8 :: ByteString -> ByteString
padTo8 bs =
  let n = align8 (BS.length bs)
  in bs <> BS.replicate (n - BS.length bs) 0

align8 :: Int -> Int
align8 n = (n + 7) .&. complement7
  where
    complement7 = -8

putMeta :: Meta -> BB.Builder
putMeta m =
  BB.word32LE (metaFlags m)
    <> BB.word32LE (metaBuiltinVersion m)
    <> BB.word32LE (metaEntryBlock m)
    <> BB.word32LE (metaFileCount m)
    <> BB.byteString (metaInterfaceHash m)
    <> putText (metaCompilerVersion m)
    <> putText (metaUnitKey m)

putFiles :: [FileEntry] -> BB.Builder
putFiles fs =
  BB.word32LE (fromIntegral (length fs))
    <> mconcat [ putWord32 (filePath f)
              <> BB.byteString (fileSourceHash f)
              <> BB.word64LE (fileSourceOffset f)
              <> BB.word64LE (fileSourceLength f)
              <> BB.word32LE (fileFlags f)
              | f <- fs ]

putStrings :: [Text] -> BB.Builder
putStrings ss =
  BB.word32LE (fromIntegral (length ss)) <> mconcat (map putText ss)

putConstants :: [Constant] -> BB.Builder
putConstants cs =
  BB.word32LE (fromIntegral (length cs)) <> mconcat (map putConstant cs)

putConstant :: Constant -> BB.Builder
putConstant = \case
  CInt n -> BB.word8 1 <> putInt n
  CFloat f -> BB.word8 2 <> putFloat f
  CString i -> BB.word8 3 <> BB.word32LE i
  CBytes b -> BB.word8 4 <> BB.word32LE (fromIntegral (BS.length b)) <> BB.byteString b
  CCtor name ty arity muts ->
    BB.word8 5 <> BB.word32LE name <> BB.word32LE ty <> BB.word32LE arity
      <> mconcat (map BB.word8 muts)
  CBoolean b -> BB.word8 6 <> BB.word8 (if b then 1 else 0)
  CNil -> BB.word8 7

putFloat :: FloatConst -> BB.Builder
putFloat = \case
  FloatFinite coeff expo -> BB.word8 0 <> putInt coeff <> BB.word64LE (fromIntegral expo)
  FloatPosInf -> BB.word8 1
  FloatNegInf -> BB.word8 2
  FloatNaN -> BB.word8 3

putTypes :: [TypeEntry] -> [EnumEntry] -> [ArgTuple] -> BB.Builder
putTypes ts es tuples =
  BB.word32LE (fromIntegral (length ts))
    <> mconcat [BB.word32LE (fromIntegral (BS.length (TE.encodeUtf8 (typeText t))))
                <> BB.byteString (TE.encodeUtf8 (typeText t)) | t <- ts]
    <> BB.word32LE (fromIntegral (length es))
    <> mconcat (map putEnum es)
    <> BB.word32LE (fromIntegral (length tuples))
    <> mconcat [ BB.word32LE (fromIntegral (length (argTupleTypes t)))
              <> mconcat (map BB.word32LE (argTupleTypes t))
              | t <- tuples ]

putEnum :: EnumEntry -> BB.Builder
putEnum e =
  BB.word32LE (enumName e)
    <> BB.word32LE (fromIntegral (length (enumParams e)))
    <> mconcat (map BB.word32LE (enumParams e))
    <> BB.word32LE (fromIntegral (length (enumCases e)))
    <> mconcat (map putCase (enumCases e))
  where
    putCase c =
      BB.word32LE (caseName c)
        <> BB.word32LE (fromIntegral (length (caseFields c)))
        <> mconcat [ BB.word8 (fieldMutability f)
                   <> BB.word32LE (fieldName f)
                   <> BB.word32LE (fieldType f)
                   | f <- caseFields c ]

putPatterns :: [PatternEntry] -> BB.Builder
putPatterns ps =
  BB.word32LE (fromIntegral (length ps)) <> mconcat (map putPattern ps)

putPattern :: PatternEntry -> BB.Builder
putPattern p =
  BB.word8 (fromIntegral (fromEnum (patternKind p)))
    <> putText (patternText p)

putHandlers :: [HandlerEntry] -> BB.Builder
putHandlers hs =
  BB.word32LE (fromIntegral (length hs)) <> mconcat (map putHandler hs)

putHandler :: HandlerEntry -> BB.Builder
putHandler h =
  BB.word32LE (handlerEffect h)
    <> BB.word32LE (handlerThen h)
    <> BB.word32LE (fromIntegral (length (handlerCaptures h)))
    <> mconcat [ BB.word32LE (captureDepth c) <> BB.word32LE (captureIndex c)
               | c <- handlerCaptures h ]
    <> BB.word32LE (fromIntegral (length (handlerClauses h)))
    <> mconcat [ BB.word32LE (clauseOperation c)
               <> BB.word32LE (clauseArity c)
               <> BB.word32LE (clauseBlock c)
               <> BB.word32LE (clauseFlags c)
               | c <- handlerClauses h ]

putCode :: [Block] -> [Instruction] -> BB.Builder
putCode blocks insns =
  BB.word32LE (fromIntegral (length blocks))
    <> mconcat (map putBlock blocks)
    <> BB.word32LE (fromIntegral (sum [1 + length (instrOperands i) | i <- insns]))
    <> mconcat (map putInstruction insns)

putBlock :: Block -> BB.Builder
putBlock b =
  BB.word32LE (blockName b)
    <> BB.word32LE (blockArity b)
    <> BB.word32LE (blockFreeVars b)
    <> BB.word32LE (blockFrameSlots b)
    <> BB.word32LE (blockCodeOffset b)
    <> BB.word32LE (blockCodeLength b)
    <> BB.word32LE (blockFlags b)

putInstruction :: Instruction -> BB.Builder
putInstruction i =
  BB.word32LE word
    <> mconcat (map BB.word32LE (instrOperands i))
  where
    word =
      fromIntegral (opcodeCode (instrOpcode i))
        .|. (fromIntegral (length (instrOperands i)) `shiftL` 8)
        .|. (fromIntegral (instrFlags i) `shiftL` 16)

putSymbols :: [Export] -> [Import] -> BB.Builder
putSymbols exports imports =
  BB.word32LE (fromIntegral (length exports))
    <> mconcat [ BB.word8 (exportKind e)
               <> BB.word32LE (exportModule e)
               <> BB.word32LE (exportName e)
               <> BB.word32LE (exportTarget e)
               <> BB.word32LE (exportFlags e)
               | e <- exports ]
    <> BB.word32LE (fromIntegral (length imports))
    <> mconcat [ BB.word32LE (importUnit i)
               <> BB.word8 (importKind i)
               <> BB.word32LE (importModule i)
               <> BB.word32LE (importName i)
               | i <- imports ]

putGlobals :: [Global] -> BB.Builder
putGlobals gs =
  BB.word32LE (fromIntegral (length gs))
    <> mconcat [ BB.word32LE (globalName g)
               <> BB.word32LE (globalInitBlock g)
               <> BB.word32LE (globalFlags g)
               | g <- gs ]

putEffects :: [EffectEntry] -> BB.Builder
putEffects es =
  BB.word32LE (fromIntegral (length es))
    <> mconcat [ BB.word32LE (effectName e)
               <> BB.word32LE (fromIntegral (length (effectOps e)))
               <> mconcat [ BB.word32LE (effectOpName o)
                          <> BB.word32LE (effectOpArity o)
                          | o <- effectOps e ]
               | e <- es ]

putNatives :: [NativeEntry] -> BB.Builder
putNatives ns =
  BB.word32LE (fromIntegral (length ns))
    <> mconcat [ BB.word32LE (nativeModule n)
               <> BB.word32LE (nativeName n)
               <> BB.word32LE (nativeArity n)
               <> BB.word32LE (nativeFlags n)
               | n <- ns ]

putSpans :: [SpanEntry] -> BB.Builder
putSpans ss =
  BB.word32LE (fromIntegral (length ss))
    <> mconcat [ BB.word32LE (spanFile s)
               <> BB.word32LE (spanStartLine s)
               <> BB.word32LE (spanStartColumn s)
               <> BB.word32LE (spanEndLine s)
               <> BB.word32LE (spanEndColumn s)
               | s <- ss ]

putNames :: [NameEntry] -> BB.Builder
putNames ns =
  BB.word32LE (fromIntegral (length ns))
    <> mconcat [ BB.word32LE (nameBlock n)
               <> BB.word32LE (fromIntegral (length (nameBindings n)))
               <> mconcat [ BB.word32LE (nameString b)
                          <> BB.word8 (nameMutability b)
                          <> BB.word32LE (nameDepth b)
                          <> BB.word32LE (nameIndex b)
                          | b <- nameBindings n ]
               | n <- ns ]

putWord32 :: Word32 -> BB.Builder
putWord32 = BB.word32LE

putText :: Text -> BB.Builder
putText t =
  let b = TE.encodeUtf8 t
  in BB.word32LE (fromIntegral (BS.length b)) <> BB.byteString b

putInt :: Integer -> BB.Builder
putInt n =
  let (sign, magnitude) = if n < 0 then (1, negate n) else (0, n)
      mag = magnitudeBytes magnitude
  in BB.word8 sign
       <> BB.word32LE (fromIntegral (length mag))
       <> mconcat (map BB.word8 mag)

magnitudeBytes :: Integer -> [Word8]
magnitudeBytes 0 = []
magnitudeBytes n = reverse (go n)
  where
    go 0 = []
    go x = fromIntegral (x `mod` 256) : go (x `div` 256)

-- ---------------------------------------------------------------------------
-- Writer validation
-- ---------------------------------------------------------------------------

validateForWrite :: Archive -> Either BamseError ()
validateForWrite arc = do
  let check cond msg = unless cond (Left (BamseError Nothing msg))
  forM_ (archiveSections arc) $ \section ->
    check (BS.length (sectionTag section) == 4)
      ("section tag " <> tshow (sectionTag section) <> " is not four bytes")
  check (BS.length (metaInterfaceHash (arcMeta arc)) == 32)
    "META.interfaceHash must be 32 bytes"
  check (metaFileCount (arcMeta arc) == fromIntegral (length (arcFiles arc)))
    "META.fileCount does not match FILE.count"
  check (length (arcStrings arc) <= 0x7fffffff) "too many strings"
  check (length (arcBlocks arc) <= 0x7fffffff) "too many blocks"
  forM_ (zip [0 :: Int ..] (arcBlocks arc)) $ \(i, b) ->
    check (fromIntegral (blockCodeOffset b) + fromIntegral (blockCodeLength b)
             <= length (arcInstructions arc))
      ("block " <> tshow i <> " points outside the instruction stream")
  forM_ (zip [0 :: Int ..] (arcInstructions arc)) $ \(i, insn) ->
    check (length (instrOperands insn) == opcodeOperands (instrOpcode insn))
      ("instruction " <> tshow i <> " has the wrong operand count for "
        <> opcodeName (instrOpcode insn))
  check (length (arcSpans arc) == length (arcInstructions arc))
    "SPAN must have one entry per instruction"
  check (length (arcNames arc) == length (arcBlocks arc))
    "NAME must have one entry per block"
  check (strictlyAscending (map (TE.encodeUtf8) (arcStrings arc)))
    "STR must be sorted and free of duplicates"
  check (strictlyAscending (map typeText (arcTypes arc)))
    "TYPE must be sorted and free of duplicates"
  check (strictlyAscending
          [(exportKind e, exportModule e, exportName e) | e <- arcExports arc])
    "SYM exports must be sorted by (kind, module, name)"
  check (strictlyAscending
          [(importUnit i, importKind i, importModule i, importName i)
          | i <- arcImports arc])
    "SYM imports must be sorted by (unit, kind, module, name)"
  forM_ (arcConstants arc) $ \c -> case c of
    CFloat f -> check (canonicalFloat f) "float constant is not canonical"
    _ -> pure ()
  forM_ (zip [0 :: Int ..] (arcNames arc)) $ \(i, n) ->
    check (nameBlock n == fromIntegral i)
      ("NAME entry " <> tshow i <> " is not for block " <> tshow i)
  let meta = arcMeta arc
      executable = metaFlags meta .&. 2 /= 0
  check (executable == (metaEntryBlock meta /= noEntry))
    "META.entryBlock must be absent exactly when the unit is not executable"
  when (metaFlags meta .&. 1 /= 0) $ do
    check (metaFlags meta .&. 2 == 0) "a runtime unit is not an entry point"
    check (metaFileCount meta == 0) "a runtime unit has no files"
    check (BS.null (arcSource arc)) "a runtime unit has no source"
    check (BS.all (== 0) (metaInterfaceHash meta))
      "a runtime unit has a zero interfaceHash"
  forM_ (arcFiles arc) $ \f -> do
    check (fromIntegral (filePath f) < length (arcStrings arc))
      "FILE.pathString is outside STR"
    check (fileSourceOffset f + fileSourceLength f <= fromIntegral (BS.length (arcSource arc)))
      "FILE source range is outside SRC"
    check (BS.length (fileSourceHash f) == 32) "FILE.sourceHash must be 32 bytes"
  forM_ (arcArgTuples arc) $ \t ->
    forM_ (argTupleTypes t) $ \ty ->
      check (fromIntegral ty < length (arcTypes arc)) "tuple type index is outside TYPE"
  forM_ (arcEnums arc) $ \e -> do
    check (fromIntegral (enumName e) < length (arcStrings arc)) "enum name is outside STR"
    forM_ (enumParams e) $ \p ->
      check (fromIntegral p < length (arcStrings arc)) "enum parameter is outside STR"
    forM_ (enumCases e) $ \c -> do
      check (fromIntegral (caseName c) < length (arcStrings arc)) "case name is outside STR"
      forM_ (caseFields c) $ \f -> do
        check (fromIntegral (fieldName f) < length (arcStrings arc)) "field name is outside STR"
        check (fromIntegral (fieldType f) < length (arcTypes arc)) "field type is outside TYPE"
  forM_ (arcHandlers arc) $ \h -> do
    check (fromIntegral (handlerEffect h) < length (arcEffects arc)) "handler effect is outside EFF"
    check (fromIntegral (handlerThen h) < length (arcBlocks arc)) "handler then block is outside CODE"
    forM_ (handlerClauses h) $ \c -> do
      check (fromIntegral (clauseBlock c) < length (arcBlocks arc)) "handler clause block is outside CODE"
      check (clauseFlags c .&. 0xfffffffe == 0)
        ("handler clause has unknown flags " <> tshow (clauseFlags c))
  forM_ (arcExports arc) $ \e -> do
    check (fromIntegral (exportModule e) < length (arcStrings arc)) "export module is outside STR"
    check (fromIntegral (exportName e) < length (arcStrings arc)) "export name is outside STR"
    when (exportFlags e .&. 1 == 0) $
      checkExportTarget e
  forM_ (arcImports arc) $ \i -> do
    check (fromIntegral (importUnit i) < length (arcStrings arc)) "import unit is outside STR"
    check (fromIntegral (importModule i) < length (arcStrings arc)) "import module is outside STR"
    check (fromIntegral (importName i) < length (arcStrings arc)) "import name is outside STR"
  forM_ (arcGlobals arc) $ \g -> do
    check (fromIntegral (globalName g) < length (arcStrings arc)) "global name is outside STR"
    check (globalInitBlock g == noEntry || fromIntegral (globalInitBlock g) < length (arcBlocks arc))
      "global initializer is outside CODE"
  forM_ (arcEffects arc) $ \e -> do
    check (fromIntegral (effectName e) < length (arcStrings arc)) "effect name is outside STR"
    forM_ (effectOps e) $ \o ->
      check (fromIntegral (effectOpName o) < length (arcStrings arc)) "operation name is outside STR"
  forM_ (arcNatives arc) $ \n -> do
    check (fromIntegral (nativeModule n) < length (arcStrings arc)) "native module is outside STR"
    check (fromIntegral (nativeName n) < length (arcStrings arc)) "native name is outside STR"
  forM_ (arcSpans arc) $ \s ->
    check (spanFile s == noEntry || fromIntegral (spanFile s) < length (arcFiles arc))
      "span file is outside FILE"
  forM_ (arcNames arc) $ \n -> do
    check (fromIntegral (nameBlock n) < length (arcBlocks arc)) "name block is outside CODE"
    forM_ (nameBindings n) $ \b -> do
      check (fromIntegral (nameString b) < length (arcStrings arc)) "name is outside STR"
      check (nameMutability b <= mutImm) "name mutability is invalid"
  where
    checkExportTarget e = case exportKind e of
      1 -> checkIndex (exportTarget e) (length (arcBlocks arc)) "code"
      2 -> checkIndex (exportTarget e) (length (arcGlobals arc)) "global"
      9 -> checkIndex (exportTarget e) (length (arcGlobals arc)) "global"
      3 -> checkIndex (exportTarget e) (length (arcTypes arc)) "type"
      4 -> checkIndex (exportTarget e) (length (arcEffects arc)) "effect"
      5 -> checkIndex (exportTarget e) (sum (map (length . effectOps) (arcEffects arc))) "operation"
      6 -> checkIndex (exportTarget e) (length (arcNatives arc)) "native"
      7 -> checkIndex (exportTarget e) (length (arcEnums arc)) "enum"
      8 -> Left (BamseError Nothing "a row export has no runtime target")
      _ -> Left (BamseError Nothing ("unknown export kind " <> tshow (exportKind e)))
    checkIndex v n what =
      unless (fromIntegral v < n)
        (Left (BamseError Nothing ("export target is outside " <> what)))

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | A canonical finite float has no trailing zero in its coefficient and
--   represents zero as @0e0@ (BS6).
canonicalFloat :: FloatConst -> Bool
canonicalFloat = \case
  FloatFinite 0 0 -> True
  FloatFinite coeff _
    | coeff == 0 -> False
    | otherwise -> coeff `mod` 10 /= 0
  _ -> True

-- | 'True' when the list is strictly increasing, which is how the canonical
--   writer proves a table is sorted and free of duplicates (BS7).
strictlyAscending :: Ord a => [a] -> Bool
strictlyAscending (a:b:rest) = a < b && strictlyAscending (b:rest)
strictlyAscending _ = True

-- ---------------------------------------------------------------------------
-- Disassembly
-- ---------------------------------------------------------------------------

-- | A deterministic textual disassembly.  It shows the preamble, every table
--   and every instruction with its source span, which is what @dump bamse@
--   prints (schema §9).
disassemble :: Archive -> Text
disassemble arc = T.unlines (header ++ files ++ strings ++ constants
  ++ types ++ enums ++ tuples ++ patterns ++ handlers ++ blocks
  ++ exports ++ imports ++ globals ++ effects ++ natives ++ spans)
  where
    meta = arcMeta arc

    header =
      [ "bamse " <> tshow formatVersion
      , "unit " <> metaUnitKey meta
      , "compiler " <> metaCompilerVersion meta
      , "builtin " <> tshow (metaBuiltinVersion meta)
      , "interface sha256:" <> hex (metaInterfaceHash meta)
      , "entry " <> (if metaEntryBlock meta == noEntry
                      then "none"
                      else "#" <> tshow (metaEntryBlock meta))
      ]

    files =
      ("files " <> tshow (length (arcFiles arc)))
        : [ "  #" <> tshow i <> " " <> strOf (filePath f)
              <> " sha256:" <> hex (fileSourceHash f)
              <> " " <> tshow (fileSourceOffset f) <> "+" <> tshow (fileSourceLength f)
          | (i, f) <- zip [0 :: Int ..] (arcFiles arc) ]

    strings =
      ("strings " <> tshow (length (arcStrings arc)))
        : [ "  #" <> tshow i <> " " <> showText s
          | (i, s) <- zip [0 :: Int ..] (arcStrings arc) ]

    constants =
      ("constants " <> tshow (length (arcConstants arc)))
        : [ "  #" <> tshow i <> " " <> showConstant c
          | (i, c) <- zip [0 :: Int ..] (arcConstants arc) ]

    types =
      ("types " <> tshow (length (arcTypes arc)))
        : [ "  #" <> tshow i <> " " <> typeText t
          | (i, t) <- zip [0 :: Int ..] (arcTypes arc) ]

    enums =
      ("enums " <> tshow (length (arcEnums arc)))
        : concat [ (("  #" <> tshow i <> " " <> strOf (enumName e)
                       <> " params " <> T.intercalate " " (map strOf (enumParams e)))
                     : [ "    case " <> strOf (caseName c)
                           <> if null (caseFields c) then ""
                              else " (" <> T.intercalate ", "
                                [ mutText (fieldMutability f) <> " "
                                    <> strOf (fieldName f) <> " : #"
                                    <> tshow (fieldType f)
                                | f <- caseFields c ] <> ")"
                       | c <- enumCases e ])
                   | (i, e) <- zip [0 :: Int ..] (arcEnums arc) ]

    tuples =
      ("tuples " <> tshow (length (arcArgTuples arc)))
        : [ "  #" <> tshow i <> " ("
              <> T.intercalate ", " ["#" <> tshow t | t <- argTupleTypes tup]
              <> ")"
          | (i, tup) <- zip [0 :: Int ..] (arcArgTuples arc) ]

    patterns =
      ("patterns " <> tshow (length (arcPatterns arc)))
        : [ "  #" <> tshow i <> " " <> patternKindName (patternKind p)
              <> " " <> patternText p
          | (i, p) <- zip [0 :: Int ..] (arcPatterns arc) ]

    handlers =
      ("handlers " <> tshow (length (arcHandlers arc)))
        : concat [ (("  #" <> tshow i <> " effect #" <> tshow (handlerEffect h)
                       <> " then #" <> tshow (handlerThen h)
                       <> " captures " <> tshow (length (handlerCaptures h)))
                     : [ "    op #" <> tshow (clauseOperation c)
                           <> " arity " <> tshow (clauseArity c)
                           <> " block #" <> tshow (clauseBlock c)
                           <> " flags " <> tshow (clauseFlags c)
                       | c <- handlerClauses h ])
                   | (i, h) <- zip [0 :: Int ..] (arcHandlers arc) ]

    blocks =
      ("blocks " <> tshow (length (arcBlocks arc)))
        : concat [ (("  #" <> tshow i <> " " <> strOf (blockName b)
                       <> " arity=" <> tshow (blockArity b)
                       <> " free=" <> tshow (blockFreeVars b)
                       <> " frame=" <> tshow (blockFrameSlots b))
                     : [ instructionLine j insn
                       | (j, insn) <- instructionRange b ])
                   | (i, b) <- zip [0 :: Int ..] (arcBlocks arc) ]

    instructionRange b =
      take (fromIntegral (blockCodeLength b))
        (drop (fromIntegral (blockCodeOffset b))
          (zip [0 :: Int ..] (arcInstructions arc)))

    instructionLine j insn =
      "    " <> pad 4 (tshow j) <> " " <> opcodeName (instrOpcode insn)
        <> flagSuffix insn <> operands insn <> spanComment j

    flagSuffix insn = case instrOpcode insn of
      OpClosure
        | instrFlags insn .&. 2 /= 0 -> ".value"
      OpSelfClosure
        | instrFlags insn .&. 2 /= 0 -> ".deferred"
      OpOperationValue
        | instrFlags insn .&. 2 /= 0 -> ".lexical"
      OpFieldGet
        | instrFlags insn .&. 2 /= 0 -> ".box"
      OpFreeze
        | instrFlags insn .&. 2 /= 0 -> ".value"
      _
        | instrFlags insn .&. 1 /= 0 -> ".delayed"
        | otherwise -> ""

    operands insn =
      let ops = instrOperands insn
          parts = case instrOpcode insn of
            OpConst -> [constRef (ops !! 0)]
            OpLoadLocal -> ["slot " <> tshow (ops !! 0)]
            OpStoreLocal -> ["slot " <> tshow (ops !! 0)]
            OpLoadCap -> ["depth " <> tshow (ops !! 0), "index " <> tshow (ops !! 1)]
            OpLoadGlobal -> [ref32 (ops !! 0)]
            OpStoreGlobal -> [ref32 (ops !! 0)]
            OpJump -> ["@" <> tshow (ops !! 0)]
            OpJumpIf -> ["@" <> tshow (ops !! 0)]
            OpJumpIfNot -> ["@" <> tshow (ops !! 0)]
            OpClosure -> [ref32 (ops !! 0), "captures " <> tshow (ops !! 1)]
            OpCall -> [tshow (ops !! 0) <> " args", continuation (ops !! 1)]
            OpTailCall -> [tshow (ops !! 0) <> " args"]
            OpConstruct -> [constRef (ops !! 0), tshow (ops !! 1) <> " fields"]
            OpFieldGet -> ["field " <> tshow (ops !! 0)
                          , mutText (fromIntegral (ops !! 1))]
            OpFieldSet -> ["path length " <> tshow (ops !! 0)
                          , "base " <> mutText (fromIntegral (ops !! 1))]
            OpMatch -> ["pattern #" <> tshow (ops !! 0)]
            OpPerform -> [ref32 (ops !! 0), tshow (ops !! 1) <> " args"]
            OpHandle -> ["handler #" <> tshow (ops !! 0)
                        , "body #" <> tshow (ops !! 1)
                        , "cont " <> tshow (ops !! 2)]
            OpNative -> ["native #" <> tshow (ops !! 0), tshow (ops !! 1) <> " args"]
            OpNativeValue -> ["native #" <> tshow (ops !! 0)]
            OpFresh -> []
            OpLoadVar -> ["slot " <> tshow (ops !! 0)]
            OpLoadCapVar -> ["depth " <> tshow (ops !! 0)
                            , "index " <> tshow (ops !! 1)]
            OpStoreVar -> ["slot " <> tshow (ops !! 0)]
            OpFreshVar -> []
            OpStoreCapVar -> ["depth " <> tshow (ops !! 0)
                             , "index " <> tshow (ops !! 1)]
            OpForkVar -> ["slot " <> tshow (ops !! 0)]
            OpForkCapVar -> ["depth " <> tshow (ops !! 0)
                            , "index " <> tshow (ops !! 1)]
            OpOperationValue -> [ref32 (ops !! 0)]
            OpFreeze -> [ ref32 (ops !! 0)
                        , tshow (ops !! 1) <> " captures" ]
            OpSelfClosure -> [ ref32 (ops !! 0)
                             , "captures " <> tshow (ops !! 1)
                             , "self " <> tshow (ops !! 2) ]
            OpTypeApp -> ["tuple #" <> tshow (ops !! 0)]
            OpArray -> [tshow (ops !! 0) <> " elements"]
            OpCase -> [ constRef (ops !! 0)
                      , tshow (ops !! 1) <> " fields"
                      , "@" <> tshow (ops !! 2) ]
            OpTestConst -> [constRef (ops !! 0), "@" <> tshow (ops !! 1)]
            OpCaseField -> ["field " <> tshow (ops !! 0)]
            OpPairGet -> ["component " <> tshow (ops !! 0)]
            OpArrayTest -> [ tshow (ops !! 0) <> " elements"
                           , if ops !! 1 == 0 then "exactly" else "at least"
                           , "@" <> tshow (ops !! 2) ]
            OpArrayField -> ["element " <> tshow (ops !! 0)]
            OpArrayRest -> ["after " <> tshow (ops !! 0)]
            _ -> []
      in if null parts then "" else " " <> T.intercalate ", " parts

    continuation c
      | c .&. (1 `shiftL` 30) /= 0 = "slot #" <> tshow (c .&. (2 ^ (30 :: Int) - 1))
      | otherwise = "@" <> tshow c

    ref32 r
      | r .&. (1 `shiftL` 31) /= 0 =
          "import #" <> tshow (r .&. (2 ^ (31 :: Int) - 1))
      | otherwise = "local #" <> tshow r

    constRef i = "#" <> tshow i <> maybe "" (\c -> " (" <> showConstant c <> ")")
      (nth (arcConstants arc) i)

    spanComment j = case nth (arcSpans arc) (fromIntegral j :: Word32) of
      Nothing -> ""
      Just s
        | spanFile s == noEntry -> ""
        | otherwise -> " ; " <> fileOf (spanFile s) <> ":"
            <> tshow (spanStartLine s) <> ":" <> tshow (spanStartColumn s)
            <> "-" <> tshow (spanEndLine s) <> ":" <> tshow (spanEndColumn s)

    exports =
      ("exports " <> tshow (length (arcExports arc)))
        : [ "  " <> exportKindName (exportKind e) <> " " <> strOf (exportName e)
              <> " -> #" <> tshow (exportTarget e)
              <> if exportFlags e .&. 1 /= 0 then " (not compiled)" else ""
              <> " [" <> strOf (exportModule e) <> "]"
          | e <- arcExports arc ]

    imports =
      ("imports " <> tshow (length (arcImports arc)))
        : [ "  " <> strOf (importUnit i) <> " " <> exportKindName (importKind i)
              <> " " <> strOf (importName i)
              <> " [" <> strOf (importModule i) <> "]"
          | i <- arcImports arc ]

    globals =
      ("globals " <> tshow (length (arcGlobals arc)))
        : [ "  #" <> tshow i <> " " <> strOf (globalName g)
              <> " init " <> (if globalInitBlock g == noEntry
                               then "none"
                               else "#" <> tshow (globalInitBlock g))
              <> " flags " <> tshow (globalFlags g)
          | (i, g) <- zip [0 :: Int ..] (arcGlobals arc) ]

    effects =
      ("effects " <> tshow (length (arcEffects arc)))
        : concat [ (("  #" <> tshow i <> " " <> strOf (effectName e))
                     : [ "    op #" <> tshow j <> " " <> strOf (effectOpName o)
                           <> " arity " <> tshow (effectOpArity o)
                       | (j, o) <- zip [0 :: Int ..] (effectOps e) ])
                   | (i, e) <- zip [0 :: Int ..] (arcEffects arc) ]

    natives =
      ("natives " <> tshow (length (arcNatives arc)))
        : [ "  #" <> tshow i <> " " <> strOf (nativeModule n) <> "."
              <> strOf (nativeName n) <> " arity " <> tshow (nativeArity n)
              <> " flags " <> tshow (nativeFlags n)
          | (i, n) <- zip [0 :: Int ..] (arcNatives arc) ]

    spans = ["spans " <> tshow (length (arcSpans arc))]

    strOf i = maybe ("#" <> tshow i) id (nth (arcStrings arc) i)

    fileOf i = case nth (arcFiles arc) i of
      Just f -> strOf (filePath f)
      Nothing -> "#" <> tshow i

    showConstant = \case
      CInt n -> "int " <> tshow n
      CFloat f -> "float " <> showFloat f
      CString i -> "string #" <> tshow i <> " (" <> showText (strOf i) <> ")"
      CBytes b -> "bytes " <> tshow (BS.length b)
      CCtor name ty arity muts ->
        "ctor " <> strOf name <> " type #" <> tshow ty
          <> " arity " <> tshow arity
          <> " [" <> T.intercalate "," (map mutText muts) <> "]"
      CBoolean True -> "boolean true"
      CBoolean False -> "boolean false"
      CNil -> "nil"

    showFloat = \case
      FloatFinite coeff expo -> tshow coeff <> "e" <> tshow expo
      FloatPosInf -> "+inf"
      FloatNegInf -> "-inf"
      FloatNaN -> "nan"

    showText t = "\"" <> T.replace "\"" "\\\"" t <> "\""

    pad n t = T.replicate (max 0 (n - T.length t)) "0" <> t

    hex = TE.decodeUtf8 . bytesToHex . BS.unpack

    bytesToHex = BS.pack . concatMap byteHex

    byteHex w = [ hexDigit (w `div` 16), hexDigit (w `mod` 16) ]

    hexDigit w
      | w < 10 = 48 + w
      | otherwise = 87 + w

    nth xs i
      | i < 0 = Nothing
      | otherwise = case drop (fromIntegral i) xs of
          (x:_) -> Just x
          [] -> Nothing

patternKindName :: PatternKind -> Text
patternKindName = \case
  PatternLiteral -> "literal"
  PatternBind -> "bind"
  PatternAs -> "as"
  PatternCast -> "cast"
  PatternWildcard -> "wildcard"
  PatternArray -> "array"
  PatternTuple -> "tuple"
  PatternConstructor -> "constructor"
  PatternVal -> "val"
  PatternStarts -> "starts"
  PatternEnds -> "ends"
  PatternRecord -> "record"

exportKindName :: Word8 -> Text
exportKindName = \case
  1 -> "code"
  2 -> "var"
  9 -> "val"
  3 -> "type"
  4 -> "effect"
  5 -> "operation"
  6 -> "native"
  7 -> "enum"
  8 -> "row"
  n -> "kind" <> tshow n

mutText :: Word8 -> Text
mutText m
  | m == mutVal = "val"
  | m == mutVar = "var"
  | m == mutImm = "imm"
  | otherwise = "mut" <> tshow m

-- ---------------------------------------------------------------------------
-- Reader
-- ---------------------------------------------------------------------------

newtype Get a = Get { runGetAt :: ByteString -> Int -> Either BamseError (a, Int) }

instance Functor Get where
  fmap f (Get g) = Get $ \bs off -> do
    (a, off') <- g bs off
    pure (f a, off')

instance Applicative Get where
  pure a = Get $ \_ off -> Right (a, off)
  Get f <*> Get g = Get $ \bs off -> do
    (h, off') <- f bs off
    (a, off'') <- g bs off'
    pure (h a, off'')

instance Monad Get where
  Get g >>= f = Get $ \bs off -> do
    (a, off') <- g bs off
    runGetAt (f a) bs off'

failAt :: Text -> Get a
failAt msg = Get $ \_ off -> Left (BamseError (Just off) msg)

need :: Int -> Get ()
need n = Get $ \bs off ->
  if off + n <= BS.length bs
  then Right ((), off)
  else Left (BamseError (Just off) ("truncated payload: need " <> tshow n <> " bytes"))

getWord8 :: Get Word8
getWord8 = do
  need 1
  Get $ \bs off -> Right (BS.index bs off, off + 1)

getWord32LE :: Get Word32
getWord32LE = do
  need 4
  Get $ \bs off ->
    let b i = fromIntegral (BS.index bs (off + i)) :: Word32
    in Right (b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24), off + 4)

getWord64LE :: Get Word64
getWord64LE = do
  need 8
  Get $ \bs off ->
    let b i = fromIntegral (BS.index bs (off + i)) :: Word64
    in Right ( b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
               .|. (b 4 `shiftL` 32) .|. (b 5 `shiftL` 40) .|. (b 6 `shiftL` 48)
               .|. (b 7 `shiftL` 56), off + 8)

getBytes :: Int -> Get ByteString
getBytes n = do
  need n
  Get $ \bs off -> Right (BS.take n (BS.drop off bs), off + n)

getText :: Get Text
getText = do
  n <- getWord32LE
  when (n > 0x7fffffff) (failAt "string length is too large")
  b <- getBytes (fromIntegral n)
  case TE.decodeUtf8' b of
    Left _ -> failAt "string is not valid UTF-8"
    Right t -> pure t

getInt :: Get Integer
getInt = do
  sign <- getWord8
  when (sign > 1) (failAt "integer sign is not 0 or 1")
  len <- getWord32LE
  when (len > 0x7fffffff) (failAt "integer length is too large")
  mag <- getBytes (fromIntegral len)
  when (not (BS.null mag) && BS.head mag == 0)
    (failAt "integer magnitude has a leading zero")
  let magnitude = BS.foldl' (\acc w -> acc * 256 + fromIntegral w) 0 mag
  when (sign == 1 && magnitude == 0) (failAt "negative zero is not canonical")
  pure (if sign == 1 then negate magnitude else magnitude)

getFloat :: Get FloatConst
getFloat = do
  kind <- getWord8
  case kind of
    0 -> FloatFinite <$> getInt <*> (fromIntegral <$> getWord64LE)
    1 -> pure FloatPosInf
    2 -> pure FloatNegInf
    3 -> pure FloatNaN
    _ -> failAt "unknown float kind"

data RawSections = RawSections
  { rawMeta :: Maybe Meta
  , rawFiles :: Maybe [FileEntry]
  , rawStrings :: Maybe [Text]
  , rawConstants :: Maybe [Constant]
  , rawTypes :: Maybe ([TypeEntry], [EnumEntry], [ArgTuple])
  , rawPatterns :: Maybe [PatternEntry]
  , rawHandlers :: Maybe [HandlerEntry]
  , rawCode :: Maybe ([Block], [Instruction])
  , rawExports :: Maybe ([Export], [Import])
  , rawGlobals :: Maybe [Global]
  , rawEffects :: Maybe [EffectEntry]
  , rawNatives :: Maybe [NativeEntry]
  , rawSpans :: Maybe [SpanEntry]
  , rawNames :: Maybe [NameEntry]
  , rawSource :: Maybe ByteString
  , rawDebug :: Maybe ByteString
  }

emptyRaw :: RawSections
emptyRaw = RawSections Nothing Nothing Nothing Nothing Nothing Nothing Nothing
  Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

parseArchive :: ByteString -> Either BamseError Archive
parseArchive bs = do
  ((sections, headerEnd), _) <- runGetAt parseHeader bs 0
  validateRanges headerEnd sections
  let required = ["META", "FILE", "STR ", "CST ", "TYPE", "CODE", "SYM ",
                  "GLOB", "EFF ", "NAT ", "SPAN", "NAME", "SRC "]
      present = map (\(tag, _, _) -> tag) sections
  forM_ required $ \tag ->
    unless (tag `elem` present) $
      Left (BamseError (Just 0) ("required section " <> T.pack (show tag) <> " is missing"))
  forM_ sections $ \(tag, off, len) ->
    unless (off >= headerEnd && off + len <= BS.length bs) $
      Left (BamseError (Just off)
        (T.pack (show tag) <> " is outside the archive"))
  raw <- foldM (parseOne bs) emptyRaw sections
  strings <- require "STR " (rawStrings raw)
  files <- require "FILE" (rawFiles raw)
  constants <- require "CONST" (rawConstants raw)
  (types, enums, tuples) <- require "TYPE" (rawTypes raw)
  code <- require "CODE" (rawCode raw)
  (exports, imports) <- require "SYM " (rawExports raw)
  globals <- require "GLOB" (rawGlobals raw)
  effects <- require "EFF " (rawEffects raw)
  natives <- require "NAT " (rawNatives raw)
  spans <- require "SPAN" (rawSpans raw)
  names <- require "NAME" (rawNames raw)
  source <- require "SRC " (rawSource raw)
  meta <- require "META" (rawMeta raw)
  let archive = Archive
        { arcMeta = meta
        , arcFiles = files
        , arcStrings = strings
        , arcConstants = constants
        , arcTypes = types
        , arcEnums = enums
        , arcArgTuples = tuples
        , arcPatterns = maybe [] id (rawPatterns raw)
        , arcHandlers = maybe [] id (rawHandlers raw)
        , arcBlocks = fst code
        , arcInstructions = snd code
        , arcExports = exports
        , arcImports = imports
        , arcGlobals = globals
        , arcEffects = effects
        , arcNatives = natives
        , arcSpans = spans
        , arcNames = names
        , arcSource = source
        , arcDebug = rawDebug raw
        }
  validateArchive archive
  pure archive
  where
    require name = \case
      Just x -> Right x
      Nothing -> Left (BamseError (Just 0) (name <> " did not parse"))

    parseOne input raw (tag, off, len) = do
      let body = BS.take len (BS.drop off input)
      case tag of
        "META" -> do x <- parseSection body parseMeta
                     pure raw {rawMeta = Just x}
        "FILE" -> do x <- parseSection body parseFiles
                     pure raw {rawFiles = Just x}
        "STR " -> do x <- parseSection body parseStrings
                     pure raw {rawStrings = Just x}
        "CST " -> do x <- parseSection body parseConstants
                     pure raw {rawConstants = Just x}
        "TYPE" -> do x <- parseSection body parseTypes
                     pure raw {rawTypes = Just x}
        "PAT " -> do x <- parseSection body parsePatterns
                     pure raw {rawPatterns = Just x}
        "HAND" -> do x <- parseSection body parseHandlers
                     pure raw {rawHandlers = Just x}
        "CODE" -> do x <- parseSection body parseCode
                     pure raw {rawCode = Just x}
        "SYM " -> do x <- parseSection body parseSymbols
                     pure raw {rawExports = Just x}
        "GLOB" -> do x <- parseSection body parseGlobals
                     pure raw {rawGlobals = Just x}
        "EFF " -> do x <- parseSection body parseEffects
                     pure raw {rawEffects = Just x}
        "NAT " -> do x <- parseSection body parseNatives
                     pure raw {rawNatives = Just x}
        "SPAN" -> do x <- parseSection body parseSpans
                     pure raw {rawSpans = Just x}
        "NAME" -> do x <- parseSection body parseNames
                     pure raw {rawNames = Just x}
        "SRC " -> pure raw {rawSource = Just body}
        "DBG " -> pure raw {rawDebug = Just body}
        _ -> pure raw

parseSection :: ByteString -> Get a -> Either BamseError a
parseSection body g = case runGetAt g body 0 of
  Left err -> Left err
  Right (a, end)
    | end == BS.length body -> Right a
    | otherwise -> Left (BamseError (Just end) "section has trailing bytes")

parseHeader :: Get ([(ByteString, Int, Int)], Int)
parseHeader = do
  m <- getBytes 8
  unless (m == magic) (failAt "not a BAMSE archive")
  version <- getWord32LE
  unless (version == formatVersion) $
    failAt ("unsupported BAMSE formatVersion " <> tshow version)
  count <- getWord32LE
  unless (count <= fromIntegral maxSections) (failAt "too many sections")
  entries0 <- replicateM (fromIntegral count) $ do
    tag <- getBytes 4
    _reserved <- getWord32LE
    off <- getWord64LE
    len <- getWord64LE
    pure (tag, off, len)
  end <- Get $ \_ o -> Right (o, o)
  let tags = map (\(t, _, _) -> t) entries0
  unless (length tags == length (dedup tags)) (failAt "duplicate section tag")
  let entries = [(t, fromIntegral o, fromIntegral l) | (t, o, l) <- entries0]
  pure (entries, end)
  where
    dedup = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

validateRanges :: Int -> [(ByteString, Int, Int)] -> Either BamseError ()
validateRanges headerEnd entries = do
  let sorted = sortOn (\(_, off, _) -> off) entries
  forM_ sorted $ \(tag, off, len) -> do
    unless (off >= headerEnd) $
      Left (BamseError (Just off) (T.pack (show tag) <> " starts inside the preamble"))
    unless (off `mod` 8 == 0) $
      Left (BamseError (Just off) (T.pack (show tag) <> " is not 8-byte aligned"))
    unless (len >= 0) $
      Left (BamseError (Just off) (T.pack (show tag) <> " has a negative length"))
  go sorted
  where
    go [] = Right ()
    go [_] = Right ()
    go ((_, off, len):rest@((_, nextOff, _):_)) = do
      unless (off + align8 len <= nextOff) $
        Left (BamseError (Just off) "sections overlap")
      go rest

parseMeta :: Get Meta
parseMeta = do
  flags <- getWord32LE
  builtin <- getWord32LE
  entry <- getWord32LE
  fileCount <- getWord32LE
  hash <- getBytes 32
  compiler <- getText
  key <- getText
  pure (Meta flags builtin entry fileCount hash compiler key)

parseFiles :: Get [FileEntry]
parseFiles = do
  n <- getWord32LE
  replicateM (fromIntegral n) $ FileEntry
    <$> getWord32LE
    <*> getBytes 32
    <*> getWord64LE
    <*> getWord64LE
    <*> getWord32LE

parseStrings :: Get [Text]
parseStrings = do
  n <- getWord32LE
  replicateM (fromIntegral n) getText

parseConstants :: Get [Constant]
parseConstants = do
  n <- getWord32LE
  replicateM (fromIntegral n) $ do
    tag <- getWord8
    case tag of
      1 -> CInt <$> getInt
      2 -> CFloat <$> getFloat
      3 -> CString <$> getWord32LE
      4 -> do
        len <- getWord32LE
        CBytes <$> getBytes (fromIntegral len)
      5 -> do
        name <- getWord32LE
        ty <- getWord32LE
        arity <- getWord32LE
        muts <- replicateM (fromIntegral arity) getWord8
        pure (CCtor name ty arity muts)
      6 -> do
        value <- getWord8
        if value > 1
          then failAt ("a Boolean constant is 0 or 1, not " <> tshow value)
          else pure (CBoolean (value == 1))
      7 -> pure CNil
      _ -> failAt ("unknown constant tag " <> tshow tag)

parseTypes :: Get ([TypeEntry], [EnumEntry], [ArgTuple])
parseTypes = do
  typeCount <- getWord32LE
  types <- replicateM (fromIntegral typeCount) $ do
    len <- getWord32LE
    bytes0 <- getBytes (fromIntegral len)
    case TE.decodeUtf8' bytes0 of
      Left _ -> failAt "type entry is not valid UTF-8"
      Right t -> pure (TypeEntry t)
  enumCount <- getWord32LE
  enums <- replicateM (fromIntegral enumCount) parseEnum
  tupleCount <- getWord32LE
  tuples <- replicateM (fromIntegral tupleCount) $ do
    n <- getWord32LE
    ArgTuple <$> replicateM (fromIntegral n) getWord32LE
  pure (types, enums, tuples)

parseEnum :: Get EnumEntry
parseEnum = do
  name <- getWord32LE
  params <- getWord32LE >>= \n -> replicateM (fromIntegral n) getWord32LE
  cases <- getWord32LE >>= \n -> replicateM (fromIntegral n) parseCase
  pure (EnumEntry name params cases)
  where
    parseCase = do
      name <- getWord32LE
      fields <- getWord32LE >>= \n -> replicateM (fromIntegral n) parseField
      pure (EnumCase name fields)
    parseField = EnumField <$> getWord8 <*> getWord32LE <*> getWord32LE

parsePatterns :: Get [PatternEntry]
parsePatterns = do
  n <- getWord32LE
  replicateM (fromIntegral n) $ do
    kind <- getWord8
    text <- getText
    if kind <= fromIntegral (fromEnum (maxBound :: PatternKind))
      then pure (PatternEntry (toEnum (fromIntegral kind)) text)
      else failAt ("unknown pattern kind " <> tshow kind)

parseHandlers :: Get [HandlerEntry]
parseHandlers = do
  n <- getWord32LE
  replicateM (fromIntegral n) $ do
    effect <- getWord32LE
    thenBlock <- getWord32LE
    captures <- getWord32LE >>= \m -> replicateM (fromIntegral m) parseCapture
    clauses <- getWord32LE >>= \m -> replicateM (fromIntegral m) parseClause
    pure (HandlerEntry effect thenBlock captures clauses)
  where
    parseCapture = HandlerCapture <$> getWord32LE <*> getWord32LE
    parseClause = HandlerClause <$> getWord32LE <*> getWord32LE <*> getWord32LE <*> getWord32LE

parseCode :: Get ([Block], [Instruction])
parseCode = do
  blockCount <- getWord32LE
  blocks <- replicateM (fromIntegral blockCount) parseBlock
  wordCount <- getWord32LE
  words0 <- replicateM (fromIntegral wordCount) getWord32LE
  instructions <- parseInstructions words0
  pure (blocks, instructions)
  where
    parseBlock = Block <$> getWord32LE <*> getWord32LE <*> getWord32LE
      <*> getWord32LE <*> getWord32LE <*> getWord32LE <*> getWord32LE

parseInstructions :: [Word32] -> Get [Instruction]
parseInstructions = go
  where
    go [] = pure []
    go (w:ws) = do
      let opcodeByte = fromIntegral (w .&. 0xff)
          count = fromIntegral ((w `shiftR'` 8) .&. 0xff)
          flags = fromIntegral ((w `shiftR'` 16) .&. 0xffff)
      op <- case opcodeOfCode opcodeByte of
        Just o -> pure o
        Nothing -> failAt ("unknown opcode " <> tshow opcodeByte)
      unless (count == opcodeOperands op) $
        failAt ("opcode " <> opcodeName op <> " has " <> tshow count <> " operands")
      -- The operand list is at most three words, so this check has to look at
      -- the slice, not at the rest of the stream: `length ws` walks every
      -- word that follows, which turns a unit with a large block into a
      -- quadratic parse.
      let (ops, rest) = splitAt count ws
      unless (length ops == count) $
        failAt ("truncated operands for " <> opcodeName op)
      (Instruction op flags ops :) <$> go rest

shiftR' :: Word32 -> Int -> Word32
shiftR' w n = w `div` (2 ^ n)

parseSymbols :: Get ([Export], [Import])
parseSymbols = do
  exports <- getWord32LE >>= \n -> replicateM (fromIntegral n) parseExport
  imports <- getWord32LE >>= \n -> replicateM (fromIntegral n) parseImport
  pure (exports, imports)
  where
    parseExport = Export <$> getWord8 <*> getWord32LE <*> getWord32LE
                         <*> getWord32LE <*> getWord32LE
    parseImport = Import <$> getWord32LE <*> getWord8 <*> getWord32LE <*> getWord32LE

parseGlobals :: Get [Global]
parseGlobals = do
  n <- getWord32LE
  replicateM (fromIntegral n) (Global <$> getWord32LE <*> getWord32LE <*> getWord32LE)

parseEffects :: Get [EffectEntry]
parseEffects = do
  n <- getWord32LE
  replicateM (fromIntegral n) $ do
    name <- getWord32LE
    ops <- getWord32LE >>= \m -> replicateM (fromIntegral m)
      (EffectOp <$> getWord32LE <*> getWord32LE)
    pure (EffectEntry name ops)

parseNatives :: Get [NativeEntry]
parseNatives = do
  n <- getWord32LE
  replicateM (fromIntegral n)
    (NativeEntry <$> getWord32LE <*> getWord32LE <*> getWord32LE <*> getWord32LE)

parseSpans :: Get [SpanEntry]
parseSpans = do
  n <- getWord32LE
  replicateM (fromIntegral n)
    (SpanEntry <$> getWord32LE <*> getWord32LE <*> getWord32LE <*> getWord32LE <*> getWord32LE)

parseNames :: Get [NameEntry]
parseNames = do
  n <- getWord32LE
  replicateM (fromIntegral n) $ do
    block <- getWord32LE
    bindings <- getWord32LE >>= \m -> replicateM (fromIntegral m)
      (NameBinding <$> getWord32LE <*> getWord8 <*> getWord32LE <*> getWord32LE)
    pure (NameEntry block bindings)

-- ---------------------------------------------------------------------------
-- Reader validation
-- ---------------------------------------------------------------------------

validateArchive :: Archive -> Either BamseError ()
validateArchive arc = do
  let strings = arcStrings arc
      files = arcFiles arc
      types = arcTypes arc
      enums = arcEnums arc
      constants = arcConstants arc
      blocks = arcBlocks arc
      instructions = arcInstructions arc
      effects = arcEffects arc
      natives = arcNatives arc
      check cond msg = unless cond (Left (BamseError Nothing msg))
      stringIndex i = check (fromIntegral i < length strings) "string index is outside STR"
      typeIndex i = check (fromIntegral i < length types) "type index is outside TYPE"
      blockIndex i = check (fromIntegral i < length blocks) "block index is outside CODE"
      constantIndex i = check (fromIntegral i < length constants) "constant index is outside CONST"
      handlerIndex i = check (fromIntegral i < length (arcHandlers arc)) "handler index is outside HAND"
      effectIndex i = check (fromIntegral i < length effects) "effect index is outside EFF"
      operationIndex i = check (fromIntegral i < sum (map (length . effectOps) effects))
        "operation index is outside EFF"
      nativeIndex i = check (fromIntegral i < length natives) "native index is outside NAT"

  check (BS.length (metaInterfaceHash (arcMeta arc)) == 32)
    "META.interfaceHash must be 32 bytes"
  check (metaFileCount (arcMeta arc) == fromIntegral (length files))
    "META.fileCount does not match FILE.count"
  check (metaEntryBlock (arcMeta arc) == noEntry
          || fromIntegral (metaEntryBlock (arcMeta arc)) < length blocks)
    "META.entryBlock is outside CODE"
  let meta = arcMeta arc
      executable = metaFlags meta .&. 2 /= 0
  check (executable == (metaEntryBlock meta /= noEntry))
    "META.entryBlock must be absent exactly when the unit is not executable"
  when (metaFlags meta .&. 1 /= 0) $ do
    check (metaFlags meta .&. 2 == 0) "a runtime unit is not an entry point"
    check (metaFileCount meta == 0) "a runtime unit has no files"
    check (BS.null (arcSource arc)) "a runtime unit has no source"
    check (BS.all (== 0) (metaInterfaceHash meta))
      "a runtime unit has a zero interfaceHash"
  forM_ files $ \f -> do
    stringIndex (filePath f)
    check (BS.length (fileSourceHash f) == 32) "FILE.sourceHash must be 32 bytes"
    check (fileSourceOffset f + fileSourceLength f <= fromIntegral (BS.length (arcSource arc)))
      "FILE source range is outside SRC"
  forM_ constants $ \c -> case c of
    CFloat f -> check (canonicalFloat f) "float constant is not canonical"
    CString i -> stringIndex i
    CCtor name ty arity muts -> do
      stringIndex name
      typeIndex ty
      check (fromIntegral arity == length muts) "constructor arity does not match its mutability list"
      forM_ muts $ \m -> check (m <= mutImm) "constructor mutability is invalid"
    _ -> pure ()
  forM_ types $ \t -> check (not (T.null (typeText t))) "type entry is empty"
  forM_ enums $ \e -> do
    stringIndex (enumName e)
    mapM_ stringIndex (enumParams e)
    forM_ (enumCases e) $ \c -> do
      stringIndex (caseName c)
      forM_ (caseFields c) $ \f -> do
        stringIndex (fieldName f)
        typeIndex (fieldType f)
        check (fieldMutability f <= mutImm) "enum field mutability is invalid"
  forM_ (arcArgTuples arc) $ \t ->
    forM_ (argTupleTypes t) typeIndex
  forM_ (arcHandlers arc) $ \h -> do
    effectIndex (handlerEffect h)
    blockIndex (handlerThen h)
    let opCount = case drop (fromIntegral (handlerEffect h)) effects of
          (e:_) -> length (effectOps e)
          [] -> 0
    forM_ (handlerClauses h) $ \c -> do
      blockIndex (clauseBlock c)
      check (fromIntegral (clauseOperation c) < opCount)
        "handler clause names an operation outside the effect"
  forM_ blocks $ \b -> do
    stringIndex (blockName b)
    check (fromIntegral (blockCodeOffset b) + fromIntegral (blockCodeLength b)
             <= length instructions)
      "block points outside the instruction stream"
  forM_ (zip [0 :: Int ..] instructions) $ \(i, insn) -> do
    check (length (instrOperands insn) == opcodeOperands (instrOpcode insn))
      ("instruction " <> tshow i <> " has the wrong operand count")
    validateOperands constantIndex blockIndex handlerIndex operationIndex
      nativeIndex (length (arcImports arc)) (length instructions)
      (length (arcArgTuples arc)) (length (arcPatterns arc))
      (length (arcGlobals arc)) insn
  forM_ (arcExports arc) $ \e -> do
    stringIndex (exportModule e)
    stringIndex (exportName e)
    when (exportFlags e .&. 1 == 0) $ case exportKind e of
      1 -> blockIndex (exportTarget e)
      2 -> check (fromIntegral (exportTarget e) < length (arcGlobals arc)) "export target is outside GLOB"
      9 -> check (fromIntegral (exportTarget e) < length (arcGlobals arc)) "export target is outside GLOB"
      3 -> typeIndex (exportTarget e)
      4 -> effectIndex (exportTarget e)
      5 -> check (fromIntegral (exportTarget e)
                    < sum (map (length . effectOps) effects)) "export target is outside EFF"
      6 -> nativeIndex (exportTarget e)
      7 -> check (fromIntegral (exportTarget e) < length enums) "export target is outside TYPE enums"
      8 -> Left (BamseError Nothing "a row export has no runtime target")
      _ -> Left (BamseError Nothing ("unknown export kind " <> tshow (exportKind e)))
  forM_ (arcImports arc) $ \i -> do
    stringIndex (importUnit i)
    stringIndex (importModule i)
    stringIndex (importName i)
  forM_ (arcGlobals arc) $ \g -> do
    stringIndex (globalName g)
    check (globalInitBlock g == noEntry || fromIntegral (globalInitBlock g) < length blocks)
      "global initializer is outside CODE"
  forM_ effects $ \e -> do
    stringIndex (effectName e)
    forM_ (effectOps e) $ \o -> stringIndex (effectOpName o)
  forM_ natives $ \n -> do
    stringIndex (nativeModule n)
    stringIndex (nativeName n)
  forM_ (arcSpans arc) $ \s ->
    check (spanFile s == noEntry || fromIntegral (spanFile s) < length files)
      "span file is outside FILE"
  check (length (arcSpans arc) == length instructions)
    "SPAN must have one entry per instruction"
  check (length (arcNames arc) == length blocks)
    "NAME must have one entry per block"
  forM_ (zip [0 :: Int ..] (arcNames arc)) $ \(i, n) -> do
    check (nameBlock n == fromIntegral i)
      ("NAME entry " <> tshow i <> " is not for block " <> tshow i)
    blockIndex (nameBlock n)
    forM_ (nameBindings n) $ \b -> do
      stringIndex (nameString b)
      check (nameMutability b <= mutImm) "name mutability is invalid"
  where
    validateOperands constantIndex blockIndex handlerIndex operationIndex
      nativeIndex importCount count tupleCount patternCount globalCount insn =
      let op = instrOpcode insn
          ops = instrOperands insn
          at i = ops !! i
      in do
        -- Bit 1 is CLOSURE's `value` flag, FRESHVAR's `quiet` flag,
        -- SELFCLOSURE's `deferred` flag and OPVALUE's `lexical` flag; bit 0
        -- is the delayed flag of the instructions that have a deferred form.
        if op == OpClosure
          then unless (instrFlags insn .&. 0xfffd == 0) $
                 Left (BamseError Nothing
                   ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else if op == OpFreshVar
            then unless (instrFlags insn .&. 0xfffd == 0) $
                   Left (BamseError Nothing
                     ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else if op == OpSelfClosure
            then unless (instrFlags insn .&. 0xfffd == 0) $
                   Left (BamseError Nothing
                     ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else if op == OpOperationValue
            then unless (instrFlags insn .&. 0xfffd == 0) $
                   Left (BamseError Nothing
                     ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else if op == OpCaseField
            then unless (instrFlags insn == 0) $
                 Left (BamseError Nothing
                   ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else if op == OpFieldGet
            then unless (instrFlags insn .&. 0xfffd == 0) $
                 Left (BamseError Nothing
                   ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else if op == OpFreeze
            then unless (instrFlags insn .&. 0xfffc == 0) $
                   Left (BamseError Nothing
                     ("instruction has unknown flags " <> tshow (instrFlags insn)))
          else do
            unless (instrFlags insn .&. 0xfffe == 0) $
              Left (BamseError Nothing
                ("instruction has unknown flags " <> tshow (instrFlags insn)))
            unless (op `elem` [OpCall, OpTailCall, OpNative, OpPerform
                              , OpHandle]) $
              unless (instrFlags insn == 0) $
                Left (BamseError Nothing
                  ("opcode " <> opcodeName op <> " does not take flags"))
        case op of
          OpConst -> constantIndex (at 0)
          OpLoadGlobal -> checkGlobalRef (at 0)
          OpStoreGlobal -> checkGlobalRef (at 0)
          OpJump -> checkTarget (at 0)
          OpJumpIf -> checkTarget (at 0)
          OpJumpIfNot -> checkTarget (at 0)
          OpClosure
            | at 0 .&. (1 `shiftL` 31) /= 0 ->
                unless (fromIntegral (at 0 .&. (2 ^ (31 :: Int) - 1)) < importCount) $
                  Left (BamseError Nothing "import index is outside SYM imports")
            | otherwise -> blockIndex (at 0)
          OpCall -> do
            let cont = at 1
            if cont .&. (1 `shiftL` 30) /= 0
              then pure ()
              else checkTarget cont
          OpConstruct -> constantIndex (at 0)
          -- The second operand of a field read is the field's mutability: a
          -- `var` one makes the machine log the read the interpreter logs.
          -- A field write carries the same byte for its base flag, and the
          -- path length that precedes it is a count, not an index.
          OpFieldGet -> checkMutability (at 1)
          OpFieldSet -> checkMutability (at 1)
          OpMatch -> unless (fromIntegral (at 0) < patternCount) $
            Left (BamseError Nothing "pattern index is outside PAT")
          OpCase -> do
            constantIndex (at 0)
            checkTarget (at 2)
          OpTestConst -> do
            constantIndex (at 0)
            checkTarget (at 1)
          OpArrayTest -> checkTarget (at 2)
          OpArrayField -> pure ()
          OpArrayRest -> pure ()
          OpCaseField -> pure ()
          OpPairGet -> pure ()
          OpPerform -> operationIndex (at 0)
          OpOperationValue -> operationIndex (at 0)
          OpHandle -> do
            _ <- handlerIndex (at 0)
            blockIndex (at 1)
            checkTarget (at 2)
          OpNative -> nativeIndex (at 0)
          OpNativeValue -> nativeIndex (at 0)
          OpFresh -> pure ()
          -- The slot is a frame position, not a table index, so there is
          -- nothing to check: a slot the block never allocated reads as empty,
          -- exactly as a plain @LOADLOCAL@ of it would.
          OpLoadVar -> pure ()
          OpLoadCapVar -> pure ()
          OpStoreVar -> pure ()
          OpFreshVar -> pure ()
          OpStoreCapVar -> pure ()
          OpForkVar -> pure ()
          OpForkCapVar -> pure ()
          -- A value freeze names no block; a lazy one runs the block it names
          -- when the snapshot is forced.
          OpFreeze
            | instrFlags insn .&. 2 /= 0 ->
                unless (at 0 == 0 && at 1 == 0) $
                  Left (BamseError Nothing "a value FREEZE takes no block or captures")
            | otherwise -> blockIndex (at 0)
          OpSelfClosure -> do
            blockIndex (at 0)
            unless (at 2 <= at 1) $
              Left (BamseError Nothing "SELFCLOSURE's self index is outside the captures")
          OpTypeApp -> unless (fromIntegral (at 0) < tupleCount) $
            Left (BamseError Nothing "tuple index is outside TYPE")
          _ -> pure ()
      where
        checkTarget t = unless (fromIntegral t < count) $
          Left (BamseError Nothing "jump target is outside CODE")
        checkGlobalRef w
          | w .&. (1 `shiftL` 31) /= 0 =
              unless (fromIntegral (w .&. (2 ^ (31 :: Int) - 1)) < importCount) $
                Left (BamseError Nothing "import index is outside SYM imports")
          | otherwise =
              unless (fromIntegral w < globalCount) $
                Left (BamseError Nothing "global index is outside GLOB")
        checkMutability m = unless (m <= fromIntegral mutImm) $
          Left (BamseError Nothing "field mutability is invalid")
