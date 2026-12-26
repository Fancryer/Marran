{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The BAMSE codec: canonical bytes, a round-trip over every table and every
--   opcode, and the malformed archives that must become @E0024@ rather than an
--   exception.
module BamseSpec (bamseSpec) where

import Data.Bits (shiftL)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word16, Word32)
import qualified Data.Text as T
import Test.Hspec

import Bamse
import ErrorContext (Diagnostic(..))

-- | A small unit that uses every table: files, strings, constants, types,
--   enums, tuples, patterns, handlers, blocks, symbols, globals, effects,
--   natives, spans and names.
sampleArchive :: Archive
sampleArchive = Archive
  { arcMeta = Meta
      { metaFlags = 2
      , metaBuiltinVersion = 1
      , metaEntryBlock = 0
      , metaFileCount = 1
      , metaInterfaceHash = BS.replicate 32 7
      , metaCompilerVersion = "0.2.9.0-alpha"
      , metaUnitKey = "src/Base.marr"
      }
  , arcFiles = [FileEntry 6 (BS.replicate 32 9) 0 24 0]
  , arcStrings =
      ["", "A", "B", "Base", "a0", "main", "src/Base.marr", "x"]
  , arcConstants =
      [ CInt 42
      , CFloat (FloatFinite 1 (-1))
      , CString 5
      , CBytes "abc"
      , CCtor 3 1 1 [mutVar]
      , CBoolean True
      , CNil
      ]
  , arcTypes = [TypeEntry "()", TypeEntry "Int"]
  , arcEnums =
      [ EnumEntry 3 [4]
          [ EnumCase 1 [EnumField mutVal 7 0]
          , EnumCase 2 []
          ] ]
  , arcArgTuples = [ArgTuple [0, 1]]
  , arcPatterns = [PatternEntry PatternLiteral "1"]
  , arcHandlers =
      [HandlerEntry 0 1 [HandlerCapture 0 0] [HandlerClause 0 2 2 0]]
  , arcBlocks =
      [ Block 5 1 0 2 0 4 0
      , Block 0 1 0 1 4 1 0
      , Block 1 0 0 0 5 1 0
      ]
  , arcInstructions =
      [ Instruction OpConst 0 [0]
      , Instruction OpLoadLocal 0 [0]
      , Instruction OpCall 0 [1, 4]
      , Instruction OpReturn 0 []
      , Instruction OpReturn 0 []
      , Instruction OpReturn 0 []
      ]
  , arcExports =
      [ Export 1 6 5 0 0
      , Export 7 6 4 0 0
      ]
  , arcImports = [Import 6 1 6 5]
  , arcGlobals = [Global 7 1 0]
  , arcEffects = [EffectEntry 3 [EffectOp 5 1]]
  , arcNatives = [NativeEntry 3 5 1 0]
  , arcSpans =
      [ SpanEntry 0 1 1 1 8
      , SpanEntry 0 1 9 1 12
      , SpanEntry noEntry 0 0 0 0
      , SpanEntry 0 2 1 2 4
      , SpanEntry 0 2 5 2 9
      , SpanEntry 0 2 10 2 12
      ]
  , arcNames =
      [ NameEntry 0 [NameBinding 5 mutVal 0 0]
      , NameEntry 1 []
      , NameEntry 2 []
      ]
  , arcSource = "funct main () : () = ()\n"
  , arcDebug = Just "labels"
  }

-- | One block that contains every opcode of the first closed set.
opcodeArchive :: Archive
opcodeArchive = Archive
  { arcMeta = Meta
      { metaFlags = 2
      , metaBuiltinVersion = 1
      , metaEntryBlock = 0
      , metaFileCount = 0
      , metaInterfaceHash = BS.replicate 32 1
      , metaCompilerVersion = "0.2.9.0-alpha"
      , metaUnitKey = "src/Base.marr"
      }
  , arcFiles = []
  , arcStrings = [""]
  , arcConstants = [CInt 0]
  , arcTypes = [TypeEntry "Int"]
  , arcEnums = [EnumEntry 0 [] [EnumCase 0 []]]
  , arcArgTuples = [ArgTuple [0]]
  , arcPatterns = [PatternEntry PatternBind "_"]
  , arcHandlers = [HandlerEntry 0 0 [] [HandlerClause 0 0 0 0]]
  , arcBlocks = [Block 0 0 0 0 0 (fromIntegral (length allOpcodes)) 0]
  , arcInstructions = zipWith insn allOpcodes operandLists
  , arcExports = [Export k 0 0 0 0 | k <- [1 .. 7]]
  , arcImports = [Import 0 1 0 0]
  , arcGlobals = [Global 0 0 0]
  , arcEffects = [EffectEntry 0 [EffectOp 0 0]]
  , arcNatives = [NativeEntry 0 0 0 0]
  , arcSpans = replicate (length allOpcodes) (SpanEntry noEntry 0 0 0 0)
  , arcNames = [NameEntry 0 []]
  , arcSource = ""
  , arcDebug = Nothing
  }
  where
    allOpcodes :: [Opcode]
    allOpcodes =
      [ OpNop, OpConst, OpLoadLocal, OpStoreLocal, OpLoadCap
      , OpLoadGlobal, OpStoreGlobal, OpPop, OpDup, OpSwap
      , OpJump, OpJumpIf, OpJumpIfNot, OpClosure, OpCall
      , OpTailCall, OpReturn, OpConstruct, OpFieldGet, OpFieldSet
      , OpMatch, OpRaise, OpPerform, OpHandle, OpResume
      , OpNative, OpForce, OpTypeApp, OpArray, OpPair
      , OpCase, OpTestConst, OpCaseField, OpPairGet
      , OpArrayTest, OpArrayField, OpArrayRest
      , OpNativeValue, OpFresh, OpSelfClosure
      , OpLoadVar, OpLoadCapVar, OpStoreVar, OpFreshVar
      , OpStoreCapVar, OpForkVar, OpForkCapVar, OpOperationValue
      , OpFreeze
      , OpIntAdd, OpIntSub, OpIntMul, OpIntEq, OpIntNeq
      , OpIntLt, OpIntGt, OpIntLe, OpIntGe
      ]

    insn :: Opcode -> [Word32] -> Instruction
    insn op = Instruction op 0

    operandLists =
      [ []
      , [0]
      , [0]
      , [0]
      , [0, 0]
      , [0]
      , [0]
      , []
      , []
      , []
      , [0]
      , [0]
      , [0]
      , [0, 0]
      , [0, 0]
      , [0]
      , []
      , [0, 0]
      , [0, 0]
      , [0, 0]
      , [0]
      , []
      , [0, 0]
      , [0, 0, 0]
      , []
      , [0, 0]
      , []
      , [0]
      , [0]
      , []
      , [0, 0, 0]
      , [0, 0]
      , [0]
      , [0]
      , [0, 0, 0]
      , [0]
      , [0]
      , [0]
      , []
      , [0, 0, 0]
      , [0]
      , [0, 0]
      , [0]
      , []
      , [0, 0]
      , [0]
      , [0, 0]
      , [0]
      , [0, 0]
      , []   -- OpIntAdd
      , []   -- OpIntSub
      , []   -- OpIntMul
      , []   -- OpIntEq
      , []   -- OpIntNeq
      , []   -- OpIntLt
      , []   -- OpIntGt
      , []   -- OpIntLe
      , []   -- OpIntGe
      ]

bamseSpec :: Spec
bamseSpec = do
  describe "BAMSE encoding" $ do

    it "encodes every opcode with the operand count of the schema" $ do
      [ (opcodeName op, opcodeOperands op) | op <- [minBound .. maxBound] ]
        `shouldBe`
          [ ("NOP", 0), ("CONST", 1), ("LOADLOCAL", 1), ("STORELOCAL", 1)
          , ("LOADCAP", 2), ("LOADGLOBAL", 1), ("STOREGLOBAL", 1)
          , ("POP", 0), ("DUP", 0), ("SWAP", 0), ("JUMP", 1)
          , ("JUMPIF", 1), ("JUMPIFNOT", 1), ("CLOSURE", 2), ("CALL", 2)
          , ("TAILCALL", 1), ("RETURN", 0), ("CONSTRUCT", 2)
          , ("FIELDGET", 2), ("FIELDSET", 2), ("MATCH", 1), ("RAISE", 0)
          , ("PERFORM", 2), ("HANDLE", 3), ("RESUME", 0), ("NATIVE", 2)
          , ("FORCE", 0), ("TYPEAPP", 1), ("ARRAY", 1), ("PAIR", 0)
          , ("CASE", 3), ("TESTCONST", 2), ("CASEFIELD", 1), ("PAIRGET", 1)
          , ("ARRAYTEST", 3), ("ARRAYFIELD", 1), ("ARRAYREST", 1)
          , ("NATIVEVAL", 1), ("FRESH", 0), ("SELFCLOSURE", 3)
          , ("LOADVAR", 1), ("LOADCAPVAR", 2), ("STOREVAR", 1)
          , ("FRESHVAR", 0), ("STORECAPVAR", 2)
          , ("FORKVAR", 1), ("FORKCAPVAR", 2), ("OPVALUE", 1)
          , ("FREEZE", 2)
          , ("IADD", 0), ("ISUB", 0), ("IMUL", 0)
          , ("IEQ", 0), ("INEQ", 0), ("ILT", 0), ("IGT", 0)
          , ("ILE", 0), ("IGE", 0)
          ]

    it "maps every opcode to its own byte and back" $ do
      [ (opcodeCode op, opcodeOfCode (opcodeCode op)) | op <- [minBound .. maxBound] ]
        `shouldBe` [ (opcodeCode op, Just op) | op <- [minBound .. maxBound] ]

    it "round-trips an archive that uses every table" $ do
      case renderArchive sampleArchive of
        Left err -> expectationFailure (show err)
        Right bytes -> parseArchive bytes `shouldBe` Right sampleArchive

    it "round-trips an archive that uses every opcode" $ do
      case renderArchive opcodeArchive of
        Left err -> expectationFailure (show err)
        Right bytes -> parseArchive bytes `shouldBe` Right opcodeArchive

    it "writes the same bytes every time" $ do
      let once = renderArchive sampleArchive
      once `shouldBe` renderArchive sampleArchive

    it "writes a canonical archive whose sections are aligned" $ do
      case renderArchive sampleArchive of
        Left err -> expectationFailure (show err)
        Right bytes -> do
          BS.take 8 bytes `shouldBe` magic
          let count = fromIntegral (word32At bytes 12) :: Int
          [ off `mod` 8 | i <- [0 .. count - 1]
                        , let off = word64At bytes (16 + 24 * i + 8) ]
            `shouldSatisfy` all (== 0)

    it "rejects an unsorted string table instead of writing it" $ do
      case renderArchive sampleArchive { arcStrings = ["b", "a"] } of
        Left _ -> pure ()
        Right _ -> expectationFailure "an unsorted STR was written"

    it "rejects a non-canonical float instead of writing it" $ do
      let bad = sampleArchive
            { arcConstants = [CFloat (FloatFinite 10 (-1))] }
      case renderArchive bad of
        Left _ -> pure ()
        Right _ -> expectationFailure "a non-canonical float was written"

  describe "BAMSE reading" $ do

    it "rejects a truncated archive" $ do
      expectLeft (parseArchive (BS.take 12 (renderOk sampleArchive)))

    it "rejects a wrong magic" $ do
      let bytes = renderOk sampleArchive
      expectLeft (parseArchive (BS.replicate 1 0 <> BS.drop 1 bytes))

    it "rejects an unsupported format version" $ do
      let bytes = setWord32At 8 99 (renderOk sampleArchive)
      expectLeft (parseArchive bytes)

    it "rejects an unknown opcode" $ do
      let bytes = renderOk opcodeArchive
      case sectionBody bytes "CODE" of
        Nothing -> expectationFailure "no CODE section"
        Just (off, _) -> do
          -- one block: blockCount (4) + one block (28) + wordCount (4)
          let firstWord = off + 4 + 28 + 4
          expectLeft (parseArchive (setWord32At firstWord 0xff bytes))

    it "rejects an unknown instruction flag" $ do
      let bytes = renderOk opcodeArchive
      case sectionBody bytes "CODE" of
        Nothing -> expectationFailure "no CODE section"
        Just (off, _) -> do
          let firstWord = off + 4 + 28 + 4
          expectLeft (parseArchive (setWord32At firstWord (2 `shiftL` 16) bytes))

    it "rejects a delayed flag on an opcode without one" $ do
      let bytes = renderOk opcodeArchive
      case sectionBody bytes "CODE" of
        Nothing -> expectationFailure "no CODE section"
        Just (off, _) -> do
          let firstWord = off + 4 + 28 + 4
              -- CONST with the delayed bit in the flag word
              word = 0x01 + (1 `shiftL` 16)
          expectLeft (parseArchive (setWord32At firstWord word bytes))

    it "rejects sections that overlap" $ do
      let bytes = renderOk sampleArchive
          first = word64At bytes (16 + 8)
          overlapping = setWord64At (16 + 24 + 8) first bytes
      expectLeft (parseArchive overlapping)

    it "rejects a section outside the file" $ do
      let bytes = renderOk sampleArchive
      expectLeft (parseArchive (setWord64At (16 + 8) (1 `shiftL` 40) bytes))

    it "reports E0024 with the unit path" $ do
      let err = BamseError (Just 12) "truncated payload"
          d = bamseDiagnostic "u.bamse" err
      diagCode d `shouldBe` Just "E0024"
      diagMessage d `shouldSatisfy` T.isInfixOf "u.bamse"

  describe "BAMSE disassembly" $ do

    it "shows the preamble, the tables and the blocks" $ do
      let out = disassemble sampleArchive
      T.isInfixOf "bamse 3" out `shouldBe` True
      T.isInfixOf "unit src/Base.marr" out `shouldBe` True
      T.isInfixOf "types 2" out `shouldBe` True
      T.isInfixOf "blocks 3" out `shouldBe` True
      T.isInfixOf "CONST #0 (int 42)" out `shouldBe` True

    it "shows the span of every instruction that has one" $ do
      let out = T.lines (disassemble sampleArchive)
          marked = [ l | l <- out, " ; " `T.isInfixOf` l ]
      length marked `shouldBe` 5
      (marked !! 0) `shouldSatisfy` T.isInfixOf "src/Base.marr:1:1-1:8"

    it "shows every opcode of the first closed set" $ do
      let out = disassemble opcodeArchive
      [ opcodeName op | op <- [minBound .. maxBound] ]
        `shouldSatisfy` all (\name -> T.isInfixOf (" " <> name) out)

    it "marks a delayed call" $ do
      let arc = sampleArchive
            { arcInstructions =
                [ Instruction OpCall 1 [0, 4]
                , Instruction OpReturn 0 []
                ]
            , arcSpans =
                [ SpanEntry 0 1 1 1 8
                , SpanEntry 0 1 1 1 8
                ]
            }
      T.isInfixOf "CALL.delayed" (disassemble arc) `shouldBe` True

    it "marks a field read on CASEFIELD" $ do
      let arc = sampleArchive
            { arcInstructions =
                [ Instruction OpCaseField 2 [0]
                , Instruction OpReturn 0 []
                ]
            , arcSpans =
                [ SpanEntry 0 1 1 1 8
                , SpanEntry 0 1 1 1 8
                ]
            }
      T.isInfixOf "CASEFIELD.read" (disassemble arc) `shouldBe` True

  describe "BAMSE instruction flags" $ do

    it "accepts the read flag on CASEFIELD" $ do
      case setCaseFieldFlag 2 opcodeArchive of
        Nothing -> expectationFailure "the opcode archive has no CASEFIELD"
        Just arc -> case renderArchive arc of
          Left err -> expectationFailure (show err)
          Right bytes -> parseArchive bytes `shouldBe` Right arc

    it "rejects the delayed flag on CASEFIELD" $ do
      case setCaseFieldFlag 1 opcodeArchive of
        Nothing -> expectationFailure "the opcode archive has no CASEFIELD"
        Just arc -> case renderArchive arc of
          Left err -> expectationFailure (show err)
          Right bytes -> expectLeft (parseArchive bytes)

setCaseFieldFlag :: Word16 -> Archive -> Maybe Archive
setCaseFieldFlag flag arc = do
  (i, _) <- case [ (i, insn) | (i, insn) <- zip [0 :: Int ..] (arcInstructions arc)
                              , instrOpcode insn == OpCaseField ] of
    (x : _) -> Just x
    [] -> Nothing
  let insns = arcInstructions arc
      (before, target : after) = splitAt i insns
  pure arc { arcInstructions = before <> [target { instrFlags = flag }] <> after }

renderOk :: Archive -> ByteString
renderOk arc = case renderArchive arc of
  Right bytes -> bytes
  Left err -> error (show err)

expectLeft :: Show a => Either BamseError a -> Expectation
expectLeft = \case
  Left _ -> pure ()
  Right value -> expectationFailure ("unexpected success: " <> show value)

word32At :: ByteString -> Int -> Integer
word32At bs off = sum
  [ fromIntegral (BS.index bs (off + i)) * (256 ^ i) | i <- [0 .. 3] ]

word64At :: ByteString -> Int -> Integer
word64At bs off = sum
  [ fromIntegral (BS.index bs (off + i)) * (256 ^ i) | i <- [0 .. 7] ]

setWord32At :: Int -> Integer -> ByteString -> ByteString
setWord32At off value = setLittleEndian 4 off value

setWord64At :: Int -> Integer -> ByteString -> ByteString
setWord64At off value = setLittleEndian 8 off value

setLittleEndian :: Int -> Int -> Integer -> ByteString -> ByteString
setLittleEndian width off value bs = BS.concat
  [ BS.take off bs
  , BS.pack [ fromIntegral ((value `div` (256 ^ i)) `mod` 256) | i <- [0 .. width - 1] ]
  , BS.drop (off + width) bs
  ]

sectionBody :: ByteString -> ByteString -> Maybe (Int, Int)
sectionBody bs tag = go [0 .. count - 1]
  where
    count = fromIntegral (word32At bs 12) :: Int
    go [] = Nothing
    go (i:rest)
      | BS.take 4 (BS.drop (16 + 24 * i) bs) == tag =
          Just ( fromIntegral (word64At bs (16 + 24 * i + 8))
               , fromIntegral (word64At bs (16 + 24 * i + 16)) )
      | otherwise = go rest
