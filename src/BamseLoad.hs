{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Linking a built BAMSE tree.
--
--   The loader reads @marr.bamse@, checks the units with the rules of
--   @design\/bamse-schema.md@ §5 and §7, resolves every import against the
--   exporting unit's @SYM @ table, and orders the units so that a unit comes
--   after everything it imports.
--
--   Linking produces two things.  'linkedUnits' keeps every unit as it was
--   read, which is what @dump@ and the checks need.  'linkedImage' is the
--   executable view: one archive whose tables are the concatenation of the
--   units' tables, whose block and instruction indices are rebased, and whose
--   @ref32@ operands point at the merged tables.  A @CLOSURE@ that names an
--   import is either patched to the callee's block -- the declaration was
--   compiled -- or left as an import reference, which the interpreter answers
--   through the AB8 boundary.  The image carries only the tables the evaluator
--   reads; source, spans, names and the checking-only tables stay in the units.
module BamseLoad
  ( Linked(..)
  , LinkedUnit(..)
  , Symbol(..)
  , SymbolKey
  , symbolKeyOf
  , symbolIsCompiled
  , loadTree
  , linkArchives
  , orderUnits
  ) where

import Control.Monad (foldM, forM, forM_)
import Data.Bits ((.&.), (.|.), shiftL)
import qualified Data.ByteString as BS
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word8)

import Bamse
  ( Archive(..), ArgTuple(..), BamseError(..), Block(..), Constant(..)
  , EffectEntry(..)
  , EffectOp(..), EnumCase(..), EnumEntry(..), EnumField(..), Export(..)
  , FileEntry(..), Global(..), HandlerClause(..), HandlerEntry(..)
  , Import(..), Instruction(..), Meta(..)
  , NativeEntry(..), Opcode(..), PatternEntry(..), SpanEntry(..)
  , TypeEntry(..), noEntry
  )
import BamseBuild
  ( bamseDirectory, readIndexAt, readVerifiedUnitsAt )

-- | A symbol the archive exports, keyed by @(unit, kind, module, name)@.
--   The module key is the declaration's @ilyn@ module key; it separates two
--   modules of one merged cycle unit that publish the same name.
data Symbol = Symbol
  { symbolKey    :: SymbolKey
  , symbolTarget :: Word32
  , symbolFlags  :: Word32
  } deriving (Eq, Show)

type SymbolKey = (Text, Word8, Text, Text)

symbolKeyOf :: Text -> Word8 -> Text -> Text -> SymbolKey
symbolKeyOf = (,,,)

-- | Flag bit 0 is "not compiled": the declaration is bound to the
--   interpreter through the AB8 adapter.
symbolIsCompiled :: Symbol -> Bool
symbolIsCompiled s = symbolFlags s .&. 1 == 0

data LinkedUnit = LinkedUnit
  { linkedUnitKey     :: Text
  , linkedUnitFile    :: Text
  , linkedUnitArchive :: Archive
  } deriving (Eq, Show)

data Linked = Linked
  { linkedUnits   :: [LinkedUnit]
  , linkedSymbols :: Map SymbolKey Symbol
    -- | The merged archive the evaluator runs.  Its @metaEntryBlock@ is
    --   'noEntry' when no unit compiled @main@; the caller then runs the
    --   interpreter (AO1).
  , linkedImage   :: Archive
  } deriving (Eq, Show)

-- | What a unit exports, before the table is turned into 'Linked'.
type UnitTable = Map Text (LinkedUnit, Map SymbolKey Symbol)

-- ---------------------------------------------------------------------------
-- Loading
-- ---------------------------------------------------------------------------

-- | Read and link the tree under @root\/.marran\/bamse@.  Every unit is
--   verified before linking, so a stale, corrupt or unsupported archive is one
--   'BamseError' and no partial image.
loadTree :: FilePath -> IO (Either BamseError Linked)
loadTree root = do
  let dir = bamseDirectory root
  readIndexAt dir >>= \case
    Left err -> pure (Left err)
    Right index -> readVerifiedUnitsAt dir index >>= \case
      Left err -> pure (Left err)
      Right units -> pure (linkArchives units)

-- ---------------------------------------------------------------------------
-- Linking
-- ---------------------------------------------------------------------------

-- | Link archives that have already been read and verified.  The first two
--   components of each triple are the unit key and file the index records.
linkArchives :: [(Text, Text, Archive)] -> Either BamseError Linked
linkArchives units = do
  table <- foldM addUnit Map.empty units
  let symbols = Map.unions [ syms | (_, syms) <- Map.elems table ]
  forM_ (Map.elems table) $ \(u, _) ->
    forM_ (arcImports (linkedUnitArchive u)) (resolveImport table u)
  deps <- fmap Map.fromList $ forM (Map.elems table) $ \(u, _) -> do
    targets <- fmap concat $ forM (arcImports (linkedUnitArchive u)) $ \imp -> do
      target <- textAt (linkedUnitArchive u) (importUnit imp)
      pure (if target == linkedUnitKey u then [] else [target])
    pure (linkedUnitKey u, sortOn id targets)
  ordered <- orderUnits deps (Map.keys table)
  let archives = Map.fromList
        [ (key, linkedUnitArchive u) | (key, (u, _)) <- Map.toList table ]
      offs = offsetsOf archives ordered
  image <- mergeUnits table ordered offs
  pure Linked
    { linkedUnits = [ fst (table Map.! key) | key <- ordered ]
    , linkedSymbols = symbols
    , linkedImage = image
    }

addUnit :: UnitTable -> (Text, Text, Archive) -> Either BamseError UnitTable
addUnit table (key, file, archive)
  | Map.member key table = Left (BamseError Nothing
      ("the index names the unit " <> key <> " more than once"))
  | otherwise = do
      entries <- forM (arcExports archive) $ \e -> do
        moduleName <- textAt archive (exportModule e)
        name <- textAt archive (exportName e)
        let sym = Symbol (symbolKeyOf key (exportKind e) moduleName name)
                         (exportTarget e) (exportFlags e)
        pure (symbolKey sym, sym)
      case duplicates (map fst entries) of
        [] -> pure ()
        k : _ -> Left (BamseError Nothing
          (key <> " exports " <> showKey k <> " more than once"))
      pure (Map.insert key (LinkedUnit key file archive, Map.fromList entries)
              table)

resolveImport ::
     UnitTable
  -> LinkedUnit
  -> Import
  -> Either BamseError ()
resolveImport table u imp = do
  target <- textAt archive (importUnit imp)
  -- A unit may name a declaration of its own that the interface does not
  -- publish: a declaration mentioned as a value is the one binding the
  -- interpreter made, and the compiled code reaches it by name.  Its own
  -- declarations are not symbols of the unit's export table.
  if target == linkedUnitKey u
    then pure ()
    else do
      moduleName <- textAt archive (importModule imp)
      name <- textAt archive (importName imp)
      case Map.lookup target table of
        Nothing -> Left (BamseError Nothing
          (linkedUnitKey u <> " imports from " <> target
            <> ", which is not in the index"))
        Just (_, targetSymbols) ->
          case Map.lookup (symbolKeyOf target (importKind imp) moduleName name) targetSymbols of
            Just _ -> pure ()
            Nothing ->
              let matching = [ s | s <- Map.elems targetSymbols
                                  , symbolModule s == moduleName
                                  , symbolName s == name ]
              in case matching of
                [] -> Left (BamseError Nothing
                  (linkedUnitKey u <> " imports " <> moduleName <> "::" <> name
                    <> " from " <> target <> ", which has no such export"))
                _ -> Left (BamseError Nothing
                  (linkedUnitKey u <> " imports " <> moduleName <> "::" <> name
                    <> " from " <> target
                    <> " as kind " <> T.pack (show (importKind imp))
                    <> ", but it is exported as "
                    <> T.intercalate ", " (map (T.pack . show . symbolKind) matching)))
  where
    archive = linkedUnitArchive u

-- ---------------------------------------------------------------------------
-- Merging the image
-- ---------------------------------------------------------------------------

-- | The offset of each of a unit's tables in the merged archive.  @oEffect@
--   counts operations, because @PERFORM@ names an operation in the flattened
--   table, not an effect; @oEffectEntry@ counts effects, which is what a
--   handler entry names.
data Offsets = Offsets
  { oFile   :: Word32
  , oStr    :: Word32
  , oConst  :: Word32
  , oBlock  :: Word32
  , oInsn   :: Word32
  , oEffect :: Word32
  , oEffectEntry :: Word32
  , oNative :: Word32
  , oImport :: Word32
  , oPattern :: Word32
  , oHandler :: Word32
  , oTuple :: Word32
  , oGlob   :: Word32
  } deriving (Eq, Show)

noOffsets :: Offsets
noOffsets = Offsets 0 0 0 0 0 0 0 0 0 0 0 0 0

offsetsOf :: Map Text Archive -> [Text] -> Map Text Offsets
offsetsOf archives ordered = snd (foldl step (noOffsets, Map.empty) ordered)
  where
    step (off, acc) key =
      let arc = archives Map.! key
          next = Offsets
            { oFile = oFile off + count (arcFiles arc)
            , oStr = oStr off + count (arcStrings arc)
            , oConst = oConst off + count (arcConstants arc)
            , oBlock = oBlock off + count (arcBlocks arc)
            , oInsn = oInsn off + count (arcInstructions arc)
            , oEffect = oEffect off + count (concatMap effectOps (arcEffects arc))
            , oEffectEntry = oEffectEntry off + count (arcEffects arc)
            , oNative = oNative off + count (arcNatives arc)
            , oImport = oImport off + count (arcImports arc)
            , oPattern = oPattern off + count (arcPatterns arc)
            , oHandler = oHandler off + count (arcHandlers arc)
            , oTuple = oTuple off + count (arcArgTuples arc)
            , oGlob = oGlob off + count (arcGlobals arc)
            }
      in (next, Map.insert key off acc)
    count = fromIntegral . length

-- | How a @CLOSURE@ that names an import is satisfied.
data Resolution
  = CompiledBlock Word32
    -- ^ The callee was compiled; the operand becomes its merged block index.
  | CompiledGlobal Word32
    -- ^ The constant was compiled; the operand becomes its merged GLOB index.
  | Boundary
    -- ^ The callee stays interpreted; the operand keeps the import reference.

mergeUnits ::
     UnitTable
  -> [Text]
  -> Map Text Offsets
  -> Either BamseError Archive
mergeUnits table ordered offs = do
  parts <- mapM rebase ordered
  let files = concatMap pFiles parts
      strings = concatMap pStrings parts
      constants = concatMap pConstants parts
      blocks = concatMap pBlocks parts
      instructions = concatMap pInstructions parts
      imports = concatMap pImports parts
      effects = concatMap pEffects parts
      natives = concatMap pNatives parts
      enums = concatMap pEnums parts
      patterns = concatMap pPatterns parts
      handlers = concatMap pHandlers parts
      spans = concatMap pSpans parts
      tuples = concatMap pTuples parts
      globals = concatMap pGlobals parts
      entry = firstEntry
  pure Archive
    { arcMeta = Meta
        { metaFlags = maybe 0 (metaFlags . arcMeta) entry
        , metaBuiltinVersion = maybe 1 (metaBuiltinVersion . arcMeta) entry
        , metaEntryBlock = case entry of
            Nothing -> noEntry
            Just arc -> case metaEntryBlock (arcMeta arc) of
              b | b == noEntry -> noEntry
                | otherwise -> b + oBlock (offFor arc)
        , metaFileCount = fromIntegral (length files)
        , metaInterfaceHash = maybe mempty (metaInterfaceHash . arcMeta) entry
        , metaCompilerVersion = maybe "" (metaCompilerVersion . arcMeta) entry
        , metaUnitKey = maybe "" (metaUnitKey . arcMeta) entry
        }
    , arcFiles = files
    , arcStrings = strings
    , arcConstants = constants
    , arcTypes = globalTypes
    , arcEnums = enums
    , arcArgTuples = tuples
    , arcPatterns = patterns
    , arcHandlers = handlers
    , arcBlocks = blocks
    , arcInstructions = instructions
    , arcExports = []
    , arcImports = imports
    , arcGlobals = globals
    , arcEffects = effects
    , arcNatives = natives
    , arcSpans = spans
    , arcNames = []
    , arcSource = BS.empty
    , arcDebug = Nothing
    }
  where
    arcs = Map.fromList
      [ (key, linkedUnitArchive u) | (key, (u, _)) <- Map.toList table ]

    -- The image has one type table, deduplicated and sorted by canonical
    -- text.  A constant's type index is local to its unit, so it is rewritten
    -- to the entry's index in the merged table.
    globalTypes =
      [ TypeEntry t
      | t <- nub (sortOn id [ typeText e
                            | arc <- Map.elems arcs
                            , e <- arcTypes arc ])
      ]
    globalTypeIndex = Map.fromList
      [ (typeText e, i) | (i, e) <- zip [0 :: Word32 ..] globalTypes ]
    typeMapOf key =
      let local = arcTypes (arcs Map.! key)
      in Map.fromList
           [ (i, Map.findWithDefault 0 (typeText e) globalTypeIndex)
           | (i, e) <- zip [0 :: Word32 ..] local ]

    firstEntry = case
      [ arc
      | key <- ordered
      , let arc = arcs Map.! key
      , metaFlags (arcMeta arc) .&. 2 /= 0
      , metaEntryBlock (arcMeta arc) /= noEntry
      ] of
        (arc : _) -> Just arc
        [] -> Nothing

    offFor arc = case Map.lookup (metaUnitKey (arcMeta arc)) offs of
      Just off -> off
      Nothing -> noOffsets

    rebase key = do
      let arc = arcs Map.! key
          off = offs Map.! key
      resolutions <- resolutionsFor table offs arc
      pure Part
        { pFiles = map (rebaseFile off) (arcFiles arc)
        , pStrings = arcStrings arc
        , pConstants = map (rebaseConstant off (typeMapOf key))
                           (arcConstants arc)
        , pBlocks = map (rebaseBlock off) (arcBlocks arc)
        , pInstructions = map (rebaseInstruction off resolutions)
                               (arcInstructions arc)
        , pImports = map (rebaseImport off) (arcImports arc)
        , pEffects = map (rebaseEffect off) (arcEffects arc)
        , pNatives = map (rebaseNative off) (arcNatives arc)
        , pEnums = map (rebaseEnum off (typeMapOf key)) (arcEnums arc)
        , pPatterns = arcPatterns arc
        , pHandlers = map (rebaseHandler off) (arcHandlers arc)
        , pSpans = map (rebaseSpan off) (arcSpans arc)
        , pTuples = map (rebaseTuple (typeMapOf key)) (arcArgTuples arc)
        , pGlobals = map (rebaseGlobal off) (arcGlobals arc)
        }

-- | Resolve the unit's import references.  The symbol pass has already
--   checked that every import exists, so a miss here is a link error rather
--   than a program one.
resolutionsFor ::
     UnitTable
  -> Map Text Offsets
  -> Archive
  -> Either BamseError (Map Int Resolution)
resolutionsFor table offs arc = fmap Map.fromList $ forM importsAt $ \(i, imp) -> do
  target <- textAt arc (importUnit imp)
  moduleName <- textAt arc (importModule imp)
  name <- textAt arc (importName imp)
  case Map.lookup target table of
    Nothing
      | target == ownKey -> pure (i, Boundary)
      | otherwise -> Left (missing target moduleName name)
    Just (_, syms) ->
      case Map.lookup (symbolKeyOf target (importKind imp) moduleName name) syms of
        Nothing
          | target == ownKey -> pure (i, Boundary)
          | otherwise -> Left (missing target moduleName name)
        Just sym
          | importKind imp == 1 && symbolIsCompiled sym ->
              case Map.lookup target offs of
                Just off -> pure (i, CompiledBlock (symbolTarget sym + oBlock off))
                Nothing -> Left (missing target moduleName name)
          | importKind imp == 9 && symbolIsCompiled sym ->
              case Map.lookup target offs of
                Just off -> pure (i, CompiledGlobal (symbolTarget sym + oGlob off))
                Nothing -> Left (missing target moduleName name)
          | otherwise -> pure (i, Boundary)
  where
    importsAt = zip [0 :: Int ..] (arcImports arc)
    ownKey = metaUnitKey (arcMeta arc)
    missing target moduleName name = BamseError Nothing
      ("internal link error: " <> linkedKey <> " imports "
        <> moduleName <> "::" <> name <> " from " <> target)
    linkedKey = case [ u | (_, (u, _)) <- Map.toList table
                        , linkedUnitArchive u == arc ] of
      (u : _) -> linkedUnitKey u
      [] -> "a unit"

rebaseConstant :: Offsets -> Map Word32 Word32 -> Constant -> Constant
rebaseConstant off types = \case
  CString s -> CString (s + oStr off)
  CCtor name ty arity muts ->
    CCtor (name + oStr off) (Map.findWithDefault 0 ty types) arity muts
  c -> c

-- | An enumeration entry names its own strings and its field types, so the
--   string indices move by the unit's offset and the type indices through the
--   merged type table, exactly as a constructor constant's do.
rebaseEnum :: Offsets -> Map Word32 Word32 -> EnumEntry -> EnumEntry
rebaseEnum off types e = e
  { enumName = enumName e + oStr off
  , enumParams = [ p + oStr off | p <- enumParams e ]
  , enumCases =
      [ c { caseName = caseName c + oStr off
          , caseFields =
              [ f { fieldName = fieldName f + oStr off
                  , fieldType =
                      Map.findWithDefault 0 (fieldType f) types }
              | f <- caseFields c ]
          }
      | c <- enumCases e ]
  }

rebaseBlock :: Offsets -> Block -> Block
rebaseBlock off b = b
  { blockName = blockName b + oStr off
  , blockCodeOffset = blockCodeOffset b + oInsn off
  }

rebaseEffect :: Offsets -> EffectEntry -> EffectEntry
rebaseEffect off e = e
  { effectName = effectName e + oStr off
  , effectOps =
      [ op { effectOpName = effectOpName op + oStr off } | op <- effectOps e ]
  }

rebaseNative :: Offsets -> NativeEntry -> NativeEntry
rebaseNative off n = n
  { nativeModule = nativeModule n + oStr off
  , nativeName = nativeName n + oStr off
  }

rebaseImport :: Offsets -> Import -> Import
rebaseImport off i = i
  { importUnit = importUnit i + oStr off
  , importModule = importModule i + oStr off
  , importName = importName i + oStr off
  }

-- | A handler names tables of its own unit: the effect entry, the two
--   component blocks and the operation inside the effect (an index local to
--   that effect, so it does not move).  Captures are addresses in a frame, not
--   archive indices, so they stay as they are.
rebaseHandler :: Offsets -> HandlerEntry -> HandlerEntry
rebaseHandler off h = h
  { handlerEffect = handlerEffect h + oEffectEntry off
  , handlerThen = handlerThen h + oBlock off
  , handlerClauses =
      [ c { clauseBlock = clauseBlock c + oBlock off }
      | c <- handlerClauses h ]
  }

-- | A span names its source file by the unit's own @FILE@ index, so merging
--   moves it by the unit's file offset.  An absent span stays absent.
-- | A file entry names its path in the unit's string table, so merging moves
--   that index by the unit's string offset.
rebaseFile :: Offsets -> FileEntry -> FileEntry
rebaseFile off f = f { filePath = filePath f + oStr off }

rebaseSpan :: Offsets -> SpanEntry -> SpanEntry
rebaseSpan off sp
  | spanFile sp == noEntry = sp
  | otherwise = sp { spanFile = spanFile sp + oFile off }

-- | A global entry names its string and initializer block, so merging moves
--   both indices by the unit's offsets.
rebaseGlobal :: Offsets -> Global -> Global
rebaseGlobal off g = g
  { globalName = globalName g + oStr off
  , globalInitBlock = if globalInitBlock g == noEntry
      then noEntry
      else globalInitBlock g + oBlock off
  }

-- | An argument tuple names types by their index in the unit's table, so a
--   merged tuple points at the merged table.
rebaseTuple :: Map Word32 Word32 -> ArgTuple -> ArgTuple
rebaseTuple types t =
  ArgTuple [ Map.findWithDefault 0 ty types | ty <- argTupleTypes t ]

-- | One unit's rebased tables, ready to be concatenated.
data Part = Part
  { pFiles        :: [FileEntry]
  , pStrings      :: [Text]
  , pConstants    :: [Constant]
  , pBlocks       :: [Block]
  , pInstructions :: [Instruction]
  , pImports      :: [Import]
  , pEffects      :: [EffectEntry]
  , pNatives      :: [NativeEntry]
  , pEnums        :: [EnumEntry]
  , pPatterns     :: [PatternEntry]
  , pHandlers     :: [HandlerEntry]
  , pSpans        :: [SpanEntry]
  , pTuples       :: [ArgTuple]
  , pGlobals      :: [Global]
  }

-- | Rebase one instruction's operands.  The high bits of a continuation and
--   the namespace bit of a @ref32@ mean something to the evaluator, so they
--   are kept and only the index part moves.
rebaseInstruction ::
     Offsets
  -> Map Int Resolution
  -> Instruction
  -> Instruction
rebaseInstruction off resolutions insn =
  Instruction (instrOpcode insn) (instrFlags insn)
              (zipWith rebaseOperand [0 :: Int ..] (instrOperands insn))
  where
    rebaseOperand i w = case instrOpcode insn of
      OpConst -> w + oConst off
      OpJump -> w + oInsn off
      OpJumpIf -> w + oInsn off
      OpJumpIfNot -> w + oInsn off
      OpClosure
        | instrFlags insn .&. 2 /= 0 ->
            -- A value mention must stay the interpreter's binding even when
            -- the declaration was compiled: that is the address the
            -- interpreter made once, and `===` depends on it.
            if i == 0 then importOnly w else w
        | otherwise -> if i == 0 then closureRef w else w
      OpCall -> if i == 1 then continuation w else w
      OpConstruct -> if i == 0 then w + oConst off else w
      OpMatch -> w + oPattern off
      OpCase -> case i of
        0 -> w + oConst off
        2 -> w + oInsn off
        _ -> w
      OpTestConst -> case i of
        0 -> w + oConst off
        1 -> w + oInsn off
        _ -> w
      OpArrayTest -> if i == 2 then w + oInsn off else w
      OpPerform -> if i == 0 then w + oEffect off else w
      OpOperationValue -> if i == 0 then w + oEffect off else w
      OpHandle -> case i of
        0 -> w + oHandler off
        1 -> w + oBlock off
        2 -> w + oInsn off
        _ -> w
      OpLoadGlobal -> if i == 0 then globalRef w else w
      OpStoreGlobal -> if i == 0 then globalRef w else w
      OpNative -> if i == 0 then w + oNative off else w
      OpNativeValue -> if i == 0 then w + oNative off else w
      OpSelfClosure -> if i == 0 then w + oBlock off else w
      -- A value freeze names no block; a lazy one names the block it runs, so
      -- only that operand is a block reference and shift it with the unit.
      OpFreeze
        | instrFlags insn .&. 2 /= 0 -> w
        | otherwise -> if i == 0 then w + oBlock off else w
      OpTypeApp -> w + oTuple off
      _ -> w

    -- A closure operand names either a block of its own unit or a symbol
    -- import.  A compiled import becomes a block index in the merged image;
    -- an interpreted one keeps the import namespace and moves to the merged
    -- import table.
    closureRef w
      | w .&. (1 `shiftL` 31) /= 0 =
          let idx = fromIntegral (w .&. (2 ^ (31 :: Int) - 1))
          in case Map.lookup idx resolutions of
            Just (CompiledBlock b) -> b
            _ -> (oImport off + fromIntegral idx) .|. (1 `shiftL` 31)
      | otherwise = w + oBlock off

    -- A global reference names either a local GLOB entry or an imported
    -- constant.  A compiled constant becomes its merged GLOB index; a
    -- boundary constant keeps the import reference for the evaluator's
    -- fallback binding.
    globalRef w
      | w .&. (1 `shiftL` 31) /= 0 =
          let idx = fromIntegral (w .&. (2 ^ (31 :: Int) - 1))
          in case Map.lookup idx resolutions of
            Just (CompiledGlobal g) -> g
            _ -> (oImport off + fromIntegral idx) .|. (1 `shiftL` 31)
      | otherwise = w + oGlob off

    -- An import reference keeps its namespace bit and moves to the merged
    -- import table.
    importOnly w
      | w .&. (1 `shiftL` 31) /= 0 =
          (oImport off + (w .&. (2 ^ (31 :: Int) - 1)))
            .|. (1 `shiftL` 31)
      | otherwise = w

    -- A continuation is an absolute instruction index; bits 30 and 31 keep
    -- their meaning ("computed", "none").
    continuation w
      | w == noEntry = w
      | otherwise =
          (w .&. 0xc0000000) .|. ((w .&. 0x3fffffff) + oInsn off)


-- | Dependency order: a unit comes after every unit it imports.  The input
--   order breaks ties, so the result is deterministic.
orderUnits :: Map Text [Text] -> [Text] -> Either BamseError [Text]
orderUnits deps keys = fmap reverse (go Set.empty Set.empty [] keys)
  where
    go _ _ acc [] = Right acc
    go done active acc (k : ks)
      | Set.member k done = go done active acc ks
      | Set.member k active = cycleAt k
      | otherwise = do
          (done', acc') <- visit done active acc k
          go done' active acc' ks

    visit done active acc k
      | Set.member k done = Right (done, acc)
      | Set.member k active = cycleAt k
      | otherwise = do
          (done', acc') <- foldM
            (\(d, a) dep -> visit d (Set.insert k active) a dep)
            (done, acc) (Map.findWithDefault [] k deps)
          pure (Set.insert k done', k : acc')

    cycleAt k = Left (BamseError Nothing
      ("the units import each other in a cycle through " <> k))

-- | The string at a validated index.
textAt :: Archive -> Word32 -> Either BamseError Text
textAt archive i = case drop (fromIntegral i) (arcStrings archive) of
  (s : _) -> Right s
  [] -> Left (BamseError Nothing
    ("string index " <> T.pack (show i) <> " is outside STR"))

duplicates :: Ord a => [a] -> [a]
duplicates = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = x : go seen xs
      | otherwise = go (Set.insert x seen) xs

showKey :: SymbolKey -> Text
showKey (unit, kind, moduleName, name) =
  unit <> " " <> moduleName <> "::" <> name
    <> " (kind " <> T.pack (show kind) <> ")"

symbolModule :: Symbol -> Text
symbolModule s = let (_, _, moduleName, _) = symbolKey s in moduleName

symbolName :: Symbol -> Text
symbolName s = let (_, _, _, name) = symbolKey s in name

symbolKind :: Symbol -> Word8
symbolKind s = let (_, kind, _, _) = symbolKey s in kind
