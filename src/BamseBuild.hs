{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @build@ for the beta series, and the check of a built tree.
--
--   A unit carries the canonical tables, the embedded sources, the symbol
--   table, and the code the subset of 'BamseGen' compiles.  A declaration
--   outside that subset is exported with the "not compiled" flag, so the
--   loader binds it to the interpreter's declaration through the AB8 adapter.
--   Globals and the remaining opcodes arrive with the stages that need them.
module BamseBuild
  ( BuildPlan(..)
  , BuiltUnit(..)
  , builtinVersion
  , bamseDirectory
  , unitSourceHashes
  , planBuild
  , buildNotice
  , writeBuild
  , readIndexAt
  , verifyUnitsAt
  , readVerifiedUnitsAt
  , verifyBuiltIndex
  , verifyArchive
  , verifyUnit
  ) where

import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64, Word8)
import GHC.IO.Handle.Lock (LockMode(ExclusiveLock), hLock, hUnlock)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryFile, IOMode(ReadWriteMode))

import Bamse
  ( Archive(..), BamseError(..), Export(..), FileEntry(..), Import(..)
  , Meta(..), noEntry, parseArchive, renderArchive
  )
import BamseGen
  ( AssembledUnit(..), GGlobal(..), GenUnit(..), assembleUnit, genUnit )
import BamseIndex (Index(..), IndexUnit(..), parseIndex, renderIndexBytes)
import Ilyn
  ( ModuleIface(..), Pub(..), UnitIface(..), decodeHash, defaultCompilerVersion
  , hashRaw, hashText, interfaceUnits, list, moduleKeyOf, normalizeSource, obj
  , renderDocument, sha256Hex, sourceHash, text
  )
import Module
  ( DeclKind(..), ImportOrigin(..), Imported(..), Module(..), ModuleHeader(..)
  , Program(..), Unit(..), tableEntries
  )
import qualified Types
import qualified TypedIR

-- | The version of the builtin (native) table (BS11).  Version 2 is the
--   table of 0.3.0.4, which renamed the length natives and removed the
--   equality specialisations; version 3 adds the @Arrays::range@ and
--   @Arrays::range.@ natives in 0.3.0.6.
builtinVersion :: Word32
builtinVersion = 3

-- | One unit the builder produced, before it is written.
data BuiltUnit = BuiltUnit
  { builtUnitKey           :: Text
  , builtUnitFile          :: Text
  , builtUnitSourceHash    :: Text
  , builtUnitInterfaceHash :: Text
  , builtUnitPayload       :: ByteString
    -- | The archive the payload encodes.  A run reads it directly instead of
    --   parsing back what the writer has just produced.
  , builtUnitArchive       :: Archive
    -- | The declarations this unit did not compile, as @(kind, name)@ in
    --   archive order (AO1).
  , builtUnitNotice        :: [(Text, Text)]
    -- | How many declarations this unit compiled.
  , builtUnitCompiled      :: Int
  } deriving (Eq, Show)

data BuildPlan = BuildPlan
  { planCompilerVersion :: Text
  , planBuiltinVersion  :: Word32
  , planUnits           :: [BuiltUnit]
  } deriving (Eq, Show)

-- | The directory the units and the index live in, relative to the project
--   root.  It mirrors @.marran/ilyn@ (BS10).
bamseDirectory :: FilePath -> FilePath
bamseDirectory root = root </> ".marran" </> "bamse"

indexFile :: FilePath
indexFile = "marr.bamse"

-- ---------------------------------------------------------------------------
-- Planning
-- ---------------------------------------------------------------------------

-- | Compute every unit and the index entries without touching the disk.
--   'renderArchive' still runs, so an archive the writer would reject is a
--   build error rather than a half-written tree.
planBuild ::
     FilePath
     -- ^ The project root, absolute.  Unit keys are relative to it.
  -> Text
     -- ^ The @compilerVersion@ the index and every unit record.
  -> Word32
     -- ^ The @builtinVersion@.
  -> Program Types.TopLevelStat
  -> Program TypedIR.TopLevelStat
  -> Either BamseError BuildPlan
planBuild root compilerVersion builtinVer program typedProgram = do
  let units = progUnits program
      typedUnits = progUnits typedProgram
      ifaces = interfaceUnits root program
      unitKeys = Map.fromList
        [ (p, uiKey iface)
        | (unit, iface) <- zip units ifaces
        , p <- unitPaths unit
        ]
      moduleKeys = Map.fromList
        [ (p, moduleKeyOf root p)
        | unit <- units
        , p <- unitPaths unit
        ]
      -- Every enumeration of the program and the module that declares it.
      -- A type text may mention an enumeration of another unit, and the
      -- canonical reference has to name it; the archive loader reads the name
      -- and attaches the linked declaration, but the text still has to be the
      -- one @ilyn@ would write for the same type.
      enumModules = Map.fromList
        [ (Types.enumName def, T.pack path)
        | u <- units
        , (path, Module _ decls) <- unitModules u
        , Types.SEnumDef _ def _ <- decls
        ]
  unless (length units == length typedUnits) $
    Left (BamseError Nothing "the typed program has a different number of units")
  built <- mapM (buildUnit compilerVersion builtinVer program unitKeys moduleKeys enumModules)
                (zip3 units typedUnits ifaces)
  pure BuildPlan
    { planCompilerVersion = compilerVersion
    , planBuiltinVersion = builtinVer
    , planUnits = built
    }

buildUnit ::
     Text
  -> Word32
  -> Program Types.TopLevelStat
  -> Map FilePath Text
  -> Map FilePath Text
  -- ^ Module key of every module path, the same key @ilyn@ records.
  -> Map Text Text
  -- ^ Every enumeration of the program and the module that declares it.
  -> (Unit Types.TopLevelStat, Unit TypedIR.TopLevelStat, UnitIface)
  -> Either BamseError BuiltUnit
buildUnit compilerVersion builtinVer program unitKeys moduleKeys enumModules
          (unit, typedUnit, iface) = do
  interfaceRaw <- case decodeHash (uiUnitHash iface) of
    Just raw -> Right raw
    Nothing -> Left (BamseError Nothing
      ("unit " <> uiKey iface <> " has an invalid interface hash"))
  let key = uiKey iface

      moduleKeyOfPath path = Map.findWithDefault (T.pack path) path moduleKeys

      -- The unit key of every module of the program.  The generator needs it
      -- to tell a module of this unit from a declaration of another one.
      unitOf = Map.fromList
        [ (moduleKeyOfPath path, k) | (path, k) <- Map.toList unitKeys ]

      -- The unit's files, with the source normalized once.  A @FILE@ entry
      -- names the module a span points at, so the table carries the module's
      -- own path.  It must not carry the unit's key: a key names a path only
      -- for a one-file unit, and even then @keyOf@ spells the separators as
      -- `/` while a span's file is the platform's spelling.  On Windows those
      -- differ, and a compiled error printed the key.
      --
      -- The order is still the unit key's, which is the order @ilyn@ sorts
      -- by, so the archive does not depend on how the loader enumerated a
      -- cycle's members; equal keys keep the loader's order, as before.
      sourcesWithKey =
        [ ( T.pack path
          , normalizeSource (fromMaybe "" (lookup path (progSources program)))
          , pathKeyOf path
          )
        | path <- unitPaths unit
        ]
      sources =
        [ (path, src) | (path, src, _) <- sortOn (\(_, _, sortKey) -> sortKey) sourcesWithKey ]
      pathKeyOf path = Map.findWithDefault (T.pack path) path unitKeys

      -- The concatenated blobs and each file's range in them.
      placed = place 0 sources

      -- The symbol table: the declarations each module publishes itself,
      -- rows included so that `SYM ` mirrors `ilyn`; a row is erased at run
      -- time and is always marked not compiled.  A re-export keeps the origin
      -- of the declaration, and an importer resolves it to that origin
      -- module's own export row, so only rows whose origin is the module
      -- itself are symbols of this unit.
      pubEntries = dedupOn (\(code, _, modName, name, _, _) -> (code, modName, name)) (sortOn order
        [ (code, pubKind p, pubOrigin p, pubName p, pubTarget p, pubOriginPath p)
        | m <- uiModules iface
        , p <- miPublished m
        , pubOrigin p == miKey m
        , Just code <- [exportKindOf (pubKind p)]
        ])
        where
          order (code, _, modName, name, _, _) = (code, modName, name)

      -- A module may rename a declaration in its export list, so the name the
      -- importer resolved (the declaration's own name) is not always the name
      -- the target's @SYM @ table carries.  An import row names the export,
      -- and the run translates it back to the declaration when it asks the
      -- interpreter for a fallback.
      publishedNames = Map.fromList
        [ ((targetKey, moduleKeyOfPath path, imName imp), local)
        | u <- progUnits program
        , (path, Module header _) <- unitModules u
        , Just targetKey <- [Map.lookup path unitKeys]
        , (local, imp) <- tableEntries (mhPublished header)
        , FromModule declarer <- [imOrigin imp]
        , declarer == path
        ]
      publishedName targetKey moduleKey name =
        Map.findWithDefault name (targetKey, moduleKey, name) publishedNames

      importEntries = dedupOn id (sortOn id
        [ (targetKey, code, moduleKeyOfPath path,
            publishedName targetKey (moduleKeyOfPath path) (imName imp))
        | (_, Module header _) <- unitModules unit
        , (_, imp) <- tableEntries (mhResolved header)
        , FromModule path <- [imOrigin imp]
        , Just targetKey <- [Map.lookup path unitKeys]
        , targetKey /= key
        , Just code <- [importKindOf (imKind imp)]
        ])

      -- The code generator plans the unit before the string table exists; its
      -- names and string constants are interned together with the ones the
      -- symbol table needs.  A call to a declaration of another unit is an
      -- import reference, so the generator is told which unit each module
      -- path belongs to.
      generated = genUnit unitOf key publishedNames enumModules moduleKeys
        [ (moduleKeyOfPath path, m) | (path, m) <- unitModules typedUnit ]

      -- A declaration of this unit mentioned as a value, or called where the
      -- compiler left its body to the interpreter, is the binding the
      -- interpreter made for it, and the machine reaches that binding the way
      -- it reaches any other: through a @SYM @ import.  The unit imports its
      -- own name, which the linker resolves without the export table, so a
      -- private helper is as reachable as an exported one and the archive's
      -- exports still mirror the interface.
      selfImports =
        [ (key, 1, moduleKey, name)
        | (targetKey, moduleKey, name) <- guImports generated
        , targetKey == key
        ]

      allImports = dedupOn id (sortOn id (importEntries <> selfImports))

      importIndex = Map.fromList
        [ ((targetKey, moduleKey, name), fromIntegral i)
        | (i, (targetKey, code, moduleKey, name)) <- zip [0 :: Int ..] allImports
        , code == 1 || code == 9
        ]

      missingImports =
        [ k | k <- guImports generated, not (Map.member k importIndex) ]

      -- A module path is spelled with `/` in the table on every platform, so
      -- the archive is the same bytes wherever it was built.  The lookup a
      -- span does keeps the platform's spelling, because that is what the
      -- generator carries.
      tablePath = T.replace "\\" "/"

      strings = dedupOn id (sortOn TE.encodeUtf8
        ( [ tablePath path | (path, _, _, _) <- placed ]
          <> [ modName | (_, _, modName, _, _, _) <- pubEntries ]
          <> [ name | (_, _, _, name, _, _) <- pubEntries ]
          <> concat [ [targetKey, modName, name] | (targetKey, _, modName, name) <- allImports ]
          <> guStrings generated
        ))

      stringIndex :: Map Text Word32
      stringIndex = Map.fromList
        [ (s, fromIntegral i) | (i, s) <- zip [0 :: Int ..] strings ]
      strIndex s = Map.findWithDefault 0 s stringIndex

      -- The FILE table is in the order of the placed sources, so the file
      -- index of a span is the position of its module path in that table.
      fileIndexOf = Map.fromList
        [ (path, fromIntegral i)
        | (i, (path, _)) <- zip [0 :: Int ..] sources
        ]
      fileOf path = Map.findWithDefault noEntry path fileIndexOf

      assembled = assembleUnit strIndex fileOf importIndex generated
      blockOf = auBlockOf assembled

      -- A function of this unit, by the name the interface exports it under.
      compiledTarget :: Text -> Maybe Word32
      compiledTarget name = listToMaybe
        [ fromIntegral i
        | (path, _) <- unitModules typedUnit
        , Just i <- [Map.lookup (moduleKeyOfPath path, name) blockOf]
        ]
      compiledBlockFor :: Text -> Maybe FilePath -> Maybe Word32
      compiledBlockFor targetName originPath = case originPath of
        Just path -> fromIntegral <$> Map.lookup (moduleKeyOfPath path, targetName) blockOf
        Nothing -> Nothing

      globalTargets :: Map (Text, Text) Word32
      globalTargets = Map.fromList
        [ (ggKey g, fromIntegral i)
        | (i, g) <- zip [0 :: Int ..] (guGlobals generated)
        , ggInitBlock g /= Nothing
        ]
      compiledGlobalFor :: Text -> Maybe FilePath -> Maybe Word32
      compiledGlobalFor targetName originPath = case originPath of
        Just path -> Map.lookup (moduleKeyOfPath path, targetName) globalTargets
        Nothing -> Nothing

      isEntry = progEntry program `elem` unitPaths unit
      entryBlock = if isEntry then compiledTarget "main" else Nothing

      files =
        [ FileEntry
            { filePath = strIndex (tablePath path)
            , fileSourceHash = hashRaw (TE.encodeUtf8 src)
            , fileSourceOffset = off
            , fileSourceLength = len
            , fileFlags = 0
            }
        | (path, src, off, len) <- placed
        ]

      sourceBlob = TE.encodeUtf8 (T.concat [ src | (_, src, _, _) <- placed ])

      -- The hash the index records is over the sorted (path, file hash) pairs.
      unitSourceHash = unitSourceHashOf program unitKeys unit

      exports =
        [ case (code, target) of
            (1, Just target) -> Export 1 (strIndex modName) (strIndex name) target 0
            (9, Just target) -> Export 9 (strIndex modName) (strIndex name) target 0
            _ -> Export code (strIndex modName) (strIndex name) noEntry notCompiled
        | (code, _, modName, name, targetName, originPath) <- pubEntries
        , let target = case code of
                1 -> compiledBlockFor targetName originPath
                9 -> compiledGlobalFor targetName originPath
                _ -> Nothing
        ]

      imported =
        [ Import (strIndex targetKey) code (strIndex modName) (strIndex name)
        | (targetKey, code, modName, name) <- allImports
        ]

      archive = Archive
        { arcMeta = Meta
            { metaFlags = if isEntry && entryBlock /= Nothing then 2 else 0
            , metaBuiltinVersion = builtinVer
            , metaEntryBlock = fromMaybe noEntry entryBlock
            , metaFileCount = fromIntegral (length files)
            , metaInterfaceHash = interfaceRaw
            , metaCompilerVersion = compilerVersion
            , metaUnitKey = key
            }
        , arcFiles = files
        , arcStrings = strings
        , arcConstants = auConstants assembled
        , arcTypes = auTypes assembled
        , arcEnums = auEnums assembled
        , arcArgTuples = auArgTuples assembled
        , arcPatterns = auPatterns assembled
        , arcHandlers = auHandlers assembled
        , arcBlocks = auBlocks assembled
        , arcInstructions = auInstructions assembled
        , arcExports = exports
        , arcImports = imported
        , arcGlobals = auGlobals assembled
        , arcEffects = auEffects assembled
        , arcNatives = auNatives assembled
        , arcSpans = auSpans assembled
        , arcNames = auNames assembled
        , arcSource = sourceBlob
        , arcDebug = Nothing
        }

  when (not (null missingImports)) $
    Left (BamseError Nothing ("internal error: " <> key
      <> " calls an import its symbol table does not carry: "
      <> T.intercalate ", " [ u <> " " <> m <> "::" <> n
                            | (u, m, n) <- missingImports ]))
  payload <- renderArchive archive
  pure BuiltUnit
    { builtUnitKey = key
    , builtUnitFile = bamseFileName (uiFile iface)
    , builtUnitSourceHash = unitSourceHash
    , builtUnitInterfaceHash = uiUnitHash iface
    , builtUnitPayload = payload
    , builtUnitArchive = archive
    , builtUnitNotice =
        [ (kind, name)
        | (code, kind, _, name, targetName, originPath) <- pubEntries
        , case code of
            1 -> case compiledBlockFor targetName originPath of
                   Just _ -> False
                   Nothing -> True
            9 -> case compiledGlobalFor targetName originPath of
                   Just _ -> False
                   Nothing -> True
            _ -> True
        ]
    , builtUnitCompiled =
        -- A declaration is one export, not one block: a lambda adds a block
        -- without adding a declaration.
        length
          [ ()
          | (code, _, _, _, targetName, originPath) <- pubEntries
          , case code of
              1 -> case compiledBlockFor targetName originPath of
                     Just _ -> True
                     Nothing -> False
              9 -> case compiledGlobalFor targetName originPath of
                     Just _ -> True
                     Nothing -> False
              _ -> False
          ]
    }

-- | The source hash of every unit of a program, in unit order.  It is the
--   value the index records, and the CLI compares it with the built tree
--   before it runs one (a stale tree asks for @build@ instead of mixing an old
--   archive with a new program).
unitSourceHashes :: FilePath -> Program Types.TopLevelStat -> [(Text, Text)]
unitSourceHashes root program = zip keys hashes
  where
    units = progUnits program
    ifaces = interfaceUnits root program
    keys = [ uiKey iface | iface <- ifaces ]
    unitKeys = Map.fromList
      [ (p, uiKey iface)
      | (unit, iface) <- zip units ifaces
      , p <- unitPaths unit
      ]
    hashes = [ unitSourceHashOf program unitKeys unit | unit <- units ]

-- | The hash of a unit's sources, over the sorted (unit key, file hash) pairs.
--   The order and the spelling are part of the index format, so 'buildUnit'
--   and 'unitSourceHashes' both call this.
unitSourceHashOf ::
     Program Types.TopLevelStat
  -> Map FilePath Text
  -> Unit Types.TopLevelStat
  -> Text
unitSourceHashOf program unitKeys unit = hashText (renderDocument (list
  [ obj [("path", text pathKey), ("sourceHash", text (sourceHash src))]
  | (pathKey, src) <- sortOn fst
      [ ( Map.findWithDefault (T.pack path) path unitKeys
        , normalizeSource (fromMaybe "" (lookup path (progSources program)))
        )
      | path <- unitPaths unit
      ]
  ]))

-- | A file name mirrors @ilyn@: @Base.bamse@ for one module,
--   @A+B-<hash>.bamse@ for a cycle (BS10).  The unit interface already chose
--   the disambiguated name, so only the suffix changes.
bamseFileName :: Text -> Text
bamseFileName name = fromMaybe name (T.stripSuffix ".ilyn" name) <> ".bamse"

-- | Each source with its offset and byte length in the concatenated blob.
place :: Word64 -> [(Text, Text)] -> [(Text, Text, Word64, Word64)]
place _ [] = []
place off ((pathKey, src) : rest) =
  let len = fromIntegral (BS.length (TE.encodeUtf8 src))
  in (pathKey, src, off, len) : place (off + len) rest

-- | Drop adjacent elements with the same key from a sorted list.
dedupOn :: Ord b => (a -> b) -> [a] -> [a]
dedupOn _ [] = []
dedupOn key (x : y : rest)
  | key x == key y = dedupOn key (y : rest)
  | otherwise = x : dedupOn key (y : rest)
dedupOn _ xs = xs

-- | The flag bit that says "not compiled" (schema §4.9).
notCompiled :: Word32
notCompiled = 1

-- | Export kinds of schema §4.9.  A row is a checking-only declaration and
--   is erased at run time, but it is still exported (kind 8) so that @SYM @
--   mirrors the unit's @ilyn@ declarations.
exportKindOf :: Text -> Maybe Word8
exportKindOf = \case
  "funct" -> Just 1
  "val" -> Just 9
  "type" -> Just 3
  "effect" -> Just 4
  "enum" -> Just 7
  "row" -> Just 8
  _ -> Nothing

importKindOf :: DeclKind -> Maybe Word8
importKindOf = \case
  KindFunct -> Just 1
  KindVal -> Just 9
  KindType -> Just 3
  KindEffect -> Just 4
  KindEnum -> Just 7
  KindRow -> Just 8

-- | The AO1 notice: one line per declaration the archive did not compile,
--   then the counts.  The list is in archive order, so two builds print the
--   same lines.
buildNotice :: BuildPlan -> [Text]
buildNotice plan =
  [ "interpreted " <> builtUnitKey u <> " " <> kind <> " " <> name
  | u <- planUnits plan
  , (kind, name) <- builtUnitNotice u
  ] <> [ "declarations: " <> T.pack (show total) <> " interpreted, "
         <> T.pack (show compiled) <> " compiled"
       ]
  where
    total = sum [ length (builtUnitNotice u) | u <- planUnits plan ]
    compiled = sum [ builtUnitCompiled u | u <- planUnits plan ]

-- ---------------------------------------------------------------------------
-- Writing
-- ---------------------------------------------------------------------------

-- | Write the units, then the index, under a lock (schema §6).  A crash
--   leaves at most an unreferenced unit and an index that still names the
--   previous tree.
writeBuild :: FilePath -> BuildPlan -> IO (Either BamseError ())
writeBuild root plan =
  case renderIndexBytes idx of
    Left err -> pure (Left err)
    Right indexBytes -> do
      let dir = bamseDirectory root
      createDirectoryIfMissing True dir
      forM_ (planUnits plan) $ \u ->
        atomicWrite (dir </> T.unpack (builtUnitFile u)) (builtUnitPayload u)
      withIndexLock dir (atomicWrite (dir </> indexFile) indexBytes)
      pure (Right ())
  where
    idx = Index
      { indexCompilerVersion = planCompilerVersion plan
      , indexBuiltinVersion = planBuiltinVersion plan
      , indexUnits =
          [ IndexUnit
              { iuUnit = builtUnitKey u
              , iuFile = builtUnitFile u
              , iuSourceHash = builtUnitSourceHash u
              , iuInterfaceHash = builtUnitInterfaceHash u
              , iuPayloadHash = sha256Hex (builtUnitPayload u)
              }
          | u <- planUnits plan
          ]
      }

atomicWrite :: FilePath -> ByteString -> IO ()
atomicWrite path bytes = do
  let tmp = path <> ".tmp"
  BS.writeFile tmp bytes
  renameFile tmp path

withIndexLock :: FilePath -> IO () -> IO ()
withIndexLock dir action =
  bracket (openBinaryFile (dir </> ".lock") ReadWriteMode) hClose $ \handle -> do
    hLock handle ExclusiveLock
    action `finally` hUnlock handle

-- ---------------------------------------------------------------------------
-- Checking
-- ---------------------------------------------------------------------------

-- | Read and parse the index of a built tree.
readIndexAt :: FilePath -> IO (Either BamseError Index)
readIndexAt dir = do
  let path = dir </> indexFile
  result <- try (BS.readFile path) :: IO (Either IOException ByteString)
  case result of
    Left err -> pure (Left (BamseError Nothing
      ("cannot read " <> T.pack path <> ": " <> T.pack (show err))))
    Right bytes -> case TE.decodeUtf8' bytes of
      Left err -> pure (Left (BamseError Nothing
        ("the index is not UTF-8: " <> T.pack (show err))))
      Right txt -> pure (parseIndex path txt)

-- | Check a whole built tree: the index header, then every unit and the
--   hashes that tie it to the index and to its own @SRC @.
verifyBuiltIndex :: FilePath -> IO (Either BamseError ())
verifyBuiltIndex root =
  readIndexAt (bamseDirectory root) >>= \case
    Left err -> pure (Left err)
    Right idx -> verifyUnitsAt (bamseDirectory root) idx

verifyUnitsAt :: FilePath -> Index -> IO (Either BamseError ())
verifyUnitsAt dir idx = fmap (fmap (const ())) (readVerifiedUnitsAt dir idx)

-- | The same check as 'verifyUnitsAt', handing back the archives it read.
--   A run links them right after verifying, and parsing every unit twice is
--   pure startup cost: the caller already has the bytes and the decoded
--   archive in hand here.
readVerifiedUnitsAt ::
     FilePath -> Index -> IO (Either BamseError [(Text, Text, Archive)])
readVerifiedUnitsAt dir idx = case checkHeader idx of
  Left err -> pure (Left err)
  Right () -> go (indexUnits idx)
  where
    go [] = pure (Right [])
    go (u : rest) = do
      result <- try (BS.readFile (dir </> T.unpack (iuFile u)))
        :: IO (Either IOException ByteString)
      case result of
        Left err -> pure (Left (BamseError Nothing
          ("cannot read " <> iuFile u <> ": " <> T.pack (show err))))
        Right bytes -> case parseArchive bytes of
          Left err -> pure (Left (inUnit u err))
          Right arc -> case verifyAgainst u bytes arc of
            Left err -> pure (Left (inUnit u err))
            Right () ->
              fmap ((iuUnit u, iuFile u, arc) :) <$> go rest

    inUnit u err = err { bamseMessage = iuFile u <> ": " <> bamseMessage err }

checkHeader :: Index -> Either BamseError ()
checkHeader idx = do
  check (indexCompilerVersion idx == defaultCompilerVersion)
    ("the index was written by compiler " <> indexCompilerVersion idx)
  check (indexBuiltinVersion idx == builtinVersion)
    ("the index was written for builtin table "
      <> T.pack (show (indexBuiltinVersion idx)))

verifyAgainst :: IndexUnit -> ByteString -> Archive -> Either BamseError ()
verifyAgainst u bytes arc = do
  check (metaUnitKey (arcMeta arc) == iuUnit u)
    ("the unit key is " <> metaUnitKey (arcMeta arc)
      <> ", the index says " <> iuUnit u)
  check (sha256Hex bytes == iuPayloadHash u)
    "the payloadHash does not match the index"
  check (decodeHash (iuInterfaceHash u) == Just (metaInterfaceHash (arcMeta arc)))
    "the interfaceHash does not match the index"
  verifyArchive arc

-- | The checks a lone unit can make: the versions it was written for (§7 step
--   8) and the hashes of its embedded sources.
verifyArchive :: Archive -> Either BamseError ()
verifyArchive arc = do
  check (metaCompilerVersion (arcMeta arc) == defaultCompilerVersion)
    ("the unit was written by compiler " <> metaCompilerVersion (arcMeta arc))
  check (metaBuiltinVersion (arcMeta arc) == builtinVersion)
    ("the unit was written for builtin table "
      <> T.pack (show (metaBuiltinVersion (arcMeta arc))))
  verifyUnit arc

-- | The hashes the archive can check without the source tree: every @FILE@
--   entry is a slice of @SRC @, and its stored hash must be that slice's.
verifyUnit :: Archive -> Either BamseError ()
verifyUnit arc = forM_ (arcFiles arc) $ \f -> do
  let path = fileText f
      off = fromIntegral (fileSourceOffset f)
      len = fromIntegral (fileSourceLength f)
      slice = BS.take len (BS.drop off (arcSource arc))
  check (BS.length slice == len)
    ("FILE " <> path <> " points outside SRC")
  check (hashRaw slice == fileSourceHash f)
    ("FILE " <> path <> " sourceHash does not match SRC")
  where
    fileText f = case drop (fromIntegral (filePath f)) (arcStrings arc) of
      (s : _) -> s
      [] -> "#" <> T.pack (show (filePath f))

check :: Bool -> Text -> Either BamseError ()
check cond msg = unless cond (Left (BamseError Nothing msg))
