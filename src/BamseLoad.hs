{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Linking a built BAMSE tree.
--
--   The loader reads @marr.bamse@, checks the units with the rules of
--   @design\/bamse-schema.md@ §5 and §7, resolves every import against the
--   exporting unit's @SYM @ table, and orders the units so that a unit comes
--   after everything it imports.  Table merging and @ref32@ patching arrive
--   with the executor; this module is the symbol layer they need.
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

import Control.Exception (IOException, try)
import Control.Monad (foldM, forM, forM_)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import System.FilePath ((</>))

import Bamse
  ( Archive(..), BamseError(..), Export(..), Import(..), Meta(..)
  , parseArchive
  )
import BamseBuild
  ( bamseDirectory, readIndexAt, verifyUnitsAt )
import BamseIndex (Index(..), IndexUnit(..))

-- | A symbol the archive exports, keyed by @(unit, kind, name)@.
data Symbol = Symbol
  { symbolKey    :: SymbolKey
  , symbolTarget :: Word32
  , symbolFlags  :: Word32
  } deriving (Eq, Show)

type SymbolKey = (Text, Word8, Text)

symbolKeyOf :: Text -> Word8 -> Text -> SymbolKey
symbolKeyOf = (,,)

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
    Right index -> verifyUnitsAt dir index >>= \case
      Left err -> pure (Left err)
      Right () -> do
        units <- mapM (readUnit dir) (indexUnits index)
        pure (sequence units >>= linkArchives)
  where
    readUnit dir u = do
      result <- try (BS.readFile (dir </> T.unpack (iuFile u)))
        :: IO (Either IOException ByteString)
      case result of
        Left err -> pure (Left (BamseError Nothing
          (iuFile u <> ": cannot read the unit: " <> T.pack (show err))))
        Right bytes -> case parseArchive bytes of
          Left err -> pure (Left (inUnit u err))
          Right archive
            | metaUnitKey (arcMeta archive) /= iuUnit u ->
                pure (Left (BamseError Nothing
                  (iuFile u <> ": the unit key is "
                    <> metaUnitKey (arcMeta archive) <> ", the index says "
                    <> iuUnit u)))
            | otherwise -> pure (Right (iuUnit u, iuFile u, archive))

    inUnit u err = err
      { bamseMessage = iuFile u <> ": " <> bamseMessage err }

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
  pure Linked
    { linkedUnits = [ fst (table Map.! key) | key <- ordered ]
    , linkedSymbols = symbols
    }

addUnit :: UnitTable -> (Text, Text, Archive) -> Either BamseError UnitTable
addUnit table (key, file, archive)
  | Map.member key table = Left (BamseError Nothing
      ("the index names the unit " <> key <> " more than once"))
  | otherwise = do
      entries <- forM (arcExports archive) $ \e -> do
        name <- textAt archive (exportName e)
        let sym = Symbol (symbolKeyOf key (exportKind e) name)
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
  name <- textAt archive (importName imp)
  case Map.lookup target table of
    Nothing -> Left (BamseError Nothing
      (linkedUnitKey u <> " imports from " <> target
        <> ", which is not in the index"))
    Just (_, targetSymbols) ->
      case Map.lookup (symbolKeyOf target (importKind imp) name) targetSymbols of
        Just _ -> pure ()
        Nothing ->
          let matching = [ s | s <- Map.elems targetSymbols
                              , symbolName s == name ]
          in case matching of
            [] -> Left (BamseError Nothing
              (linkedUnitKey u <> " imports " <> name <> " from " <> target
                <> ", which has no such export"))
            _ -> Left (BamseError Nothing
              (linkedUnitKey u <> " imports " <> name <> " from " <> target
                <> " as kind " <> T.pack (show (importKind imp))
                <> ", but it is exported as "
                <> T.intercalate ", " (map (T.pack . show . symbolKind) matching)))
  where
    archive = linkedUnitArchive u

-- | Dependency order: a unit comes after every unit it imports.  The input
--   order breaks ties, so the result is deterministic.
orderUnits :: Map Text [Text] -> [Text] -> Either BamseError [Text]
orderUnits deps keys = fmap reverse (go Set.empty Set.empty [] keys)
  where
    go done active acc [] = Right acc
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
showKey (unit, kind, name) =
  unit <> " " <> name <> " (kind " <> T.pack (show kind) <> ")"

symbolName :: Symbol -> Text
symbolName s = let (_, _, name) = symbolKey s in name

symbolKind :: Symbol -> Word8
symbolKind s = let (_, kind, _) = symbolKey s in kind
