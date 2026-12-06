{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The @marr.bamse@ text index (schema §6).  It is an Av document in the
--   strict @ilyn@ profile, written by the canonical Av writer so that a build
--   is byte-for-byte reproducible.  The binary units live beside it under
--   @.marran/bamse/@.
module BamseIndex
  ( Index(..)
  , IndexUnit(..)
  , indexFormatVersion
  , renderIndex
  , renderIndexBytes
  , parseIndex
  ) where

import qualified Data.ByteString as BS
import Data.List (sortOn)
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)

import Av (Value(..), ValueNode(..), Entry(..), parseInterface)
import Bamse (BamseError(..))
import Ilyn (renderDocument, text, int, obj, list)

-- | The schema version of the index document.
indexFormatVersion :: Word32
indexFormatVersion = 1

data Index = Index
  { indexCompilerVersion :: Text
  , indexBuiltinVersion  :: Word32
  , indexUnits           :: [IndexUnit]
  } deriving (Eq, Show)

data IndexUnit = IndexUnit
  { iuUnit          :: Text
  , iuFile          :: Text
  , iuSourceHash    :: Text
  , iuInterfaceHash :: Text
  , iuPayloadHash   :: Text
  } deriving (Eq, Show)

-- | Write the canonical document.  Units are sorted by key; a duplicate key
--   is an error rather than a silent overwrite.
renderIndex :: Index -> Either BamseError Text
renderIndex idx = do
  let units = sortOn iuUnit (indexUnits idx)
  check (strictlyAscending (map iuUnit units))
    "the index has two units with the same key"
  mapM_ checkUnit units
  pure (renderDocument (obj
    [ ("format", text "bamse")
    , ("formatVersion", int (fromIntegral indexFormatVersion))
    , ("compilerVersion", text (indexCompilerVersion idx))
    , ("builtinVersion", int (fromIntegral (indexBuiltinVersion idx)))
    , ("units", list (map unitValue units))
    ]))
  where
    checkUnit u = do
      check (hashish (iuSourceHash u)) "index sourceHash is not a sha256"
      check (hashish (iuInterfaceHash u)) "index interfaceHash is not a sha256"
      check (hashish (iuPayloadHash u)) "index payloadHash is not a sha256"

    unitValue u = obj
      [ ("unit", text (iuUnit u))
      , ("file", text (iuFile u))
      , ("sourceHash", text (iuSourceHash u))
      , ("interfaceHash", text (iuInterfaceHash u))
      , ("payloadHash", text (iuPayloadHash u))
      ]

renderIndexBytes :: Index -> Either BamseError BS.ByteString
renderIndexBytes idx = TE.encodeUtf8 <$> renderIndex idx

-- | Read an index, rejecting anything the schema does not allow.  Order is
--   not significant on input; the writer restores it.
parseIndex :: FilePath -> Text -> Either BamseError Index
parseIndex path text0 = do
  value <- case parseInterface path text0 of
    Left err -> Left (BamseError Nothing ("index is not valid Av: " <> T.pack (show err)))
    Right v -> Right v
  fields <- asMap "the index" value
  format <- stringField "format" fields
  check (format == "bamse") "the index is not a bamse document"
  version <- intField "formatVersion" fields
  check (version == fromIntegral indexFormatVersion)
    ("unsupported bamse index formatVersion " <> tshow version)
  compiler <- stringField "compilerVersion" fields
  builtin <- intField "builtinVersion" fields
  check (builtin >= 0 && builtin <= fromIntegral (maxBound :: Word32))
    "index builtinVersion is out of range"
  unitsValue <- required "units" fields
  units <- case valueNode unitsValue of
    VList vs -> mapM unitFromValue vs
    _ -> Left (BamseError Nothing "index units is not a list")
  check (strictlyAscending (map iuUnit (sortOn iuUnit units)))
    "the index has two units with the same key"
  pure (Index compiler (fromIntegral builtin) units)
  where
    unitFromValue v = do
      fields <- asMap "a unit" v
      IndexUnit
        <$> stringField "unit" fields
        <*> stringField "file" fields
        <*> hashField "sourceHash" fields
        <*> hashField "interfaceHash" fields
        <*> hashField "payloadHash" fields

    hashField name fields = do
      h <- stringField name fields
      check (hashish h) ("index " <> name <> " is not a sha256")
      pure h

-- ---------------------------------------------------------------------------
-- Av access
-- ---------------------------------------------------------------------------

asMap :: Text -> Value -> Either BamseError [Entry]
asMap what v = case valueNode v of
  VMap entries -> Right entries
  _ -> Left (BamseError Nothing (what <> " is not a map"))

required :: Text -> [Entry] -> Either BamseError Value
required name entries = case lookupEntry name entries of
  Just v -> Right v
  Nothing -> Left (BamseError Nothing ("the index has no " <> name))

stringField :: Text -> [Entry] -> Either BamseError Text
stringField name entries = required name entries >>= \v -> case valueNode v of
  VString s -> Right s
  _ -> Left (BamseError Nothing ("index " <> name <> " is not a string"))

intField :: Text -> [Entry] -> Either BamseError Integer
intField name entries = required name entries >>= \v -> case valueNode v of
  VInt n -> Right n
  _ -> Left (BamseError Nothing ("index " <> name <> " is not an integer"))

lookupEntry :: Text -> [Entry] -> Maybe Value
lookupEntry name entries = case [ v | Entry k _ v <- entries, k == name ] of
  (v:_) -> Just v
  [] -> Nothing

-- ---------------------------------------------------------------------------
-- Small checks
-- ---------------------------------------------------------------------------

check :: Bool -> Text -> Either BamseError ()
check cond msg = if cond then Right () else Left (BamseError Nothing msg)

strictlyAscending :: Ord a => [a] -> Bool
strictlyAscending (a:b:rest) = a < b && strictlyAscending (b:rest)
strictlyAscending _ = True

hashish :: Text -> Bool
hashish t = case T.stripPrefix "sha256:" t of
  Just hex -> T.length hex == 64 && T.all isHex hex
  Nothing -> False
  where
    isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

tshow :: Show a => a -> Text
tshow = T.pack . show
