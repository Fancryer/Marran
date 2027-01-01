{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The @ilyn@ interface format: the canonical writer, the hashing rules and
--   the per-unit emitter.
--
--   The document envelope and the file layout are described in
--   @docs/reference-manual/13-artifacts.md@ §13.1–§13.2.
--   The writer is deterministic: UTF-8, LF, no BOM, sorted collections and
--   canonical binder names.  The same bytes are written to a file and hashed.
module Ilyn
  ( -- * Emitting
    EmitOptions(..)
  , defaultCompilerVersion
  , emitProgram
  , interfaceUnits
  , moduleKeyOf
    -- * Unit interfaces
  , ModuleIface(..)
  , UnitIface(..)
  , Pub(..)
    -- * Writing
  , renderDocument
  , renderBytes
  , renderTypeText
  , renderTypeTextIn
  , renderTypeTextInWith
  , enumNamesOf
    -- * Hashing
  , sha256Hex
  , hashRaw
  , decodeHash
  , hashBytes
  , hashText
  , sourceHash
  , normalizeSource
    -- * Reading the envelope
  , Envelope(..)
  , IlynError(..)
  , readEnvelope
  , renderIlynError
    -- * Construction
  , atom
  , text
  , int
  , list
  , obj
  ) where

import Control.Monad (forM, forM_, unless)
import Control.Monad.State.Strict (State, evalState, execState, get, modify')
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Digest.Pure.SHA (bytestringDigest, sha256)
import Data.List (intercalate, nub, sort, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.FilePath
  ( (</>), isAbsolute, makeRelative, normalise, pathSeparator
  , splitDirectories, takeBaseName
  )

import Av (Entry(..), Value(..), ValueNode(..), parseInterface)
import Builtins (Builtin(..), BuiltinKind(..), builtins)
import qualified Av
import ErrorContext
  ( Diagnostic(..), Severity(SevError), diagnostic, emptySourceMap
  , insertSource, primaryLabel, renderDiagnostic
  )
import Module
  ( DeclKind(..), Imported(..), ImportOrigin(..), Module(..), ModuleHeader(..)
  , Program(..), Table, Unit(..), prettyDeclKind, tableEntries
  )
import Release (releaseVersion)
import Span (Span(..), isNoSpan)
import Utils (Pretty(..))
import qualified Types
import Types
  ( EffCons(..), EffDef(..), EffRow(..), ECons(..), EnumCase(..), EnumDef(..)
  , Funct(..), Mutability(..), RowDef(..), Scheme(..), Taste, TypeArg(..)
  , Typ(..), tasteName
  )
import Infer (Interface(..), declaredInterface)

-- ---------------------------------------------------------------------------
-- Writer
-- ---------------------------------------------------------------------------

-- | Render a document in the strict @ilyn@ profile.
--
--   The result always ends in a newline.  A map is one entry per line; a list
--   of maps, or a long list, is one item per line; a short list of scalar
--   values stays on one line.
renderDocument :: Value -> Text
renderDocument v = renderValue 0 v <> "\n"

-- | The UTF-8 bytes of 'renderDocument', which is what a hash covers.
renderBytes :: Value -> ByteString
renderBytes = TE.encodeUtf8 . renderDocument

renderValue :: Int -> Value -> Text
renderValue ind v = case valueNode v of
  VAtom a -> a
  VString s -> "\"" <> escape s <> "\""
  VInt n -> T.pack (show n)
  VMap es -> renderMap ind es
  VList xs
    | inlineable ind xs -> renderInline xs
    | otherwise -> renderBlock ind xs

renderMap :: Int -> [Entry] -> Text
renderMap _ [] = "{}"
renderMap ind es = T.concat
  [ "{\n"
  , T.concat
      [ indent (ind + 1) <> entryKey e <> ": " <> renderValue (ind + 1) (entryValue e) <> "\n"
      | e <- es
      ]
  , indent ind
  , "}"
  ]

renderBlock :: Int -> [Value] -> Text
renderBlock ind xs = T.concat
  [ "[\n"
  , T.concat
      [ indent (ind + 1) <> renderValue (ind + 1) x <> "\n"
      | x <- xs
      ]
  , indent ind
  , "]"
  ]

renderInline :: [Value] -> Text
renderInline xs = "[" <> T.intercalate ", " (map (renderValue 0) xs) <> "]"

-- | A list stays on one line when every item is scalar and the line is short
--   enough to read.  A list that holds a map or a list is always one item per
--   line.
inlineable :: Int -> [Value] -> Bool
inlineable ind xs =
  all scalar xs
    && T.length (renderInline xs) + ind * 2 <= 72
  where
    scalar v = case valueNode v of
      VAtom _ -> True
      VString _ -> True
      VInt _ -> True
      VList _ -> False
      VMap _ -> False

indent :: Int -> Text
indent n = T.replicate n "  "

-- | Escape the characters the interface profile reserves.  Other Unicode is
--   written as UTF-8, and control characters use the Av escapes.
escape :: Text -> Text
escape = T.concatMap $ \c -> case c of
  '"' -> "\\\""
  '\\' -> "\\\\"
  '\b' -> "\\b"
  '\f' -> "\\f"
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  _ | c < ' ' || c == '\DEL' -> "\\u" <> hex4 (fromEnum c)
    | otherwise -> T.singleton c
  where
    hex4 n =
      let s = showHex n ""
      in T.pack (replicate (4 - length s) '0' ++ s)

atom :: Text -> Value
atom t = Value noSpan (VAtom t)

text :: Text -> Value
text t = Value noSpan (VString t)

int :: Integer -> Value
int n = Value noSpan (VInt n)

list :: [Value] -> Value
list xs = Value noSpan (VList xs)

-- | A map in the order given.  The caller supplies the schema order; the
--   writer never reorders.
obj :: [(Text, Value)] -> Value
obj fields =
  Value noSpan (VMap [ Entry k noSpan v | (k, v) <- fields ])

noSpan :: Span
noSpan = Span T.empty 0 0 0 0

-- | Drop the entries whose key is @display@ or @doc@, recursively.  This is
--   how the public hash is computed from the same value the file stores.
stripNonPublic :: Value -> Value
stripNonPublic v = case valueNode v of
  VMap es -> Value (valueSpan v) (VMap
    [ Entry k s (stripNonPublic x)
    | Entry k s x <- es, k /= "display", k /= "doc" ])
  VList xs -> Value (valueSpan v) (VList (map stripNonPublic xs))
  node -> Value (valueSpan v) node

-- ---------------------------------------------------------------------------
-- Hashing
-- ---------------------------------------------------------------------------

-- | The normalized source text an interface records: UTF-8 without a BOM and
--   with LF line endings.  Comments and whitespace are preserved.
normalizeSource :: Text -> Text
normalizeSource src =
  T.replace "\r" "\n" (T.replace "\r\n" "\n" withoutBom)
  where
    withoutBom = maybe src id (T.stripPrefix "\xFEFF" src)

-- | SHA-256 as the 32 raw bytes.  This is what the BAMSE archive stores.
hashRaw :: ByteString -> ByteString
hashRaw = BL.toStrict . bytestringDigest . sha256 . BL.fromStrict

-- | SHA-256 as lowercase hexadecimal with the @sha256:@ prefix.
sha256Hex :: ByteString -> Text
sha256Hex = ("sha256:" <>) . hexOf . hashRaw

hexOf :: ByteString -> Text
hexOf = T.pack . concatMap byte . BS.unpack
  where
    byte n =
      let s = showHex n ""
      in replicate (2 - length s) '0' ++ s

-- | The raw bytes of a @sha256:@ text form, or 'Nothing' when the text is not
--   one.  It is the inverse of 'sha256Hex'.
decodeHash :: Text -> Maybe ByteString
decodeHash t = do
  hex <- T.stripPrefix "sha256:" t
  if T.length hex /= 64
    then Nothing
    else BS.pack <$> go (T.unpack hex)
  where
    go [] = Just []
    go (a : b : rest) = (:) <$> byte a b <*> go rest
    go _ = Nothing

    byte a b = do
      hi <- nibble a
      lo <- nibble b
      pure (fromIntegral (hi * 16 + lo) :: Word8)

    nibble c
      | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
      | c >= 'a' && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
      | otherwise = Nothing

hashBytes :: ByteString -> Text
hashBytes = sha256Hex

-- | The hash of an arbitrary text, without normalization.
hashText :: Text -> Text
hashText = sha256Hex . TE.encodeUtf8

-- | The hash of a source file, after 'normalizeSource'.
sourceHash :: Text -> Text
sourceHash = hashText . normalizeSource

shortHash :: Text -> Text
shortHash = T.take 8 . T.drop (T.length ("sha256:" :: Text))

-- ---------------------------------------------------------------------------
-- The document envelope
-- ---------------------------------------------------------------------------

defaultCompilerVersion :: Text
defaultCompilerVersion = releaseVersion

data EmitOptions = EmitOptions
  { emitCompilerVersion :: Text
    -- | The project root.  Keys are paths relative to it.
  , emitRoot :: FilePath
    -- | Write the full units into @marr.ilyn@ as a distribution bundle.
  , emitBundle :: Bool
  } deriving (Eq, Show)

-- | What a reader needs from the envelope before it trusts the payload.
data Envelope = Envelope
  { envFormat :: Text
  , envFormatVersion :: Integer
  , envCompilerVersion :: Text
  } deriving (Eq, Show)

data IlynError = IlynError
  { ieCode :: Text
  , ieFile :: Maybe FilePath
  , ieSource :: Text
  , ieSpan :: Maybe Span
  , ieMessage :: Text
  } deriving (Eq, Show)

-- | Parse and validate the envelope of an interface file.  A corrupt or
--   incompatible file is a cache problem (@E0023@), not a user error.
readEnvelope :: FilePath -> Text -> Either IlynError Envelope
readEnvelope path src = case parseInterface path src of
  Left ae -> Left IlynError
    { ieCode = "E0023"
    , ieFile = Just path
    , ieSource = src
    , ieSpan = Just (Av.aeSpan ae)
    , ieMessage = Av.aeMessage ae
    }
  Right (Value _ (VMap entries)) -> do
    format <- stringField "format" entries
    unless (format == "ilyn") $ bad "the document is not an `ilyn` interface"
    version <- intField "formatVersion" entries
    unless (version >= 1 && version <= 4) $
      bad "the interface `formatVersion` is not supported"
    compiler <- stringField "compilerVersion" entries
    pure Envelope
      { envFormat = format
      , envFormatVersion = version
      , envCompilerVersion = compiler
      }
  Right _ -> bad "an interface document is one map"
  where
    bad message = Left IlynError
      { ieCode = "E0023"
      , ieFile = Just path
      , ieSource = src
      , ieSpan = Nothing
      , ieMessage = message
      }

    stringField key entries = case lookupEntry key entries of
      Just (Value _ (VString s)) -> Right s
      Just _ -> bad ("`" <> key <> "` must be a string")
      Nothing -> bad ("the interface has no `" <> key <> "`")

    intField key entries = case lookupEntry key entries of
      Just (Value _ (VInt n)) -> Right n
      Just _ -> bad ("`" <> key <> "` must be an integer")
      Nothing -> bad ("the interface has no `" <> key <> "`")

    lookupEntry key = go
      where
        go [] = Nothing
        go (Entry k _ x : rest)
          | k == key = Just x
          | otherwise = go rest

-- | Render an interface error with the ordinary diagnostic renderer.
renderIlynError :: IlynError -> Text
renderIlynError e =
  let base = (diagnostic SevError (Just (ieCode e)) (ieMessage e))
        { diagLabels = [ primaryLabel sp "" | Just sp <- [ieSpan e] ]
        }
      sm = case ieFile e of
        Just f -> insertSource (T.pack f) (ieSource e) emptySourceMap
        Nothing -> emptySourceMap
  in renderDiagnostic sm base

-- ---------------------------------------------------------------------------
-- Binders
-- ---------------------------------------------------------------------------

data Sort = SortType | SortEffect | SortRow
  deriving (Eq, Ord, Show)

sortName :: Sort -> Text
sortName = \case
  SortType -> "a"
  SortEffect -> "e"
  SortRow -> "r"

data Binders = Binders
  { bExact   :: Map Taste Text
  , bByName  :: Map (Sort, Text) Text
  , bCount   :: Map Sort Int
  , bSource  :: Map Text (Sort, Text)
  }

emptyBinders :: Binders
emptyBinders = Binders Map.empty Map.empty Map.empty Map.empty

-- | Add a binder named by the declaration.  An explicit parameter and the
--   variable the elaborator put in the body share the same source spelling but
--   not the same 'Taste'; both must reach one canonical name.
addParam :: Sort -> Taste -> State Binders Text
addParam srt taste = do
  env <- get
  case Map.lookup taste (bExact env) of
    Just name -> pure name
    Nothing -> case Map.lookup (srt, tasteName taste) (bByName env) of
      Just name -> do
        modify' (\e -> e { bExact = Map.insert taste name (bExact e) })
        pure name
      Nothing -> fresh srt taste True

-- | Add a nested @forall@ binder.  It always gets a fresh number, even when it
--   reuses an outer spelling.
addLocal :: Sort -> Taste -> State Binders Text
addLocal srt taste = do
  env <- get
  case Map.lookup taste (bExact env) of
    Just name -> pure name
    Nothing -> fresh srt taste False

fresh :: Sort -> Taste -> Bool -> State Binders Text
fresh srt taste alsoByName = do
  env <- get
  let n = Map.findWithDefault 0 srt (bCount env)
      name = sortName srt <> T.pack (show n)
      source = (srt, tasteName taste)
      env' = env
        { bCount = Map.insert srt (n + 1) (bCount env)
        , bExact = Map.insert taste name (bExact env)
        , bSource = Map.insert name source (bSource env)
        }
      env'' = if alsoByName
        then env' { bByName = Map.insert source name (bByName env') }
        else env'
  modify' (const env'')
  pure name

-- | The canonical name of a binder that the encoder meets in a type.
binderOf :: Sort -> Taste -> State Binders Text
binderOf srt taste = do
  env <- get
  case Map.lookup taste (bExact env) of
    Just name -> pure name
    Nothing -> case Map.lookup (srt, tasteName taste) (bByName env) of
      Just name -> do
        modify' (\e -> e { bExact = Map.insert taste name (bExact e) })
        pure name
      Nothing -> fresh srt taste True

-- | The @display@ entry: canonical spelling to source spelling, only where the
--   two differ.
displayValue :: Binders -> Maybe Value
displayValue env
  | null pairs = Nothing
  | otherwise = Just $ obj [("names", obj (sortOnName pairs))]
  where
    pairs =
      [ (canonical, source)
      | (canonical, (_, source)) <- Map.toList (bSource env)
      , canonical /= source
      ]
    sortOnName = sortBy (comparing fst) . map (\(k, v) -> (k, text v))

-- ---------------------------------------------------------------------------
-- Encoding a type
-- ---------------------------------------------------------------------------

data Resolver = Resolver
  { rKey       :: Text
  , rPath      :: FilePath
  , rOwn       :: Map (Text, DeclKind) ()
  , rResolved  :: Table
  , rGlobal    :: Map (Text, DeclKind) FilePath
  , rNativeEff :: Set Text
  , rKeys      :: Map FilePath Text
  }

-- | The @ref@ of a name.  A local declaration shadows an import of the same
--   spelling; otherwise the resolved import names the declaring module.  A
--   type that appears only inside an imported scheme is not in this module's
--   resolved table, so the project-wide table answers for it.  A built-in
--   effect such as @Output@ is native even when no import names it.
refValue :: Resolver -> DeclKind -> Text -> Value
refValue r kind name
  | Map.member (name, kind) (rOwn r) = moduleRef r (rPath r) name
  | otherwise = case found of
      Just imp -> case imOrigin imp of
        FromModule p -> moduleRef r p (imName imp)
        FromNative _ -> obj [("native", text (imName imp))]
      Nothing
        | Just p <- Map.lookup (name, kind) (rGlobal r) -> moduleRef r p name
        | kind == KindEffect && name `Set.member` rNativeEff r ->
            obj [("native", text name)]
        | otherwise -> moduleRef r (rPath r) name
  where
    found = case Map.lookup name (rResolved r) of
      Nothing -> Nothing
      Just is -> case filter ((== kind) . imKind) is of
        i : _ -> Just i
        [] -> Nothing

moduleRef :: Resolver -> FilePath -> Text -> Value
moduleRef r p name =
  obj [ ("module", text (Map.findWithDefault (T.pack (slash p)) p (rKeys r)))
      , ("name", text name)
      ]

-- | The reference of a foreign type.  Its identity is the logical library and
--   the declared type name, not the module that wrote the declaration.
foreignRef :: Text -> Text -> Value
foreignRef library name =
  obj [ ("foreign", obj [ ("library", text library), ("name", text name) ]) ]

-- | The canonical text of one type, as a @TYPE@ entry carries it.
--
--   The encoder gives an enumeration's reference the module that declares it,
--   and a bare 'Typ' names the enumeration without a module.  Such a type is
--   refused here rather than written with an empty module, which would make
--   the loader guess; 'renderTypeTextIn' is the form for a caller that knows
--   the module.
renderTypeText :: Typ -> Either Text Text
renderTypeText t
  | name : _ <- enumNamesOf t =
      Left ("the type mentions the enumeration `" <> name
            <> "`, and a bare type does not carry its module")
  | otherwise =
      Right (renderDocument (evalState (encTyp emptyResolver t) emptyBinders))
  where
    emptyResolver = Resolver "" "" Map.empty Map.empty Map.empty Set.empty Map.empty

-- | The canonical text of a type whose enumerations are declared in modules
--   the caller knows.
--
--   @renderTypeTextIn own enums@ writes the reference of every enumeration in
--   @t@ as the module @enums@ gives it, and refuses a type that names an
--   enumeration the map does not hold: writing the default module instead
--   would make the loader resolve the wrong declaration.
renderTypeTextIn :: Text -> Map Text Text -> Typ -> Either Text Text
renderTypeTextIn own enums = renderTypeTextInWith own enums []

-- | 'renderTypeTextIn' with the binders a declaration's parameter list
--   contributes.  A field type of an enumeration is rendered on its own, so
--   the parameters have to be seeded first: otherwise each field would number
--   its variables from @a0@ and two parameters would collapse into one name.
renderTypeTextInWith :: Text -> Map Text Text -> [Taste] -> Typ -> Either Text Text
renderTypeTextInWith own enums params t
  | name : _ <- [ n | n <- enumNamesOf t, not (Map.member n enums) ] =
      Left ("the type mentions the enumeration `" <> name
            <> "`, whose module is not known here")
  | otherwise =
      Right (renderDocument (evalState (encTyp resolver t) seeded))
  where
    resolver = Resolver
      { rKey = ""
      , rPath = T.unpack own
      , rOwn = Map.empty
      , rResolved = Map.empty
      , rGlobal = Map.fromList
          [ ((n, KindEnum), T.unpack p) | (n, p) <- Map.toList enums ]
      , rNativeEff = Set.empty
      , rKeys = Map.empty
      }
    seeded = execState (mapM_ (addParam SortType) params) emptyBinders

-- | Every enumeration a type names, in the order the encoder meets it.
enumNamesOf :: Typ -> [Text]
enumNamesOf = \case
  TEnum name args -> name : concatMap argNames args
  TArray el _ -> enumNamesOf el
  TPair a b _ -> enumNamesOf a <> enumNamesOf b
  TFunct (Funct i o _) -> enumNamesOf i <> enumNamesOf o
  TRecord props row ->
    concatMap (\(Types.TRecordProp _ _ ft _ _) -> enumNamesOf ft) props
      <> concatMap consNames rowConses
    where
      rowConses = case row of
        RClosed cons -> cons
        ROpen cons _ -> cons
        RVar _ -> []
      consNames (EffCons (ECons _ as)) =
        concatMap (enumNamesOf . Types.typeArgToTyp) as
      consNames (EVar _) = []
  TForall _ _ _ _ _ body -> enumNamesOf body
  TOpaque _ _ args -> concatMap (enumNamesOf . Types.typeArgToTyp) args
  TForeign _ _ -> []
  _ -> []
  where
    argNames = \case
      TAEnum n as -> n : concatMap argNames as
      TAArray a -> argNames a
      TAPair a b -> argNames a <> argNames b
      TAFunct a b -> argNames a <> argNames b
      TARecord props ->
        concatMap (\(Types.TARecordProp _ _ a) -> argNames a) props
      TAOpaque _ _ as -> concatMap argNames as
      _ -> []

encTyp :: Resolver -> Typ -> State Binders Value
encTyp r = \case
  TInt -> pure (tagged "int")
  TFloat -> pure (tagged "float")
  TBoolean -> pure (tagged "boolean")
  TString -> pure (tagged "string")
  TBytes -> pure (tagged "bytes")
  TNil -> pure (tagged "unit")
  TNothing -> pure (tagged "nothing")
  TCScalar c -> pure $ obj
    [ ("tag", text "ref")
    , ("ref", obj [("native", text (pretty c))])
    ]
  TFlat n -> pure $ obj
    [ ("tag", text "ref")
    , ("ref", obj [("native", text n)])
    ]
  TArray t row -> do
    t' <- encTyp r t
    row' <- encRow r row
    pure $ obj [("tag", text "array"), ("elem", t'), ("row", row')]
  TPair a b row -> do
    a' <- encTyp r a
    b' <- encTyp r b
    row' <- encRow r row
    pure $ obj
      [ ("tag", text "pair"), ("first", a'), ("second", b'), ("row", row') ]
  TFunct (Funct i o row) -> do
    i' <- encTyp r i
    o' <- encTyp r o
    row' <- encRow r row
    pure $ obj
      [ ("tag", text "funct"), ("arg", i'), ("ret", o'), ("row", row') ]
  TRecord props row -> do
    fields <- forM (sortBy (comparing Types.tName) props) $ \p -> do
      t' <- encTyp r (Types.tTyp p)
      pure $ withDoc (Types.tDoc p) $ obj
        [ ("mut", text (mutability (Types.tMut p)))
        , ("name", text (Types.tName p))
        , ("type", t')
        ]
    row' <- encRow r row
    pure $ obj
      [ ("tag", text "record"), ("fields", list fields), ("row", row') ]
  TEnum name args -> do
    args' <- mapM (encTypeArg r) args
    pure $ obj
      [ ("tag", text "enum")
      , ("ref", refValue r KindEnum name)
      , ("types", list args')
      , ("effects", list [])
      , ("rows", list [])
      ]
  TOpaque m n args -> do
    args' <- mapM (encTypeArg r) args
    pure $ obj
      [ ("tag", text "opaque")
      , ("ref", moduleRef r (T.unpack m) n)
      , ("types", list args')
      ]
  TForeign l n ->
    pure $ obj
      [ ("tag", text "foreign")
      , ("ref", foreignRef l n)
      ]
  TVar t -> do
    name <- binderOf SortType t
    pure $ obj [("tag", text "var"), ("name", text name)]
  TForall ts es rs effLacks rowLacks body -> do
    ts' <- mapM (addLocal SortType) ts
    es' <- mapM (addLocal SortEffect) es
    rs' <- mapM (addLocal SortRow) rs
    body' <- encTyp r body
    lacks' <- encLacks r effLacks rowLacks
    pure $ obj
      [ ("tag", text "forall")
      , ("vars", varsValue ts' es' rs')
      , ("lacks", lacks')
      , ("body", body')
      ]

tagged :: Text -> Value
tagged t = obj [("tag", text t)]

varsValue :: [Text] -> [Text] -> [Text] -> Value
varsValue ts es rs = obj
  [ ("types", list (map text (nub ts)))
  , ("effects", list (map text (nub es)))
  , ("rows", list (map text (nub rs)))
  ]

encTypeArg :: Resolver -> TypeArg -> State Binders Value
encTypeArg r = \case
  TAInt -> pure (tagged "int")
  TAFloat -> pure (tagged "float")
  TABoolean -> pure (tagged "boolean")
  TAString -> pure (tagged "string")
  TABytes -> pure (tagged "bytes")
  TANil -> pure (tagged "unit")
  TANothing -> pure (tagged "nothing")
  TACScalar c -> pure $ obj
    [ ("tag", text "ref")
    , ("ref", obj [("native", text (pretty c))])
    ]
  TAFlat n -> pure $ obj
    [ ("tag", text "ref")
    , ("ref", obj [("native", text n)])
    ]
  TAArray t -> do
    t' <- encTypeArg r t
    pure $ obj
      [ ("tag", text "array"), ("elem", t'), ("row", closedRow) ]
  TAPair a b -> do
    a' <- encTypeArg r a
    b' <- encTypeArg r b
    pure $ obj
      [ ("tag", text "pair"), ("first", a'), ("second", b')
      , ("row", closedRow) ]
  TAFunct i o -> do
    i' <- encTypeArg r i
    o' <- encTypeArg r o
    pure $ obj
      [ ("tag", text "funct"), ("arg", i'), ("ret", o')
      , ("row", closedRow) ]
  TARecord props -> do
    fields <- forM (sortBy (comparing (\(Types.TARecordProp _ n _) -> n)) props) $ \(Types.TARecordProp m n t) -> do
      t' <- encTypeArg r t
      pure $ obj
        [ ("mut", text (mutability m))
        , ("name", text n)
        , ("type", t')
        ]
    pure $ obj
      [ ("tag", text "record"), ("fields", list fields), ("row", closedRow) ]
  TAEnum name args -> do
    args' <- mapM (encTypeArg r) args
    pure $ obj
      [ ("tag", text "enum")
      , ("ref", refValue r KindEnum name)
      , ("types", list args')
      , ("effects", list [])
      , ("rows", list [])
      ]
  TAOpaque m n args -> do
    args' <- mapM (encTypeArg r) args
    pure $ obj
      [ ("tag", text "opaque")
      , ("ref", moduleRef r (T.unpack m) n)
      , ("types", list args')
      ]
  TAForeign l n ->
    pure $ obj
      [ ("tag", text "foreign")
      , ("ref", foreignRef l n)
      ]
  TAVar t -> do
    name <- binderOf SortType t
    pure $ obj [("tag", text "var"), ("name", text name)]

closedRow :: Value
closedRow = obj [("tag", text "closed"), ("effects", list [])]

encRow :: Resolver -> EffRow -> State Binders Value
encRow r = \case
  RClosed cons -> do
    cons' <- encEffects r cons
    pure $ obj [("tag", text "closed"), ("effects", list cons')]
  ROpen cons tail' -> do
    cons' <- encEffects r cons
    name <- binderOf SortRow tail'
    pure $ obj
      [ ("tag", text "open")
      , ("effects", list cons')
      , ("tail", text name)
      ]
  RVar t -> do
    name <- binderOf SortRow t
    pure $ obj [("tag", text "var"), ("name", text name)]

-- | Effects in a row are a set: sort and deduplicate by their canonical
--   encoding.
encEffects :: Resolver -> [EffCons] -> State Binders [Value]
encEffects r cons = do
  vs <- mapM (encEffect r) cons
  pure $ uniqueBy renderDocument (sortBy (comparing renderDocument) vs)

encEffect :: Resolver -> EffCons -> State Binders Value
encEffect r = \case
  EVar t -> do
    name <- binderOf SortEffect t
    pure $ obj [("tag", text "var"), ("name", text name)]
  EffCons (ECons name args) -> do
    args' <- mapM (encTypeArg r) args
    pure $ obj
      [ ("tag", text "effect")
      , ("ref", refValue r KindEffect name)
      , ("types", list args')
      , ("effects", list [])
      , ("rows", list [])
      ]

uniqueBy :: Ord b => (a -> b) -> [a] -> [a]
uniqueBy key = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | key x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert (key x) seen) xs

encLacks :: Resolver -> Map Taste (Set Text) -> Map Taste (Set Text) -> State Binders Value
encLacks r effLacks rowLacks = do
  effs <- forM (Map.toList effLacks) $ \(t, names) -> do
    name <- binderOf SortEffect t
    pure (name, names)
  rows <- forM (Map.toList rowLacks) $ \(t, names) -> do
    name <- binderOf SortRow t
    pure (name, names)
  effs' <- forM (sortBy (comparing fst) effs) (lacksEntry r)
  rows' <- forM (sortBy (comparing fst) rows) (lacksEntry r)
  pure $ obj
    [ ("effects", list effs')
    , ("rows", list rows')
    ]

lacksEntry :: Resolver -> (Text, Set Text) -> State Binders Value
lacksEntry r (name, names) = do
  effects <- forM (sort (Set.toList names)) $ \n ->
    encEffect r (EffCons (ECons n []))
  pure $ obj
    [ ("var", text name)
    , ("without", list (uniqueBy renderDocument (sortBy (comparing renderDocument) effects)))
    ]

mutability :: Mutability -> Text
mutability = \case
  Val -> "val"
  Var -> "var"
  Imm -> "imm"

-- ---------------------------------------------------------------------------
-- Declarations
-- ---------------------------------------------------------------------------

-- | A scheme and its display hint.
encScheme :: Resolver -> Types.TypeScheme -> State Binders (Value, Maybe Value)
encScheme r (Scheme ts es rs effLacks rowLacks body) = do
  ts' <- mapM (addParam SortType) ts
  es' <- mapM (addParam SortEffect) es
  rs' <- mapM (addParam SortRow) rs
  body' <- encTyp r body
  lacks' <- encLacks r effLacks rowLacks
  env <- get
  pure ( obj
      [ ("vars", varsValue ts' es' rs')
      , ("lacks", lacks')
      , ("type", body')
      ]
    , displayValue env )

encAlias :: Resolver -> Text -> [Text] -> Typ -> State Binders (Value, Maybe Value)
encAlias r name params body = do
  ts <- mapM (addParamByName SortType) params
  body' <- encTyp r body
  env <- get
  pure ( obj
      [ ("kind", text "alias")
      , ("name", text name)
      , ("vars", varsValue ts [] [])
      , ("body", body')
      ]
    , displayValue env )

-- | A binder for a declaration parameter that is known only by its spelling.
addParamByName :: Sort -> Text -> State Binders Text
addParamByName srt name = do
  env <- get
  case Map.lookup (srt, name) (bByName env) of
    Just canonical -> pure canonical
    Nothing -> fresh srt (Types.Bound name 0) True

encEnum :: Resolver -> EnumDef -> State Binders (Value, Maybe Value)
encEnum r (EnumDef name params cases _) = do
  ps <- mapM (addParam SortType) params
  cases' <- forM (sortBy (comparing caseName) cases) $ \(EnumCase _ cname fields caseDoc) -> do
    fs <- forM (sortBy (comparing fieldName) fields) $ \(m, fname, t) -> do
      t' <- encTyp r t
      pure $ obj
        [ ("mut", text (mutability m))
        , ("name", text fname)
        , ("type", t')
        ]
    pure $ withDoc caseDoc $ obj [("name", text cname), ("fields", list fs)]
  env <- get
  pure ( obj
      [ ("kind", text "enum")
      , ("name", text name)
      , ("vars", varsValue ps [] [])
      , ("cases", list cases')
      ]
    , displayValue env )
  where
    caseName (EnumCase _ n _ _) = n
    fieldName (_, n, _) = n

-- | An opaque declaration publishes its name and parameters, never its
--   representation: an importer sees the nominal type only.
encOpaque :: Resolver -> Types.OpaqueDef -> State Binders (Value, Maybe Value)
encOpaque _r def = do
  ps <- mapM (addParamByName SortType) (map Types.tasteName (Types.opaqueParams def))
  env <- get
  pure ( obj
      [ ("kind", text "opaque")
      , ("name", text (Types.opaqueName def))
      , ("vars", varsValue ps [] [])
      ]
    , displayValue env )

encEffectDef :: Resolver -> EffDef -> State Binders (Value, Maybe Value)
encEffectDef r (EffDef name params ops _ opDocs _) = do
  ps <- mapM (addParam SortType) params
  ops' <- forM (sortBy (comparing fst) ops) $ \(opName, funct) -> do
    t' <- encTyp r (TFunct funct)
    pure $ withDoc (Map.findWithDefault Nothing opName opDocs) $
      obj [("name", text opName), ("type", t')]
  env <- get
  pure ( obj
      [ ("name", text name)
      , ("vars", varsValue ps [] [])
      , ("operations", list ops')
      ]
    , displayValue env )

-- | A declared foreign effect carries its logical library and the C symbol of
--   every operation along with the operation signatures.
encForeignEffectDef :: Resolver -> Types.ForeignEffectDef -> State Binders (Value, Maybe Value)
encForeignEffectDef r def = do
  ops' <- forM (sortBy (comparing (\(op, _, _) -> op)) (Types.foreignEffectOps def)) $
    \(opName, symbol, funct) -> do
      t' <- encTyp r (TFunct funct)
      pure $ withDoc (Map.findWithDefault Nothing opName (Types.foreignEffectOpDocs def)) $
        obj
          [ ("name", text opName)
          , ("symbol", text symbol)
          , ("type", t')
          ]
  env <- get
  pure ( obj
      [ ("kind", text "foreign-effect")
      , ("name", text (Types.foreignEffectName def))
      , ("library", text (Types.foreignEffectLibrary def))
      , ("vars", varsValue [] [] [])
      , ("operations", list ops')
      ]
    , displayValue env )

encRowDef :: Resolver -> RowDef -> State Binders (Value, Maybe Value)
encRowDef r (RowDef name params body _) = do
  ps <- mapM (addParamByName SortType) params
  body' <- encRow r body
  env <- get
  pure ( obj
      [ ("name", text name)
      , ("vars", varsValue ps [] [])
      , ("body", body')
      ]
    , displayValue env )

declWithDisplay :: Value -> Maybe Value -> Value
declWithDisplay body display = case display of
  Nothing -> body
  Just d -> Value (valueSpan body) $ case valueNode body of
    VMap es -> VMap (es <> [Entry "display" noSpan d])
    node -> node

-- | Add the documentation entry to a record when the declaration has one.
--   It is written before @display@, and the public hash strips it.
withDoc :: Maybe Text -> Value -> Value
withDoc Nothing v = v
withDoc (Just d) v = case valueNode v of
  VMap es -> Value (valueSpan v) (VMap (es <> [Entry "doc" noSpan (text d)]))
  _ -> v

-- ---------------------------------------------------------------------------
-- Building one module
-- ---------------------------------------------------------------------------

data Pub = Pub
  { pubName       :: Text
  , pubKind       :: Text
  , pubOrigin     :: Text
  , pubTarget     :: Text
  , pubOriginPath :: Maybe FilePath
  , pubOriginHash :: Maybe Text
  , pubEnum       :: Maybe Text
  } deriving (Eq, Show)

pubValue :: Pub -> Value
pubValue p = obj $
  [ ("name", text (pubName p))
  , ("kind", text (pubKind p))
  , ("origin", text (pubOrigin p))
  , ("target", text (pubTarget p))
  ] <>
  maybe [] (\h -> [("originPublicHash", text h)]) (pubOriginHash p) <>
  maybe [] (\e -> [("enum", text e)]) (pubEnum p)

data ModuleIface = ModuleIface
  { miKey        :: Text
  , miHeader     :: Text
  , miDoc        :: Maybe Text
  , miNames      :: [Text]
  , miSource     :: Text
  , miSourceHash :: Text
  , miPublicHash :: Text
  , miPublished  :: [Pub]
  , miValues     :: [Value]
  , miTypes      :: [Value]
  , miEffects    :: [Value]
  , miRows       :: [Value]
  , miSupport    :: ( [Value], [Value], [Value] )
  , miSpans      :: [Value]
  }

-- | The part of the module that enters @publicHash@.  @display@ is stripped by
--   the caller; the key, source, source hash, public hash and spans are not
--   here at all.
moduleHashValue :: ModuleIface -> Value
moduleHashValue m = obj
  [ ("header", text (miHeader m))
  , ("names", list (map text (miNames m)))
  , ("published", list (map pubValue (miPublished m)))
  , ("values", list (miValues m))
  , ("types", list (miTypes m))
  , ("effects", list (miEffects m))
  , ("rows", list (miRows m))
  , ("support", supportValue (miSupport m))
  ]

supportValue :: ([Value], [Value], [Value]) -> Value
supportValue (ts, es, rs) = obj
  [ ("types", list ts)
  , ("effects", list es)
  , ("rows", list rs)
  ]

moduleValue :: ModuleIface -> Value
moduleValue m = obj $
  [ ("key", text (miKey m))
  , ("header", text (miHeader m))
  ] <>
  maybe [] (\d -> [("doc", text d)]) (miDoc m) <>
  [ ("names", list (map text (miNames m)))
  , ("source", text (miSource m))
  , ("sourceHash", text (miSourceHash m))
  , ("publicHash", text (miPublicHash m))
  , ("published", list (map pubValue (miPublished m)))
  , ("values", list (miValues m))
  , ("types", list (miTypes m))
  , ("effects", list (miEffects m))
  , ("rows", list (miRows m))
  , ("support", supportValue (miSupport m))
  , ("spans", list (miSpans m))
  ]

modulePublicHash :: ModuleIface -> Text
modulePublicHash = hashText . renderDocument . stripNonPublic . moduleHashValue

data UnitIface = UnitIface
  { uiKey      :: Text
  , uiFile     :: Text
  , uiModules  :: [ModuleIface]
  , uiUnitHash :: Text
  , uiDeps     :: [(Text, Text)]
  }

unitHashValue :: [Text] -> Value
unitHashValue hashes = list (map text (sort hashes))

unitValue :: UnitIface -> Value
unitValue u = obj
  [ ("key", text (uiKey u))
  , ("publicHash", text (uiUnitHash u))
  , ("deps", list
      [ obj [("unit", text k), ("publicHash", text h)]
      | (k, h) <- uiDeps u
      ])
  , ("modules", list (map moduleValue (uiModules u)))
  ]

-- ---------------------------------------------------------------------------
-- Emitting a program
-- ---------------------------------------------------------------------------

emitProgram :: EmitOptions -> Program Types.TopLevelStat -> IO ()
emitProgram opts program = do
  root <- makeAbsolute (emitRoot opts)
  emitProgramAt root opts program

emitProgramAt :: FilePath -> EmitOptions -> Program Types.TopLevelStat -> IO ()
emitProgramAt root0 opts program = do
  createDirectoryIfMissing True outDir
  forM_ units $ \u ->
    BS.writeFile (outDir </> T.unpack (uiFile u))
      (renderBytes (unitDoc u))
  BS.writeFile (outDir </> "marr.ilyn") (renderBytes (indexDoc units))
  where
    root = normalise root0
    outDir = root </> ".marran" </> "ilyn"
    units = interfaceUnits root program

    unitDoc u = obj
      [ ("format", text "ilyn")
      , ("formatVersion", int 4)
      , ("compilerVersion", text (emitCompilerVersion opts))
      , ("units", list [unitValue u])
      ]

    indexDoc us = if emitBundle opts
      then obj
        [ ("format", text "ilyn")
        , ("formatVersion", int 4)
        , ("compilerVersion", text (emitCompilerVersion opts))
        , ("index", list (indexEntries us))
        , ("units", list (map unitValue us))
        ]
      else obj
        [ ("format", text "ilyn")
        , ("formatVersion", int 4)
        , ("compilerVersion", text (emitCompilerVersion opts))
        , ("index", list (indexEntries us))
        ]

    indexEntries us = sortBy (comparing keyOfEntry)
      [ obj
          [ ("module", text (miKey m))
          , ("names", list (map text (miNames m)))
          , ("unit", text (uiFile u))
          , ("publicHash", text (miPublicHash m))
          ]
      | u <- us
      , m <- uiModules u
      ]
      where
        keyOfEntry v = case valueNode v of
          VMap es -> case [ x | Entry k _ (Value _ (VString x)) <- es, k == "module" ] of
            x : _ -> x
            [] -> ""
          _ -> ""

-- | The @ilyn@ unit records of a program without writing them.  The interface
--   emitter and the BAMSE builder share this computation, so a unit key or a
--   public hash cannot be derived twice.
interfaceUnits :: FilePath -> Program Types.TopLevelStat -> [UnitIface]
interfaceUnits root0 program = units
  where
    root = normalise root0

    pathKeys :: Map FilePath Text
    pathKeys = Map.fromList
      [ (p, keyOf root p) | p <- concatMap unitPaths (progUnits program) ]

    sourceOf p = fromMaybe "" (lookup p (progSources program))

    ctorEnums :: Map (FilePath, Text) Text
    ctorEnums = Map.fromList
      [ ((p, c), en)
      | Unit _ mods <- progUnits program
      , (p, Module _ decls) <- mods
      , Types.SEnumDef _ (EnumDef en _ cases _) _ <- decls
      , EnumCase _ c _ _ <- cases
      ]

    nativeEff :: Set Text
    nativeEff = Set.fromList [ eff | Builtin _ _ (Op eff) <- builtins ]

    globalOrigins :: Map (Text, DeclKind) FilePath
    globalOrigins = Map.mapMaybe onlyOne entries
      where
        entries = Map.fromListWith Set.union
          ( [ ((n, k), Set.singleton p)
            | (p, Module _ decls) <- allModules
            , (n, k) <- declaredKinds decls
            ]
         <> [ ((imName imp, imKind imp), Set.singleton p)
            | (_, Module header _) <- allModules
            , (_, imp) <- tableEntries (mhPublished header)
            , FromModule p <- [imOrigin imp]
            ]
          )
        onlyOne s = case Set.toList s of
          [p] -> Just p
          _ -> Nothing

    allModules = [ (p, m) | u <- progUnits program, (p, m) <- unitModules u ]

    unitKeyByPath :: Map FilePath Text
    unitKeyByPath = Map.fromList
      [ (p, unitKeyOf root u)
      | u <- progUnits program
      , p <- unitPaths u
      ]

    (_, _, units0) = foldl' step (Map.empty, Map.empty, []) (progUnits program)

    step (moduleHashes, unitHashes, acc) unit =
      let mods0 = sortBy (comparing miKey) $
                    map (buildModule pathKeys ctorEnums globalOrigins nativeEff sourceOf)
                      (unitModules unit)
          mods1 = map (fillOriginHashes moduleHashes) mods0
          mods = map (\m -> m { miPublicHash = modulePublicHash m }) mods1
          uKey = unitKeyOf root unit
          uHash = hashText (renderDocument (unitHashValue (map miPublicHash mods)))
          deps = nub $ sortBy (comparing fst)
            [ (k, h)
            | p <- unitOrigins unit
            , Just k <- [Map.lookup p unitKeyByPath]
            , k /= uKey
            , Just h <- [Map.lookup k unitHashes]
            ]
          iface = UnitIface
            { uiKey = uKey
            , uiFile = ""
            , uiModules = mods
            , uiUnitHash = uHash
            , uiDeps = deps
            }
          moduleHashes' = Map.union
            (Map.fromList [ (p, miPublicHash m) | (p, m) <- zip (unitPaths unit) mods ])
            moduleHashes
          unitHashes' = Map.insert uKey uHash unitHashes
      in (moduleHashes', unitHashes', acc <> [iface])

    units = disambiguate [ u { uiFile = unitFileName u } | u <- units0 ]

-- | Add @originPublicHash@ to a re-export from a unit that is already settled.
--   A re-export inside the same unit omits it: the two hashes would depend on
--   one another, and the reader reaches the declaration through the unit's own
--   module records.
fillOriginHashes :: Map FilePath Text -> ModuleIface -> ModuleIface
fillOriginHashes known m = m
  { miPublished =
      [ p { pubOriginHash = pubOriginPath p >>= (`Map.lookup` known) }
      | p <- miPublished m
      ]
  }

unitOrigins :: Unit a -> [FilePath]
unitOrigins unit = nub
  [ p
  | (_, Module header _) <- unitModules unit
  , (_, imp) <- tableEntries (mhResolved header) <> tableEntries (mhPublished header)
  , FromModule p <- [imOrigin imp]
  ]

-- ---------------------------------------------------------------------------
-- Building a module record
-- ---------------------------------------------------------------------------

buildModule ::
     Map FilePath Text
  -> Map (FilePath, Text) Text
  -> Map (Text, DeclKind) FilePath
  -> Set Text
  -> (FilePath -> Text)
  -> (FilePath, Module Types.TopLevelStat)
  -> ModuleIface
buildModule keys ctorEnums globalOrigins nativeEff sourceOf (path, Module header decls) =
  let key = Map.findWithDefault (T.pack (slash path)) path keys
      r = Resolver
        { rKey = key
        , rPath = path
        , rOwn = Map.fromList [ (nk, ()) | nk <- declaredKinds decls ]
        , rResolved = mhResolved header
        , rGlobal = globalOrigins
        , rNativeEff = nativeEff
        , rKeys = keys
        }
      face = declaredInterface (Module header decls)
      public name kind = any
        (\(_, imp) -> imOrigin imp == FromModule path
          && imName imp == name && imKind imp == kind)
        (tableEntries (mhPublished header))
      ownCtors = [ c | (_, c) <- allConstructors decls ]
      valueDocs = Map.fromList
        ( [ (Types.fName d, ddoc) | Types.SFunctDef _ d ddoc <- decls ]
       <> [ (Types.constName d, ddoc) | Types.SConstDef _ d ddoc <- decls ] )
      publicValues =
        [ (name, scheme, Map.findWithDefault Nothing name valueDocs)
        | (name, scheme) <- Map.toList (inValues face)
        , name `notElem` ownCtors
        , public name KindFunct || public name KindVal
        ]
      headerName = mhName header
      names = sort (nub [headerName, T.pack (takeBaseName path)])
      sortedDecls = sortBy (comparing statName) decls
      source = normalizeSource (sourceOf path)
      modIface = ModuleIface
        { miKey = key
        , miHeader = headerName
        , miDoc = mhDoc header
        , miNames = names
        , miSource = sourceHint keys path
        , miSourceHash = sourceHash source
        , miPublicHash = ""
        , miPublished = encPublished keys ctorEnums r (mhPublished header)
        , miValues =
            [ encValue r name scheme doc
            | (name, scheme, doc) <- sortBy (comparing (\(n, _, _) -> n)) publicValues
            ]
        , miTypes = [ encTypeDecl r d | d <- sortedDecls, isPublicDecl public d ]
        , miEffects = [ encEffectDecl r d | d <- sortedDecls, isPublicEff public d ]
        , miRows = [ encRowDecl r d | d <- sortedDecls, isPublicRow public d ]
        , miSupport = encSupport r decls public [s | (_, s, _) <- publicValues]
        , miSpans = encSpans public decls
        }
  in modIface

-- | Build one value definition through the state monad.
encValue :: Resolver -> Text -> Types.TypeScheme -> Maybe Text -> Value
encValue r name scheme doc = evalState (do
  (s, display) <- encScheme r scheme
  pure $ declWithDisplay
    (withDoc doc (obj [("name", text name), ("scheme", s)]))
    display) emptyBinders

encTypeDecl :: Resolver -> Types.TopLevelStat -> Value
encTypeDecl r = \case
  Types.STypeDef _ name params body doc -> evalState (do
    (v, display) <- encAlias r name params body
    pure (declWithDisplay (withDoc doc v) display)) emptyBinders
  Types.SEnumDef _ enumDef doc -> evalState (do
    (v, display) <- encEnum r enumDef
    pure (declWithDisplay (withDoc doc v) display)) emptyBinders
  Types.SOpaqueDef _ def doc -> evalState (do
    (v, display) <- encOpaque r def
    pure (declWithDisplay (withDoc doc v) display)) emptyBinders
  Types.SForeignTypeDef _ def doc ->
    withDoc doc $ obj
      [ ("kind", text "foreign")
      , ("name", text (Types.foreignName def))
      , ("library", text (Types.foreignLibrary def))
      , ("close", text (Types.foreignClose def))
      ]
  _ -> obj []

encEffectDecl :: Resolver -> Types.TopLevelStat -> Value
encEffectDecl r = \case
  Types.SEffDef _ def doc -> evalState (do
    (v, display) <- encEffectDef r def
    pure (declWithDisplay (withDoc doc v) display)) emptyBinders
  Types.SForeignEffectDef _ def doc -> evalState (do
    (v, display) <- encForeignEffectDef r def
    pure (declWithDisplay (withDoc doc v) display)) emptyBinders
  _ -> obj []

encRowDecl :: Resolver -> Types.TopLevelStat -> Value
encRowDecl r = \case
  Types.SRowDef _ def doc -> evalState (do
    (v, display) <- encRowDef r def
    pure (declWithDisplay (withDoc doc v) display)) emptyBinders
  _ -> obj []

isPublicDecl :: (Text -> DeclKind -> Bool) -> Types.TopLevelStat -> Bool
isPublicDecl public = \case
  Types.STypeDef _ n _ _ _ -> public n KindType
  Types.SEnumDef _ d _ -> public (enumNameOf d) KindEnum
  Types.SOpaqueDef _ d _ -> public (Types.opaqueName d) KindType
  Types.SForeignTypeDef _ d _ -> public (Types.foreignName d) KindType
  _ -> False

isPublicEff :: (Text -> DeclKind -> Bool) -> Types.TopLevelStat -> Bool
isPublicEff public = \case
  Types.SEffDef _ d _ -> public (effNameOf d) KindEffect
  Types.SForeignEffectDef _ d _ -> public (Types.foreignEffectName d) KindEffect
  _ -> False

isPublicRow :: (Text -> DeclKind -> Bool) -> Types.TopLevelStat -> Bool
isPublicRow public = \case
  Types.SRowDef _ d _ -> public (rowNameOf d) KindRow
  _ -> False

enumNameOf :: EnumDef -> Text
enumNameOf (EnumDef n _ _ _) = n

effNameOf :: EffDef -> Text
effNameOf (EffDef n _ _ _ _ _) = n

rowNameOf :: RowDef -> Text
rowNameOf (RowDef n _ _ _) = n

allConstructors :: [Types.TopLevelStat] -> [(Text, Text)]
allConstructors = concatMap $ \case
  Types.SEnumDef _ (EnumDef en _ cs _) _ -> [ (en, c) | EnumCase _ c _ _ <- cs ]
  _ -> []

-- | The name a declaration introduces.
statName :: Types.TopLevelStat -> Text
statName = \case
  Types.STypeDef _ n _ _ _ -> n
  Types.SEnumDef _ (EnumDef n _ _ _) _ -> n
  Types.SEffDef _ (EffDef n _ _ _ _ _) _ -> n
  Types.SForeignEffectDef _ d _ -> Types.foreignEffectName d
  Types.SForeignTypeDef _ d _ -> Types.foreignName d
  Types.SOpaqueDef _ d _ -> Types.opaqueName d
  Types.SRowDef _ (RowDef n _ _ _) _ -> n
  Types.SFunctDef _ d _ -> Types.fName d
  Types.SConstDef _ d _ -> Types.constName d

-- | The names a module declares, with the namespace each lives in.
declaredKinds :: [Types.TopLevelStat] -> [(Text, DeclKind)]
declaredKinds = concatMap $ \case
  Types.STypeDef _ n _ _ _ -> [(n, KindType)]
  Types.SEnumDef _ (EnumDef n _ cs _) _ ->
    (n, KindEnum) : [ (c, KindFunct) | EnumCase _ c _ _ <- cs ]
  Types.SEffDef _ (EffDef n _ _ _ _ _) _ -> [(n, KindEffect)]
  Types.SForeignEffectDef _ d _ -> [(Types.foreignEffectName d, KindEffect)]
  Types.SForeignTypeDef _ d _ -> [(Types.foreignName d, KindType)]
  Types.SOpaqueDef _ d _ -> [(Types.opaqueName d, KindType)]
  Types.SRowDef _ (RowDef n _ _ _) _ -> [(n, KindRow)]
  Types.SFunctDef _ d _ -> [(Types.fName d, KindFunct)]
  Types.SConstDef _ d _ -> [(Types.constName d, KindVal)]

-- ---------------------------------------------------------------------------
-- Published
-- ---------------------------------------------------------------------------

encPublished ::
     Map FilePath Text
  -> Map (FilePath, Text) Text
  -> Resolver
  -> Table
  -> [Pub]
encPublished keys ctorEnums _r table =
  sortBy (comparing (\p -> (pubKind p, pubName p))) $ nub
    [ Pub
        { pubName = local
        , pubKind = prettyDeclKind (imKind imp)
        , pubOrigin = origin
        , pubTarget = imName imp
        , pubOriginPath = mpath
        , pubOriginHash = Nothing
        , pubEnum = case imKind imp of
            KindFunct -> mpath >>= \p -> Map.lookup (p, imName imp) ctorEnums
            _ -> Nothing
        }
    | (local, imp) <- tableEntries table
    , let (origin, mpath) = case imOrigin imp of
            FromModule p ->
              (Map.findWithDefault (T.pack (slash p)) p keys, Just p)
            FromNative n ->
              ("@native" <> if T.null n then "" else " " <> n, Nothing)
    ]

-- ---------------------------------------------------------------------------
-- Support closure
-- ---------------------------------------------------------------------------

-- | The private declarations reachable from the public surface.  A reference
--   to another module or to a native name adds nothing: the declaration is
--   public there, and the reader reaches it through @deps@.
encSupport ::
     Resolver
  -> [Types.TopLevelStat]
  -> (Text -> DeclKind -> Bool)
  -> [Types.TypeScheme]
  -> ([Value], [Value], [Value])
encSupport r decls public schemes =
  ( map (encTypeDecl r) (sortBy declOrder (reverse supTypes))
  , map (encEffectDecl r) (sortBy declOrder (reverse supEffects))
  , map (encRowDecl r) (sortBy declOrder (reverse supRows))
  )
  where
    aliases = [ (n, aliasBody) | Types.STypeDef _ n _ aliasBody _ <- decls ]
    enums = [ d | Types.SEnumDef _ d _ <- decls ]
    effects = [ d | Types.SEffDef _ d _ <- decls ]
    rows = [ d | Types.SRowDef _ d _ <- decls ]

    aliasMap = Map.fromList aliases
    enumMap = Map.fromList [ (enumNameOf d, d) | d <- enums ]
    effectMap = Map.fromList [ (effNameOf d, d) | d <- effects ]
    rowMap = Map.fromList [ (rowNameOf d, d) | d <- rows ]

    roots = concat
      [ [ refsOfTyp aliasBody | (n, aliasBody) <- aliases, public n KindType ]
      , [ caseRefs c | d <- enums, public (enumNameOf d) KindEnum, c <- cases d ]
      , [ concatMap (refsOfTyp . TFunct . snd) (ops d)
        | d <- effects, public (effNameOf d) KindEffect ]
      , [ refsOfRow (body d) | d <- rows, public (rowNameOf d) KindRow ]
      , [ refsOfTyp (Types._a s) | s <- schemes ]
      ]
    (supTypes, supEffects, supRows) =
      go Set.empty Set.empty Set.empty [] [] [] (concat roots)

    go _ _ _ ts es rs [] = (ts, es, rs)
    go seenT seenE seenR ts es rs (RefType n : rest)
      | n `Set.member` seenT = go seenT seenE seenR ts es rs rest
      | public n KindType || public n KindEnum =
          go (Set.insert n seenT) seenE seenR ts es rs rest
      | otherwise = case Map.lookup n aliasMap of
          Just aliasBody ->
            go (Set.insert n seenT) seenE seenR (decl n : ts) es rs
              (refsOfTyp aliasBody <> rest)
          Nothing -> case Map.lookup n enumMap of
            Just d ->
              go (Set.insert n seenT) seenE seenR (decl n : ts) es rs
                (concatMap caseRefs (cases d) <> rest)
            Nothing -> go (Set.insert n seenT) seenE seenR ts es rs rest
    go seenT seenE seenR ts es rs (RefEffect n : rest)
      | n `Set.member` seenE = go seenT seenE seenR ts es rs rest
      | public n KindEffect =
          go seenT (Set.insert n seenE) seenR ts es rs rest
      | otherwise = case Map.lookup n effectMap of
          Just d ->
            go seenT (Set.insert n seenE) seenR ts (decl n : es) rs
              (concatMap (refsOfTyp . TFunct . snd) (ops d) <> rest)
          Nothing -> go seenT (Set.insert n seenE) seenR ts es rs rest
    go seenT seenE seenR ts es rs (RefRow n : rest)
      | n `Set.member` seenR = go seenT seenE seenR ts es rs rest
      | public n KindRow =
          go seenT seenE (Set.insert n seenR) ts es rs rest
      | otherwise = case Map.lookup n rowMap of
          Just d ->
            go seenT seenE (Set.insert n seenR) ts es (decl n : rs)
              (refsOfRow (body d) <> rest)
          Nothing -> go seenT seenE (Set.insert n seenR) ts es rs rest

    decl :: Text -> Types.TopLevelStat
    decl n = fromMaybe (error ("ilyn: missing declaration " <> T.unpack n))
      (Map.lookup n byName)
    byName = Map.fromList [ (nameOf d, d) | d <- decls ]

    cases (EnumDef _ _ cs _) = cs
    caseRefs (EnumCase _ _ fs _) = concatMap (\(_, _, t) -> refsOfTyp t) fs
    ops (EffDef _ _ os _ _ _) = os
    body (RowDef _ _ b _) = b

    nameOf = \case
      Types.STypeDef _ n _ _ _ -> n
      Types.SEnumDef _ (EnumDef n _ _ _) _ -> n
      Types.SEffDef _ (EffDef n _ _ _ _ _) _ -> n
      Types.SForeignEffectDef _ d _ -> Types.foreignEffectName d
      Types.SForeignTypeDef _ d _ -> Types.foreignName d
      Types.SOpaqueDef _ d _ -> Types.opaqueName d
      Types.SRowDef _ (RowDef n _ _ _) _ -> n
      Types.SFunctDef _ d _ -> Types.fName d
      Types.SConstDef _ d _ -> Types.constName d

    declOrder = comparing nameOf

data Ref = RefType Text | RefEffect Text | RefRow Text

refsOfTyp :: Typ -> [Ref]
refsOfTyp = \case
  TArray t row -> refsOfTyp t <> refsOfRow row
  TPair a b row -> refsOfTyp a <> refsOfTyp b <> refsOfRow row
  TFunct (Funct a b row) -> refsOfTyp a <> refsOfTyp b <> refsOfRow row
  TRecord props row ->
    concatMap (refsOfTyp . Types.tTyp) props <> refsOfRow row
  TEnum n args -> RefType n : concatMap refsOfArg args
  TOpaque _ n args -> RefType n : concatMap refsOfArg args
  TForeign _ n -> [RefType n]
  TForall _ _ _ _ _ body -> refsOfTyp body
  _ -> []

refsOfArg :: TypeArg -> [Ref]
refsOfArg = \case
  TAArray t -> refsOfArg t
  TAPair a b -> refsOfArg a <> refsOfArg b
  TAFunct a b -> refsOfArg a <> refsOfArg b
  TARecord props -> concatMap (\(Types.TARecordProp _ _ t) -> refsOfArg t) props
  TAEnum n args -> RefType n : concatMap refsOfArg args
  TAOpaque _ n args -> RefType n : concatMap refsOfArg args
  TAForeign _ n -> [RefType n]
  _ -> []

refsOfRow :: EffRow -> [Ref]
refsOfRow = \case
  RClosed cons -> concatMap one cons
  ROpen cons _ -> concatMap one cons
  RVar _ -> []
  where
    one = \case
      EVar _ -> []
      EffCons (ECons n args) -> RefEffect n : concatMap refsOfArg args

-- ---------------------------------------------------------------------------
-- Spans
-- ---------------------------------------------------------------------------

encSpans :: (Text -> DeclKind -> Bool) -> [Types.TopLevelStat] -> [Value]
encSpans public decls =
  sortBy (comparing spanKey) (concatMap one decls)
  where
    one = \case
      Types.SFunctDef sp d _
        | public (Types.fName d) KindFunct -> spanValue "funct" (Types.fName d) sp
      Types.SConstDef sp d _
        | public (Types.constName d) KindVal -> spanValue "val" (Types.constName d) sp
      Types.STypeDef sp n _ _ _
        | public n KindType -> spanValue "type" n sp
      Types.SOpaqueDef sp d _
        | public (Types.opaqueName d) KindType ->
            spanValue "type" (Types.opaqueName d) sp
      Types.SForeignTypeDef sp d _
        | public (Types.foreignName d) KindType ->
            spanValue "type" (Types.foreignName d) sp
      Types.SEnumDef sp d _
        | public (enumNameOf d) KindEnum -> spanValue "enum" (enumNameOf d) sp
      Types.SEffDef sp d _
        | public (effNameOf d) KindEffect -> spanValue "effect" (effNameOf d) sp
      Types.SForeignEffectDef sp d _
        | public (Types.foreignEffectName d) KindEffect ->
            spanValue "effect" (Types.foreignEffectName d) sp
      Types.SRowDef sp d _
        | public (rowNameOf d) KindRow -> spanValue "row" (rowNameOf d) sp
      _ -> []

    spanValue kind name sp
      | isNoSpan sp = []
      | otherwise = [obj
          [ ("kind", text kind)
          , ("name", text name)
          , ("start", list
              [ int (fromIntegral (spanStartLine sp))
              , int (fromIntegral (spanStartColumn sp))
              ])
          , ("end", list
              [ int (fromIntegral (spanEndLine sp))
              , int (fromIntegral (spanEndColumn sp))
              ])
          ]]

    spanKey v = case valueNode v of
      VMap es -> (field "kind" es, field "name" es)
      _ -> ("", "")
    field k es = case [ x | Entry key _ (Value _ (VString x)) <- es, key == k ] of
      x : _ -> x
      [] -> ""

-- ---------------------------------------------------------------------------
-- Unit names and paths
-- ---------------------------------------------------------------------------

unitKeyOf :: FilePath -> Unit a -> Text
unitKeyOf root unit =
  T.intercalate "+" (sort [ keyOf root p | p <- unitPaths unit ])

unitFileName :: UnitIface -> Text
unitFileName u
  | [m] <- uiModules u =
      T.pack (takeBaseName (T.unpack (miKey m))) <> ".ilyn"
  | otherwise =
      T.pack (intercalate "+"
        (sort [ takeBaseName (T.unpack (miKey m)) | m <- uiModules u ]))
        <> "-" <> shortHash (hashText (uiKey u)) <> ".ilyn"

disambiguate :: [UnitIface] -> [UnitIface]
disambiguate us = map fix us
  where
    counts = Map.fromListWith (+) [ (uiFile u, 1 :: Int) | u <- us ]
    fix u = case Map.findWithDefault 0 (uiFile u) counts of
      n | n > 1 ->
        u { uiFile = T.dropEnd (T.length (".ilyn" :: Text)) (uiFile u)
              <> "-" <> shortHash (uiKey u) <> ".ilyn" }
      _ -> u


-- ---------------------------------------------------------------------------
-- Paths
-- ---------------------------------------------------------------------------

-- | The normalized project-relative module key for a source path, shared
--   with the BAMSE builder so a symbol's module name matches its @ilyn@ key.
moduleKeyOf :: FilePath -> FilePath -> Text
moduleKeyOf = keyOf

keyOf :: FilePath -> FilePath -> Text
keyOf root p
  | isAbsolute p = keyIfUnder root p
  | hasParent p = externalKey p
  | otherwise = T.pack (slash (normalise p))

keyIfUnder :: FilePath -> FilePath -> Text
keyIfUnder root p =
  let rel = normalise (makeRelative root p)
  in if hasParent rel || isAbsolute rel
       then externalKey p
       else T.pack (slash rel)

hasParent :: FilePath -> Bool
hasParent p = ".." `elem` splitDirectories (normalise p)

externalKey :: FilePath -> Text
externalKey p = "external/" <> T.drop (T.length ("sha256:" :: Text))
  (hashText (T.pack (slash (normalise p))))

slash :: FilePath -> FilePath
slash = map (\c -> if c == pathSeparator then '/' else c)

sourceHint :: Map FilePath Text -> FilePath -> Text
sourceHint keys p = case Map.lookup p keys of
  Just k
    | "external/" `T.isPrefixOf` k -> T.pack (slash (normalise p))
    | otherwise -> k
  Nothing -> T.pack (slash (normalise p))
