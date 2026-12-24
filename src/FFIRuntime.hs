{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The Haskell side of the native FFI helper in @cbits/marran_ffi.c@.
--   It owns dynamic loading, libffi calls, callback closures and the boundary
--   marshalling of the flat C types fixed in design/ffi-interop.md §13.  No
--   interpreter policy or Mårran value appears here: the caller passes
--   boundary types and already extracted payloads.
module FFIRuntime (
    BoundaryType(..)
  , LoadedLibrary
  , ForeignSymbol
  , Callback(..)
  , FFIArg(..)
  , FFIResult(..)
  , loadLibrary
  , lookupSymbol
  , callForeign
  ) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef)
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Word (Word64, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (allocaBytes, free, mallocBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (FunPtr, Ptr, castFunPtrToPtr, castPtr, freeHaskellFunPtr,
                    nullPtr)
import Foreign.StablePtr (StablePtr, castPtrToStablePtr, castStablePtrToPtr,
                          deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (Storable(..), peek, poke)

-- | A type that may cross the C boundary.  Opaque aliases are expanded by the
--   caller before marshalling; a foreign handle stays nominal only so the
--   caller can validate its library and type.
data BoundaryType
  = BI8 | BI16 | BI32 | BI64
  | BU8 | BU16 | BU32 | BU64
  | BSize
  | BFloat | BDouble
  | BBoolean
  | BString | BBytes
  | BHandle Text Text
  | BCallback [BoundaryType] BoundaryType
  deriving (Eq, Ord, Show)

-- | An opaque loaded shared library.
newtype LoadedLibrary = LoadedLibrary (Ptr ())

-- | An opaque resolved C symbol.
newtype ForeignSymbol = ForeignSymbol (Ptr ())

-- | A pure Mårran callback to be called by C through a libffi closure.
data Callback = Callback
  { cbArgTypes   :: [BoundaryType]
  , cbResultType :: BoundaryType
  , cbRun        :: [FFIArg] -> IO (Either Text FFIResult)
  }

-- | An argument payload already extracted from a Mårran value.  The boundary
--   type says how the C helper must view it.
data FFIArg
  = FFIInt Int64
  | FFIWord Word64
  | FFIDouble Double
  | FFIBool Bool
  | FFIBytes BS.ByteString
  | FFICallback Callback

-- | A result payload copied out of the C call.
data FFIResult
  = ResultInt Int64
  | ResultWord Word64
  | ResultDouble Double
  | ResultBytes BS.ByteString
  deriving (Eq, Show)

foreign import ccall unsafe "marran_args_new"
  c_args_new :: CInt -> IO (Ptr ())
foreign import ccall unsafe "marran_args_free"
  c_args_free :: Ptr () -> CInt -> IO ()
foreign import ccall unsafe "marran_arg_set_kind"
  c_arg_set_kind :: Ptr () -> CInt -> CInt -> IO ()
foreign import ccall unsafe "marran_arg_set_i"
  c_arg_set_i :: Ptr () -> CInt -> Int64 -> IO ()
foreign import ccall unsafe "marran_arg_set_u"
  c_arg_set_u :: Ptr () -> CInt -> Word64 -> IO ()
foreign import ccall unsafe "marran_arg_set_d"
  c_arg_set_d :: Ptr () -> CInt -> Double -> IO ()
foreign import ccall unsafe "marran_arg_set_slice"
  c_arg_set_slice :: Ptr () -> CInt -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "marran_arg_set_callback"
  c_arg_set_callback :: Ptr () -> CInt -> Ptr () -> Ptr () -> IO ()
foreign import ccall unsafe "marran_ffi_load"
  c_ffi_load :: CString -> Ptr (Ptr ()) -> CString -> CSize -> IO CInt
foreign import ccall unsafe "marran_ffi_symbol"
  c_ffi_symbol :: Ptr () -> CString -> Ptr (Ptr ()) -> CString -> CSize -> IO CInt
foreign import ccall safe "marran_ffi_call"
  c_ffi_call :: Ptr () -> CInt -> Ptr () -> CInt
             -> Ptr Int64 -> Ptr Word64 -> Ptr Double
             -> Ptr (Ptr Word8) -> Ptr CSize
             -> CString -> CSize -> IO CInt
foreign import ccall unsafe "marran_ffi_free"
  c_ffi_free :: Ptr () -> IO ()
foreign import ccall unsafe "marran_ffi_callback_new"
  c_callback_new :: CInt -> Ptr CInt -> CInt -> Ptr () -> Ptr ()
                 -> Ptr (Ptr ()) -> Ptr (Ptr ()) -> CString -> CSize -> IO CInt
foreign import ccall unsafe "marran_ffi_callback_free"
  c_callback_free :: Ptr () -> IO ()
foreign import ccall unsafe "marran_cb_arg_i"
  c_cb_arg_i :: Ptr (Ptr ()) -> CInt -> CInt -> IO Int64
foreign import ccall unsafe "marran_cb_arg_u"
  c_cb_arg_u :: Ptr (Ptr ()) -> CInt -> CInt -> IO Word64
foreign import ccall unsafe "marran_cb_arg_d"
  c_cb_arg_d :: Ptr (Ptr ()) -> CInt -> CInt -> IO Double
foreign import ccall unsafe "marran_cb_arg_slice"
  c_cb_arg_slice :: Ptr (Ptr ()) -> CInt -> Ptr (Ptr Word8) -> Ptr CSize -> IO ()
foreign import ccall unsafe "marran_cb_write_i"
  c_cb_write_i :: Ptr () -> CInt -> Int64 -> IO ()
foreign import ccall unsafe "marran_cb_write_u"
  c_cb_write_u :: Ptr () -> CInt -> Word64 -> IO ()
foreign import ccall unsafe "marran_cb_write_d"
  c_cb_write_d :: Ptr () -> CInt -> Double -> IO ()
foreign import ccall unsafe "marran_cb_write_slice"
  c_cb_write_slice :: Ptr () -> Ptr Word8 -> CSize -> IO ()

type CallbackInvoker =
  Ptr () -> Ptr () -> Ptr (Ptr ()) -> CString -> CSize -> IO CInt

foreign import ccall "wrapper"
  makeCallbackInvoker :: CallbackInvoker -> IO (FunPtr CallbackInvoker)

data CallbackState = CallbackState
  { cbsArgTypes :: [BoundaryType]
  , cbsRetType  :: BoundaryType
  , cbsRun      :: [FFIArg] -> IO (Either Text FFIResult)
  , cbsAllocs   :: IORef [Ptr Word8]
  , cbsError    :: IORef (Maybe Text)
  }

data CallbackCleanup = CallbackCleanup
  { ccHandle :: Ptr ()
  , ccFun    :: FunPtr CallbackInvoker
  , ccStable :: StablePtr CallbackState
  , ccAllocs :: IORef [Ptr Word8]
  }

errSize :: CSize
errSize = 1024

-- | Load one shared library once.  The caller caches the handle by logical
--   library name.
loadLibrary :: FilePath -> IO (Either Text LoadedLibrary)
loadLibrary path =
  withCString path $ \cpath ->
    allocaBytes (fromIntegral errSize) $ \err -> do
      poke err (0 :: Word8)
      let perr = castPtr err :: CString
      with nullPtr $ \out -> do
        rc <- c_ffi_load cpath out perr errSize
        if rc == 0
          then Right . LoadedLibrary <$> peek out
          else Left <$> peekText err

lookupSymbol :: LoadedLibrary -> String -> IO (Either Text ForeignSymbol)
lookupSymbol (LoadedLibrary handle) symbol =
  withCString symbol $ \csym ->
    allocaBytes (fromIntegral errSize) $ \err -> do
      poke err (0 :: Word8)
      let perr = castPtr err :: CString
      with nullPtr $ \out -> do
        rc <- c_ffi_symbol handle csym out perr errSize
        if rc == 0
          then Right . ForeignSymbol <$> peek out
          else Left <$> peekText err

-- | Call one C symbol through libffi.  The caller has already validated the
--   library policy and the handles; this function only marshals, manages the
--   callback closures for the duration of the call, and reports failures.
callForeign ::
     ForeignSymbol -> [BoundaryType] -> [FFIArg] -> BoundaryType
  -> IO (Either Text FFIResult)
callForeign (ForeignSymbol fn) argTypes args retType
  | length argTypes /= length args =
      pure (Left "internal FFI error: argument type/value count mismatch")
  | otherwise = do
      let n = length args
      argBuf <- c_args_new (fromIntegral n)
      if argBuf == nullPtr
        then pure (Left "out of memory while preparing a foreign call")
        else do
          cbError <- newIORef Nothing
          prepared <- prepareArgs argBuf cbError (zip3 [0 ..] argTypes args)
          case prepared of
            Left msg -> do
              c_args_free argBuf (fromIntegral n)
              pure (Left msg)
            Right cleanups ->
              allocaBytes (fromIntegral errSize) $ \err -> do
                poke err (0 :: Word8)
                let perr = castPtr err :: CString
                with 0 $ \retI ->
                  with 0 $ \retU ->
                    with 0 $ \retD ->
                      with nullPtr $ \retP ->
                        with 0 $ \retL -> do
                          rc <- c_ffi_call fn (fromIntegral n) argBuf
                                  (kindOf retType)
                                  retI retU retD retP retL perr errSize
                          freeCallbacks cleanups
                          c_args_free argBuf (fromIntegral n)
                          cbFailed <- readIORef cbError
                          case cbFailed of
                            Just msg -> pure (Left msg)
                            Nothing
                              | rc /= 0 -> Left <$> peekText err
                              | otherwise -> do
                                  ptr <- peek retP
                                  len <- peek retL
                                  bytes <- if ptr == nullPtr
                                    then pure BS.empty
                                    else do
                                      bs <- BS.packCStringLen (castPtr ptr, fromIntegral len)
                                      c_ffi_free (castPtr ptr)
                                      pure bs
                                  result <- readResult retType retI retU retD bytes
                                  pure (Right result)

prepareArgs ::
     Ptr () -> IORef (Maybe Text) -> [(Int, BoundaryType, FFIArg)]
  -> IO (Either Text [CallbackCleanup])
prepareArgs buf errRef0 = go []
  where
    go acc [] = pure (Right acc)
    go acc ((i, typ, arg) : rest) = do
      let idx = fromIntegral i
      c_arg_set_kind buf idx (kindOf typ)
      placed <- place idx typ arg
      case placed of
        Left msg -> do
          freeCallbacks acc
          pure (Left msg)
        Right cs -> go (acc <> cs) rest

    place idx typ arg = case (typ, arg) of
      (BI8, FFIInt v) -> c_arg_set_i buf idx v >> ok
      (BI16, FFIInt v) -> c_arg_set_i buf idx v >> ok
      (BI32, FFIInt v) -> c_arg_set_i buf idx v >> ok
      (BI64, FFIInt v) -> c_arg_set_i buf idx v >> ok
      (BU8, FFIWord v) -> c_arg_set_u buf idx v >> ok
      (BU16, FFIWord v) -> c_arg_set_u buf idx v >> ok
      (BU32, FFIWord v) -> c_arg_set_u buf idx v >> ok
      (BU64, FFIWord v) -> c_arg_set_u buf idx v >> ok
      (BSize, FFIWord v) -> c_arg_set_u buf idx v >> ok
      (BFloat, FFIDouble v) -> c_arg_set_d buf idx v >> ok
      (BDouble, FFIDouble v) -> c_arg_set_d buf idx v >> ok
      (BBoolean, FFIBool b) -> c_arg_set_u buf idx (if b then 1 else 0) >> ok
      (BString, FFIBytes bs) -> setSlice idx bs
      (BBytes, FFIBytes bs) -> setSlice idx bs
      (BHandle _ _, FFIWord v) -> c_arg_set_u buf idx v >> ok
      (BCallback cbs rbs, FFICallback cb)
        | cbs /= cbArgTypes cb || rbs /= cbResultType cb ->
            pure (Left "internal FFI error: callback type mismatch")
        | any isCallbackType cbs || isCallbackType rbs ->
            pure (Left "nested foreign callbacks are not supported")
        | otherwise -> createCallback idx cb errRef0
      _ -> pure (Left (T.pack ("internal FFI error: argument " ++ show idx
                                ++ " does not match its boundary type " ++ show typ)))
    ok = pure (Right [])

    setSlice idx bs =
      BS.useAsCStringLen bs $ \(ptr, len) -> do
        okSet <- c_arg_set_slice buf idx (castPtr ptr) (fromIntegral len)
        pure $ if okSet == 0
          then Left "out of memory while copying a String or Bytes argument"
          else Right []

    createCallback idx cb cbErrRef = do
      allocs <- newIORef []
      let st = CallbackState
            { cbsArgTypes = cbArgTypes cb
            , cbsRetType = cbResultType cb
            , cbsRun = cbRun cb
            , cbsAllocs = allocs
            , cbsError = cbErrRef
            }
      stable <- newStablePtr st
      invoker <- makeCallbackInvoker callbackTrampoline
      withArray (map kindOf (cbArgTypes cb)) $ \kinds ->
        allocaBytes (fromIntegral errSize) $ \err -> do
          poke err (0 :: Word8)
          with nullPtr $ \codeOut ->
            with nullPtr $ \handleOut -> do
              rc <- c_callback_new
                      (fromIntegral (length (cbArgTypes cb)))
                      kinds
                      (kindOf (cbResultType cb))
                      (castFunPtrToPtr invoker)
                      (castStablePtrToPtr stable)
                      codeOut handleOut
                      (castPtr err) errSize
              if rc /= 0
                then do
                  msg <- peekText err
                  freeHaskellFunPtr invoker
                  freeStablePtr stable
                  pure (Left msg)
                else do
                  code <- peek codeOut
                  handle <- peek handleOut
                  c_arg_set_callback buf idx code nullPtr
                  pure (Right [CallbackCleanup handle invoker stable allocs])

isCallbackType :: BoundaryType -> Bool
isCallbackType = \case
  BCallback _ _ -> True
  _ -> False

freeCallbacks :: [CallbackCleanup] -> IO ()
freeCallbacks = mapM_ $ \c -> do
  c_callback_free (ccHandle c)
  freeHaskellFunPtr (ccFun c)
  freeStablePtr (ccStable c)
  ptrs <- readIORef (ccAllocs c)
  forM_ ptrs free

callbackTrampoline ::
  Ptr () -> Ptr () -> Ptr (Ptr ()) -> CString -> CSize -> IO CInt
callbackTrampoline ctx ret args _err _errlen = do
  st <- deRefStablePtr (castPtrToStablePtr ctx)
  outcome <- try (runCallbackState st ret args)
    :: IO (Either SomeException (Either Text ()))
  case outcome of
    Left ex -> do
      recordCallbackError st (T.pack (displayException ex))
      pure 1
    Right (Left msg) -> do
      recordCallbackError st msg
      pure 1
    Right (Right ()) -> pure 0

recordCallbackError :: CallbackState -> Text -> IO ()
recordCallbackError st msg = do
  current <- readIORef (cbsError st)
  case current of
    Just _ -> pure ()
    Nothing -> writeIORef (cbsError st) (Just msg)

runCallbackState :: CallbackState -> Ptr () -> Ptr (Ptr ()) -> IO (Either Text ())
runCallbackState st ret args = do
  rawArgs <- readCallbackArgs (cbsArgTypes st) args
  case rawArgs of
    Left msg -> pure (Left msg)
    Right ffiArgs -> do
      outcome <- cbsRun st ffiArgs
      case outcome of
        Left msg -> pure (Left msg)
        Right result -> writeCallbackResult st ret result

readCallbackArgs ::
  [BoundaryType] -> Ptr (Ptr ()) -> IO (Either Text [FFIArg])
readCallbackArgs types args = go (0 :: Int) types []
  where
    go _ [] acc = pure (Right (reverse acc))
    go i (bt : rest) acc = do
      let idx = fromIntegral i
          k = kindOf bt
      v <- case bt of
        BI8 -> Right . FFIInt <$> c_cb_arg_i args idx k
        BI16 -> Right . FFIInt <$> c_cb_arg_i args idx k
        BI32 -> Right . FFIInt <$> c_cb_arg_i args idx k
        BI64 -> Right . FFIInt <$> c_cb_arg_i args idx k
        BU8 -> Right . FFIWord <$> c_cb_arg_u args idx k
        BU16 -> Right . FFIWord <$> c_cb_arg_u args idx k
        BU32 -> Right . FFIWord <$> c_cb_arg_u args idx k
        BU64 -> Right . FFIWord <$> c_cb_arg_u args idx k
        BSize -> Right . FFIWord <$> c_cb_arg_u args idx k
        BBoolean -> (\w -> Right (FFIBool (w /= 0))) <$> c_cb_arg_u args idx k
        BFloat -> Right . FFIDouble <$> c_cb_arg_d args idx k
        BDouble -> Right . FFIDouble <$> c_cb_arg_d args idx k
        BString -> readSlice idx
        BBytes -> readSlice idx
        BHandle _ _ -> Right . FFIWord <$> c_cb_arg_u args idx k
        BCallback _ _ ->
          pure (Left "nested foreign callbacks are not supported")
      case v of
        Left msg -> pure (Left msg)
        Right arg -> go (i + 1) rest (arg : acc)

    readSlice idx =
      with (nullPtr :: Ptr Word8) $ \pOut ->
        with (0 :: CSize) $ \lOut -> do
          c_cb_arg_slice args idx (castPtr pOut) lOut
          ptr <- peek pOut
          len <- peek lOut
          if len > 0 && ptr == nullPtr
            then pure (Left "a foreign callback received a null buffer with a non-zero length")
            else if len == 0
              then pure (Right (FFIBytes BS.empty))
              else do
                bs <- BS.packCStringLen (castPtr ptr, fromIntegral len)
                pure (Right (FFIBytes bs))

writeCallbackResult ::
  CallbackState -> Ptr () -> FFIResult -> IO (Either Text ())
writeCallbackResult st ret result = case (cbsRetType st, result) of
  (BI8, ResultInt v) -> writeI v
  (BI16, ResultInt v) -> writeI v
  (BI32, ResultInt v) -> writeI v
  (BI64, ResultInt v) -> writeI v
  (BU8, ResultWord v) -> writeU v
  (BU16, ResultWord v) -> writeU v
  (BU32, ResultWord v) -> writeU v
  (BU64, ResultWord v) -> writeU v
  (BSize, ResultWord v) -> writeU v
  (BBoolean, ResultWord v) -> writeU v
  (BHandle _ _, ResultWord v) -> writeU v
  (BFloat, ResultDouble v) -> writeD v
  (BDouble, ResultDouble v) -> writeD v
  (BString, ResultBytes bs) -> writeBytes bs
  (BBytes, ResultBytes bs) -> writeBytes bs
  (BCallback _ _, _) ->
    pure (Left "returning a foreign callback is not supported")
  _ -> pure (Left "internal FFI error: callback result does not match its boundary type")
  where
    k = kindOf (cbsRetType st)
    writeI v = c_cb_write_i ret k v >> pure (Right ())
    writeU v = c_cb_write_u ret k v >> pure (Right ())
    writeD v = c_cb_write_d ret k v >> pure (Right ())
    writeBytes bs = do
      let len = BS.length bs
      buf <- mallocBytes (max 1 len)
      when (len > 0) $
        BS.useAsCStringLen bs $ \(src, _) ->
          copyBytes buf (castPtr src) len
      modifyIORef (cbsAllocs st) (buf :)
      c_cb_write_slice ret buf (fromIntegral len)
      pure (Right ())

kindOf :: BoundaryType -> CInt
kindOf = \case
  BI8 -> 1
  BI16 -> 2
  BI32 -> 3
  BI64 -> 4
  BU8 -> 5
  BU16 -> 6
  BU32 -> 7
  BU64 -> 8
  BSize -> 9
  BFloat -> 10
  BDouble -> 11
  BBoolean -> 12
  BString -> 13
  BBytes -> 13
  BHandle _ _ -> 14
  BCallback _ _ -> 15

readResult ::
     BoundaryType -> Ptr Int64 -> Ptr Word64 -> Ptr Double -> BS.ByteString
  -> IO FFIResult
readResult typ retI retU retD bytes = case typ of
  BI8 -> ResultInt <$> peek retI
  BI16 -> ResultInt <$> peek retI
  BI32 -> ResultInt <$> peek retI
  BI64 -> ResultInt <$> peek retI
  BU8 -> ResultWord <$> peek retU
  BU16 -> ResultWord <$> peek retU
  BU32 -> ResultWord <$> peek retU
  BU64 -> ResultWord <$> peek retU
  BSize -> ResultWord <$> peek retU
  BFloat -> ResultDouble <$> peek retD
  BDouble -> ResultDouble <$> peek retD
  BBoolean -> do
    v <- peek retU
    pure (ResultWord v)
  BString -> pure (ResultBytes bytes)
  BBytes -> pure (ResultBytes bytes)
  BHandle _ _ -> ResultWord <$> peek retU
  BCallback _ _ -> pure (ResultWord 0)

peekText :: Ptr Word8 -> IO Text
peekText p = TE.decodeUtf8 <$> BS.packCString (castPtr p)
