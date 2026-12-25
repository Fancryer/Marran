{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The runtime FFI suite.  It uses a small mock C shared library compiled
--   into a temporary directory, so the deterministic suite stays free of
--   native calls and machine-dependent behaviour.
module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory,
                         removePathForcibly)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, (</>))
import System.Info (os)
import System.Process (readProcessWithExitCode)
import Test.Hspec

import ForeignPolicy (ForeignLibrary(..), ForeignPolicy(..), ffiAbiVersion)
import Suite (Backend(..), runSourceWithPolicy, runSourceWithPolicyOn)

data Mock = Mock
  { mockLib :: FilePath
  }

main :: IO ()
main = hspec $ do
  mock <- runIO setupMock
  describe "foreign runtime" $ foreignRuntimeSpec mock

setupMock :: IO Mock
setupMock = do
  tmp <- getTemporaryDirectory
  dir <- freshDirectory tmp "marran-ffi-lib-"
  let srcPath = "test-ffi/mock.c"
  src <- TIO.readFile srcPath
  let windows = os == "mingw32"
      cPath = dir </> "mock.c"
      libPath = dir </> if windows then "mock.dll" else "libmock.so"
      flags =
        if windows
          then ["-shared", "-O0", "-Wl,--export-all-symbols", "-o", libPath, cPath]
          else ["-shared", "-fPIC", "-O0", "-o", libPath, cPath]
  TIO.writeFile cPath src
  compileShared windows flags libPath
  pure (Mock libPath)

compileShared :: Bool -> [String] -> FilePath -> IO ()
compileShared windows flags libPath = do
  home <- maybe "" id <$> lookupEnv "HOME"
  envCC <- lookupEnv "CC"
  let candidates =
        [ cc | Just cc <- [envCC] ]
        <> (if windows then ["gcc", "clang", "cc"] else ["cc", "gcc", home </> ".cache/marran-tools/bin/gcc"])
  let attempt [] = error ("no working C compiler found to build " ++ libPath)
      attempt (cc : rest) = do
        outcome <- try (readProcessWithExitCode cc flags "")
          :: IO (Either IOException (ExitCode, String, String))
        case outcome of
          Right (ExitSuccess, _, _) -> pure ()
          Right (ExitFailure _, _, _) -> attempt rest
          Left _ -> attempt rest
  attempt candidates

freshDirectory :: FilePath -> String -> IO FilePath
freshDirectory tmp prefix = go (0 :: Int)
  where
    go n = do
      let dir = tmp </> (prefix <> show n)
      exists <- doesDirectoryExist dir
      if exists then go (n + 1) else do
        createDirectoryIfMissing True dir
        pure dir

policyFor :: Mock -> ForeignPolicy
policyFor mock = ForeignPolicy
  { fpAllowed = Set.singleton "mock"
  , fpLibraries = Map.singleton "mock" (ForeignLibrary (mockLib mock) ffiAbiVersion)
  }

runProgram :: Mock -> [(FilePath, T.Text)] -> T.Text -> IO (Either String String)
runProgram mock files src = do
  tmp <- getTemporaryDirectory
  dir <- freshDirectory tmp "marran-ffi-test-"
  forM_ files $ \(path, text) -> do
    let full = dir </> path
    createDirectoryIfMissing True (takeDirectory full)
    TIO.writeFile full text
  let mainPath = dir </> "main.marr"
  result <- runSourceWithPolicy (policyFor mock) [dir] mainPath "" src
  removePathForcibly dir
  pure result

runProgramOn :: Mock -> Backend -> T.Text -> IO (Either String String)
runProgramOn mock backend src = do
  tmp <- getTemporaryDirectory
  dir <- freshDirectory tmp "marran-ffi-backend-"
  let mainPath = dir </> "main.marr"
  result <- runSourceWithPolicyOn (policyFor mock) backend [dir] mainPath "" src
  removePathForcibly dir
  pure result

cleanLines :: String -> [String]
cleanLines = filter (not . ("EVENTS:" `isPrefixOf`)) . lines

expectLines :: IO (Either String String) -> [String] -> Expectation
expectLines action expected = action >>= \case
  Left err -> expectationFailure ("unexpected failure:\n" ++ err)
  Right out -> cleanLines out `shouldBe` expected

expectFailure :: T.Text -> IO (Either String String) -> Expectation
expectFailure needle action = action >>= \case
  Left err
    | T.unpack needle `isInfixOf` err -> pure ()
    | otherwise -> expectationFailure ("expected `" ++ T.unpack needle ++ "` in:\n" ++ err)
  Right out -> expectationFailure ("expected a failure, got:\n" ++ out)

foreignRuntimeSpec :: Mock -> Spec
foreignRuntimeSpec mock = do
  describe "scalars and tuples" $ do
    it "round-trips every C scalar, Boolean and nested tuple arguments" $
      expectLines (runProgram mock [] scalarsProgram)
        [ "-128", "-32768", "-2147483648", "-9223372036854775808"
        , "255", "65535", "4294967295", "18446744073709551615"
        , "123456789", "1.5", "-2.25", "7", "false", "true"
        ]

  describe "opaque aliases" $ do
    it "passes opaque aliases, including parameterised ones, across the boundary" $
      expectLines (runProgram mock [] opaqueProgram) ["41", "41", "42"]

  describe "strings and bytes" $ do
    it "copies strings and bytes in both directions, preserving lengths and NULs" $
      expectLines (runProgram mock [] stringsProgram)
        [ "4", "3", "97", "true", "97", "0", "0", "a\NULé"
        , "a\NULbé", "[1, 2, 3]"
        ]

  describe "handles" $ do
    it "prints handles, compares identity, reuses live tokens and creates fresh generations" $
      expectLines (runProgram mock [] handleProgram)
        [ "<handle mock::Handle #1>", "true", "true", "0", "false"
        , "<handle mock::Handle #2>", "1"
        ]

    it "rejects a stale handle before the C call" $
      expectFailure "stale" (runProgram mock [] staleHandleProgram)

  describe "using and finalizers" $ do
    it "closes nested and sequential scopes in order, including after an Error" $
      expectLines (runProgram mock [] usingProgram)
        ["normal", "2", "body", "3", "after", "4"]

    it "reports a failing close as an ordinary Error and allows a later acquire" $
      expectLines (runProgram mock [] failedCloseProgram)
        ["caught", "1", "after", "2"]

    it "lets a body error win over a failing close" $
      expectLines (runProgram mock [] bodyErrorWinsProgram)
        ["body", "handled", "1"]

    it "closes escaped handles once at shutdown as a safety net" $
      expectLines (runProgram mock [] leakedHandleProgram)
        [ "before", "noisy-close 9001" ]

    it "keeps a snapshot inside the lifetime and closes once" $
      expectLines (runProgram mock [] snapshotProgram)
        [ "true", "1" ]

    it "closes on an early resume out of the body and out of a clause" $ do
      expectLines (runProgram mock [] resumeBodyProgram) [ "5", "1" ]
      expectLines (runProgram mock [] resumeClauseProgram) [ "0", "1" ]

  describe "callbacks" $ do
    it "passes pure Mårran functions through libffi closures" $
      expectLines (runProgram mock [] callbackProgram)
        ["false", "true", "HÉLLO", "[0x01, 0x02]", "7", "7", "3.5"]

    it "turns callback argument errors into a diagnostic after the C call" $
      expectFailure "invalid UTF-8" (runProgram mock [] badCallbackProgram)


  describe "runtime diagnostics" $ do
    it "reports a missing symbol and invalid UTF-8 results clearly" $ do
      expectFailure "cannot find foreign symbol `missing_symbol`"
        (runProgram mock [] missingSymbolProgram)
      expectFailure "not valid UTF-8"
        (runProgram mock [] badTextProgram)
      expectFailure "null buffer" (runProgram mock [] nullTextProgram)
      let broke = ForeignPolicy
            { fpAllowed = Set.singleton "mock"
            , fpLibraries = Map.singleton "mock"
                (ForeignLibrary "/nonexistent/marran-missing.so" ffiAbiVersion)
            }
      expectFailure "cannot load foreign library"
        (runSourceWithPolicy broke [] "main.marr" "" simpleEchoProgram)

  describe "imports and parity" $ do
    it "dispatches imported, renamed and qualified foreign operations" $ do
      let provider = T.unlines
            [ "module Provider [type Handle effect Mock funct open]"
            , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
            , ""
            , "foreign 'mock' effect Mock"
            , "  'make_handle' as make : CInt32 -> Handle;"
            , "  'pass_handle' as pass : Handle -> Handle;"
            , "  'close_handle' as close : Handle -> CInt32"
            , "end"
            , ""
            , "foreign 'mock' type Handle close"
            , ""
            , "funct open (n CInt32) : {Mock} Handle = pass (make n)"
            ]
          consumer = T.unlines
            [ "module Main"
            , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
            , "import Provider [type Handle as H effect Mock as DB funct open]"
            , ""
            , "funct main () : {Output; Error; DB} () ="
            , "  using h = open (cint32_of_int 5) in sayn h"
            ]
      expectLines (runProgram mock [("Provider.marr", provider)] consumer)
        ["<handle mock::Handle #1>"]

    it "agrees between the interpreter and the TROLL path" $ do
      let src = callbackProgram
      i <- runProgramOn mock ViaInterpreter src
      t <- runProgramOn mock ViaTroll src
      (cleanLines <$> i) `shouldBe` (cleanLines <$> t)
      case i of
        Left err -> expectationFailure ("interpreter failed:\n" ++ err)
        Right out -> cleanLines out `shouldBe`
          ["false", "true", "HÉLLO", "[0x01, 0x02]", "7", "7", "3.5"]

    it "runs a compiled main that calls an interpreted foreign wrapper" $ do
      i <- runProgramOn mock ViaInterpreter parityProgram
      t <- runProgramOn mock ViaTrollRequired parityProgram
      case (i, t) of
        (Right a, Right b) -> cleanLines a `shouldBe` cleanLines b
        (Left err, _) -> expectationFailure ("interpreter failed:\n" ++ err)
        (_, Left err) -> expectationFailure ("TROLL failed:\n" ++ err)

scalarsProgram :: T.Text
scalarsProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'echo_i8' as e8 : CInt8 -> CInt8;"
  , "  'echo_i16' as e16 : CInt16 -> CInt16;"
  , "  'echo_i32' as e32 : CInt32 -> CInt32;"
  , "  'echo_i64' as e64 : CInt64 -> CInt64;"
  , "  'echo_u8' as u8 : CUInt8 -> CUInt8;"
  , "  'echo_u16' as u16 : CUInt16 -> CUInt16;"
  , "  'echo_u32' as u32 : CUInt32 -> CUInt32;"
  , "  'echo_u64' as u64 : CUInt64 -> CUInt64;"
  , "  'echo_size' as sz : CSize -> CSize;"
  , "  'echo_float' as f : CFloat -> CFloat;"
  , "  'echo_double' as d : CDouble -> CDouble;"
  , "  'add_i32' as add : (CInt32, CInt32) -> CInt32;"
  , "  'sum_i32_3' as sum3 : ((CInt32, CInt32), CInt32) -> CInt32;"
  , "  'not_bool' as notb : Boolean -> Boolean"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (int_of_cint8 (e8 (cint8_of_int (-128))));"
  , "  sayn (int_of_cint16 (e16 (cint16_of_int (-32768))));"
  , "  sayn (int_of_cint32 (e32 (cint32_of_int (-2147483648))));"
  , "  sayn (int_of_cint64 (e64 (cint64_of_int (-9223372036854775808))));"
  , "  sayn (int_of_cuint8 (u8 (cuint8_of_int 255)));"
  , "  sayn (int_of_cuint16 (u16 (cuint16_of_int 65535)));"
  , "  sayn (int_of_cuint32 (u32 (cuint32_of_int 4294967295)));"
  , "  sayn (int_of_cuint64 (u64 (cuint64_of_int 18446744073709551615)));"
  , "  sayn (int_of_csize (sz (csize_of_int 123456789)));"
  , "  sayn (float_of_cfloat (f (cfloat_of_float 1.5)));"
  , "  sayn (float_of_cdouble (d (cdouble_of_float (-2.25))));"
  , "  imm a = cint32_of_int 3;"
  , "  imm b = cint32_of_int 4;"
  , "  sayn (int_of_cint32 (sum3 ((a, b), cint32_of_int 0)));"
  , "  sayn (notb true);"
  , "  sayn (notb false)"
  ]

stringsProgram :: T.Text
stringsProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'slice_len' as len : String -> CSize;"
  , "  'bytes_slice_len' as blen : Bytes -> CSize;"
  , "  'slice_first' as first : String -> CInt32;"
  , "  'id_slice' as id_str : String -> String;"
  , "  'id_bytes_slice' as id_bytes : Bytes -> Bytes;"
  , "  'static_text_value' as static_text : CInt32 -> String"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  imm text = ++ 'a' (++ (chr 0) 'é');"
  , "  sayn (int_of_csize (len text));"
  , "  sayn (int_of_csize (blen (of_array [1, 2, 3])));"
  , "  sayn (int_of_cint32 (first text));"
  , "  sayn (== text (id_str text));"
  , "  sayn (int_of_cint32 (first (id_str text)));"
  , "  sayn (int_of_csize (len ''));"
  , "  sayn (int_of_csize (blen (of_array [])));"
  , "  sayn (id_str text);"
  , "  sayn (static_text (cint32_of_int 0));"
  , "  sayn (to_array (id_bytes (of_array [1, 2, 3])))"
  ]

handleProgram :: T.Text
handleProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'pass_handle' as pass : Handle -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  imm h1 = make (cint32_of_int 7);"
  , "  imm h2 = make (cint32_of_int 7);"
  , "  sayn h1;"
  , "  sayn (== h1 h2);"
  , "  imm p = pass h1;"
  , "  sayn (== h1 p);"
  , "  sayn (int_of_cint32 (close h1));"
  , "  imm h3 = make (cint32_of_int 7);"
  , "  sayn (== h1 h3);"
  , "  sayn h3;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]

staleHandleProgram :: T.Text
staleHandleProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'pass_handle' as pass : Handle -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  imm h = make (cint32_of_int 7);"
  , "  close h;"
  , "  sayn (pass h)"
  ]

usingProgram :: T.Text
usingProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct nested () : {Output; Error; Mock} () ="
  , "  using inner = make (cint32_of_int 2) in sayn 'normal'"
  , ""
  , "funct fail_body () : {Error; Mock} String ="
  , "  error 'body'"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  using outer = make (cint32_of_int 1) in nested ();"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)));"
  , "  imm r = try {using h = make (cint32_of_int 3) in fail_body ()} {e = e};"
  , "  sayn r;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)));"
  , "  using h = make (cint32_of_int 4) in sayn 'after';"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]

failedCloseProgram :: T.Text
failedCloseProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct close_and_string (h Handle) : {Mock} String ="
  , "  close h;"
  , "  'done'"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  imm r = try {using h = make (cint32_of_int 0) in close_and_string h} {e = 'caught'};"
  , "  sayn r;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)));"
  , "  using h = make (cint32_of_int 0) in sayn 'after';"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]

bodyErrorWinsProgram :: T.Text
bodyErrorWinsProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct close_then_error (h Handle) : {Error; Mock} String ="
  , "  close h;"
  , "  error 'body'"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  imm r = try {using h = make (cint32_of_int 0) in close_then_error h} {e = sayn e; 'handled'};"
  , "  sayn r;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]

leakedHandleProgram :: T.Text
leakedHandleProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_noisy' as make : CInt32 -> Noisy;"
  , "  'close_noisy' as close : Noisy -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Noisy close"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn 'before';"
  , "  make (cint32_of_int 1);"
  , "  ()"
  ]

callbackProgram :: T.Text
callbackProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'call_bool' as cbool : ((Boolean -> Boolean), Boolean) -> Boolean;"
  , "  'call_i32' as ci32 : ((CInt32 -> CInt32), CInt32) -> CInt32;"
  , "  'call_double' as cdbl : ((CDouble -> CDouble), CDouble) -> CDouble;"
  , "  'call_slice' as cslice : ((String -> String), String) -> String;"
  , "  'call_slice_bytes' as cbytes : ((Bytes -> Bytes), Bytes) -> Bytes;"
  , "  'call_pair' as cpair : (((CInt32, CInt32) -> CInt32), (CInt32, CInt32)) -> CInt32"
  , "end"
  , ""
  , "funct bytes_cb (b Bytes) : Bytes = b"
  , ""
  , "funct first_cb (p (CInt32, CInt32)) : CInt32 = fst p"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (cbool (not, true));"
  , "  sayn (cbool (not, false));"
  , "  sayn (cslice (upper, 'héllo'));"
  , "  sayn (cbytes (bytes_cb, of_array [1, 2]));"
  , "  sayn (int_of_cint32 (ci32 ({x = x}, cint32_of_int 7)));"
  , "  sayn (int_of_cint32 (cpair (first_cb, (cint32_of_int 7, cint32_of_int 9))));"
  , "  sayn (float_of_cdouble (cdbl ({x = x}, cdouble_of_float 2.5)))"
  ]

badCallbackProgram :: T.Text
badCallbackProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'call_slice_bad' as cbad : ((String -> String), CInt32) -> String"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (cbad (upper, cint32_of_int 0))"
  ]

missingSymbolProgram :: T.Text
missingSymbolProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'missing_symbol' as missing : CInt32 -> CInt32"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (int_of_cint32 (missing (cint32_of_int 1)))"
  ]

badTextProgram :: T.Text
badTextProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'bad_text_value' as bad : CInt32 -> String"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (bad (cint32_of_int 0))"
  ]

nullTextProgram :: T.Text
nullTextProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'null_text_value' as bad : CInt32 -> String"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (bad (cint32_of_int 0))"
  ]


parityProgram :: T.Text
parityProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct open_handle () : {Error; Mock} Handle = make (cint32_of_int 7)"
  , ""
  , "funct use_handle () : {Output; Error; Mock} () ="
  , "  using h = open_handle () in sayn h"
  , ""
  , "funct main () : {Output; Error; Mock} () = use_handle ()"
  ]


snapshotProgram :: T.Text
snapshotProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct inside (h Handle) : {Output; Mock} () ="
  , "  imm h2 = h;"
  , "  sayn (== h h2)"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  using h = make (cint32_of_int 9) in inside h;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]

resumeBodyProgram :: T.Text
resumeBodyProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "effect E"
  , "  ask : () -> Int"
  , "end"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  imm v = (under E to"
  , "    (using h = make (cint32_of_int 1) in ask ())"
  , "  handle"
  , "  | ask c => resume 5"
  , "  | then s => s);"
  , "  sayn v;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]

resumeClauseProgram :: T.Text
resumeClauseProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "effect E"
  , "  ask : () -> Int"
  , "end"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'make_handle' as make : CInt32 -> Handle;"
  , "  'close_handle' as close : Handle -> CInt32;"
  , "  'count_close' as count : CInt32 -> CInt32;"
  , "  'reset_close' as reset : CInt32 -> CInt32"
  , "end"
  , ""
  , "foreign 'mock' type Handle close"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  reset (cint32_of_int 0);"
  , "  imm v = (under E to"
  , "    (ask (); 0)"
  , "  handle"
  , "  | ask c => using hc = make (cint32_of_int 2) in resume 7"
  , "  | then s => s);"
  , "  sayn v;"
  , "  sayn (int_of_cint32 (count (cint32_of_int 0)))"
  ]


opaqueProgram :: T.Text
opaqueProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "opaque type Wrapped = CInt32"
  , "opaque type Box [T] = T"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'echo_i32' as echo_w : Wrapped -> Wrapped;"
  , "  'echo_i32_b' as echo_b : Box#[CInt32] -> Box#[CInt32]"
  , "end"
  , ""
  , "funct roundtrip_w (w Wrapped) : {Mock} Wrapped = echo_w w"
  , "funct roundtrip_b (b Box#[CInt32]) : {Mock} Box#[CInt32] = echo_b b"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  imm w = roundtrip_w (cint32_of_int 41);"
  , "  sayn w;"
  , "  sayn (int_of_cint32 w);"
  , "  imm b = roundtrip_b (cint32_of_int 42);"
  , "  sayn (int_of_cint32 b)"
  ]

simpleEchoProgram :: T.Text
simpleEchoProgram = T.unlines
  [ "module Main"
  , "import @native Numbers [* + - / % < > <= >=]\nimport @native Strings [++ chr upper]\nimport @native Booleans [not]\nimport @native Conv [==]\nimport @native Pairs [fst snd]\nimport @native Bytes [of_array to_array]\nimport @native Output [sayn]\nimport @native Error [error try]\nimport @native FFI [_]"
  , ""
  , "foreign 'mock' effect Mock"
  , "  'echo_i32' as echo : CInt32 -> CInt32"
  , "end"
  , ""
  , "funct main () : {Output; Error; Mock} () ="
  , "  sayn (int_of_cint32 (echo (cint32_of_int 1)))"
  ]
