{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | One probe for every module of the standard library, run once by the
--   interpreter and once by TROLL, with the two outputs compared byte for
--   byte (Q24 a).
--
--   A probe calls a few of the module's own functions, so a compiled @main@
--   reaches the module's compiled blocks through the archive's imports; a
--   function the compiler left to the interpreter is still called, but
--   through the AB8 boundary, which is the same call an interpreted run
--   makes.  The build plan is checked as well: the entry unit has to have a
--   compiled @main@, and the function the probe names has to have a block
--   rather than an @interpreted@ notice.  Without that second check a program
--   that fell back wholesale would compare equal to itself and hide a
--   regression in the standard library's coverage.
module StdlibVmSpec (stdlibVmSpec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Either (isRight)
import qualified Data.Map as Map
import qualified Data.Text as T
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec

import Bamse (BamseError(..))
import BamseBuild (BuildPlan(..), BuiltUnit(..), builtinVersion, planBuild)
import Ilyn (defaultCompilerVersion)
import qualified StdlibSources
import Suite
  ( Backend(..), Failure(..), prepareInterfaces, prepareTyped
  , runSourceOnWithArgs )

stdlibVmSpec :: Spec
stdlibVmSpec = describe "standard library on TROLL" $ do
  forM_ probes $ \p ->
    it ("agrees with the interpreter on " <> probeName p) $ do
      (interpreted, compiled) <- withoutEventCheck $ do
        i <- runSourceOnWithArgs ViaInterpreter entryPath (probeInput p) []
               (probeSource p)
        -- A required machine run fails instead of falling back, so equal
        -- output cannot mean that both runs used the interpreter.
        c <- runSourceOnWithArgs ViaTrollRequired entryPath (probeInput p) []
               (probeSource p)
        pure (i, c)
      interpreted `shouldSatisfy` isRight
      compiled `shouldBe` interpreted

  -- The probes above prove that the machine runs the entry unit.  This test
  -- proves that the unit each probe calls published its function as a block,
  -- so the call the machine makes is the compiled body and not a fallback.
  it "compiles every probed declaration" $ do
    prepared <- prepareInterfaces coveragePath coverageSource
    typed <- prepareTyped coveragePath coverageSource
    case (prepared, typed) of
      (Right elaborated, Right inferred) ->
        case planBuild "." defaultCompilerVersion builtinVersion
                       elaborated inferred of
          Left err ->
            expectationFailure ("build failed: " ++ T.unpack (bamseMessage err))
          Right plan -> do
            forM_ coverageDeclarations $ \(key, name) -> do
              unit <- findUnit key plan
              ("funct", name) `shouldBeCompiledIn` unit
      (Left err, _) ->
        expectationFailure ("elaboration failed: " ++ failureText err)
      (_, Left err) ->
        expectationFailure ("typing failed: " ++ failureText err)

shouldBeCompiledIn :: (T.Text, T.Text) -> BuiltUnit -> Expectation
shouldBeCompiledIn declaration unit =
  declaration `shouldSatisfy` (`notElem` builtUnitNotice unit)

findUnit :: T.Text -> BuildPlan -> IO BuiltUnit
findUnit key plan = case [ u | u <- planUnits plan, builtUnitKey u == key ] of
  (u : _) -> pure u
  [] -> case [ u | u <- planUnits plan
                 , key `elem` T.splitOn "+" (builtUnitKey u) ] of
    (u : _) -> pure u
    [] -> do
      expectationFailure ("no built unit " <> T.unpack key)
      fail "unreachable"

withoutEventCheck :: IO a -> IO a
withoutEventCheck action =
  bracket (lookupEnv "MARRAN_CHECK_EVENTS") restore $ \_ ->
    unsetEnv "MARRAN_CHECK_EVENTS" >> action
  where
    restore (Just v) = setEnv "MARRAN_CHECK_EVENTS" v
    restore Nothing = unsetEnv "MARRAN_CHECK_EVENTS"

data Probe = Probe
  { probeName   :: String
  , probeExpect :: Maybe (T.Text, T.Text)
  , probeInput  :: String
  , probeSource :: T.Text
  }

entryPath :: FilePath
entryPath = "test/StdlibVmSpec.marr"

stdlibUnit :: String -> T.Text -> (T.Text, T.Text)
stdlibUnit modName name =
  ( T.pack
      (maybe (error ("StdlibVmSpec: no path for " <> modName)) id
        (Map.lookup (T.pack modName) StdlibSources.modulePaths))
  , name
  )

-- | A program that imports one declaration from every probed module, so one
--   build plans every unit of the standard library.
coverageSource :: T.Text
coverageSource = T.unlines $
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  ]
  <> [ "import " <> T.pack modName <> " ["
       <> name <> " as cov_" <> T.pack modName <> "_"
       <> T.replace "." "_" name <> "]"
     | (modName, name) <- coverageImports
     ]
  <> [ ""
     , "funct main () : {Output} () ="
     , "  sayn 'coverage'"
     ]

coveragePath :: FilePath
coveragePath = "test/StdlibVmCoverage.marr"

coverageImports :: [(String, T.Text)]
coverageImports =
  [ (moduleName key, offered name) | (key, name) <- coverageDeclarations ]
  <> [("prelude", "compare_int")]

-- | The name a module offers for a declaration.  Only @random@ renames one in
--   its export list, and the notice names the declaration rather than the
--   export it was reached by.
offered :: T.Text -> T.Text
offered name = name

coverageDeclarations :: [(T.Text, T.Text)]
coverageDeclarations =
  [ e | Just e <- map probeExpect probes ]
  <> [ stdlibUnit "array" "init"
     , stdlibUnit "array" "make"
     , stdlibUnit "list" "init"
     , stdlibUnit "list" "make"
     , stdlibUnit "iter" "init"
     , stdlibUnit "iter" "make"
     ]

moduleName :: T.Text -> String
moduleName key = case [ T.unpack name | (name, path) <- Map.toList StdlibSources.modulePaths, T.pack path == key ] of
  name : _ -> name
  [] -> error ("StdlibVmSpec: no module for " <> T.unpack key)

probe :: String -> Maybe (T.Text, T.Text) -> [String] -> [String] -> Probe
probe name expect imports body = Probe name expect "" $
  T.unlines $
    [ "module Main"
    , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
    ] <> map T.pack imports
      <> [ ""
         , "funct main ()"
           <> " : {Output; Error; Input; File; Env; Process; Random; Net} () ="
         ] <> map (T.pack . ("  " <>)) body

probes :: [Probe]
probes =
  [ probe "args" (Just (stdlibUnit "args" "parse"))
      [ "import args [Spec Parsed parse as args_parse]" ]
      [ "val spec = #{val flags = ['verbose']; val options = ['name']};"
      , "sayn (args_parse spec ['--verbose', '--name=x', 'pos']);"
      , "()"
      ]

  , probe "array" (Just (stdlibUnit "array" "index_of"))
      [ "import array ["
      , "  last as array_last reverse as array_reverse"
      , "  index_of as array_index_of is_empty as array_is_empty"
      , "]"
      ]
      [ "sayn (array_reverse [1, 2, 3]);"
      , "sayn (array_index_of 2 [1, 2, 3]);"
      , "sayn (array_index_of 9 [1, 2, 3]);"
      , "sayn (array_last [4, 5]);"
      , "sayn (array_is_empty []);"
      , "sayn (array_is_empty [1]);"
      , "()"
      ]

  , probe "collections" Nothing
      [ "import array ["
      , "  init as array_init make as array_make"
      , "  range as array_range range. as array_range_f"
      , "]"
      , "import list ["
      , "  init as list_init make as list_make"
      , "  to_array as list_to_array"
      , "]"
      , "import iter ["
      , "  init as iter_init make as iter_make"
      , "  take as iter_take to_array as iter_to_array"
      , "]"
      ]
      [ "sayn (array_init 3 7);"
      , "sayn (array_make 3 {i = i});"
      , "sayn (array_range 0 1 3);"
      , "sayn (array_range_f 0.0 0.5 1.0);"
      , "sayn (list_to_array (list_init 2 8));"
      , "sayn (list_to_array (list_make 2 {i = + i 1}));"
      , "sayn (iter_to_array (iter_take 2 (iter_init 4 5)));"
      , "sayn (iter_to_array (iter_make 2 {i = + i 10}));"
      , "()"
      ]

  , probe "bytes" (Just (stdlibUnit "bytes" "check"))
      [ "import bytes ["
      , "  of_array as bts_of_array to_array as bts_to_array"
      , "  check as bts_check compare as bts_compare"
      , "  ends_with as bts_ends_with"
      , "]"
      ]
      [ "sayn (bts_to_array (bts_of_array [65, 66, 67]));"
      , "sayn (bts_compare (bts_of_array [1]) (bts_of_array [2]));"
      , "sayn (bts_check [1, 256]);"
      , "sayn (bts_ends_with (bts_of_array [66, 67]) (bts_of_array [65, 66, 67]));"
      , "()"
      ]

  , probe "csv" (Just (stdlibUnit "csv" "show_csv"))
      [ "import csv [parse_csv as csv_parse show_csv as csv_show]" ]
      [ "sayn (csv_show [['a', 'b'], ['c,d', 'ef']]);"
      , "sayn (csv_parse 'x,\"y\"');"
      , "()"
      ]

  , probe "either" (Just (stdlibUnit "either" "swap"))
      [ "import either ["
      , "  Either Left Right"
      , "  swap as either_swap to_maybe as either_to_maybe"
      , "  map_left as either_map_left"
      , "]"
      ]
      [ "sayn (either_swap (Left 3));"
      , "sayn (either_swap (Right 'hi'));"
      , "sayn (either_to_maybe (Right 'hi'));"
      , "sayn (either_map_left {x = + x 1} (Left 4));"
      , "()"
      ]

  , probe "encoding" (Just (stdlibUnit "encoding" "encode_utf8"))
      [ "import encoding ["
      , "  encode_utf8 as enc_utf8 decode_utf8 as dec_utf8"
      , "  encode_hex as enc_hex encode_base64 as enc_b64"
      , "]"
      , "import bytes [to_array as enc_bytes_to_array]"
      ]
      [ "sayn (enc_hex (enc_utf8 'hé'));"
      , "sayn (dec_utf8 (enc_utf8 'hé'));"
      , "sayn (enc_b64 (enc_utf8 'hi'));"
      , "()"
      ]

  , probe "env" (Just (stdlibUnit "env" "get_or"))
      [ "import env [get_or as env_get_or has as env_present]" ]
      [ "sayn (env_get_or 'MARRAN_STDLIB_VM_PROBE' 'absent');"
      , "sayn (env_present 'MARRAN_STDLIB_VM_PROBE');"
      , "()"
      ]

  , probe "file" (Just (stdlibUnit "file" "exists"))
      [ "import file [exists as file_present read_text as file_text]" ]
      [ "sayn (file_present '/nonexistent/marran-stdlib-vm-probe');"
      , "sayn (file_text '/nonexistent/marran-stdlib-vm-probe');"
      , "()"
      ]

  , probe "format" (Just (stdlibUnit "format" "format"))
      [ "import format ["
      , "  text as fmt_text pad_left as fmt_pad_left build as fmt_build"
      , "  format as fmt fixed as fmt_fixed"
      , "]"
      ]
      [ "sayn (fmt '{} {}' ['a', 'b']);"
      , "sayn (fmt_build (fmt_pad_left 5 '.' (fmt_text 'ab')));"
      , "sayn (fmt_build (fmt_fixed 2 3.14159));"
      , "()"
      ]

  , probe "http" (Just (stdlibUnit "http" "parse_url"))
      [ "import either [Either Left Right]"
      , "import http [parse_url as http_parse_url show_url as http_show_url]"
      ]
      [ "sayn (match (http_parse_url 'http://example.com:8080/p?q=1#f') to"
      , "  | #Left e => e"
      , "  | #Right u => http_show_url u);"
      , "sayn (match (http_parse_url 'not a url') to"
      , "  | #Left e => e"
      , "  | #Right u => http_show_url u);"
      , "()"
      ]

  , (probe "io" (Just (stdlibUnit "io" "read_lines"))
      [ "import io [read_lines as io_read_lines]" ]
      [ "sayn (io_read_lines ());"
      , "()"
      ]) { probeInput = "one\ntwo\n" }

  , probe "iter" (Just (stdlibUnit "iter" "map"))
      [ "import iter ["
      , "  of_array as iter_of_array take as iter_take"
      , "  map as iter_map to_array as iter_to_array"
      , "]"
      ]
      [ "sayn (iter_to_array (iter_map {x = * x 2} (iter_of_array [1, 2, 3])));"
      , "sayn (iter_to_array (iter_take 2 (iter_of_array [4, 5, 6])));"
      , "()"
      ]

  , probe "json" (Just (stdlibUnit "json" "show_json"))
      [ "import either [Either Left Right]"
      , "import json ["
      , "  Json JString JNumber JNull JBool JArray"
      , "  show_json as json_show parse_json as json_parse"
      , "]"
      ]
      [ "sayn (json_show (JString 'plain'));"
      , "sayn (json_show (JArray [JNull, JBool true, JNumber 2.5]));"
      , "sayn (json_parse '{\"a\":[1, 2.5]}');"
      , "()"
      ]

  , probe "list" (Just (stdlibUnit "list" "map"))
      [ "import list ["
      , "  of_array as list_of_array to_array as list_to_array"
      , "  reverse as list_reverse map as list_map"
      , "  find_index as list_find_index index_of as list_index_of"
      , "  is_empty as list_is_empty"
      , "]"
      ]
      [ "sayn (list_to_array (list_reverse (list_of_array [1, 2, 3])));"
      , "sayn (list_to_array (list_map {x = + x 1} (list_of_array [1, 2])));"
      , "sayn (list_find_index {x = x `==` 2} (list_of_array [1, 2, 3]));"
      , "sayn (list_index_of 3 (list_of_array [1, 2, 3]));"
      , "sayn (list_is_empty (list_of_array []));"
      , "()"
      ]

  , probe "log" (Just (stdlibUnit "log" "level_of_string"))
      [ "import log ["
      , "  Level Debug Info Warn Error"
      , "  level_of_string as log_level default as log_default"
      , "  enabled as log_enabled"
      , "]"
      ]
      [ "sayn (log_level 'warn');"
      , "sayn (log_level 'shout');"
      , "sayn (log_enabled (log_default ()) Warn);"
      , "()"
      ]

  , probe "map" (Just (stdlibUnit "map" "insert"))
      [ "import map ["
      , "  of_array as map_of_array to_array as map_to_array"
      , "  insert as map_insert lookup as map_lookup"
      , "  is_empty as map_is_empty"
      , "]"
      , "import ordering [compare_int as ord_compare_int]"
      ]
      [ "val m = map_insert 2 'b'"
        <> " (map_of_array ord_compare_int [(1, 'a'), (3, 'c')]);"
      , "sayn (map_to_array m);"
      , "sayn (map_lookup 2 m);"
      , "sayn (map_lookup 9 m);"
      , "sayn (map_is_empty m);"
      , "sayn (map_is_empty (map_of_array ord_compare_int []));"
      , "()"
      ]

  , probe "math" (Just (stdlibUnit "math" "clamp"))
      [ "import math [clamp as math_clamp sign as math_sign sqrt as math_sqrt]" ]
      [ "sayn (math_clamp 0.0 10.0 15.0);"
      , "sayn (math_sign 1.5);"
      , "sayn (math_sqrt 9.0);"
      , "()"
      ]

  , probe "maybe" (Just (stdlibUnit "maybe" "map"))
      [ "import maybe ["
      , "  Maybe Some None"
      , "  map as maybe_map unwrap_or as maybe_unwrap_or"
      , "  to_array as maybe_to_array"
      , "]"
      ]
      [ "sayn (maybe_map {x = + x 1} (Some 1));"
      , "sayn (maybe_unwrap_or 0 None);"
      , "sayn (maybe_to_array (Some 'x'));"
      , "()"
      ]

  , probe "net" (Just (stdlibUnit "net" "resolve"))
      [ "import net [resolve as probe_resolve]" ]
      [ "sayn (probe_resolve '127.0.0.1');"
      , "()"
      ]

  , probe "ordering" (Just (stdlibUnit "ordering" "compare_int"))
      [ "import ordering ["
      , "  Ordering LT EQ GT compare_int as ord_compare"
      , "  reverse as ord_reverse is_lt as ord_is_lt"
      , "]"
      ]
      [ "sayn (ord_compare 1 2);"
      , "sayn (ord_reverse (ord_compare 1 2));"
      , "sayn (ord_is_lt (ord_compare 1 2));"
      , "()"
      ]

  , probe "parse" (Just (stdlibUnit "parse" "parse_int"))
      [ "import parse ["
      , "  parse_int as parse_int parse_float as parse_float"
      , "  parse_boolean as parse_bool parse_text as parse_text"
      , "  parse_or as parse_or"
      , "]"
      ]
      [ "sayn (parse_int '42');"
      , "sayn (parse_float '2.5');"
      , "sayn (parse_bool 'true');"
      -- A type-directed function consumes its hidden parameter as a leading
      -- argument at run time, and the default of `parse_or` is applied where
      -- the parse fails.
      , "sayn (parse_text with [Int] '17');"
      , "sayn (parse_or with [Int] 7 'not a number');"
      , "()"
      ]

  , probe "path" (Just (stdlibUnit "path" "normalize"))
      [ "import path ["
      , "  normalize as path_normalize split as path_split join as path_join"
      , "]"
      ]
      [ "sayn (path_normalize '/a/./b/../c');"
      , "sayn (path_split '/a/b/c');"
      , "sayn (path_join 'a' 'b');"
      , "()"
      ]

  , probe "prelude" Nothing
      [ "import prelude ["
      , "  Maybe Some None is_some as pre_is_some"
      , "  compare_int as pre_compare_int"
      , "]"
      ]
      [ "sayn (pre_compare_int 1 2);"
      , "sayn (pre_is_some (Some 1));"
      , "()"
      ]

  , probe "process" (Just (stdlibUnit "process" "run"))
      [ "import process [run as proc_run]" ]
      [ "sayn (proc_run 'sh' ['-c', 'printf hi']);"
      , "()"
      ]

  , probe "random" (Just (stdlibUnit "random" "random_int"))
      [ "import random ["
      , "  seed as rnd_seed random_int as rnd_int shuffle as rnd_shuffle"
      , "]"
      ]
      [ "sayn (rnd_seed 42);"
      , "sayn (rnd_int 0 1000000);"
      , "sayn (rnd_int 0 1000000);"
      , "sayn (rnd_shuffle []);"
      , "()"
      ]

  , probe "regex" (Just (stdlibUnit "regex" "matches"))
      [ "import either [Either Left Right]"
      , "import regex ["
      , "  compile as regex_compile matches as regex_matches"
      , "  replace as regex_replace"
      , "]"
      ]
      [ "sayn (match (regex_compile 'a+') to"
      , "  | #Left e => false"
      , "  | #Right r => regex_matches r 'aaa');"
      , "sayn (match (regex_compile 'a') to"
      , "  | #Left e => e"
      , "  | #Right r => regex_replace r 'b' 'banana');"
      , "()"
      ]

  , probe "set" (Just (stdlibUnit "set" "insert"))
      [ "import set ["
      , "  of_array as set_of_array to_array as set_to_array"
      , "  insert as set_insert member as set_member"
      , "  is_empty as set_is_empty"
      , "]"
      , "import ordering [compare_int as ord_compare_int]"
      ]
      [ "val s = set_insert 4 (set_of_array ord_compare_int [2, 1, 2, 3]);"
      , "sayn (set_to_array s);"
      , "sayn (set_member 2 s);"
      , "sayn (set_is_empty s);"
      , "sayn (set_is_empty (set_of_array ord_compare_int []));"
      , "()"
      ]

  , probe "sort" (Just (stdlibUnit "sort" "sort"))
      [ "import ordering [compare_int as ord_compare_int]"
      , "import sort [sort as sort_sort sort_by as sort_by]"
      ]
      [ "sayn (sort_sort [3, 1, 2]);"
      , "sayn (sort_by ord_compare_int [3, 1, 2]);"
      , "()"
      ]

  , probe "test" (Just (stdlibUnit "test" "assert_eq"))
      [ "import test [assert_eq as test_assert_eq]" ]
      [ "sayn (test_assert_eq 1 1);"
      , "()"
      ]

  , probe "text" (Just (stdlibUnit "text" "lines"))
      [ "import text ["
      , "  lines as text_lines words as text_words"
      , "  replace as text_replace"
      , "]"
      ]
      [ "sayn (text_lines 'a\\r\\nb\\nc');"
      , "sayn (text_words ' one  two ');"
      , "sayn (text_replace 'a' 'X' 'banana');"
      , "()"
      ]

  , probe "time" (Just (stdlibUnit "time" "to_iso8601"))
      [ "import either [Either Left Right]"
      , "import time ["
      , "  DateTime of_unix_ms as time_from"
      , "  to_iso8601 as time_iso to_rfc3339 as time_rfc"
      , "  parse_iso8601 as time_parse_iso days_in_month as time_days"
      , "  validate as time_validate"
      , "]"
      ]
      [ "sayn (time_iso (time_from 0));"
      , "sayn (time_iso (time_from 1700000000123));"
      , "sayn (time_rfc (time_from 1700000000123));"
      , "sayn (match (time_parse_iso (time_iso (time_from 0))) to"
      , "  | #Left e => e"
      , "  | #Right dt => time_iso dt);"
      , "sayn (time_days 2024 2);"
      , "sayn (time_validate (time_from 0));"
      , "()"
      ]
  ]
