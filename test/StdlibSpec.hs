{-# LANGUAGE OverloadedStrings #-}

-- | The standard-library modules of @app/stdlib@.
--
--   Every module is a program-level test: the source imports the module by
--   name, calls the public functions and prints the result.  The loader finds
--   @app/stdlib@ through its bundled search path, exactly as a user program
--   does, so the test also checks that the modules import each other cleanly.
module StdlibSpec (stdlibSpec) where

import Control.Exception (finally)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  , withCurrentDirectory
  )
import System.FilePath ((</>), takeExtension)
import System.IO (hClose, openTempFile)
import Test.Hspec

import qualified StdlibSources
import Suite (runSource, withModuleHeader)

stdlibSpec :: Spec
stdlibSpec = describe "standard library" $ do
  let run src = runSource "test/StdlibSpec.marr" "" (withModuleHeader src)

  it "Map stores its comparator and lets the second map win in `union`" $ do
    r <- run $ T.unlines
      [ "import ordering [compare_int]"
      , "import map ["
      , "  of_array to_array insert lookup union"
      , "  filter as filter_map show as map_show equal as map_equal"
      , "]"
      , "funct main () : {Output} () ="
      , "  val m = of_array compare_int [(3, 'c'), (1, 'a'), (2, 'b')];"
      , "  sayn (to_array m);"
      , "  sayn (to_array (insert 2 'B' m));"
      , "  sayn (lookup 2 m);"
      , "  val l = of_array compare_int [(2, 'L'), (5, 'E')];"
      , "  val r = of_array compare_int [(2, 'R'), (6, 'F')];"
      , "  sayn (to_array (union l r));"
      , "  sayn (to_array (filter_map {k v = == 0 (- k 2)} m));"
      , "  sayn (map_show m);"
      , "  sayn (map_equal m (of_array compare_int [(1, 'a'), (2, 'b'), (3, 'c')]))"
      ]
    expectOutput
      [ "[(1, a), (2, b), (3, c)]"
      , "[(1, a), (2, B), (3, c)]"
      , "Some b"
      , "[(2, R), (5, E), (6, F)]"
      , "[(2, b)]"
      , "[(1, a), (2, b), (3, c)]"
      , "true"
      ] r

  it "Set reads the comparator of the container and keeps `a@cmp`" $ do
    r <- run $ T.unlines
      [ "import ordering [Ordering compare_int]"
      , "import set ["
      , "  of_array to_array insert intersection difference subset"
      , "  show as set_show"
      , "]"
      , "funct rev_cmp (a Int) (b Int) : Ordering = compare_int b a"
      , "funct main () : {Output} () ="
      , "  val s = of_array compare_int [2, 1, 2, 3];"
      , "  sayn (to_array s);"
      , "  val b = of_array rev_cmp [1, 2, 3];"
      , "  sayn (to_array b);"
      , "  sayn (to_array (intersection s b));"
      , "  sayn (to_array (difference s b));"
      , "  sayn (subset s b);"
      , "  sayn (to_array (insert 0 s));"
      , "  sayn (set_show s)"
      ]
    expectOutput
      [ "[1, 2, 3]"
      , "[3, 2, 1]"
      , "[1, 2, 3]"
      , "[]"
      , "true"
      , "[0, 1, 2, 3]"
      , "[1, 2, 3]"
      ] r

  it "List.take and List.drop treat a non-positive count like Iter" $ do
    r <- run $ T.unlines
      [ "import list [of_array to_array take as list_take drop as list_drop]"
      , "funct main () : {Output} () ="
      , "  val l = of_array [1, 2, 3];"
      , "  sayn (to_array (list_take 0 l));"
      , "  sayn (to_array (list_take (- 0 1) l));"
      , "  sayn (to_array (list_take 2 l));"
      , "  sayn (to_array (list_drop 0 l));"
      , "  sayn (to_array (list_drop (- 0 1) l));"
      , "  sayn (to_array (list_drop 2 l))"
      ]
    expectOutput
      [ "[]"
      , "[]"
      , "[1, 2]"
      , "[1, 2, 3]"
      , "[1, 2, 3]"
      , "[3]"
      ] r

  it "Either covers both sides and converts to Maybe" $ do
    r <- run $ T.unlines
      [ "import either ["
      , "  Left Right is_left is_right"
      , "  map_left map_right bimap swap"
      , "  unwrap_left_or unwrap_right_or to_maybe"
      , "]"
      , "funct main () : {Output} () ="
      , "  sayn (is_left (Left 1));"
      , "  sayn (is_right (Right 2));"
      , "  sayn (map_left {x = + x 1} (Left 2));"
      , "  sayn (map_right {x = + x 1} (Left 2));"
      , "  sayn (bimap {x = + x 1} {x = * x 2} (Right 3));"
      , "  sayn (swap (Left 1));"
      , "  sayn (unwrap_left_or 9 (Right 5));"
      , "  sayn (unwrap_right_or 9 (Left 5));"
      , "  sayn (to_maybe (Right 3))"
      ]
    expectOutput
      [ "true"
      , "true"
      , "Left 3"
      , "Left 2"
      , "Right 6"
      , "Right 1"
      , "9"
      , "9"
      , "Some 3"
      ] r

  it "Maybe chains its operations" $ do
    r <- run $ T.unlines
      [ "import maybe [Some None is_none is_some map as maybe_map and_then to_array]"
      , "funct main () : {Output} () ="
      , "  sayn (is_none None);"
      , "  sayn (is_some (Some 1));"
      , "  sayn (maybe_map {x = + x 1} (Some 2));"
      , "  sayn (and_then {x = Some (+ x 1)} (Some 4));"
      , "  sayn (to_array (Some 5))"
      ]
    expectOutput
      [ "true"
      , "true"
      , "Some 3"
      , "Some 5"
      , "[5]"
      ] r

  it "Ordering exposes its tests and reverses correctly" $ do
    r <- run $ T.unlines
      [ "import ordering [compare_int compare_string is_lt chain reverse]"
      , "funct main () : {Output} () ="
      , "  sayn (compare_int 1 2);"
      , "  sayn (compare_string 'a' 'b');"
      , "  sayn (is_lt (compare_int 1 2));"
      , "  sayn (chain (compare_int 1 1) (compare_int 2 1));"
      , "  sayn (reverse (compare_int 1 2));"
      , "  sayn (reverse (compare_int 2 1))"
      ]
    expectOutput
      [ "LT"
      , "LT"
      , "true"
      , "GT"
      , "GT"
      , "LT"
      ] r

  it "List.filter visits the elements from left to right" $ do
    r <- run $ T.unlines
      [ "import list [of_array filter as list_filter to_array]"
      , "funct main () : {Output} () ="
      , "  sayn (to_array (list_filter {x = sayn x; == 0 (- x 2)} (of_array [1, 2, 3])))"
      ]
    expectOutput
      [ "1"
      , "2"
      , "3"
      , "[2]"
      ] r

  it "Prelude re-exports the types and the unambiguous eliminators" $ do
    r <- run $ T.unlines
      [ "import prelude"
      , "funct main () : {Output} () ="
      , "  sayn (Some 1);"
      , "  sayn None;"
      , "  sayn (is_some (Some 2));"
      , "  sayn (Left 'x');"
      , "  sayn (is_left (Left 'y'));"
      , "  sayn (either {l = 0} {r = r} (Right 7));"
      , "  sayn (compare_int 1 2);"
      , "  sayn (is_lt LT)"
      ]
    expectOutput
      [ "Some 1"
      , "None"
      , "true"
      , "Left x"
      , "true"
      , "7"
      , "LT"
      , "true"
      ] r

  it "Iter takes, drops and folds a finite stream" $ do
    r <- run $ T.unlines
      [ "import iter [of_array to_array take as iter_take drop as iter_drop foldl as iter_foldl]"
      , "funct main () : {Output} () ="
      , "  val it = of_array [1, 2, 3];"
      , "  sayn (to_array (iter_take 2 it));"
      , "  sayn (to_array (iter_take 0 it));"
      , "  sayn (to_array (iter_drop 1 it));"
      , "  sayn (iter_foldl {acc x = + acc x} 0 it)"
      ]
    expectOutput
      [ "[1, 2]"
      , "[]"
      , "[2, 3]"
      , "6"
      ] r

  it "Text works in code points and CRLF-aware lines" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import text ["
      , "  length is_empty append concat split join sub trim upper lower"
      , "  contains replace starts_with ends_with index_of chars of_chars"
      , "  lines words repeat pad_left pad_right compare"
      , "]"
      , "funct main () : {Output} () ="
      , "  sayn (length 'héllo');"
      , "  sayn (is_empty '');"
      , "  sayn (append 'ab' 'cd');"
      , "  sayn (concat ['a', 'b']);"
      , "  sayn (split ',' 'a,b,,c');"
      , "  sayn (join '-' ['a', 'b']);"
      , "  sayn (sub 1 3 'hello');"
      , "  sayn (trim '  x  ');"
      , "  sayn (upper 'aBc');"
      , "  sayn (lower 'aBc');"
      , "  sayn (contains 'ell' 'hello');"
      , "  sayn (replace 'l' 'L' 'hello');"
      , "  sayn (starts_with 'he' 'hello');"
      , "  sayn (ends_with 'lo' 'hello');"
      , "  sayn (index_of 'll' 'hello');"
      , "  sayn (chars 'aé');"
      , "  sayn (of_chars ['x', 'y']);"
      , "  sayn (lines 'a\\r\\nb\\n');"
      , "  sayn (words ' a  b\\tc ');"
      , "  sayn (repeat 3 'ab');"
      , "  sayn (pad_left 5 '.' 'ab');"
      , "  sayn (pad_right 5 '.' 'ab');"
      , "  sayn (compare 'a' 'b')"
      ]
    expectOutput
      [ "5"
      , "true"
      , "abcd"
      , "ab"
      , "[a, b, , c]"
      , "a-b"
      , "ell"
      , "x"
      , "ABC"
      , "abc"
      , "true"
      , "heLLo"
      , "true"
      , "true"
      , "Some 2"
      , "[a, é]"
      , "xy"
      , "[a, b]"
      , "[a, b, c]"
      , "ababab"
      , "...ab"
      , "ab..."
      , "LT"
      ] r

  it "Bytes is a checked [Int] with lexicographic comparison" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import bytes [check is_byte concat slice compare length]"
      , "funct main () : {Output} () ="
      , "  sayn (is_byte 255);"
      , "  sayn (is_byte 256);"
      , "  sayn (length (concat [[1, 2], [3]]));"
      , "  sayn (slice 1 2 [0, 1, 2, 3]);"
      , "  sayn (check [1, 2, 300]);"
      , "  sayn (check [1, 2, 3]);"
      , "  sayn (compare [1, 2] [1, 3])"
      ]
    expectOutput
      [ "true"
      , "false"
      , "3"
      , "[1, 2]"
      , "Left byte at index 2 is not in 0..255"
      , "Right [1, 2, 3]"
      , "LT"
      ] r

  it "Encoding round-trips UTF-8, hex and base64" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import encoding ["
      , "  encode_utf8 decode_utf8 encode_hex decode_hex"
      , "  encode_base64 decode_base64"
      , "  encode_base64url decode_base64url"
      , "]"
      , "funct main () : {Output} () ="
      , "  sayn (encode_utf8 'Aé€😀');"
      , "  sayn (decode_utf8 (encode_utf8 'Aé€😀'));"
      , "  sayn (decode_utf8 [0xC0, 0x80]);"
      , "  sayn (encode_hex [0, 15, 255]);"
      , "  sayn (decode_hex '00ff');"
      , "  sayn (decode_hex 'abc');"
      , "  sayn (encode_base64 [77, 97, 110]);"
      , "  sayn (decode_base64 'TWFu');"
      , "  sayn (decode_base64 'TQ==');"
      , "  sayn (decode_base64 'TQ=');"
      , "  sayn (encode_base64url [251, 255]);"
      , "  sayn (decode_base64url '-_8')"
      ]
    expectOutput
      [ "[65, 195, 169, 226, 130, 172, 240, 159, 152, 128]"
      , "Right Aé€😀"
      , "Left invalid UTF-8 at byte 0"
      , "000fff"
      , "Right [0, 255]"
      , "Left odd number of hex digits at 2"
      , "TWFu"
      , "Right [77, 97, 110]"
      , "Right [77]"
      , "Left base64 padding does not complete a block"
      , "-_8"
      , "Right [251, 255]"
      ] r

  it "Parse is type-directed and offers the concrete helpers" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import parse [parse_text parse_int parse_float parse_boolean parse_or]"
      , "funct main () : {Output; Error} () ="
      , "  sayn (parse_text with [Int] '42');"
      , "  sayn (parse_text with [Boolean] 'true');"
      , "  sayn (parse_int '7');"
      , "  sayn (parse_float '1.5');"
      , "  sayn (parse_boolean 'false');"
      , "  sayn (parse_or with [Int] 9 'xx');"
      , "  sayn (parse_or with [Int] 9 '12')"
      ]
    expectOutput
      [ "42"
      , "true"
      , "7"
      , "1.5"
      , "false"
      , "9"
      , "12"
      ] r

  it "Format builds, pads and fills templates" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @native Conv [show]"
      , "import format ["
      , "  empty text int append concat build"
      , "  pad_left pad_right format printf printfln"
      , "]"
      , "funct main () : {Output; Error} () ="
      , "  sayn (build (append (text 'a') (int 2)));"
      , "  sayn (build (concat [text 'x', int 3]));"
      , "  sayn (build (pad_left 5 '.' (text 'ab')));"
      , "  sayn (build (pad_right 5 '.' (text 'ab')));"
      , "  sayn (format 'x={} y={{}}' [show 1]);"
      , "  sayn (format '{{}}' []);"
      , "  sayn (under Error to (format '{}' []) handle"
      , "        | error e => e"
      , "        | then s => s);"
      , "  sayn (under Error to (format '{}' ['a', 'b']) handle"
      , "        | error e => e"
      , "        | then s => s);"
      , "  sayn (under Error to (format '{' []) handle"
      , "        | error e => e"
      , "        | then s => s);"
      , "  printf 'hi {}\\n' ['bob'];"
      , "  printfln '[{}]' ['x']"
      ]
    expectOutput
      [ "a2"
      , "x3"
      , "...ab"
      , "ab..."
      , "x=1 y={}"
      , "{}"
      , "format: too few arguments at position 0"
      , "format: too many arguments at position 2"
      , "format: lone `{` at position 0"
      , "hi bob"
      , "[x]"
      ] r

  it "Json parses RFC 8259, reports offsets, and its accessors are typed" $ do
    r <- run $ T.unlines
      [ "import json [Json JString JNumber show_json parse_json field index as_int as_float as_string]"
      , "import either [Either Left Right]"
      , ""
      , "funct unwrap (e Either#[String; Json]) : Json ="
      , "  match e to"
      , "  | #Left m => unwrap (parse_json 'null')"
      , "  | #Right v => v"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (show_json (JString 'q\"b\\\\c\\td'));"
      , "  sayn (show_json (JNumber (1.0 `/.` 0.0)));"
      , "  sayn (show_json (unwrap (parse_json '[1, [2, {\"k\": \"v\"}], null]')));"
      , "  sayn (show_json (unwrap (parse_json '\"a\\\\nb\"')));"
      , "  sayn (show_json (unwrap (parse_json '\"a\\\\u0041b\"')));"
      , "  sayn (show_json (unwrap (parse_json '\"a\\\\\"b\"')));"
      , "  sayn (show_json (unwrap (parse_json '\"a\\\\\\\\b\"')));"
      , "  sayn (parse_json '[1,]');"
      , "  sayn (parse_json '{\"a\":1,}');"
      , "  sayn (parse_json '01');"
      , "  sayn (parse_json '');"
      , "  sayn (field 'k' (unwrap (parse_json '{\"k\": 1, \"k\": 2}')));"
      , "  sayn (field 'z' (unwrap (parse_json '{\"k\": 1}')));"
      , "  sayn (index 5 (unwrap (parse_json '[10, 20]')));"
      , "  sayn (as_int (unwrap (parse_json '1.5')));"
      , "  sayn (as_int (unwrap (parse_json '42')));"
      , "  sayn (as_float (unwrap (parse_json '1e2')));"
      , "  sayn (as_string (unwrap (parse_json 'null')));"
      , "  sayn (parse_json '{\"a\": 1} x');"
      , "  sayn (parse_json '\"\\\\uD83D\\\\uDE00\"');"
      , "  sayn (parse_json '\"\\\\uD83D\"')"
      ]
    expectOutput
      [ "\"q\\\"b\\\\c\\td\""
      , "null"
      , "[1,[2,{\"k\":\"v\"}],null]"
      , "\"a\\nb\""
      , "\"aAb\""
      , "\"a\\\"b\""
      , "\"a\\\\b\""
      , "Left at 3: trailing comma in an array"
      , "Left at 7: trailing comma in an object"
      , "Left at 0: invalid number"
      , "Left at 0: unexpected end of input"
      , "Right JNumber 1.0"
      , "Left missing field `z`"
      , "Left index: `5` is out of range"
      , "Left as_int: the number is fractional or not finite"
      , "Right 42"
      , "Right 100.0"
      , "Left as_string: the value is not a string"
      , "Left at 9: trailing characters after the JSON value"
      , "Right JString 😀"
      , "Left at 7: unpaired high surrogate"
      ]
      r

  it "Csv round-trips RFC 4180 records and reports line and column" $ do
    r <- run $ T.unlines
      [ "import csv [parse_csv show_csv]"
      , "import either [Either Left Right]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (parse_csv '');"
      , "  sayn (parse_csv 'a,b\\nc,d');"
      , "  sayn (parse_csv 'a,b\\n');"
      , "  sayn (parse_csv 'a,b\\r\\nc,d\\r\\n');"
      , "  sayn (parse_csv '\"a,b\",\"c\"\"d\"\\n\"x\\ny\",z');"
      , "  sayn (parse_csv '\"abc');"
      , "  sayn (parse_csv 'ab\"c');"
      , "  sayn (parse_csv '\"a\"b');"
      , "  sayn (parse_csv 'a\\tb');"
      , "  sayn (show_csv []);"
      , "  sayn (show_csv [['a', 'b']]);"
      , "  sayn (show_csv [['a,b', 'c\"d', ' e ', 'x\\ny']])"
      ]
    expectOutput
      [ "Right []"
      , "Right [[a, b], [c, d]]"
      , "Right [[a, b]]"
      , "Right [[a, b], [c, d]]"
      , "Right [[a,b, c\"d], [x"
      , "y, z]]"
      , "Left line 1, column 1: unclosed quoted field"
      , "Left line 1, column 3: a quote inside an unquoted field"
      , "Left line 1, column 4: a character after a closing quote"
      , "Left line 1, column 2: a control character"
      , ""
      , "a,b"
      , "\"a,b\",\"c\"\"d\",\" e \",\"x"
      , "y\""
      ]
      r

  it "Regex compiles to a Thompson NFA and matches, finds and replaces" $ do
    r <- run $ T.unlines
      [ "import regex [Regex compile matches full_match find find_all replace as regex_replace]"
      , "import either [Either Left Right]"
      , "import maybe [Maybe Some None]"
      , ""
      , "funct r (p String) : Regex ="
      , "  match (compile p) to"
      , "  | #Left m => r 'x'"
      , "  | #Right x => x"
      , ""
      , "funct show_m (m Maybe#[String]) : String ="
      , "  match m to"
      , "  | #Some s => s"
      , "  | #None => '<none>'"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (matches (r 'a') 'b');"
      , "  sayn (full_match (r 'a') 'a');"
      , "  sayn (full_match (r 'a') 'aa');"
      , "  sayn (matches (r '^a$') 'a');"
      , "  sayn (matches (r '^a$') 'ba');"
      , "  sayn (show_m (find (r 'a+b') 'aab'));"
      , "  sayn (find_all (r '[0-9]+') 'a1b2');"
      , "  sayn (regex_replace (r '[0-9]+') '#' 'a1b2');"
      , "  sayn (full_match (r '(ab|cd)+') 'abcdab');"
      , "  sayn (full_match (r '[^a-c]+') 'xyz');"
      , "  sayn (matches (r 'a.c') 'abc');"
      , "  sayn (matches (r 'a.c') 'a\\nc');"
      , "  sayn (find_all (r 'a*') 'ba');"
      , "  sayn (full_match (r '^(a|b)$') 'a');"
      , "  sayn (full_match (r '^(a|b)$') 'ab');"
      , "  sayn (matches (r 'a\\\\*b') 'a*b');"
      , "  sayn (matches (r '[a-]') '-');"
      , "  sayn (matches (r '[^0-9]') 'x');"
      , "  sayn (full_match (r '') '');"
      , "  sayn (find_all (r '.*') 'ab');"
      , "  sayn (regex_replace (r '') '-' 'ab');"
      , "  sayn (matches (r '(a+)+') 'aaaa');"
      , "  sayn (matches (r '(a*)*') 'aaaa');"
      , "  sayn (matches (r 'a$') 'a');"
      , "  sayn (matches (r '^') 'abc');"
      , "  sayn (compile '(');"
      , "  sayn (compile '*');"
      , "  sayn (compile 'a{2}');"
      , "  sayn (compile '[z-a]')"
      ]
    expectOutput
      [ "false"
      , "true"
      , "false"
      , "true"
      , "false"
      , "aab"
      , "[1, 2]"
      , "a#b#"
      , "true"
      , "true"
      , "true"
      , "false"
      , "[, a, ]"
      , "true"
      , "false"
      , "true"
      , "true"
      , "true"
      , "true"
      , "[ab, ]"
      , "-a-b-"
      , "true"
      , "true"
      , "true"
      , "true"
      , "Left at 1: expected `)`"
      , "Left at 0: nothing to repeat"
      , "Left at 1: counted repetition is not supported"
      , "Left at 3: a range has its lower bound above its upper bound"
      ]
      r

  it "Math wraps the float natives and reports the total order" $ do
    r <- run $ T.unlines
      [ "import math [pi e sqrt cbrt pow log log2 floor ceil round trunc clamp sign]"
      , "import ordering [Ordering LT EQ GT]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (feq (pi ()) 3.141592653589793);"
      , "  sayn (feq (e ()) 2.718281828459045);"
      , "  sayn (sqrt 4.0);"
      , "  sayn (cbrt 27.0);"
      , "  sayn (pow 2.0 10.0);"
      , "  sayn (feq (log (e ())) 1.0);"
      , "  sayn (log2 8.0);"
      , "  sayn (sin 0.0);"
      , "  sayn (cos 0.0);"
      , "  sayn (tan 0.0);"
      , "  sayn (asin 0.0);"
      , "  sayn (acos 1.0);"
      , "  sayn (atan 0.0);"
      , "  sayn (floor 3.7);"
      , "  sayn (ceil 3.2);"
      , "  sayn (round 3.5);"
      , "  sayn (trunc 3.9);"
      , "  sayn (floor (fneg 3.2));"
      , "  sayn (round (fneg 3.5));"
      , "  sayn (trunc (fneg 3.9));"
      , "  sayn (clamp 0.0 10.0 15.0);"
      , "  sayn (clamp 0.0 10.0 (fneg 5.0));"
      , "  sayn (clamp 0.0 10.0 5.0);"
      , "  sayn (sign (fneg 2.0));"
      , "  sayn (sign 0.0);"
      , "  sayn (sign 2.0)"
      ]
    expectOutput
      [ "true"
      , "true"
      , "2.0"
      , "3.0"
      , "1024.0"
      , "true"
      , "3.0"
      , "0.0"
      , "1.0"
      , "0.0"
      , "0.0"
      , "0.0"
      , "0.0"
      , "3"
      , "4"
      , "4"
      , "3"
      , "-4"
      , "-4"
      , "-3"
      , "10.0"
      , "0.0"
      , "5.0"
      , "LT"
      , "EQ"
      , "GT"
      ]
      r

  it "Sort is stable in every variant and sorts negative integers" $ do
    r <- run $ T.unlines
      [ "import sort [sort sort_by insertion_sort_by merge_sort_by timsort_by radix_sort]"
      , "import ordering [Ordering compare_int]"
      , "import list [of_array to_array]"
      , ""
      , "funct cmp_fst (a (Int, String)) (b (Int, String)) : Ordering ="
      , "  compare_int (fst a) (fst b)"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (sort []);"
      , "  sayn (sort [3, neg 1, 2, neg 1, 0]);"
      , "  sayn (sort [0, 10, 9, 100, neg 100, 5]);"
      , "  sayn (radix_sort [12, 2, 21, 1, 0, neg 3, neg 30]);"
      , "  sayn (sort_by compare_int [5, 1, 4, 2, 3]);"
      , "  sayn (to_array (insertion_sort_by compare_int (of_array [5, 1, 4, 2, 3])));"
      , "  sayn (to_array (merge_sort_by compare_int (of_array [5, 1, 4, 2, 3])));"
      , "  sayn (to_array (timsort_by compare_int (of_array [5, 1, 4, 2, 3])));"
      , "  sayn (sort_by cmp_fst [(1, 'a'), (0, 'b'), (1, 'c'), (0, 'd')])"
      ]
    expectOutput
      [ "[]"
      , "[-1, -1, 0, 2, 3]"
      , "[-100, 0, 5, 9, 10, 100]"
      , "[-30, -3, 0, 1, 2, 12, 21]"
      , "[1, 2, 3, 4, 5]"
      , "[1, 2, 3, 4, 5]"
      , "[1, 2, 3, 4, 5]"
      , "[1, 2, 3, 4, 5]"
      , "[(0, b), (0, d), (1, a), (1, c)]"
      ]
      r

  it "Random bounds its results and rejects an empty choice" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @native Numbers [- <= <=. >=. <. >.]"
      , "import @native Conv [==]"
      , "import @native Booleans [&& || not]"
      , "import @native Arrays [alen]"
      , "import @native Strings [slen]"
      , "import @native Error [error]"
      , "import random [random_int random_float random_boolean random_string choose shuffle]"
      , "import sort [sort]"
      , "import either [Either Left Right]"
      , ""
      , "funct in_bounds (x Int) : Boolean = (0 `<=` x) `&&` (x `<=` 3)"
      , ""
      , "funct check_many (k Int) : {Random; Output; Error} () ="
      , "  if k `==` 0 then sayn true"
      , "  else"
      , "    (val x = random_int 0 3;"
      , "     if in_bounds x then check_many (k `-` 1) else sayn false)"
      , ""
      , "funct check_float (k Int) (ok Boolean) : {Random} Boolean ="
      , "  if k `==` 0 then ok"
      , "  else"
      , "    (val x = random_float ();"
      , "     check_float (k `-` 1) (ok `&&` (0.0 `<=.` x) `&&` (x `<=.` 1.0)))"
      , ""
      , "funct no_ints () : [Int] = []"
      , ""
      , "funct main () : {Output; Random; Error} () ="
      , "  sayn (random_int 5 5);"
      , "  sayn (random_int 7 7);"
      , "  check_many 50;"
      , "  sayn (check_float 50 true);"
      , "  sayn (alen (shuffle [1, 2, 3, 4, 5, 6]));"
      , "  sayn (sort (shuffle [1, 2, 3, 4, 5, 6]));"
      , "  sayn (slen (random_string 12));"
      , "  sayn (slen (random_string 0));"
      , "  sayn (choose [42]);"
      , "  val b = random_boolean ();"
      , "  sayn (b `||` not b);"
      , "  sayn (under Error to (match choose (no_ints ()) to | x => Right x) handle"
      , "        | error e => Left e"
      , "        | then v => v);"
      , "  sayn (under Error to (match random_int 5 1 to | x => Right x) handle"
      , "        | error e => Left e"
      , "        | then v => v)"
      ]
    expectOutput
      [ "5"
      , "7"
      , "true"
      , "true"
      , "6"
      , "[1, 2, 3, 4, 5, 6]"
      , "12"
      , "0"
      , "42"
      , "true"
      , "Left choose: the array is empty"
      , "Left random_int: the lower bound is greater than the upper bound"
      ]
      r
  it "finds the stdlib without `app/stdlib` on disk" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $ do
      r <- runSource "main.marr" "" (withModuleHeader $ T.unlines
        [ "import ordering [compare_int]"
        , "import map [of_array to_array]"
        , "funct main () : {Output} () ="
        , "  sayn (to_array (of_array compare_int [(1, 'a')]))"
        ])
      expectOutput ["[(1, a)]"] r

  it "embeds every stdlib source that is on disk" $ do
    names <- listDirectory "app/stdlib"
    onDisk <- forM [ n | n <- names, takeExtension n == ".marr" ] $ \n -> do
      let path = "app/stdlib" </> n
      raw <- BS.readFile path
      pure (path, TE.decodeUtf8 raw)
    Map.toList StdlibSources.sources `shouldMatchList` onDisk

-- | Compare the printed lines, ignoring the interpreter's event report.
--
--   'ExamplesSpec' turns the event check on for the whole test process; the
--   standard-library programs do not mutate anything, but the interpreter
--   still prints the report at the end of a run.
expectOutput :: [String] -> Either String String -> Expectation
expectOutput expected result = case result of
  Left err -> expectationFailure $ "program failed: " ++ err
  Right out -> filter (not . isReport) (lines out) `shouldBe` expected
  where
    isReport line = "EVENTS:" `T.isPrefixOf` T.pack line

-- | A fresh directory that is removed when the action ends.
withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "marran-stdlib-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removeDirectoryRecursive path
