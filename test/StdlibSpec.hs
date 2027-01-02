{-# LANGUAGE OverloadedStrings #-}

-- | The standard-library modules of @packages\/std.*\/src@.
--
--   Every module is a program-level test: the source imports the module by
--   name, calls the public functions and prints the result.  The loader finds
--   the built-in packages through its embedded set, exactly as a user program
--   does, so the test also checks that the modules import each other cleanly.
module StdlibSpec (stdlibSpec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.List (isInfixOf)
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  , withCurrentDirectory
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), normalise, takeExtension)
import System.IO
  ( BufferMode(LineBuffering)
  , SeekMode(AbsoluteSeek)
  , hClose
  , hFlush
  , hSeek
  , hSetBuffering
  , openTempFile
  , stderr
  )
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import Test.Hspec

import Platform (skipOnWindows)
import qualified StdlibSources
import Strict (runSource, runSourceOnce, runSourceWithInput)
import Suite (withModuleHeader)

stdlibSpec :: Spec
stdlibSpec = describe "standard library" $ do
  let run src = runSource "test/StdlibSpec.marr" "" (withModuleHeader src)
      -- The loopback tests own a one-shot server, so the program runs once.
      runOne src = runSourceOnce "test/StdlibSpec.marr" "" (withModuleHeader src)

  it "Map stores its comparator and lets the second map win in `union`" $ do
    r <- run $ T.unlines
      [ "import ordering [compare_int]"
      , "import map ["
      , "  of_array to_array insert lookup union"
      , "  filter as filter_map show as map_show equal as map_equal"
      , "  is_empty as map_is_empty"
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
      , "  sayn (map_equal m (of_array compare_int [(1, 'a'), (2, 'b'), (3, 'c')]));"
      , "  sayn (map_is_empty m);"
      , "  sayn (map_is_empty (of_array compare_int []))"
      ]
    expectOutput
      [ "[(1, a), (2, b), (3, c)]"
      , "[(1, a), (2, B), (3, c)]"
      , "Some b"
      , "[(2, R), (5, E), (6, F)]"
      , "[(2, b)]"
      , "[(1, a), (2, b), (3, c)]"
      , "true"
      , "false"
      , "true"
      ] r

  it "Set reads the comparator of the container and keeps `a@cmp`" $ do
    r <- run $ T.unlines
      [ "import ordering [Ordering compare_int]"
      , "import set ["
      , "  of_array to_array insert intersection difference subset"
      , "  show as set_show is_empty as set_is_empty"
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
      , "  sayn (set_show s);"
      , "  sayn (set_is_empty s);"
      , "  sayn (set_is_empty (of_array compare_int []))"
      ]
    expectOutput
      [ "[1, 2, 3]"
      , "[3, 2, 1]"
      , "[1, 2, 3]"
      , "[]"
      , "true"
      , "[0, 1, 2, 3]"
      , "[1, 2, 3]"
      , "false"
      , "true"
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

  it "List finds indices and Array reports emptiness" $ do
    r <- run $ T.unlines
      [ "import list ["
      , "  of_array to_array find_index as list_find_index"
      , "  index_of as list_index_of is_empty as list_is_empty"
      , "]"
      , "import array [is_empty as array_is_empty]"
      , "funct main () : {Output} () ="
      , "  val l = of_array [10, 20, 30];"
      , "  sayn (list_find_index {x = x `==` 20} l);"
      , "  sayn (list_index_of 30 l);"
      , "  sayn (list_index_of 40 l);"
      , "  sayn (list_is_empty l);"
      , "  sayn (list_is_empty (of_array []));"
      , "  sayn (array_is_empty []);"
      , "  sayn (array_is_empty [1])"
      ]
    expectOutput
      [ "Some 1"
      , "Some 2"
      , "None"
      , "false"
      , "true"
      , "true"
      , "false"
      ] r

  it "collection constructors share `init` cells, build `make` values and keep `iter` lazy" $ do
    r <- run $ T.unlines
      [ "import array [init as array_init make as array_make at as array_at]"
      , "import list [to_array as list_to_array init as list_init make as list_make]"
      , "import iter ["
      , "  Iter take as iter_take to_array as iter_to_array"
      , "  init as iter_init make as iter_make"
      , "]"
      , "funct eff (n Int) : {Output} Int = (sayn n; n)"
      , "funct tag (it Iter#[Int]) : {Output} () ="
      , "  match it to"
      , "    | #Done => sayn 'done'"
      , "    | #Yield _ _ => sayn 'yield'"
      , "funct main () : {Output; Error; Read; Rebind; Var; Cell} () ="
      , "  sayn (array_init 3 7);"
      , "  sayn (array_make 4 {i = i});"
      , "  sayn (array_init 0 (eff 90));"
      , "  sayn (array_make (0 `-` 1) {i = eff i});"
      , "  sayn (list_to_array (list_init 2 8));"
      , "  sayn (list_to_array (list_make 3 {i = i `*` 2}));"
      , "  sayn (array_make 3 {i = eff i});"
      , "  tag (iter_make 2 {i = eff i});"
      , "  tag (iter_init 2 (eff 99));"
      , "  sayn (iter_to_array (iter_take 2 (iter_make 5 {i = eff (+ 10 i)})));"
      , "  sayn (iter_to_array (iter_init 2 (eff 77)));"
      , "  (val r = #{var n = 0};"
      , "   val a = array_init 3 r;"
      , "   val a0 = array_at a 0;"
      , "   a0@n := 5;"
      , "   sayn (array_at a 2)@n;"
      , "   val b = array_make 2 {i = #{var n = i}};"
      , "   val b0 = array_at b 0;"
      , "   b0@n := 9;"
      , "   sayn (array_at b 0)@n;"
      , "   sayn (array_at b 1)@n;"
      , "   val rs = #{var n = 0};"
      , "   val ys = list_to_array (list_init 2 rs);"
      , "   val y0 = array_at ys 0;"
      , "   y0@n := 4;"
      , "   sayn (array_at ys 1)@n)"
      ]
    expectOutput
      [ "[7, 7, 7]"
      , "[0, 1, 2, 3]"
      , "[]"
      , "[]"
      , "[8, 8]"
      , "[0, 2, 4]"
      , "0"
      , "1"
      , "2"
      , "[0, 1, 2]"
      , "yield"
      , "yield"
      , "10"
      , "11"
      , "[10, 11]"
      , "77"
      , "[77, 77]"
      , "5"
      , "9"
      , "1"
      , "4"
      ] r

  it "Array re-exports the range functions with their catchable Error" $ do
    r <- run $ T.unlines
      [ "import array [range as array_range range. as array_range_f]"
      , "funct bad () : {Error} [Int] = array_range 0 0 3"
      , "funct main () : {Output; Error} () ="
      , "  sayn (array_range 0 1 3);"
      , "  sayn (array_range_f 0.0 0.5 1.0);"
      , "  sayn (try bad {m = []});"
      , "  sayn (under Error to (array_range 0 0 3) handle"
      , "    | error m => []"
      , "    | then xs => xs)"
      ]
    expectOutput
      [ "[0, 1, 2, 3]"
      , "[0.0, 0.5, 1.0]"
      , "[]"
      , "[]"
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
      [ "import prelude [_]"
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
      [ "import @native Numbers [+ <]"
      , "import iter ["
      , "  of_array to_array take as iter_take drop as iter_drop"
      , "  foldl as iter_foldl iterate cycle enumerate enumerate_from"
      , "  take_while drop_while chain"
      , "]"
      , "funct main () : {Output} () ="
      , "  val it = of_array [1, 2, 3];"
      , "  sayn (to_array (iter_take 2 it));"
      , "  sayn (to_array (iter_take 0 it));"
      , "  sayn (to_array (iter_drop 1 it));"
      , "  sayn (iter_foldl {acc x = acc `+` x} 0 it);"
      , "  sayn (to_array (iter_take 4 (iterate {x = x `+` 1} 1)));"
      , "  sayn (to_array (iter_take 5 (cycle (of_array [1, 2]))));"
      , "  sayn (to_array (cycle (of_array [])));"
      , "  sayn (to_array (enumerate (of_array [10, 20])));"
      , "  sayn (to_array (enumerate_from 5 (of_array [10])));"
      , "  sayn (to_array (take_while {x = x `<` 3} (of_array [1, 2, 3, 1])));"
      , "  sayn (to_array (drop_while {x = x `<` 3} (of_array [1, 2, 3, 1])));"
      , "  sayn (to_array (chain (of_array [1, 2]) (of_array [3])))"
      ]
    expectOutput
      [ "[1, 2]"
      , "[]"
      , "[2, 3]"
      , "6"
      , "[1, 2, 3, 4]"
      , "[1, 2, 1, 2, 1]"
      , "[]"
      , "[(0, 10), (1, 20)]"
      , "[(5, 10)]"
      , "[1, 2]"
      , "[3, 1]"
      , "[1, 2, 3]"
      ] r

  it "Text works in code points and CRLF-aware lines" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import text ["
      , "  length is_empty append concat split join sub trim upper lower"
      , "  contains replace starts_with ends_with index_of chars"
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
      , "[a, b]"
      , "[a, b, c]"
      , "ababab"
      , "...ab"
      , "ab..."
      , "LT"
      ] r

  it "Bytes is an opaque checked byte string with lexicographic comparison" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @native Numbers [neg]"
      , "import @native Conv [===]"
      , "import @native Error [try]"
      , "import bytes [Bytes check is_byte concat slice compare ends_with length empty at to_array]"
      , "import either [Either Left Right]"
      , "funct bytes (xs [Int]) : Bytes ="
      , "  match check xs to"
      , "  | #Right b => b"
      , "  | #Left e => empty"
      , "funct read_at (bs Bytes) (i Int) : Either#[String; Int] ="
      , "  try {match at bs i to | n => Right n} Left"
      , "funct main () : {Output} () ="
      , "  sayn (is_byte 255);"
      , "  sayn (is_byte 256);"
      , "  sayn (length (concat [bytes [1, 2], bytes [3]]));"
      , "  sayn (slice 1 2 (bytes [0, 1, 2, 3]));"
      , "  sayn (slice (neg 1) 4 (bytes [0, 1, 2, 3]));"
      , "  sayn (slice 2 99 (bytes [0, 1, 2, 3]));"
      , "  sayn (read_at (bytes [10, 20]) 1);"
      , "  sayn (read_at (bytes [10, 20]) 5);"
      , "  sayn (to_array (bytes [9, 8]));"
      , "  sayn (check [1, 2, 300]);"
      , "  sayn (check [1, 2, 3]);"
      , "  sayn (compare (bytes [1, 2]) (bytes [1, 3]));"
      , "  sayn (ends_with (bytes [2, 3]) (bytes [1, 2, 3]));"
      , "  sayn (ends_with (bytes [1, 2]) (bytes [1, 2, 3]));"
      , "  sayn (ends_with (bytes []) (bytes [1]));"
      , "  sayn (bytes [1, 2] `===` bytes [1, 2]);"
      , "  val b = bytes [1, 2];"
      , "  sayn (b `===` b)"
      ]
    expectOutput
      [ "true"
      , "false"
      , "3"
      , "[0x01, 0x02]"
      , "[0x00, 0x01, 0x02, 0x03]"
      , "[0x02, 0x03]"
      , "Right 20"
      , "Left `at`: index 5 is out of range for a byte string of 2 bytes"
      , "[9, 8]"
      , "Left byte at index 2 is not in 0..255"
      , "Right [0x01, 0x02, 0x03]"
      , "LT"
      , "true"
      , "false"
      , "true"
      , "false"
      , "true"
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
      , "import bytes [of_array]"
      , "funct main () : {Output; Error} () ="
      , "  sayn (encode_utf8 'Aé€😀');"
      , "  sayn (decode_utf8 (encode_utf8 'Aé€😀'));"
      , "  sayn (decode_utf8 (of_array [0xC0, 0x80]));"
      , "  sayn (encode_hex (of_array [0, 15, 255]));"
      , "  sayn (decode_hex '00ff');"
      , "  sayn (decode_hex 'abc');"
      , "  sayn (encode_base64 (of_array [77, 97, 110]));"
      , "  sayn (decode_base64 'TWFu');"
      , "  sayn (decode_base64 'TQ==');"
      , "  sayn (decode_base64 'TQ=');"
      , "  sayn (encode_base64url (of_array [251, 255]));"
      , "  sayn (decode_base64url '-_8')"
      ]
    expectOutput
      [ "[0x41, 0xc3, 0xa9, 0xe2, 0x82, 0xac, 0xf0, 0x9f, 0x98, 0x80]"
      , "Right Aé€😀"
      , "Left invalid UTF-8 at byte 0"
      , "000fff"
      , "Right [0x00, 0xff]"
      , "Left odd number of hex digits at 2"
      , "TWFu"
      , "Right [0x4d, 0x61, 0x6e]"
      , "Right [0x4d]"
      , "Left base64 padding does not complete a block"
      , "-_8"
      , "Right [0xfb, 0xff]"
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

  it "Parse reads the canonical form of a byte string" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @native Error [try]"
      , "import either [Either Left Right]"
      , "import bytes [Bytes]"
      , "import parse [parse_text]"
      , "funct attempt (s String) : Either#[String; Bytes] ="
      , "  try {match parse_text with [Bytes] s to | b => Right b} Left"
      , "funct main () : {Output} () ="
      , "  sayn (attempt '[0x00, 0x0a, 0xff]');"
      , "  sayn (attempt '[]');"
      , "  sayn (attempt '[0, 10, 255]');"
      , "  sayn (attempt '[0x0, 0xa]');"
      , "  sayn (attempt '[0x100]')"
      ]
    expectOutput
      [ "Right [0x00, 0x0a, 0xff]"
      , "Right []"
      , "Left `parse`: expected a two-digit lowercase hex byte such as `0x0a`"
      , "Left `parse`: expected a two-digit lowercase hex byte such as `0x0a`"
      , "Left `parse`: expected `,` or `]` after a byte"
      ] r

  it "Format builds, pads and fills templates" $ do
    r <- run $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @native Conv [show]"
      , "import @native Numbers [/. -.]"
      , "import format ["
      , "  empty text int float fixed append concat build"
      , "  pad_left pad_right format sayf sayfn"
      , "]"
      , "funct main () : {Output; Error} () ="
      , "  sayn (build (append (text 'a') (int 2)));"
      , "  sayn (build (append empty (text 'e')));"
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
      , "  sayn (build (fixed 2 3.14159));"
      , "  sayn (build (fixed 2 3.145));"
      , "  sayn (build (fixed 2 (-3.145)));"
      , "  sayn (build (fixed 0 3.5));"
      , "  sayn (build (fixed 3 1.2));"
      , "  sayn (build (fixed 2 (1.0 `/.` 0.0)));"
      , "  sayn (build (fixed 2 (0.0 `/.` 0.0)));"
      , "  sayn (build (fixed 2 (0.0 `-.` 1.5)));"
      , "  sayf 'hi {}\\n' ['bob'];"
      , "  sayfn '[{}]' ['x']"
      ]
    expectOutput
      [ "a2"
      , "e"
      , "x3"
      , "...ab"
      , "ab..."
      , "x=1 y={}"
      , "{}"
      , "format: too few arguments at position 0"
      , "format: too many arguments at position 2"
      , "format: lone `{` at position 0"
      , "3.14"
      , "3.15"
      , "-3.15"
      , "4"
      , "1.200"
      , "Infinity"
      , "NaN"
      , "-1.50"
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
      , "  sayn (matches (r 'b') 'ab');"
      , "  sayn (matches (r '^b') 'ab');"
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
      , "  sayn (matches (r 'a{2}') 'aa');"
      , "  sayn (matches (r 'a{2}') 'a');"
      , "  sayn (matches (r 'a{2,3}') 'aaa');"
      , "  sayn (matches (r 'a{2,}') 'aaaa');"
      , "  sayn (matches (r '\\d+') '123');"
      , "  sayn (matches (r '\\w+') 'ab_1');"
      , "  sayn (matches (r '\\s') ' ');"
      , "  sayn (compile 'a{1001}');"
      , "  sayn (compile 'a{3,2}');"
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
      , "true"
      , "false"
      , "true"
      , "true"
      , "true"
      , "true"
      , "true"
      , "Left at 2: counted repetition exceeds 1000"
      , "Left at 4: the upper count is below the lower count"
      , "Left at 3: a range has its lower bound above its upper bound"
      ]
      r

  it "Math wraps the float natives and reports the total order" $ do
    r <- run $ T.unlines
      [ "import math [pi e sqrt cbrt pow log log2 floor ceil round trunc clamp sign]"
      , "import ordering [Ordering LT EQ GT]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (== pi 3.141592653589793);"
      , "  sayn (== e 2.718281828459045);"
      , "  sayn (sqrt 4.0);"
      , "  sayn (cbrt 27.0);"
      , "  sayn (pow 2.0 10.0);"
      , "  sayn (== (log e) 1.0);"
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
      , "  sayn (floor (neg. 3.2));"
      , "  sayn (round (neg. 3.5));"
      , "  sayn (trunc (neg. 3.9));"
      , "  sayn (clamp 0.0 10.0 15.0);"
      , "  sayn (clamp 0.0 10.0 (neg. 5.0));"
      , "  sayn (clamp 0.0 10.0 5.0);"
      , "  sayn (sign (neg. 2.0));"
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
      , "import @native Arrays [length]"
      , "import @native Strings [length as string_length]"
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
      , "  sayn (length (shuffle [1, 2, 3, 4, 5, 6]));"
      , "  sayn (sort (shuffle [1, 2, 3, 4, 5, 6]));"
      , "  sayn (string_length (random_string 12));"
      , "  sayn (string_length (random_string 0));"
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
  it "Io reads lines, typed values and the rest of standard input" $ do
    r <- runSourceWithInput "test/StdlibSpec.marr" "one\ntwo\n3\n4.5\ntrue\nrest" $ T.unlines
      [ "import io [read_line read_line_opt read_int read_float read_boolean read_all as io_read_all]"
      , "funct main () : {Input; Output} () ="
      , "  sayn (read_line ());"
      , "  sayn (read_line_opt ());"
      , "  sayn (read_int ());"
      , "  sayn (read_float ());"
      , "  sayn (read_boolean ());"
      , "  sayn (io_read_all ())"
      ]
    expectOutput
      [ "one"
      , "Some two"
      , "3"
      , "4.5"
      , "true"
      , "rest"
      ] r

  it "Io.read_lines keeps the input order and stops at EOF" $ do
    r <- runSourceWithInput "test/StdlibSpec.marr" "a\nb\nc\n" $ T.unlines
      [ "import io [read_lines read_line_opt]"
      , "funct main () : {Input; Output} () ="
      , "  sayn (read_lines ());"
      , "  sayn (read_line_opt ())"
      ]
    expectOutput ["[a, b, c]", "None"] r

  it "Io writes standard error without touching standard output" $ do
    (r, err) <- runSourceCapturingStderr "" $ T.unlines
      [ "import io [esay as io_esay esayn as io_esayn]"
      , "funct main () : {Output} () ="
      , "  sayn 'out';"
      , "  io_esay 'err';"
      , "  io_esayn 'line'"
      ]
    expectOutput ["out"] r
    err `shouldBe` "errline\n"

  it "File wraps the native file operations as Either" $
    withTempDir $ \dir -> do
      r <- run $ T.unlines
        [ "import file ["
        , "  read_text write_text append_text"
        , "  read_bytes as file_read_bytes write_bytes as file_write_bytes"
        , "  append_bytes as file_append_bytes"
        , "  read_lines as file_read_lines write_lines"
        , "  exists delete rename copy list"
        , "  make_directory as file_make_directory"
        , "  make_directory_all as file_make_directory_all"
        , "  remove_directory as file_remove_directory"
        , "  size modified_ms"
        , "]"
        , "import either [Either Left Right]"
        , "import bytes [of_array]"
        , "funct main () : {Output; File; Error} () ="
        , T.pack ("  val dir = '" ++ dir ++ "';")
        , "  val a = dir `++` '/a.txt';"
        , "  val b = dir `++` '/b.txt';"
        , "  val c = dir `++` '/c.bin';"
        , "  sayn (file_make_directory_all dir);"
        , "  sayn (match file_make_directory dir to | #Left _ => 'Left' | #Right _ => 'Right');"
        , "  sayn (write_text a 'hello');"
        , "  sayn (copy a (dir `++` '/d.txt'));"
        , "  sayn (read_text (dir `++` '/d.txt'));"
        , "  sayn (delete (dir `++` '/d.txt'));"
        , "  sayn (append_text a ' world');"
        , "  sayn (read_text a);"
        , "  sayn (size a);"
        , "  sayn (exists a);"
        , "  sayn (write_lines a ['one', 'two']);"
        , "  sayn (file_read_lines a);"
        , "  sayn (match read_text (dir `++` '/missing') to"
        , "        | #Left _ => 'Left' | #Right _ => 'Right');"
        , "  sayn (file_write_bytes c (of_array [104, 105]));"
        , "  sayn (file_read_bytes c);"
        , "  sayn (file_append_bytes c (of_array [33]));"
        , "  sayn (file_read_bytes c);"
        , "  sayn (rename a b);"
        , "  sayn (exists a);"
        , "  sayn (match list dir to | #Right xs => array_length xs | #Left _ => 0);"
        , "  sayn (match modified_ms b to | #Right n => n `>` 0 | #Left _ => false);"
        , "  sayn (delete b);"
        , "  sayn (delete c);"
        , "  sayn (file_remove_directory dir);"
        , "  sayn (file_make_directory dir);"
        , "  sayn (file_remove_directory dir)"
        ]
      expectOutput
        [ "Right ()"
        , "Left"
        , "Right ()"
        , "Right ()"
        , "Right hello"
        , "Right ()"
        , "Right ()"
        , "Right hello world"
        , "Right 11"
        , "true"
        , "Right ()"
        , "Right [one, two]"
        , "Left"
        , "Right ()"
        , "Right [0x68, 0x69]"
        , "Right ()"
        , "Right [0x68, 0x69, 0x21]"
        , "Right ()"
        , "false"
        , "2"
        , "true"
        , "Right ()"
        , "Right ()"
        , "Right ()"
        , "Right ()"
        , "Right ()"
        ] r

  it "File tells a file from a directory and walks the tree" $
    withTempDir $ \dir -> do
      r <- run $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import @native Strings [++]"
        , "import @native Arrays [length]"
        , "import either [Either Left Right]"
        , "import file [write_text make_directory_all as file_make_directory_all is_file is_dir walk]"
        , "funct main () : {Output; File} () ="
        , T.pack ("  val dir = '" ++ dir ++ "';")
        , "  sayn (file_make_directory_all (dir `++` '/a/b'));"
        , "  sayn (write_text (dir `++` '/top.txt') 'top');"
        , "  sayn (write_text (dir `++` '/a/b/deep.txt') 'deep');"
        , "  sayn (is_file (dir `++` '/top.txt'));"
        , "  sayn (is_dir (dir `++` '/a'));"
        , "  sayn (is_file dir);"
        , "  match walk dir to"
        , "  | #Right xs => sayn (length xs)"
        , "  | #Left e => sayn e"
        ]
      expectOutput
        [ "Right ()"
        , "Right ()"
        , "Right ()"
        , "true"
        , "true"
        , "false"
        , "2"
        ] r

  it "Path is the lexical POSIX subset the design fixes" $ do
    r <- run $ T.unlines
      [ "import path ["
      , "  separator join as path_join join_all split as path_split normalize"
      , "  basename dirname extension stem is_absolute is_relative"
      , "]"
      , "funct main () : {Output} () ="
      , "  sayn separator;"
      , "  sayn (path_join 'a' 'b');"
      , "  sayn (path_join 'a/' '/b');"
      , "  sayn (path_join '/a' '/b');"
      , "  sayn (path_join '' 'b');"
      , "  sayn (path_join 'a' '');"
      , "  sayn (join_all ['a', 'b', 'c']);"
      , "  sayn (path_split '/a//b/c/');"
      , "  sayn (normalize '/a/./b/../c/');"
      , "  sayn (normalize 'a/../../b');"
      , "  sayn (normalize '');"
      , "  sayn (normalize '/');"
      , "  sayn (basename '/');"
      , "  sayn (basename '/a/b/');"
      , "  sayn (dirname '/');"
      , "  sayn (dirname 'a');"
      , "  sayn (dirname '/a/b');"
      , "  sayn (extension 'a.tar.gz');"
      , "  sayn (extension '.bashrc');"
      , "  sayn (stem 'a.tar.gz');"
      , "  sayn (is_absolute '/a');"
      , "  sayn (is_relative 'a')"
      ]
    expectOutput
      [ "/"
      , "a/b"
      , "/b"
      , "/b"
      , "b"
      , "a"
      , "a/b/c"
      , "[a, b, c]"
      , "/a/c"
      , "../b"
      , "."
      , "/"
      , "/"
      , "b"
      , "/"
      , "."
      , "/a"
      , ".gz"
      , ""
      , "a.tar"
      , "true"
      , "true"
      ] r

  it "Args parses flags, options and positionals over a list of strings" $ do
    r <- run $ T.unlines
      [ "import args [parse as args_parse has_flag option positional]"
      , "import either [Either Left Right]"
      , "funct main () : {Output} () ="
      , "  val spec = #{val flags = ['verbose']; val options = ['output']};"
      , "  val p = (match args_parse spec ['--verbose', '--output', 'x', 'in', '--', '--raw'] to"
      , "    | #Right p => p"
      , "    | #Left _ => #{val flags = []; val options = []; val positional = []});"
      , "  sayn (p@flags);"
      , "  sayn (p@options);"
      , "  sayn (p@positional);"
      , "  sayn (has_flag 'verbose' p);"
      , "  sayn (option 'output' p);"
      , "  val q = (match args_parse spec ['--output=y', 'z'] to"
      , "    | #Right q => q"
      , "    | #Left _ => #{val flags = []; val options = []; val positional = []});"
      , "  sayn (option 'output' q);"
      , "  sayn (positional q);"
      , "  sayn (match args_parse spec ['--bad'] to | #Left _ => 'Left' | #Right _ => 'Right');"
      , "  sayn (match args_parse spec ['-x'] to | #Left _ => 'Left' | #Right _ => 'Right');"
      , "  sayn (match args_parse spec ['--output'] to | #Left _ => 'Left' | #Right _ => 'Right');"
      , "  sayn (match args_parse #{val flags = ['dup']; val options = ['dup']} [] to"
      , "        | #Left _ => 'Left' | #Right _ => 'Right');"
      , "  val late = (match args_parse spec ['--output', 'a', '--output=b'] to"
      , "    | #Right late => late"
      , "    | #Left _ => #{val flags = []; val options = []; val positional = []});"
      , "  sayn (option 'output' late)"
      ]
    expectOutput
      [ "[verbose]"
      , "[(output, x)]"
      , "[in, --raw]"
      , "true"
      , "Some x"
      , "Some y"
      , "[z]"
      , "Left"
      , "Left"
      , "Left"
      , "Left"
      , "Some b"
      ] r

  it "Env reads, writes, removes and lists the process environment" $ do
    r <- run (T.unlines
      [ "import env [get get_or set unset has names]"
      , "funct main () : {Output; Env} () ="
      , "  unset 'MARRAN_STDLIB_ENV';"
      , "  sayn (get 'MARRAN_STDLIB_ENV');"
      , "  sayn (has 'MARRAN_STDLIB_ENV');"
      , "  sayn (set 'MARRAN_STDLIB_ENV' 'value');"
      , "  sayn (get 'MARRAN_STDLIB_ENV');"
      , "  sayn (get_or 'MARRAN_STDLIB_ENV' 'fallback');"
      , "  sayn (get_or 'MARRAN_STDLIB_MISSING' 'fallback');"
      , "  sayn (has 'MARRAN_STDLIB_ENV');"
      , "  sayn (unset 'MARRAN_STDLIB_ENV');"
      , "  sayn (has 'MARRAN_STDLIB_ENV');"
      , "  sayn (array_length (names ()) `>` 0)"
      ]) `finally` unsetEnv "MARRAN_STDLIB_ENV"
    expectOutput
      [ "None"
      , "false"
      , "()"
      , "Some value"
      , "value"
      , "fallback"
      , "true"
      , "()"
      , "false"
      , "true"
      ] r

  it "Process runs without a shell, captures both streams and checks codes" $
    skipOnWindows "the fixture runs `sh`, which Windows does not have" $ do
    r <- run $ T.unlines
      [ "import process [Result run run_in check]"
      , "import either [Either Left Right]"
      , "funct main () : {Output; Process} () ="
      , "  val ok = (match run 'sh' ['-c', 'printf hi'] to"
      , "    | #Right r => r"
      , "    | #Left e => #{val code = 0 `-` 1; val stdout = e; val stderr = ''});"
      , "  sayn (ok@code);"
      , "  sayn (ok@stdout);"
      , "  sayn (match check ok to | #Right _ => 'Right' | #Left e => e);"
      , "  val both = (match run 'sh' ['-c', 'printf out; printf err >&2'] to"
      , "    | #Right r => r"
      , "    | #Left e => #{val code = 0 `-` 1; val stdout = e; val stderr = ''});"
      , "  sayn (both@stdout);"
      , "  sayn (both@stderr);"
      , "  val here = (match run_in '/tmp' 'sh' ['-c', 'test \"$PWD\" = /tmp && printf ok'] to"
      , "    | #Right r => r"
      , "    | #Left e => #{val code = 0 `-` 1; val stdout = e; val stderr = ''});"
      , "  sayn (here@stdout);"
      , "  val failed = (match run 'sh' ['-c', 'exit 3'] to"
      , "    | #Right r => r"
      , "    | #Left e => #{val code = 0 `-` 1; val stdout = e; val stderr = ''});"
      , "  sayn (failed@code);"
      , "  sayn (match check failed to | #Left e => e | #Right _ => 'Right');"
      , "  sayn (match run 'no-such-command-marran' [] to"
      , "        | #Left _ => 'Left' | #Right _ => 'Right')"
      ]
    expectOutput
      [ "0"
      , "hi"
      , "Right"
      , "out"
      , "err"
      , "ok"
      , "3"
      , "command failed with code 3"
      , "Left"
      ] r

  it "Time converts civil dates and reads the three clocks" $ do
    r <- run $ T.unlines
      [ "import time ["
      , "  Date Clock DateTime of_unix_ms to_unix_ms to_iso8601 to_rfc3339"
      , "  validate validate_date validate_clock is_leap days_in_month"
      , "  parse_iso8601 parse_rfc3339"
      , "  now cpu_ms monotonic_ms unix_ms sleep_ms"
      , "]"
      , "import either [Either Left Right]"
      , "funct mk_date (y Int) (m Int) (d Int) : Date ="
      , "  #{val year = y; val month = m; val day = d}"
      , "funct mk_clock (h Int) (mi Int) (s Int) (ms Int) : Clock ="
      , "  #{val hour = h; val minute = mi; val second = s; val millisecond = ms}"
      , "funct with_offset (dt DateTime) (offset Int) : DateTime ="
      , "  #{val date = dt@date; val clock = dt@clock; val offset_minutes = offset}"
      , "funct mk_dt (y Int) (m Int) (d Int) (h Int) (mi Int) (s Int) (ms Int) (o Int) : DateTime ="
      , "  #{val date = mk_date y m d; val clock = mk_clock h mi s ms; val offset_minutes = o}"
      , "funct bad_date () : DateTime ="
      , "  #{val date = mk_date 2020 13 1;"
      , "    val clock = mk_clock 0 0 0 0;"
      , "    val offset_minutes = 0}"
      , "funct main () : {Output; Time} () ="
      , "  sayn (to_iso8601 (of_unix_ms 0));"
      , "  sayn (to_rfc3339 (of_unix_ms 0));"
      , "  sayn (to_iso8601 (of_unix_ms 1700000000123));"
      , "  sayn (to_unix_ms (of_unix_ms 1700000000123));"
      , "  sayn (to_iso8601 (of_unix_ms (0 `-` 1)));"
      , "  sayn (to_unix_ms (of_unix_ms (0 `-` 86400000)));"
      , "  sayn (to_rfc3339 (with_offset (of_unix_ms 0) 90));"
      , "  sayn (to_rfc3339 (with_offset (of_unix_ms 0) (0 `-` 90)));"
      , "  sayn (to_unix_ms (with_offset (of_unix_ms 0) 90));"
      , "  sayn (match parse_iso8601 (to_iso8601 (of_unix_ms 1700000000123)) to | #Right dt => to_iso8601 dt | #Left e => e);"
      , "  sayn (match parse_rfc3339 (to_rfc3339 (with_offset (of_unix_ms 0) 90)) to | #Right dt => to_rfc3339 dt | #Left e => e);"
      , "  sayn (match parse_iso8601 (to_iso8601 (mk_dt (0 `-` 1) 1 2 3 4 5 6 0)) to | #Right dt => to_iso8601 dt | #Left e => e);"
      , "  sayn (match parse_iso8601 '2020-13-01T00:00:00.000' to | #Right dt => to_iso8601 dt | #Left e => e);"
      , "  sayn (match parse_iso8601 '2020-01-01T00:00:00.000Z' to | #Right dt => to_iso8601 dt | #Left e => e);"
      , "  sayn (match parse_rfc3339 '2020-01-01T00:00:00.000' to | #Right dt => to_iso8601 dt | #Left e => e);"
      , "  sayn (days_in_month 2024 2);"
      , "  sayn (days_in_month 2024 13);"
      , "  sayn (is_leap 2000);"
      , "  sayn (is_leap 1900);"
      , "  sayn (validate_date (mk_date 2020 2 29));"
      , "  sayn (validate_date (mk_date 2021 2 29));"
      , "  sayn (validate_clock (mk_clock 24 0 0 0));"
      , "  sayn (validate (of_unix_ms 0));"
      , "  sayn (validate (mk_dt 2020 1 2 3 4 5 6 1439));"
      , "  sayn (validate (mk_dt 2020 1 2 3 4 5 6 (0 `-` 1439)));"
      , "  sayn (validate (mk_dt 2020 1 2 3 4 5 6 1440));"
      , "  sayn (validate (mk_dt 2020 1 2 3 4 5 6 (0 `-` 1440)));"
      , "  sayn (match parse_rfc3339 '2020-01-02T03:04:05.006+24:00' to | #Right dt => to_rfc3339 dt | #Left e => e);"
      , "  sayn (match parse_rfc3339 (to_rfc3339 (mk_dt 2020 1 2 3 4 5 6 (0 `-` 1439))) to | #Right dt => to_rfc3339 dt | #Left e => e);"
      , "  sayn (match to_unix_ms (bad_date ()) to | #Left e => e | #Right _ => 'Right');"
      , "  sayn (match to_unix_ms (now ()) to | #Right n => n `>` 0 | #Left _ => false);"
      , "  sayn (monotonic_ms () `>=` 0);"
      , "  sayn (unix_ms () `>` 0);"
      , "  sayn (cpu_ms () `>=` 0);"
      , "  sayn (sleep_ms 1)"
      ]
    expectOutput
      [ "1970-01-01T00:00:00.000"
      , "1970-01-01T00:00:00.000Z"
      , "2023-11-14T22:13:20.123"
      , "Right 1700000000123"
      , "1969-12-31T23:59:59.999"
      , "Right -86400000"
      , "1970-01-01T00:00:00.000+01:30"
      , "1970-01-01T00:00:00.000-01:30"
      , "Right -5400000"
      , "2023-11-14T22:13:20.123"
      , "1970-01-01T00:00:00.000+01:30"
      , "-0001-01-02T03:04:05.006"
      , "month is not in 1..12"
      , "expected YYYY-MM-DDTHH:MM:SS.mmm"
      , "expected YYYY-MM-DDTHH:MM:SS.mmmZ or +HH:MM/-HH:MM"
      , "Some 29"
      , "None"
      , "true"
      , "false"
      , "None"
      , "Some day is not in the month"
      , "Some hour is not in 0..23"
      , "None"
      , "None"
      , "None"
      , "Some offset_minutes is not in -23:59..+23:59"
      , "Some offset_minutes is not in -23:59..+23:59"
      , "offset_minutes is not in -23:59..+23:59"
      , "2020-01-02T03:04:05.006-23:59"
      , "month is not in 1..12"
      , "true"
      , "true"
      , "true"
      , "true"
      , "()"
      ] r

  it "Test runs every case and reports the counts" $ do
    r <- run $ T.unlines
      [ "import test [test assert_eq assert_true run]"
      , "funct main () : {Output} () ="
      , "  val cases = ["
      , "    test 'addition' {() = assert_eq 4 (2 `+` 2)},"
      , "    test 'truth' {() = assert_true true 'must be true'},"
      , "    test 'failure' {() = assert_eq 1 2}"
      , "  ];"
      , "  val report = run cases;"
      , "  sayn report@passed;"
      , "  sayn report@failed"
      ]
    expectOutput
      [ "ok addition"
      , "ok truth"
      , "FAIL failure: expected 1, got 2"
      , "2"
      , "1"
      ] r

  it "Test assertions report the documented messages" $ do
    r <- run $ T.unlines
      [ "import test [assert_eq assert_ne assert_true assert_false assert_error]"
      , "funct capture (body () -> {Error; Output} ()) : {Output} String ="
      , "  try ({() = (body (); 'no error')}) {msg = msg}"
      , "funct main () : {Output} () ="
      , "  sayn (capture {() = assert_eq 1 2});"
      , "  sayn (capture {() = assert_ne 3 3});"
      , "  sayn (capture {() = assert_true false 'custom'});"
      , "  sayn (capture {() = assert_false true 'custom'});"
      , "  sayn (capture {() = assert_error {() = 42}});"
      , "  sayn (capture {() = assert_error {() = error 'boom'}})"
      ]
    expectOutput
      [ "expected 1, got 2"
      , "expected values to differ, both are 3"
      , "custom"
      , "custom"
      , "expected an error, got 42"
      , "no error"
      ] r

  it "Test.run_main exits with 0 when every case passes" $ do
    passing <- try (runSource "test/StdlibSpec.marr" "" (withModuleHeader (passingMain)))
      :: IO (Either ExitCode (Either String String))
    passing `shouldBe` Left ExitSuccess

  it "Test.run_main exits with 1 when a case fails" $ do
    failing <- try (runSource "test/StdlibSpec.marr" "" (withModuleHeader (failingMain)))
      :: IO (Either ExitCode (Either String String))
    failing `shouldBe` Left (ExitFailure 1)

  it "Log accepts the four level names and filters by threshold" $ do
    r <- run $ T.unlines
      [ "import log [level_of_string enabled Logger Level]"
      , "funct mk (level Level) : Logger = #{val level = level}"
      , "funct main () : {Output} () ="
      , "  sayn (level_of_string 'Debug');"
      , "  sayn (level_of_string '  WARN ');"
      , "  sayn (level_of_string 'verbose');"
      , "  sayn (enabled (mk Warn) Info);"
      , "  sayn (enabled (mk Warn) Warn);"
      , "  sayn (enabled (mk Warn) Error)"
      ]
    expectOutput
      [ "Some Debug"
      , "Some Warn"
      , "None"
      , "false"
      , "true"
      , "true"
      ] r

  it "Log.default reads MARR_LOG_LEVEL and filters the stderr lines" $
    withEnv "MARR_LOG_LEVEL" (Just "warn") $ do
      (r, err) <- runSourceCapturingStderr "" $ T.unlines
        [ "import log [default debug info warn error as log_error]"
        , "funct main () : {Output; Env} () ="
        , "  val logger = default ();"
        , "  debug logger 'hidden-debug';"
        , "  info logger 'hidden-info';"
        , "  warn logger 'shown-warn';"
        , "  log_error logger 'shown-error'"
        ]
      expectOutput [] r
      err `shouldBe` "WARN shown-warn\nERROR shown-error\n"

  it "Log.default falls back to Info for an unknown MARR_LOG_LEVEL" $
    withEnv "MARR_LOG_LEVEL" (Just "verbose") $ do
      (r, err) <- runSourceCapturingStderr "" $ T.unlines
        [ "import log [default debug info]"
        , "funct main () : {Output; Env} () ="
        , "  val logger = default ();"
        , "  debug logger 'hidden';"
        , "  info logger 'shown'"
        ]
      expectOutput [] r
      err `shouldBe` "INFO shown\n"

  it "Map and Set agree with a naive model, including mixed comparators" $ do
    r <- run $ T.unlines
      [ "import @native Numbers [rem quot]"
      , "import ordering [compare_int Ordering LT EQ GT reverse]"
      , "import map ["
      , "  Map of_array as map_of_array lookup member as map_member"
      , "  delete as map_delete size as map_size keys values"
      , "  map as map_map filter as map_filter union as map_union"
      , "  show as map_show"
      , "]"
      , "import set ["
      , "  Set of_array as set_of_array member as set_member"
      , "  insert as set_insert delete as set_delete size as set_size"
      , "  union as set_union intersection difference subset"
      , "  map as set_map filter as set_filter show as set_show"
      , "]"
      , "funct compare_desc (a Int) (b Int) : Ordering = reverse (compare_int a b)"
      , "funct main () : {Output} () ="
      , "  val pairs = [(3, 'c'), (1, 'a'), (2, 'b'), (3, 'C'), (5, 'e')];"
      , "  val m = map_of_array compare_int pairs;"
      , "  sayn (map_show m);"
      , "  sayn (lookup 3 m);"
      , "  sayn (lookup 4 m);"
      , "  sayn (lookup 0 m);"
      , "  sayn (lookup 6 m);"
      , "  sayn (map_member 2 m);"
      , "  sayn (map_member 4 m);"
      , "  sayn (map_show (map_delete 3 m));"
      , "  sayn (map_show (map_delete 4 m));"
      , "  sayn (map_size m);"
      , "  sayn (keys m);"
      , "  sayn (values m);"
      , "  sayn (map_show (map_filter {k v = (rem k 2) `==` 0} m));"
      , "  sayn (map_show (map_map {k v = k} m));"
      , "  sayn (map_show (map_union m (map_of_array compare_int [(2, 'R'), (6, 'F')])));"
      , "  val d = map_of_array compare_desc [(1, 'a'), (2, 'b'), (3, 'c')];"
      , "  sayn (map_show d);"
      , "  sayn (lookup 2 d);"
      , "  val s = set_of_array compare_int [3, 1, 2, 3, 1];"
      , "  sayn (set_show s);"
      , "  sayn (set_member 2 s);"
      , "  sayn (set_member 4 s);"
      , "  sayn (set_show (set_insert 2 s));"
      , "  sayn (set_show (set_insert 4 s));"
      , "  sayn (set_show (set_delete 2 s));"
      , "  sayn (set_show (set_map compare_int {x = x `*` 10} s));"
      , "  sayn (set_show (set_map compare_int {x = quot x 2} s));"
      , "  sayn (set_show (set_filter {x = (rem x 2) `==` 1} s));"
      , "  val a = set_of_array compare_int [1, 2, 3];"
      , "  val b = set_of_array compare_desc [2, 3, 4];"
      , "  sayn (set_show (set_union a b));"
      , "  sayn (set_show (intersection a b));"
      , "  sayn (set_show (difference a b));"
      , "  sayn (subset (set_of_array compare_int [1, 2]) a);"
      , "  sayn (subset (set_of_array compare_int [1, 4]) a)"
      ]
    expectOutput
      [ "[(1, a), (2, b), (3, C), (5, e)]"
      , "Some C"
      , "None"
      , "None"
      , "None"
      , "true"
      , "false"
      , "[(1, a), (2, b), (5, e)]"
      , "[(1, a), (2, b), (3, C), (5, e)]"
      , "4"
      , "[1, 2, 3, 5]"
      , "[a, b, C, e]"
      , "[(2, b)]"
      , "[(1, 1), (2, 2), (3, 3), (5, 5)]"
      , "[(1, a), (2, R), (3, C), (5, e), (6, F)]"
      , "[(3, c), (2, b), (1, a)]"
      , "Some b"
      , "[1, 2, 3]"
      , "true"
      , "false"
      , "[1, 2, 3]"
      , "[1, 2, 3, 4]"
      , "[1, 3]"
      , "[10, 20, 30]"
      , "[0, 1]"
      , "[1, 3]"
      , "[1, 2, 3, 4]"
      , "[2, 3]"
      , "[1]"
      , "true"
      , "false"
      ] r

  it "Random.seed reproduces the same sequence" $ do
    let source = T.unlines
          [ "module Main"
          , "import @native Output [sayn]"
          , "import random [random_int random_boolean seed]"
          , "funct main () : {Output; Random; Error} () ="
          , "  seed 4201;"
          , "  sayn (random_int 0 1000000);"
          , "  sayn (random_int 0 1000000);"
          , "  sayn (random_boolean ())"
          ]
    first <- run source
    second <- run source
    first `shouldBe` second
    first `shouldSatisfy` (not . null)

  it "Net resolves, connects to a loopback echo server and reports the peer" $ do
    withEchoServer $ \port -> do
      r <- runOne $ T.unlines
        [ "import @native Output [sayn]"
        , "import @native Conv [show]"
        , "import either [Either Left Right]"
        , "import bytes [Bytes check empty as make_empty_bytes]"
        , "import encoding [decode_utf8]"
        , "import net ["
        , "  connect send_text send_all recv_text send_bytes recv_bytes"
        , "  recv_line recv_all peer_address close resolve"
        , "]"
        , "funct binary (xs [Int]) : Bytes ="
        , "  match check xs to"
        , "  | #Right b => b"
        , "  | #Left e => make_empty_bytes"
        , "funct line (raw Bytes) : String ="
        , "  match decode_utf8 raw to"
        , "  | #Left e => e"
        , "  | #Right text => text"
        , "funct main () : {Output; Net} () ="
        , "  sayn (resolve '127.0.0.1');"
        , "  match connect '127.0.0.1' " <> T.pack (show port) <> " to"
        , "  | #Left e => sayn e"
        , "  | #Right sock =>"
        , "      (match send_all sock (make_empty_bytes) to"
        , "       | #Left e => sayn e"
        , "       | #Right _ => sayn 'empty write');"
        , "      (match send_text sock 'hello' to"
        , "       | #Left e => sayn e"
        , "       | #Right _ =>"
        , "           match recv_text sock 5 to"
        , "           | #Left e => sayn e"
        , "           | #Right text => sayn text);"
        , "      (match send_bytes sock (binary [0, 128, 255]) to"
        , "       | #Left e => sayn e"
        , "       | #Right _ =>"
        , "           match recv_bytes sock 3 to"
        , "           | #Left e => sayn e"
        , "           | #Right raw => sayn raw);"
        , "      (match send_text sock 'one\\r\\ntwo\\n' to"
        , "       | #Left e => sayn e"
        , "       | #Right _ => sayn 'lines sent');"
        , "      (match recv_line sock 64 to"
        , "       | #Left e => sayn e"
        , "       | #Right raw => sayn (line raw));"
        , "      (match recv_line sock 64 to"
        , "       | #Left e => sayn e"
        , "       | #Right raw => sayn (line raw));"
        , "      (match send_text sock '0123' to"
        , "       | #Left e => sayn e"
        , "       | #Right _ => sayn 'digits sent');"
        , "      (match recv_all sock 3 to"
        , "       | #Left _ => sayn 'too long'"
        , "       | #Right raw => sayn raw);"
        , "      (match peer_address sock to"
        , "       | #Left e => sayn e"
        , "       | #Right a => sayn a@host);"
        , "      close sock"
        ]
      expectOutput
        [ "Right [127.0.0.1]"
        , "empty write"
        , "hello"
        , "[0x00, 0x80, 0xff]"
        , "lines sent"
        , "one"
        , "two"
        , "digits sent"
        , "too long"
        , "127.0.0.1"
        ] r

  it "Http parses URLs, responses, requests and headers without the network" $ do
    r <- run $ T.unlines
      [ "import @native Output [sayn]"
      , "import @native Strings [++]"
      , "import either [Either Left Right]"
      , "import maybe [Maybe Some None]"
      , "import bytes [Bytes]"
      , "import http ["
      , "  Url parse_url show_url Response"
      , "  parse_response_text parse_request_text header body_text"
      , "]"
      , "funct show_parsed (s String) : {Output} () ="
      , "  match parse_url s to"
      , "  | #Left e => sayn ('left: ' `++` e)"
      , "  | #Right u => sayn (show_url u)"
      , "funct show_body (b Bytes) : {Output; Error} () ="
      , "  match body_text b to"
      , "  | #Left e => sayn ('left: ' `++` e)"
      , "  | #Right t => sayn t"
      , "funct show_status (raw String) : {Output; Error} () ="
      , "  match parse_response_text raw to"
      , "  | #Left e => sayn ('left: ' `++` e)"
      , "  | #Right r => (sayn (show r@status); show_body r@body)"
      , "funct main () : {Output; Error} () ="
      , "  show_parsed 'http://example.com';"
      , "  show_parsed 'http://example.com:8080/a/b?x=1';"
      , "  show_parsed 'https://example.com/';"
      , "  show_parsed 'http://';"
      , "  show_parsed 'http://example.com/a#frag';"
      , "  show_parsed 'http://[::1]:8080/a';"
      , "  show_parsed 'http://user:pass@example.com/';"
      , "  show_status 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhi';"
      , "  show_status 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n';"
      , "  show_status 'HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip\r\n\r\n';"
      , "  show_status 'HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhi';"
      , "  match parse_request_text 'POST /x?q=1 HTTP/1.1\r\nHost: a\r\nContent-Length: 3\r\n\r\nabc' to"
      , "  | #Left e => sayn ('left: ' `++` e)"
      , "  | #Right request =>"
      , "      (sayn (request@method `++` ' ' `++` request@path);"
      , "       show_body request@body);"
      , "      match parse_response_text 'HTTP/1.1 201 Created\r\nX-A: one\r\nContent-Length: 0\r\n\r\n' to"
      , "      | #Left e => sayn ('left: ' `++` e)"
      , "      | #Right response =>"
      , "          match header 'x-a' response to"
      , "          | #Some value => sayn value"
      , "          | #None => sayn 'missing'"
      ]
    expectOutput
      [ "http://example.com/"
      , "http://example.com:8080/a/b?x=1"
      , "left: https is not supported in this release"
      , "left: the URL has no host"
      , "http://example.com/a#frag"
      , "http://[::1]:8080/a"
      , "left: credentials in the URL are not supported"
      , "200"
      , "hi"
      , "200"
      , "Wikipedia"
      , "left: the Transfer-Encoding `gzip` is not supported"
      , "left: the body is shorter than Content-Length"
      , "POST /x?q=1"
      , "abc"
      , "one"
      ] r

  it "Http reads a loopback response with Content-Length" $ do
    withHttpServer $ \port -> do
      r <- runOne $ T.unlines
        [ "import @native Output [sayn]"
        , "import @native Strings [++]"
        , "import either [Either Left Right]"
        , "import http [get body_text]"
        , "funct main () : {Output; Net} () ="
        , "  match get 'http://127.0.0.1:" <> T.pack (show port) <> "/hello' to"
        , "  | #Left e => sayn e"
        , "  | #Right r =>"
        , "      (sayn (show r@status);"
        , "       match body_text r@body to"
        , "       | #Left e => sayn e"
        , "       | #Right t => sayn t)"
        ]
      expectOutput ["200", "hello there"] r

  it "Http serve_once answers a loopback client" $ do
    port <- freePort
    setEnv "MARR_TEST_HTTP_PORT" (show port)
    result <- newEmptyMVar
    _ <- forkIO $ httpClient port result
    r <- runOne $ T.unlines
      [ "import @native Output [sayn]"
      , "import @native Strings [++]"
      , "import @native Conv [show]"
      , "import env [get_or]"
      , "import parse [parse_or]"
      , "import either [Either Left Right]"
      , "import http [Request Response serve_once]"
      , "import encoding [encode_utf8]"
      , "import net [listen local_port close_listener]"
      , "funct main () : {Output; Env; Net} () ="
      , "  val port = parse_or with [Int] 0 (get_or 'MARR_TEST_HTTP_PORT' '0');"
      , "  match listen '127.0.0.1' port to"
      , "  | #Left e => sayn e"
      , "  | #Right listener =>"
      , "      (match serve_once listener answer to"
      , "       | #Left e => sayn e"
      , "       | #Right _ => close_listener listener)"
      , "funct answer (request Request) : Response ="
      , "  #{val status = 200; val reason = 'OK';"
      , "    val headers = [('Content-Type', 'text/plain')];"
      , "    val body = encode_utf8 'pong'}"
      ]
    received <- takeMVar result
    unsetEnv "MARR_TEST_HTTP_PORT"
    expectOutput [] r
    received `shouldSatisfy` (\x -> "200" `isInfixOf` show x)
    received `shouldSatisfy` (\x -> "pong" `isInfixOf` show x)

  it "finds the stdlib with no package tree on disk" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $ do
      r <- runSource "main.marr" "" (withModuleHeader $ T.unlines
        [ "import ordering [compare_int]"
        , "import map [of_array to_array]"
        , "funct main () : {Output} () ="
        , "  sayn (to_array (of_array compare_int [(1, 'a')]))"
        ])
      expectOutput ["[(1, a)]"] r

  -- The embedded copy is a fallback, not an override: a module next to the
  -- importer wins, which is what lets a project test its own copy of a
  -- standard-library name without editing the compiler.
  it "prefers a module on disk to the embedded copy" $
    withTempDir $ \dir ->
    withCurrentDirectory dir $ do
      writeFile (dir </> "ordering.marr") $ unlines
        [ "module Ordering [Ordering compare_int]"
        , ""
        , "enum Ordering | LT | EQ | GT"
        , ""
        , "funct compare_int (a Int) (b Int) : Ordering = EQ"
        ]
      r <- runSource "main.marr" "" (withModuleHeader $ T.unlines
        [ "import ordering [compare_int]"
        , "funct main () : {Output} () ="
        , "  sayn (compare_int 1 2)"
        ])
      expectOutput ["EQ"] r

  it "embeds every stdlib source that is on disk" $ do
    onDisk <- concat <$> forM [ dir | (_, dir) <- StdlibSources.packages ] (\dir -> do
      names <- listDirectory (dir </> "src")
      forM [ n | n <- names, takeExtension n == ".marr" ] (\n -> do
        let path = dir </> "src" </> n
        raw <- BS.readFile path
        pure (path, TE.decodeUtf8 raw) :: IO (FilePath, T.Text)))
    -- The map's keys use @/@, the repository's spelling, while @onDisk@
    -- carries the platform's separators.
    [ (normalise path, src) | (path, src) <- Map.toList StdlibSources.sources ]
      `shouldMatchList` [ (normalise path, src) | (path, src) <- onDisk ]

-- | A test program whose only case passes.
passingMain :: T.Text
passingMain = T.unlines
  [ "import test [test assert_eq run_main]"
  , "funct main () : {Output; System} () ="
  , "  run_main [test 'case' {() = assert_eq 1 1}]"
  ]

-- | A test program whose only case fails.
failingMain :: T.Text
failingMain = T.unlines
  [ "import test [test assert_eq run_main]"
  , "funct main () : {Output; System} () ="
  , "  run_main [test 'case' {() = assert_eq 1 2}]"
  ]

-- | A loopback echo server: every chunk is sent back unchanged.
withEchoServer :: (Int -> IO a) -> IO a
withEchoServer action =
  bracket open close $ \(listener, port, done) -> do
    _ <- forkIO $ (echoLoop listener `finally` putMVar done ())
    action port
  where
    open = do
      listener <- NS.socket NS.AF_INET NS.Stream 0
      NS.setSocketOption listener NS.ReuseAddr 1
      NS.bind listener (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
      NS.listen listener 1
      port <- socketPort listener
      done <- newEmptyMVar
      pure (listener, port, done)
    close (listener, _, done) = do
      NS.close listener
      _ <- try (takeMVar done) :: IO (Either SomeException ())
      pure ()
    echoLoop listener = do
      (client, _) <- NS.accept listener
      let pump = do
            chunk <- NSB.recv client 4096
            if BS.null chunk then pure () else NSB.sendAll client chunk >> pump
      pump `finally` NS.close client

-- | A loopback HTTP server that answers one request with a fixed response.
withHttpServer :: (Int -> IO a) -> IO a
withHttpServer action =
  bracket open close $ \(listener, port, done) -> do
    _ <- forkIO $ (serveOne listener `finally` putMVar done ())
    action port
  where
    open = do
      listener <- NS.socket NS.AF_INET NS.Stream 0
      NS.setSocketOption listener NS.ReuseAddr 1
      NS.bind listener (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
      NS.listen listener 1
      port <- socketPort listener
      done <- newEmptyMVar
      pure (listener, port, done)
    close (listener, _, done) = do
      NS.close listener
      _ <- try (takeMVar done) :: IO (Either SomeException ())
      pure ()
    serveOne listener = do
      (client, _) <- NS.accept listener
      _ <- readUntilHeaders client BS.empty
      NSB.sendAll client
        "HTTP/1.1 200 OK\r\nContent-Length: 11\r\nConnection: close\r\n\r\nhello there"
      NS.close client

-- | A port that was free a moment ago.  The test binds it, reads the number
--   and releases it, then hands the number to the interpreter.
freePort :: IO Int
freePort = bracket (NS.socket NS.AF_INET NS.Stream 0) NS.close $ \sock -> do
  NS.setSocketOption sock NS.ReuseAddr 1
  NS.bind sock (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
  socketPort sock

socketPort :: NS.Socket -> IO Int
socketPort sock = do
  addr <- NS.getSocketName sock
  case addr of
    NS.SockAddrInet port _ -> pure (fromIntegral port)
    _ -> fail "loopback: expected an IPv4 address"

readUntilHeaders :: NS.Socket -> BS.ByteString -> IO BS.ByteString
readUntilHeaders sock acc
  | "\r\n\r\n" `BS.isInfixOf` acc = pure acc
  | otherwise = do
      chunk <- NSB.recv sock 4096
      if BS.null chunk then pure acc else readUntilHeaders sock (acc <> chunk)

-- | A Haskell client for the `serve_once` test.  It retries the connection
--   while the interpreter is still starting.
httpClient :: Int -> MVar (Either String String) -> IO ()
httpClient port result = do
  outcome <- try (do
    sock <- connectRetry port
    NSB.sendAll sock
      "GET /hello HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"
    response <- readUntilClosed sock BS.empty
    NS.close sock
    pure (T.unpack (TE.decodeUtf8 response))
    ) :: IO (Either SomeException String)
  putMVar result (either (Left . show) Right outcome)

connectRetry :: Int -> IO NS.Socket
connectRetry port = go (200 :: Int)
  where
    address =
      NS.SockAddrInet (fromIntegral port) (NS.tupleToHostAddress (127, 0, 0, 1))
    go 0 = ioError (userError "http client: the server did not start")
    go n = do
      attempt <- try (do
        sock <- NS.socket NS.AF_INET NS.Stream 0
        NS.connect sock address
        pure sock
        ) :: IO (Either SomeException NS.Socket)
      case attempt of
        Right sock -> pure sock
        Left _ -> threadDelay 50000 >> go (n - 1)

readUntilClosed :: NS.Socket -> BS.ByteString -> IO BS.ByteString
readUntilClosed sock acc = do
  chunk <- NSB.recv sock 4096
  if BS.null chunk then pure acc else readUntilClosed sock (acc <> chunk)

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

-- | Run a program with standard error redirected to a temporary file.
--
--   'runSource' captures standard output itself; this lets a test check what
--   `io.esay` wrote without also capturing the report the suite writes.
runSourceCapturingStderr :: String -> T.Text -> IO (Either String String, String)
runSourceCapturingStderr input src = do
  tmp <- getTemporaryDirectory
  (path, h) <- openTempFile tmp "marran-err.txt"
  let cleanup = do
        hClose h
        r <- try (removeFile path) :: IO (Either IOError ())
        either (const (pure ())) pure r
  bracket (hDuplicate stderr) (\saved -> hDuplicateTo saved stderr >> hClose saved) $ \saved -> do
    hDuplicateTo h stderr
    hSetBuffering stderr LineBuffering
    r <- runSourceOnce "test/StdlibSpec.marr" input (withModuleHeader src)
    hFlush stderr
    hDuplicateTo saved stderr
    hSeek h AbsoluteSeek 0
    err <- TIO.hGetContents h
    pure (r, T.unpack err)
    `finally` cleanup

-- | A fresh directory that is removed when the action ends.
withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "marran-stdlib-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` do
    r <- try (removeDirectoryRecursive path) :: IO (Either IOError ())
    either (const (pure ())) pure r

-- | Set an environment variable for the action and restore it afterwards.
withEnv :: String -> Maybe String -> IO a -> IO a
withEnv key value action = do
  old <- lookupEnv key
  case value of
    Just v -> setEnv key v
    Nothing -> unsetEnv key
  action `finally` case old of
    Just v -> setEnv key v
    Nothing -> unsetEnv key
