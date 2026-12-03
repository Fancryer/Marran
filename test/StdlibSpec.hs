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
