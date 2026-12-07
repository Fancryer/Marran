{-# LANGUAGE OverloadedStrings #-}

module TrollSpec (trollSpec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.Text as T
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec

import Suite (Backend(..), runSourceOnWithArgs)

-- | Every case is run twice -- once by the interpreter and once by TROLL -- and
--   the two results must agree byte for byte (Q24 a).  The subset the beta code
--   generator accepts is total and effect-free in delayed positions and has no
--   mutation at all, so the only observable difference could be a bug.
--
--   @MARRAN_CHECK_EVENTS@ is the interpreter's event-report hook, which
--   @ExamplesSpec@ turns on for the whole process.  It appends a report to
--   stdout that no compiler-emitted code produces, so both runs here are made
--   without it; the differential guarantee is about the default surface.
trollSpec :: Spec
trollSpec = describe "TROLL" $ forM_ programs $ \(name, src) ->
  it ("agrees with the interpreter on " <> name) $ do
    (interpreted, compiled) <- withoutEventCheck $ do
      i <- runSourceOnWithArgs ViaInterpreter ("vm/" <> name <> ".marr") "" [] src
      c <- runSourceOnWithArgs ViaTroll ("vm/" <> name <> ".marr") "" [] src
      pure (i, c)
    compiled `shouldBe` interpreted

withoutEventCheck :: IO a -> IO a
withoutEventCheck action =
  bracket (lookupEnv "MARRAN_CHECK_EVENTS") restore $ \_ ->
    unsetEnv "MARRAN_CHECK_EVENTS" >> action
  where
    restore (Just v) = setEnv "MARRAN_CHECK_EVENTS" v
    restore Nothing = unsetEnv "MARRAN_CHECK_EVENTS"

programs :: [(String, T.Text)]
programs =
  [ ("scalars", T.unlines
      [ "module Main"
      , "import @native"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn 5;"
      , "  sayn 1_000;"
      , "  sayn 0xCAFEBABE;"
      , "  sayn 5.324;"
      , "  sayn 3512e-7;"
      , "  sayn true;"
      , "  sayn false;"
      , "  sayn ();"
      , "  sayn (+ 1 (* 2 3));"
      , "  sayn (++ 'a' 'b');"
      , "  ()"
      ])
  , ("locals", T.unlines
      [ "module Main"
      , "import @native"
      , ""
      , "funct pick (c Boolean) (a Int) (b Int) : Int ="
      , "  if c then a else b"
      , ""
      , "funct main () : {Output} () ="
      , "  val x = 10;"
      , "  val y = + x 5;"
      , "  sayn (pick (> y x) x y);"
      , "  sayn (pick true (if false then 1 else 2) 3);"
      , "  sayn (neg x);"
      , "  sayn (abs (neg y));"
      , "  sayn (max x y);"
      , "  sayn (min x y);"
      , "  sayn (not true);"
      , "  sayn (^ true false);"
      , "  sayn (nor false false);"
      , "  sayn (nand true true);"
      , "  sayn x;"
      , "  sayn y;"
      , "  ()"
      ])
  , ("calls", T.unlines
      [ "module Main"
      , "import @native"
      , ""
      , "funct inc (x Int) : Int = + x 1"
      , ""
      , "funct twice (x Int) : Int = inc (inc x)"
      , ""
      , "funct tail (x Int) : Int = inc x"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (inc 0);"
      , "  sayn (twice 40);"
      , "  sayn (tail 41);"
      , "  ()"
      ])
  , ("strings", T.unlines
      [ "module Main"
      , "import @native"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (slen 'hello');"
      , "  sayn (is_empty '');"
      , "  sayn (is_empty 'x');"
      , "  sayn (starts_with 'hello' 'he');"
      , "  sayn (ends_with 'hello' 'lo');"
      , "  sayn (contains 'hello' 'll');"
      , "  sayn (++ 'one' 'two');"
      , "  ()"
      ])
  , ("tailunit", T.unlines
      [ "module Main"
      , "import @native"
      , ""
      , "funct keep (x Int) : Int = x"
      , ""
      , "funct main () : {Output} () ="
      , "  val a = keep 7;"
      , "  sayn a;"
      , "  ()"
      ])
  , ("fallback", T.unlines
      [ "module Main"
      , "import @native"
      , ""
      , "funct main () : {Output} () ="
      , "  val pair = (1, 2);"
      , "  sayn pair;"
      , "  ()"
      ])
  ]
