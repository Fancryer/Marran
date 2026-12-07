{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module BamseGenSpec (bamseGenSpec) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Test.Hspec

import Bamse (Block(..), Instruction(..), NameEntry(..), Opcode(..))
import BamseGen
  ( AssembledUnit(..), GBlock(..), GEffect(..), GNative(..), GenUnit(..)
  , assembleUnit, genUnit
  )
import Module (Program(..), Unit(..))
import Suite (Failure(..), prepareTyped)

-- | The generator's own contract: what the beta subset accepts, what it
--   refuses, and the instruction shape it emits for a call.  The end-to-end
--   agreement with the interpreter lives in @TrollSpec@.
bamseGenSpec :: Spec
bamseGenSpec = describe "BAMSE code generation" $ do

  it "compiles total scalar functions and their caller" $ do
    gen <- generated total
    map gbName (guBlocks gen) `shouldBe` ["inc", "twice", "pick", "main"]

  it "leaves a recursive function and its caller to the interpreter" $ do
    gen <- generated recursion
    map gbName (guBlocks gen) `shouldBe` []

  it "refuses pairs, records and matches" $ do
    gen <- generated unsupported
    map gbName (guBlocks gen) `shouldBe` []

  -- A binding is delayed in the interpreter.  A native application in its
  -- right-hand side is evaluated at binding time by compiled code, so it may
  -- not force an effect early; the caller must stay interpreted.
  it "refuses a caller that would force an effect at binding time" $ do
    gen <- generated earlyEffect
    map gbName (guBlocks gen) `shouldBe` ["noisy"]

  it "emits a load, a constant, a native call and a return" $ do
    gen <- generated total
    let asm = assembleUnit (const 0) Map.empty gen
    case auBlocks asm of
      (b : _) -> do
        map (instrOpcode . (auInstructions asm !!)) [0 .. 3]
          `shouldBe` [OpLoadLocal, OpConst, OpNative, OpReturn]
        blockCodeLength b `shouldBe` 4
      [] -> expectationFailure "expected the inc block"

  it "interns each used native and effect once" $ do
    gen <- generated total
    map gnArity (guNatives gen) `shouldBe` [2]
    map (map snd . geOps) (guEffects gen) `shouldBe` [[1]]

  it "gives every block a name and every instruction a span" $ do
    gen <- generated total
    let asm = assembleUnit (const 0) Map.empty gen
    length (auNames asm) `shouldBe` length (auBlocks asm)
    length (auSpans asm) `shouldBe` length (auInstructions asm)
    map nameBlock (auNames asm)
      `shouldBe` [0 .. fromIntegral (length (auBlocks asm)) - 1]

-- ---------------------------------------------------------------------------
-- Sources
-- ---------------------------------------------------------------------------

total :: T.Text
total = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct inc (x Int) : Int = + x 1"
  , ""
  , "funct twice (x Int) : Int = inc (inc x)"
  , ""
  , "funct pick (c Boolean) (a Int) (b Int) : Int ="
  , "  if c then a else b"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (pick true (twice 20) 0)"
  ]

recursion :: T.Text
recursion = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct fact (n Int) : Int ="
  , "  if < n 1 then 1 else * n (fact (- n 1))"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (fact 5)"
  ]

unsupported :: T.Text
unsupported = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "type Point = #{val x Int; val y Int}"
  , ""
  , "funct paired (x Int) : (Int, Int) = (x, x)"
  , ""
  , "funct origin () : Point = #{val x = 0; val y = 0}"
  , ""
  , "funct label (n Int) : String ="
  , "  match (n) to"
  , "  | 0 => 'zero'"
  , "  | _ => 'other'"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (paired 1);"
  , "  sayn origin;"
  , "  sayn (label 0)"
  ]

-- | @main@ binds a native application that forces an operation.  The
--   interpreter does not run it until @a@ is used, so compiled code may not
--   run it at binding time.
earlyEffect :: T.Text
earlyEffect = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct noisy () : {Output} Int ="
  , "  sayn 'noisy';"
  , "  7"
  , ""
  , "funct main () : {Output} () ="
  , "  val a = + (noisy ()) 1;"
  , "  sayn 'before';"
  , "  sayn a"
  ]

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

generated :: T.Text -> IO GenUnit
generated src =
  prepareTyped "src/Main.marr" src >>= \case
    Left (Failure _ message) ->
      expectationFailure ("the front end rejected the test program: " <> message)
        >> pure (genUnit Map.empty "" [])
    Right typed ->
      let mods = [ (T.pack path, m)
                 | u <- progUnits typed, (path, m) <- unitModules u ]
      in pure (genUnit (Map.fromList [ (k, "Main.marr") | (k, _) <- mods ])
                       "Main.marr" mods)
