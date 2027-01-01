{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module TrollSpec (trollSpec) where

import Control.Exception (bracket, bracket_)
import Control.Monad (forM_)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly
  , withCurrentDirectory
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

import Bamse (BamseError(..))
import BamseBuild (builtinVersion, planBuild, writeBuild)
import Ilyn (defaultCompilerVersion)
import Suite (Backend(..), Failure(..), prepareInterfaces, prepareTyped,
              runSourceOnWithArgs)

-- | Every case is run twice -- once by the interpreter and once by TROLL -- and
--   the two results must agree byte for byte (Q24 a).  Both the plain run and
--   the run with the event check enabled are compared: the event report carries
--   the `var` reads, snapshots and rebindings, so a machine that performs the
--   same effects in a different order or with a different count is caught here.
--   The machine run asks for a compiled @main@: equal output cannot mean that
--   both runs fell back to the interpreter.
trollSpec :: Spec
trollSpec = describe "TROLL" $ do
  forM_ programs $ \(name, src) ->
    it ("agrees with the interpreter on " <> name) $
      agrees $ do
        i <- runSourceOnWithArgs ViaInterpreter ("vm/" <> name <> ".marr") "" [] src
        c <- runSourceOnWithArgs ViaTrollRequired ("vm/" <> name <> ".marr") "" [] src
        pure (i, c)

  -- Cross-unit calls go through the AB8 boundary: the compiled caller keeps
  -- the interpreter's call-by-need rule, so the order of effects has to match
  -- even when the call sits in a delayed position.
  forM_ modules $ \(name, files) ->
    it ("agrees across units on " <> name) $
      agrees $ do
        i <- runModules ViaInterpreter files
        c <- runModules ViaTrollRequired files
        pure (i, c)

  it "runs the same program from the tree build wrote" $ do
    let files = lookupModule "delayed-import" modules
    agrees $ do
      i <- runModules ViaInterpreter files
      c <- runBuilt files
      pure (i, c)

  -- The delayed flag on HANDLE has to survive the archive: the built tree
  -- must install the handler when the cell is forced, not when the unit
  -- loads.
  it "runs a handler from the tree build wrote" $ do
    let files = lookupModule "handler-import" modules
    agrees $ do
      i <- runModules ViaInterpreter files
      c <- runBuilt files
      pure (i, c)

  -- The entry file is named once and the compiler has to agree with itself
  -- about that name: the graph key, the unit path and the span's file must be
  -- one string, or the FILE table cannot place the span and the compiled error
  -- loses its position.  `./` is the cheapest spelling that differs from its
  -- normal form; on Windows every `a/b` does.
  it "keeps the position of an error in an entry named by an unnormalised path" $ do
    let src = T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct bomb () : {Error} Int = 1 `/` 0"
          , ""
          , "funct main () : {Output; Error} () ="
          , "  sayn (bomb ())"
          ]
    agrees $ do
      i <- runSourceOnWithArgs ViaInterpreter "./main.marr" "" [] src
      c <- runSourceOnWithArgs ViaTrollRequired "./main.marr" "" [] src
      pure (i, c)

  it "asks for build when the tree is missing" $ do
    let files = lookupModule "delayed-import" modules
    result <- withModules files $ \_ ->
      runSourceOnWithArgs ViaTrollBuilt "Main.marr" "" [] (entryOf files)
    case result of
      Left message -> do
        message `shouldContain` "E0024"
        message `shouldContain` "run `marran build` first"
      Right _ -> expectationFailure "a run without a tree succeeded"

-- | Compare the two engines with the event check off and with it on.  The
--   event report depends on the environment variable, and @ExamplesSpec@ turns
--   it on for the whole process; the bracket makes both states explicit here
--   whatever order the suite runs in.
agrees :: IO (Either String String, Either String String) -> Expectation
agrees pair = do
  (plainI, plainC) <- withoutEventCheck pair
  plainC `shouldBe` plainI
  (eventI, eventC) <- withEventCheck pair
  eventC `shouldBe` eventI

withoutEventCheck :: IO a -> IO a
withoutEventCheck action =
  bracket (lookupEnv "MARRAN_CHECK_EVENTS") restore $ \_ ->
    unsetEnv "MARRAN_CHECK_EVENTS" >> action
  where
    restore (Just v) = setEnv "MARRAN_CHECK_EVENTS" v
    restore Nothing = unsetEnv "MARRAN_CHECK_EVENTS"

withEventCheck :: IO a -> IO a
withEventCheck action =
  bracket (lookupEnv "MARRAN_CHECK_EVENTS") restore $ \_ ->
    setEnv "MARRAN_CHECK_EVENTS" "1" >> action
  where
    restore (Just v) = setEnv "MARRAN_CHECK_EVENTS" v
    restore Nothing = unsetEnv "MARRAN_CHECK_EVENTS"

programs :: [(String, T.Text)]
programs =
  [ ("scalars", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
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
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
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
  -- A `let` evaluates its right-hand side where it stands and binds the cell
  -- the interpreter binds: the name is not a fresh cell, a pair pattern forces
  -- only the subject, and a wildcard keeps its component unforced.
  , ("let", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (x Int) : {Output} Int ="
      , "  sayn 'noisy';"
      , "  + x 1"
      , ""
      , "funct main () : {Output} () ="
      , "  let x = 5 in sayn x;"
      , "  let (a, b) = (1, 2) in sayn (+ a b);"
      , "  let (a, (b, c)) = (1, (2, 3)) in sayn (+ a (+ b c));"
      , "  let x = sayn 'first' in sayn 'second';"
      , "  let _ = sayn 'wildcard' in sayn 'kept';"
      , "  val lazy = noisy 5;"
      , "  let (_, b2) = (lazy, 4) in sayn b2;"
      , "  let named = lazy in sayn (=== named lazy);"
      , "  let a = 1 in let a = 2 in sayn a;"
      , "  ()"
      ])
  -- A local function that calls itself is a `val` or a recursive `let`.  The
  -- machine ties the knot by making the closure capture the cell the binding
  -- names, so a self-call and an outside call see one binding and `===` agrees.
  , ("local-recursion", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct sum_to (n Int) : Int ="
      , "  val rec go : Int -> Int -> Int = {(i Int) (acc Int) ="
      , "    if == i 0 then acc else go (- i 1) (+ acc i)};"
      , "  go n 0"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (sum_to 5);"
      , "  val rec down : Int -> Int = {(m Int) ="
      , "    if == m 0 then 0 else down (- m 1)};"
      , "  sayn (down 3);"
      , "  sayn (=== down down);"
      , "  let rec count : Int -> Int = {(k Int) ="
      , "    if == k 0 then 0 else count (- k 1)} in sayn (count 4);"
      , "  ()"
      ])
  -- A `let rec` whose right-hand side names itself ties the same knot as a
  -- `val rec`: the binding's cell is filled with the delayed computation.
  , ("let-self-cell", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  let rec a = snd (({(x Int) : Int = a}), 1) in sayn (show a)"
      ])
  -- A `let rec` that does not mention itself is an alias of the right-hand
  -- side's cell, while an unused `val rec` still makes its own cell.
  , ("rec-alias", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  val y = 1;"
      , "  let rec x = y in sayn (=== x y);"
      , "  val rec z = y;"
      , "  sayn (=== z y)"
      ])
  -- A signed literal has the sign in the token, while `- 1` is the operator.
  , ("negative-literals", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (-1);"
      , "  sayn (-3.5);"
      , "  sayn (-0x10);"
      , "  sayn ((- 1) 3)"
      ])
  -- A type-directed function consumes one representation per hidden parameter
  -- before its value arguments.  A literal `with [T]` boxes a representation,
  -- and forwarding the function's own hidden parameter passes its cell on.
  , ("type-directed", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct read_as [T] (s String) : {Error} T = parse with [T] s"
      , ""
      , "funct relay [T] (s String) : {Error} T = read_as with [T] s"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (read_as with [Int] '42');"
      , "  sayn (relay with [Float] '2.5');"
      , "  sayn (relay with [Boolean] 'true');"
      , "  sayn (try {u = read_as with [Int] 'oops'} {e = length e});"
      , "  ()"
      ])
  -- A type-directed lambda is a declared function in miniature: its type
  -- parameters are leading hidden slots, so a `with [Int]` on the name feeds
  -- the representation before the value argument.  An `imm` copy freezes the
  -- cells the lambda closes over, and two readers run the body separately.
  , ("typed-lambda", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  imm read = {[T] (s String) : T = parse with [T] s};"
      , "  sayn (read with [Int] '42');"
      , "  sayn (read with [Float] '2.5');"
      , "  sayn (read with [Int] '7');"
      , "  val ident = {[T] (x T) : T = x};"
      , "  sayn (ident with [Boolean] true);"
      , "  sayn (ident with [String] 'hi');"
      , "  ()"
      ])
  , ("calls", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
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
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (length 'hello');"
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
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct keep (x Int) : Int = x"
      , ""
      , "funct main () : {Output} () ="
      , "  val a = keep 7;"
      , "  sayn a;"
      , "  ()"
      ])
  , ("deferred-perform", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  val a = sayn 'one';"
      , "  sayn 'before';"
      , "  sayn a"
      ])
  , ("deferred-local", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct twice (x Int) : {Output} Int ="
      , "  sayn 'twice';"
      , "  * x 2"
      , ""
      , "funct main () : {Output} () ="
      , "  val y = twice 3;"
      , "  sayn 'before';"
      , "  sayn y"
      ])
  , ("deferred-unforced", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct twice (x Int) : {Output} Int ="
      , "  sayn 'twice';"
      , "  * x 2"
      , ""
      , "funct main () : {Output} () ="
      , "  val y = twice 3;"
      , "  sayn 'before'"
      ])
  , ("deferred-statement", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct twice (x Int) : {Output} Int ="
      , "  sayn 'twice';"
      , "  * x 2"
      , ""
      , "funct h () : {Output} Int ="
      , "  val a = twice 3;"
      , "  a"
      , ""
      , "funct main () : {Output} () ="
      , "  h ();"
      , "  sayn 'after'"
      ])
  , ("imm-copy", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy () : {Output} Int ="
      , "  sayn 'noisy';"
      , "  7"
      , ""
      , "funct main () : {Output} () ="
      , "  val a = noisy ();"
      , "  imm b = a;"
      , "  sayn a;"
      , "  sayn b"
      ])
  -- A parameter is a thunk in the interpreter, so a callee that forces it
  -- only when it needs it runs the argument's effect at that moment.  A
  -- compiled caller passes the cell along instead of running the argument
  -- before the call, and the compiled callee reaches it through a forced
  -- position.
  , ("deferred-parameter-component", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct keep (p (Int, Int)) : (Int, Int) = (fst p, 2)"
      , ""
      , "funct noisy () : {Output} (Int, Int) ="
      , "  sayn 'noisy';"
      , "  (1, 2)"
      , ""
      , "funct main () : {Output} () ="
      , "  keep (noisy ());"
      , "  sayn 'done'"
      ])
  , ("deferred-parameter-read", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct pair (p Int) : (Int, Int) = (+ p 1, 2)"
      , ""
      , "funct noisy () : {Output} Int ="
      , "  sayn 'noisy';"
      , "  41"
      , ""
      , "funct main () : {Output} () ="
      , "  pair (noisy ());"
      , "  sayn 'done'"
      ])
  -- The effect sits one aggregate deeper: `snd` hands the component cell on
  -- without forcing it, and only `+` reads it.
  , ("deferred-nested-component", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy () : {Output} Int ="
      , "  sayn 'noisy';"
      , "  41"
      , ""
      , "funct main () : {Output} () ="
      , "  val y = + (snd (1, noisy ())) 1;"
      , "  sayn 'before';"
      , "  sayn y"
      ])
  -- A native that never reads an argument keeps it a cell: the call runs
  -- where it stands, and the argument stays unevaluated for good.
  , ("lazy-native-argument", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy () : {Output} Int ="
      , "  sayn 'noisy';"
      , "  41"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (const 1 (noisy ()));"
      , "  sayn 'after'"
      ])
  -- The short-circuit connectives keep the interpreter's laziness even when
  -- they are compiled: the second operand is a cell that only a deciding
  -- first operand leaves unforced.
  , ("short-circuit", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy () : {Output} Boolean ="
      , "  sayn 'noisy';"
      , "  true"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (&& false (noisy ()));"
      , "  sayn (|| true (noisy ()));"
      , "  sayn (&& true (noisy ()));"
      , "  val d = && false (noisy ());"
      , "  sayn 'before';"
      , "  sayn d"
      ])
  -- A higher-order native applies the function only when it has an element
  -- to apply it to, so an empty array must not run the function's effect.
  , ("lazy-function-argument", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct makeF () : {Output} (Int -> Int) ="
      , "  sayn 'make';"
      , "  {x = + x 1}"
      , ""
      , "funct makeP () : {Output} (Int -> Boolean) ="
      , "  sayn 'make';"
      , "  {x = false}"
      , ""
      , "funct makeG () : {Output} (Int -> Int -> Int) ="
      , "  sayn 'make';"
      , "  {a = {b = + a b}}"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (array_length (map (makeF ()) []));"
      , "  sayn (array_length (filter (makeP ()) []));"
      , "  sayn (any (makeP ()) []);"
      , "  sayn (all (makeP ()) []);"
      , "  sayn (foldl (makeG ()) 7 []);"
      , "  sayn (foldr (makeG ()) 7 []);"
      , "  sayn (array_length (map (makeF ()) [1, 2]));"
      , "  sayn 'after'"
      ])
  -- `array_length` and `empty` read the array value without forcing an element.
  , ("array-measures", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy () : {Output} Int ="
      , "  sayn 'noisy';"
      , "  41"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (array_length [noisy (), noisy ()]);"
      , "  sayn (empty [noisy ()]);"
      , "  sayn (id 5);"
      , "  sayn (id (noisy ()));"
      , "  sayn 'after'"
      ])
  -- The floating-point operations are total: a division by zero is an IEEE
  -- infinity or NaN, not an `Error`, and a domain boundary is a NaN.
  , ("natives-float", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (+. 1.5 2.5);"
      , "  sayn (-. 1.0 0.5);"
      , "  sayn (*. 2.0 3.5);"
      , "  sayn (/. 1.0 0.0);"
      , "  sayn (%. 1.0 0.0);"
      , "  sayn (sqrt 2.0);"
      , "  sayn (pow 2.0 10.0);"
      , "  sayn (log 0.0);"
      , "  sayn (abs. (neg. 2.5));"
      , "  sayn (compare_float_total 1.0 2.0);"
      , "  sayn (to_float 3)"
      ])
  -- The string operations are total: a slice past the end is clamped, an
  -- empty needle is at zero, and `chars` builds fresh strings.
  , ("natives-strings", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (sub 1 3 'abcdef');"
      , "  sayn (sub 10 5 'abc');"
      , "  sayn (split ',' 'a,b,c');"
      , "  sayn (join '-' (split ',' 'a,b,c'));"
      , "  sayn (trim '  hi  ');"
      , "  sayn (upper 'aBc');"
      , "  sayn (lower 'AbC');"
      , "  sayn (replace 'a' 'x' 'banana');"
      , "  sayn (chars 'abc');"
      , "  sayn (index_of 'll' 'hello');"
      , "  sayn (index_of '' 'abc');"
      , "  sayn (== 'a' 'a');"
      , "  sayn (!= 'a' 'b');"
      , "  sayn (compare 'a' 'b');"
      , "  sayn (ends_with 'lo' 'hello')"
      ])
  -- A byte string is a flat buffer: every operation but `of_array`
  -- stays total, and `of_array` reports a byte outside 0..255.
  , ("natives-bytes", T.unlines
      [ "module Main"
      , "import @native Bytes [empty length at slice concat repeat of_array to_array compare append find split starts_with] import @native Output [sayn]"
      , ""
      , "funct bytes3 () : {Error} Bytes = of_array [65 66 67]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  val b = bytes3 ();"
      , "  sayn b;"
      , "  sayn (length b);"
      , "  sayn empty;"
      , "  sayn (to_array b);"
      , "  sayn (slice 1 1 b);"
      , "  sayn (repeat 2 b);"
      , "  sayn (append b b);"
      , "  sayn (compare b b);"
      , "  sayn (find (of_array [66]) b);"
      , "  sayn (split (of_array [66]) b);"
      , "  sayn (starts_with (of_array [65]) b)"
      ])
  -- A built-in effect that is not `Output`/`Error` reaches the interpreter's
  -- global handler from compiled code too.
  , ("natives-system", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output; System} () ="
      , "  sayn (args ());"
      , "  sayn (hostname ())"
      ])
  , ("fallback", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct label (n Int) : String ="
      , "  match (n) to"
      , "  | 0 => 'zero'"
      , "  | _ => 'other'"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (label 0);"
      , "  ()"
      ])
  , ("closures", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct apply (f Int -> Int) (x Int) : Int = f x"
      , ""
      , "funct main () : {Output} () ="
      , "  val base = 10;"
      , "  val offset = {x = + x base};"
      , "  sayn (offset 5);"
      , "  val twice = {x = * 2 x};"
      , "  sayn (apply twice 21);"
      , "  val make = {(a Int) = {x = + x a}};"
      , "  val add5 = make 5;"
      , "  sayn (add5 7);"
      , "  sayn ({x = * x x} 6);"
      , "  ()"
      ])
  , ("partials", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct add3 (a Int) (b Int) (c Int) : Int = + (+ a b) c"
      , ""
      , "funct main () : {Output} () ="
      , "  val g = add3 1;"
      , "  val h = g 2;"
      , "  sayn (h 3);"
      , "  val inc = + 1;"
      , "  sayn (inc 41);"
      , "  sayn (({a = {b = + a b}} 2) 3);"
      , "  sayn ({a = {b = {c = + (+ a b) c}}} 1 2 3);"
      , "  ()"
      ])
  , ("over-application", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct adder (a Int) : (Int -> Int) = {(b) = + a b}"
      , ""
      , "funct go () : Int = adder 1 2"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (adder 3 4);"
      , "  sayn (go ());"
      , "  ()"
      ])
  , ("closure-effect", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (x Int) : {Output} Int ="
      , "  sayn 'noisy';"
      , "  + x 1"
      , ""
      , "funct main () : {Output} () ="
      , "  val d = noisy 5;"
      , "  val f = {x = + x d};"
      , "  sayn 'before';"
      , "  sayn (f 1);"
      , "  val print = {x = sayn x};"
      , "  print 7;"
      , "  ()"
      ])
  , ("arrays", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct build (n Int) : [Int] = [n, + n 1, + n 2]"
      , ""
      , "funct main () : {Output} () ="
      , "  val xs = [1, 2, 3];"
      , "  sayn xs;"
      , "  sayn (array_length xs);"
      , "  sayn (build 5);"
      , "  val none = [];"
      , "  sayn (array_length none);"
      , "  ()"
      ])
  , ("pairs", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct swap (p (Int, String)) : (String, Int) = (snd p, fst p)"
      , ""
      , "funct main () : {Output} () ="
      , "  val p = (1, 'one');"
      , "  sayn (fst p);"
      , "  sayn (snd p);"
      , "  sayn p;"
      , "  val q = swap p;"
      , "  sayn q;"
      , "  sayn (fst q);"
      , "  ()"
      ])
  -- An element is a thunk in the interpreter, so its call waits for the
  -- aggregate to be forced.  `array_length` reads the array without descending, and
  -- showing it afterwards must run both elements, in order.
  , ("array-effects", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (x Int) : {Output} Int ="
      , "  sayn 'noisy';"
      , "  * x 2"
      , ""
      , "funct main () : {Output} () ="
      , "  val xs = [noisy 1, noisy 2];"
      , "  sayn 'before';"
      , "  sayn (array_length xs);"
      , "  sayn 'length';"
      , "  sayn xs;"
      , "  ()"
      ])
  -- The same for the two components of a pair: `fst` runs only the first,
  -- and showing the pair runs the second after it.
  -- A record is an environment of cells.  The literal writes its fields in a
  -- different order than the canonical one, so the read indices and the
  -- construction order have to agree, and a record crosses the function
  -- boundary in both directions.
  , ("records", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct point (a Int) (b Int) : #{val x Int; val y Int} ="
      , "  #{val y = b; val x = a}"
      , ""
      , "funct sum (r : #{val x Int; val y Int}) : Int ="
      , "  + r@x r@y"
      , ""
      , "funct label (r : #{val x Int; val inner #{val a Int; val b Int}; val c String}) : String ="
      , "  r@c"
      , ""
      , "funct shift (r : #{val x Int; val y Int}) (dx Int) : #{val x Int; val y Int} ="
      , "  #{r | val x = + r@x dx}"
      , ""
      , "funct main () : {Output} () ="
      , "  val p = #{val x = 1; val y = 2};"
      , "  sayn p@x;"
      , "  sayn p@y;"
      , "  sayn p;"
      , "  sayn (sum p);"
      , "  sayn (sum (point 3 4));"
      , "  sayn (shift p 10);"
      , "  sayn (sum (shift p 10));"
      , "  sayn p;"
      , "  val n = #{val inner = #{val b = 2; val a = 1}; val c = 'q'};"
      , "  sayn (label n);"
      , "  sayn n@inner@a;"
      , "  sayn n@inner;"
      , "  ()"
      ])
  -- A field is a thunk in the interpreter, so an effect inside a literal waits
  -- for the field to be forced.  Reading one field must not run another, and
  -- showing the record runs every field once, in canonical order.
  , ("record-effects", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (s String) : {Output} String ="
      , "  sayn s;"
      , "  ++ s '!'"
      , ""
      , "funct main () : {Output} () ="
      , "  val r = #{val b = noisy 'second'; val a = noisy 'first'};"
      , "  sayn 'before';"
      , "  sayn r@b;"
      , "  sayn 'between';"
      , "  sayn r@a;"
      , "  sayn r;"
      , "  ()"
      ])
  -- A statement forces only to weak head normal form, and a field read on its
  -- own forces the field it names: building the record runs neither field.
  , ("record-statements", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (s String) : {Output} String ="
      , "  sayn s;"
      , "  s"
      , ""
      , "funct main () : {Output} () ="
      , "  #{val a = noisy 'field'};"
      , "  val r = #{val b = noisy 'read'; val a = noisy 'skip'};"
      , "  r@b;"
      , "  sayn 'end';"
      , "  ()"
      ])
  -- A record with a mutable field is a compiled value too: the literal counts
  -- one creation, a read of the field counts a read, and the write replaces
  -- the field's cell in the record.  The record it builds also crosses into a
  -- compiled reader, so both engines have to agree on the layout the
  -- interpreter's environment already has, and the cell a `var` field names
  -- has to cross unchanged: the reader sees the write the caller made.
  , ("record-boundary", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct sum (r : #{val x Int; val y Int}) : Int ="
      , "  + r@x r@y"
      , ""
      , "funct twice (c #{var n Int}) : {Read} Int ="
      , "  + c@n c@n"
      , ""
      , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
      , "  var c = #{var n = 0};"
      , "  c@n := + c@n 1;"
      , "  sayn c@n;"
      , "  sayn (twice c);"
      , "  sayn (sum #{val x = 1; val y = 2});"
      , "  sayn (sum #{val y = 9; val x = 4})"
      ])
  -- A `val` whose right-hand side is not a lambda but names itself is a thunk
  -- in the interpreter: the machine makes the binding's cell and fills it with
  -- the delayed call of a block that captures that cell.  The right-hand side
  -- runs on the first force, and a self-read that does not force the name is
  -- fine.
  , ("self-cell", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  val rec a : Int = snd (({(x Int) : Int = a}), 1);"
      , "  sayn (show a);"
      , "  sayn (show a)"
      ])
  -- The same knot forced through itself: the read reaches the cell that is
  -- still being forced, which is the blackhole both engines report as E0020.
  , ("self-cell-blackhole", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct f (x Int) : Int = x"
      , ""
      , "funct main () : {Output} () ="
      , "  val rec a : Int = f a;"
      , "  sayn (show a)"
      ])
  -- An operation mentioned where a value stands is the interpreter's own
  -- binding: the root environment for a built-in, the handler stack for a
  -- name no binding names.  Applying the value calls the operation exactly as
  -- a direct call does.
  , ("operation-value", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect C"
      , "  send : Int -> Int -> Int"
      , "end"
      , ""
      , "funct use () : {C} Int ="
      , "  val g = send;"
      , "  val h = g 1;"
      , "  val k = send 1;"
      , "  + (h 2) (k 3)"
      , ""
      , "funct main () : {Output; C} () ="
      , "  sayn (show (under C to use ()"
      , "  handle"
      , "  | send a b => + a b"
      , "  | then s => s))"
      ])
  -- A built-in operation used as a value is the binding the interpreter made
  -- once in its root environment, so binding it to a name and calling that
  -- name runs the operation.
  , ("operation-value-root", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  let print = sayn in"
      , "  print 9"
      ])
  -- The value of a name two installed effects provide is the ambiguity the
  -- interpreter's lookup reports, at the position of the name.
  , ("operation-value-ambiguous", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect A"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "effect B"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct main () : {Output; A; B} () ="
      , "  sayn (show (under A to"
      , "    (under B to"
      , "      (val p = ask; p ())"
      , "    handle"
      , "    | ask c => 20"
      , "    | then s => s)"
      , "  handle"
      , "  | ask c => 10"
      , "  | then s => s))"
      ])
  -- A lambda built outside the handlers is called under both of them, so the
  -- operation it names has two providers.  The diagnostic is the interpreter's.
  , ("operation-ambiguous", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect A"
      , "  ping : () -> Int"
      , "end"
      , ""
      , "effect B"
      , "  ping : () -> Int"
      , "end"
      , ""
      , "funct keep (x () -> {A} Int) : {A} #{ val f : () -> {A} Int } ="
      , "  #{ val f = x }"
      , ""
      , "funct main () : {Output; A; B} () ="
      , "  val r = keep {ping ()};"
      , "  sayn (under A to"
      , "    (under B to"
      , "      (r@f) ()"
      , "    handle"
      , "    | ping c => 2"
      , "    | then s => s)"
      , "  handle"
      , "  | ping c => 1"
      , "  | then s => s)"
      ])
  , ("pair-effects", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (x Int) : {Output} Int ="
      , "  sayn 'noisy';"
      , "  * x 2"
      , ""
      , "funct mark (s String) : {Output} String ="
      , "  sayn 'mark';"
      , "  s"
      , ""
      , "funct main () : {Output} () ="
      , "  val p = (noisy 1, mark 'tail');"
      , "  sayn 'before';"
      , "  sayn (fst p);"
      , "  sayn 'after';"
      , "  sayn p;"
      , "  ()"
      ])
  -- A constructor is a value with its case and one cell per field.  A nullary
  -- constructor is the value itself, a case with fields is a function, and an
  -- enumeration crosses the function boundary in both directions.
  , ("enums", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum Maybe[a]"
      , "  | None"
      , "  | Some (val value a)"
      , "  | Both (val first a) (val second a)"
      , ""
      , "funct wrap (x Int) : Maybe#[Int] = Some x"
      , ""
      , "funct none () : Maybe#[Int] = None"
      , ""
      , "funct keep (m Maybe#[Int]) : Maybe#[Int] = m"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (wrap 4);"
      , "  sayn (none ());"
      , "  sayn (Some 5);"
      , "  sayn None;"
      , "  sayn (Both 1 2);"
      , "  sayn (keep (Both 3 4));"
      , "  ()"
      ])
  -- A field of a case is a thunk in the interpreter, so an effect inside the
  -- constructor waits until the field is forced.  Showing the value runs every
  -- field once, in the order the case declares.
  , ("enum-effects", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum Pair"
      , "  | Pair (val left String) (val right String)"
      , ""
      , "funct noisy (s String) : {Output} String ="
      , "  sayn s;"
      , "  s"
      , ""
      , "funct main () : {Output} () ="
      , "  val p = Pair (noisy 'left') (noisy 'right');"
      , "  sayn 'before';"
      , "  sayn p;"
      , "  ()"
      ])
  -- A case may mention the enumeration itself, so a value of finite depth is
  -- built and printed without the layout expanding.
  , ("enum-recursive", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum Tree"
      , "  | Leaf"
      , "  | Node (val left Tree) (val right Tree) (val tag Int)"
      , ""
      , "funct leaf () : Tree = Leaf"
      , ""
      , "funct node (t Tree) (n Int) : Tree = Node t Leaf n"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (leaf ());"
      , "  sayn (node (leaf ()) 1);"
      , "  sayn (Node (node Leaf 2) (Node Leaf Leaf 3) 4);"
      , "  ()"
      ])
  -- `parse with [T]` is a type-directed native: the machine gets the type as
  -- a value from the @TYPE@ table and applies the native to it before the
  -- text.  Every shape a representation can take is exercised, so a wrong
  -- table entry or a wrong type argument would show in the output.
  , ("parse-scalars", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (parse with [Int] '42');"
      , "  sayn (parse with [Float] '2.5');"
      , "  sayn (parse with [String] '  hello  ');"
      , "  sayn (parse with [Boolean] 'true');"
      , "  sayn (parse with [Bytes] '[0x00, 0x0a, 0xff]')"
      ])
  -- An aggregate names its components, and an enumeration is described by
  -- the @ENUM@ table: the code never builds `Maybe`, but the declaration the
  -- type argument names still has to travel.
  , ("parse-aggregates", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "type P = #{val x Int; val y String}"
      , ""
      , "enum Maybe[a]"
      , "  | None"
      , "  | Some (val value a)"
      , ""
      , "type R = #{val m Maybe#[Int]; val n Int}"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (parse with [[Int]] '[1, 2, 3]');"
      , "  sayn (parse with [(Int, String)] '(1, \"one\")');"
      , "  sayn (parse with [P] '#{x = 1; y = \"one\"}');"
      , "  sayn (parse with [Maybe#[Int]] 'Some 5');"
      , "  sayn (parse with [R] '#{m = Some 5; n = 2}');"
      , "  sayn (parse with [[Maybe#[Int]]] '[Some 1, None]')"
      ])
  -- A binding postpones the parse, so a text that is not a value reports
  -- `Error` only when the cell is forced; a cell that is never forced stays
  -- silent.  A `try` around the parse sees the same message in both backends.
  , ("parse-late", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum Maybe[a]"
      , "  | None"
      , "  | Some (val value a)"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  val x = parse with [Int] '41';"
      , "  sayn (+ x 1);"
      , "  val p = parse with [Int];"
      , "  sayn (p '7');"
      , "  sayn (try {u = parse with [Int] 'oops'} {e = length e});"
      , "  try {u = sayn (parse with [Maybe#[Int]] 'Nope')} {e = sayn e};"
      , "  val bad = parse with [Int] 'still oops';"
      , "  sayn 'before'"
      ])
  -- A `var` field of an enumeration is a box cell; a pattern binder names the
  -- box, a read counts one `Read`, and an assignment moves the box and so
  -- changes the field.  A binder wrapped around a destructuring keeps the box
  -- while the inner pattern reads the current cell.
  , ("enum-var-mutation", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum Box | MkBox (var x : Int)"
      , ""
      , "enum PairBox | MkPairBox (var pair : (Int, Int))"
      , ""
      , "funct bump (b Box) : {Read; Rebind} () ="
      , "  match b to"
      , "    | #MkBox x => (x := + x 1; ())"
      , ""
      , "funct get (b Box) : {Read} Int ="
      , "  match b to"
      , "    | #MkBox x => x"
      , ""
      , "funct swap (b PairBox) : {Read; Rebind} () ="
      , "  match b to"
      , "    | #MkPairBox ((a, c) as whole) => (whole := (c, a); ())"
      , ""
      , "funct first (b PairBox) : {Read} Int ="
      , "  match b to"
      , "    | #MkPairBox (a, _) => a"
      , ""
      , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
      , "  var b = MkBox 1;"
      , "  sayn (get b);"
      , "  bump b;"
      , "  sayn (get b);"
      , "  match b to"
      , "    | #MkBox x => (sayn x; x := * x 10; sayn x; ());"
      , "  sayn (get b);"
      , "  var p = MkPairBox (1, 2);"
      , "  sayn (first p);"
      , "  swap p;"
      , "  sayn (first p);"
      , "  sayn (match p to | #MkPairBox (_, c) => c);"
      , "  ()"
      ])

  -- Record patterns in `match`: partial, exact, nested, alias, refutable and
  -- guards, plus a `var` field binder that updates the field through a linked
  -- box and an alias around a destructuring.  The event counters must match
  -- the interpreter exactly.
  , ("record-patterns", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "type Box = #{ var x : Int; val label : String }"
      , "type Pure = #{ val x : Int; val label : String }"
      , "type Outer = #{ val inner : Pure; val n : Int }"
      , "type Q = #{ var pair : (Int, Int) }"
      , ""
      , "funct partial (b Box) : String ="
      , "  match b to"
      , "  | #{label; ...} => label"
      , ""
      , "funct exact (b Box) : {Read} Int ="
      , "  match b to"
      , "  | #{x; label} => + x (length label)"
      , ""
      , "funct nested (o Outer) : Int ="
      , "  match o to"
      , "  | #{inner = #{x = n; ...}; ...} => n"
      , ""
      , "funct refutable (b Box) : {Read} String ="
      , "  match b to"
      , "  | #{x = 0; ...} => 'zero'"
      , "  | #{x = n; ...} if > n 0 => 'pos'"
      , "  | _ => 'other'"
      , ""
      , "funct bump (b Box) : {Read; Rebind} Int ="
      , "  match b to"
      , "  | #{x; ...} => (x := + x 1; x)"
      , ""
      , "funct touch (b Box) : {Read} Int ="
      , "  match b to"
      , "  | #{x; ...} => x"
      , ""
      , "funct ignore (b Box) : Int ="
      , "  match b to"
      , "  | #{x = _; ...} => 0"
      , ""
      , "funct swap (q Q) : {Read; Rebind} Int ="
      , "  match q to"
      , "  | #{pair = ((a, b) as whole); ...} =>"
      , "      whole := (b, a);"
      , "      a"
      , ""
      , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
      , "  var b = #{var x = 1; val label = 'hi'};"
      , "  sayn (partial b);"
      , "  sayn (exact b);"
      , "  val p = #{val x = 4; val label = 'ok'};"
      , "  sayn (nested #{ val inner = p; val n = 9 });"
      , "  sayn (refutable b);"
      , "  var z = #{var x = 0; val label = 'z'};"
      , "  sayn (refutable z);"
      , "  sayn (touch b);"
      , "  sayn (bump b);"
      , "  sayn (touch b);"
      , "  sayn (ignore b);"
      , "  sayn (match b to | #{x; ...} => (sayn x; x := * x 10; sayn x; ()));"
      , "  sayn (touch b);"
      , "  var q = #{var pair = (1, 2)};"
      , "  sayn (swap q);"
      , "  sayn (q@pair);"
      , "  ()"
      ])

  -- A qualified native operator used as a backtick infix name compiles and
  -- resolves through the same alias table as an ordinary qualified name.
  , ("qualified-infix", T.unlines
      [ "module Main"
      , "import @native Numbers as N [+]"
      , "import @native Output [sayn]"
      , ""
      , "funct main () : {Output} () = sayn (1 `N::+` 2)"
      ])

  -- A `match` is a chain of tests: a literal and a constructor compare
  -- against a constant, a name binds the subject's cell, `as` binds the whole
  -- value, a tuple descends into both components, a guard runs after the
  -- pattern, and a nested `match` is a value of the outer clause.  The
  -- checker proves the clauses total, so no compiled code has to fail.
  , ("match", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum Shape"
      , "  | Dot"
      , "  | Circle (val r Int) (val tag String)"
      , "  | Rect (val w Int) (val h Int)"
      , ""
      , "funct area (s Shape) : Int ="
      , "  match (s) to"
      , "  | #Circle r tag => * r r"
      , "  | #Rect w h => * w h"
      , "  | #Dot => 0"
      , ""
      , "funct classify (s Shape) : String ="
      , "  match (s) to"
      , "  | #Circle 0 tag => tag"
      , "  | #Circle r tag as whole => tag"
      , "  | #Rect w h if < w h => 'tall'"
      , "  | #Rect w h => 'wide'"
      , "  | #Dot => 'dot'"
      , ""
      , "funct describe (n Int) : String ="
      , "  match (n) to"
      , "  | 0 => 'zero'"
      , "  | 1 2 3 as small => 'small'"
      , "  | m if < m 0 => 'negative'"
      , "  | _ => 'big'"
      , ""
      , "funct pair_kind (p (Int, Shape)) : String ="
      , "  match (p) to"
      , "  | (0, #Dot) => 'origin'"
      , "  | (n, #Circle r tag) if > r 3 => tag"
      , "  | (n, _) => 'other'"
      , ""
      , "funct nested (n Int) (s Shape) : String ="
      , "  match (n) to"
      , "  | 0 => (match (s) to"
      , "          | #Dot => 'zero-dot'"
      , "          | _ => 'zero-other')"
      , "  | _ => 'other'"
      , ""
      , "funct scalar (b Boolean) (f Float) (u ()) : String ="
      , "  match (b) to"
      , "  | true => (match (f) to"
      , "             | 1.5 => 'true-half'"
      , "             | _ => 'true-other')"
      , "  | false => (match (u) to"
      , "              | () => 'false-unit')"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (area (Circle 3 'c'));"
      , "  sayn (area (Rect 4 5));"
      , "  sayn (area Dot);"
      , "  sayn (classify (Circle 0 'tagged'));"
      , "  sayn (classify (Circle 9 'round'));"
      , "  sayn (classify (Rect 2 7));"
      , "  sayn (classify (Rect 8 3));"
      , "  sayn (classify Dot);"
      , "  sayn (describe 0);"
      , "  sayn (describe 2);"
      , "  sayn (describe (- 0 5));"
      , "  sayn (describe 99);"
      , "  sayn (pair_kind (0, Dot));"
      , "  sayn (pair_kind (1, Circle 5 'big'));"
      , "  sayn (pair_kind (1, Dot));"
      , "  sayn (nested 0 Dot);"
      , "  sayn (nested 1 Dot);"
      , "  sayn (scalar true 1.5 ());"
      , "  sayn (scalar true 2.5 ());"
      , "  sayn (scalar false 0.0 ());"
      , "  ()"
      ])
  -- The subject is forced where the match stands, even when the accepting
  -- clause is a wildcard, so a delayed call runs at the same point in both
  -- engines.  A pattern binding is the cells' value, not a copy: the bound
  -- name is a thunk exactly as the interpreter's clause environment has it.
  , ("match-effects", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy (x Int) : {Output} Int ="
      , "  sayn 'forced';"
      , "  x"
      , ""
      , "funct ignore (x Int) : {Output} Int ="
      , "  match (x) to"
      , "  | _ => 7"
      , ""
      , "funct keep (x Int) : Int ="
      , "  match (x) to"
      , "  | n => n"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (ignore (noisy 3));"
      , "  sayn (keep (noisy 4));"
      , "  ()"
      ])
  -- Recursion, direct and mutual, tail and not.  A tail call replaces the
  -- frame, and the accepting clause of a `match` is a tail position too, so
  -- the 5000-step loops turn into `TAILCALL`; a guard that rejects a clause
  -- falls through to the next one.  A partial application of a recursive
  -- function builds a closure.  The last binding holds a call that never
  -- returns; the interpreter never forces it and neither does the machine,
  -- because a recursive callee is never run at binding time.
  , ("recursion", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "enum List"
      , "  | Nil"
      , "  | Cons (val head Int) (val tail List)"
      , ""
      , "funct factorial (n Int) : Int ="
      , "  if < n 1 then 1 else * n (factorial (- n 1))"
      , ""
      , "funct sumto (n Int) (acc Int) : Int ="
      , "  if == n 0 then acc else sumto (pred n) (+ acc n)"
      , ""
      , "funct even (n Int) : Boolean ="
      , "  if == n 0 then true else odd (pred n)"
      , ""
      , "funct odd (n Int) : Boolean ="
      , "  if == n 0 then false else even (pred n)"
      , ""
      , "funct build (n Int) : List ="
      , "  if == n 0 then Nil else Cons n (build (pred n))"
      , ""
      , "funct total (xs List) : Int ="
      , "  match (xs) to"
      , "  | #Nil => 0"
      , "  | #Cons h t => + h (total t)"
      , ""
      , "funct count (xs List) (acc Int) : Int ="
      , "  match (xs) to"
      , "  | #Nil => acc"
      , "  | #Cons h t => count t (+ acc h)"
      , ""
      , "funct find (n Int) (target Int) : Int ="
      , "  match (n) to"
      , "  | 0 => 0"
      , "  | m if == m target => 100"
      , "  | m => find (pred m) target"
      , ""
      , "funct spin (n Int) : Int = spin (+ n 1)"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (factorial 5);"
      , "  sayn (sumto 5000 0);"
      , "  sayn (even 5000);"
      , "  sayn (odd 5000);"
      , "  sayn (total (build 100));"
      , "  sayn (count (build 2000) 0);"
      , "  sayn (find 600 597);"
      , "  val addFrom = sumto 100;"
      , "  sayn (addFrom 0);"
      , "  val never = spin 0;"
      , "  sayn 'lazy';"
      , "  ()"
      ])
  -- A clause without `resume` aborts the handled block: its result is the
  -- value of the whole `under`, and the rest of the body never runs.  `then`
  -- is applied to that result, exactly as it is to a normal return.  The body
  -- of the first handler forces a delayed operation, so the name has to reach
  -- the installed handler when the cell is forced, not when it was built.
  , ("handler-abort", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Ask"
      , "  ask : String -> Int;"
      , "  abort : Int -> Int"
      , "end"
      , ""
      , "funct guarded () : {Ask} Int ="
      , "  val n = ask 'only';"
      , "  val never = abort 0;"
      , "  + n never"
      , ""
      , "funct lazyBody () : {Ask} Int ="
      , "  val d = ask 'lazy';"
      , "  + d 1"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under Ask to guarded ()"
      , "    handle"
      , "    | ask label => 7"
      , "    | abort n => n);"
      , "  sayn (under Ask to guarded ()"
      , "    handle"
      , "    | ask label => 7"
      , "    | abort n => n"
      , "    | then x => * x 100);"
      , "  val k = 5;"
      , "  sayn (under Ask to guarded ()"
      , "    handle"
      , "    | ask label => k"
      , "    | abort n => n);"
      , "  sayn (under Ask to lazyBody ()"
      , "    handle"
      , "    | ask label => 40"
      , "    | abort n => n"
      , "    | then x => * x 2)"
      ])
  -- An aborting clause unwinds through the handlers installed inside its
  -- body: the outer `ask` stops the whole block, so the inner handler never
  -- contributes anything.
  , ("handler-nested", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Ask"
      , "  ask : String -> Int"
      , "end"
      , ""
      , "effect Ask2"
      , "  ask2 : String -> Int"
      , "end"
      , ""
      , "funct body () : {Ask; Ask2} Int ="
      , "  + (ask 'a') (ask2 'b')"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under Ask to (under Ask2 to body ()"
      , "    handle"
      , "    | ask2 s => 5)"
      , "    handle"
      , "    | ask s => 100)"
      ])
  -- A handler bound to a `val` is a delayed computation: the body performs
  -- nothing until the binding is forced, and forcing it later installs the
  -- handler under whatever stack is there at that moment.
  , ("handler-deferred", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Ask"
      , "  ask : String -> Int;"
      , "  stop : Int -> Int"
      , "end"
      , ""
      , "funct noisy () : {Output; Ask} Int ="
      , "  sayn 'body';"
      , "  ask 'q'"
      , ""
      , "funct main () : {Output} () ="
      , "  val y = (under Ask to noisy ()"
      , "    handle"
      , "    | ask label => 1"
      , "    | stop n => n"
      , "    | then x => * x 2);"
      , "  sayn 'after';"
      , "  sayn y;"
      , "  ()"
      ])
  -- A resuming clause continues the handled computation with the value the
  -- clause supplies; the continuation is one-shot, and `then` still runs on
  -- the value of the whole body.  The inner handler's continuation resumes the
  -- operation the outer handler never sees.
  , ("handler-resume", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Ask"
      , "  ask : String -> Int;"
      , "  stop : Int -> Int"
      , "end"
      , ""
      , "funct twice (label String) : {Ask} Int ="
      , "  + (ask label) (ask label)"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under Ask to twice 'ab'"
      , "    handle"
      , "    | ask label => resume (length label)"
      , "    | stop n => n);"
      , "  sayn (under Ask to (ask 'abcd')"
      , "    handle"
      , "    | ask label => resume (+ (length label) 1)"
      , "    | stop n => n"
      , "    | then x => * x 10);"
      , "  sayn (under Ask to (under Ask to ask 'q'"
      , "      handle"
      , "      | ask label => resume 3)"
      , "    handle"
      , "    | ask label => resume 4)"
      ])
  -- Inside a handled body the clause's operations are bound around the
  -- handler's environment, so an operation shadows a native or a local
  -- binding of the same name; outside the handler the name is what it was.
  , ("handler-shadow", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Pick"
      , "  min : Int -> Int -> Int"
      , "end"
      , ""
      , "funct nativeMin () : Int = min 3 2"
      , ""
      , "funct main () : {Output} () ="
      , "  val min = {(a Int) (b Int) = 999};"
      , "  sayn (under Pick to (min 1 2)"
      , "    handle"
      , "    | min a b => resume (+ (* a 10) b));"
      , "  sayn (min 3 2);"
      , "  sayn (nativeMin ());"
      , "  sayn (under Pick to (min 7 2)"
      , "    handle"
      , "    | min a b => resume (+ (* a 10) b)"
      , "    | then x => min x 3);"
      , "  ()"
      ])
  -- A clause's value is computed before its return becomes the resumption, so
  -- a `resume` under an `if` branch takes control where it stands.  Both
  -- engines evaluate the branch and continue the body with 1.
  , ("handler-resume-branch", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Ask"
      , "  ask : Int -> Int"
      , "end"
      , ""
      , "funct body () : {Ask} Int = ask 1"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under Ask to body ()"
      , "    handle"
      , "    | ask n => if == n 0 then 42 else resume n)"
      ])
  -- `resume` transfers control from any position: an `if` branch, an argument
  -- of a native, the right-hand side of a `let`, the body of a lambda the
  -- clause applies, and a statement before the clause's tail.  In every case
  -- the handled body continues with the resumed value, and the rest of the
  -- clause does not run.
  , ("resume-positions", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "effect Ask"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct body () : {Ask} Int = ask ()"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under Ask to body ()"
      , "    handle"
      , "    | ask c => if == 1 1 then resume 5 else 0);"
      , "  sayn (under Ask to body ()"
      , "    handle"
      , "    | ask c => + (resume 5) 1);"
      , "  sayn (under Ask to body ()"
      , "    handle"
      , "    | ask c => let v = resume 5 in v);"
      , "  sayn (under Ask to body ()"
      , "    handle"
      , "    | ask c => ({(x Int) = resume x}) 5);"
      , "  sayn (under Ask to body ()"
      , "    handle"
      , "    | ask c => sayn (resume 5); 7)"
      ])
  -- `error` is an ordinary operation of the built-in `Error` effect, so a
  -- compiled body performs it and a compiled clause catches it.  `/` and `%`
  -- report a zero divisor through the same effect, and `try` handles it
  -- without a clause in the program.
  , ("error-abort", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct boom () : {Error} Int = + 1 (error 'boom')"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under Error to (boom ())"
      , "    handle"
      , "    | error e => length e);"
      , "  sayn (under Error to (1 `/` 0)"
      , "    handle"
      , "    | error e => length e);"
      , "  sayn (under Error to (1 `%` 0)"
      , "    handle"
      , "    | error e => length e);"
      , "  sayn (try {u = boom ()} {e = * 10 (length e)});"
      , "  sayn (try {u = 8 `/` 2} {e = neg 1})"
      ])
  -- `try` evaluates its body where the interpreter does, and its second
  -- argument only on a caught error.  A binding keeps the call delayed, so a
  -- program that says something before forcing it still says it first.
  , ("error-deferred", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct work (n Int) : {Output; Error} () ="
      , "  val y = try {u = 10 `/` n} {e = neg 1};"
      , "  sayn 'before';"
      , "  sayn y"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  work 5;"
      , "  work 0"
      ])
  -- `assert` reports a failed condition through `Error`, so a `try` around it
  -- catches the message and a true condition keeps the value.
  , ("error-assert", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct chk (b Boolean) : {Error} Int ="
      , "  assert b 'bad condition';"
      , "  7"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (try {u = chk true} {e = 0});"
      , "  sayn (try {u = chk false} {e = length e})"
      ])
  -- The position a diagnostic reports belongs to the call that failed, not
  -- to the statement around it.  A tail call keeps its position as well: the
  -- division inside `bomb` is the last expression of its body, and both
  -- engines still name it.
  , ("span-tail-div", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct bomb () : {Error} Int = 1 `/` 0"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (bomb ())"
      ])
  -- A binding postpones the failing call; forcing the cell later must still
  -- report the call's own position, not the `sayn` that happened to force it.
  , ("span-deferred-assert", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  val a = assert false 'x';"
      , "  sayn a"
      ])
  -- A right-hand side that is not a call is still a thunk in the interpreter:
  -- its condition must not run before the binding is used, even though a
  -- compiled condition has no delayed form of its own.  The binding becomes a
  -- block of its own and the `if` runs on the first force.
  , ("deferred-if-binding", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct noisy () : {Output} Boolean ="
      , "  sayn 'cond';"
      , "  true"
      , ""
      , "funct main () : {Output} () ="
      , "  val c = noisy ();"
      , "  val d = if c then 1 else 2;"
      , "  sayn 'before';"
      , "  sayn d;"
      , "  sayn 'after'"
      ])
  -- A native named as a value is the binding the interpreter made once, so
  -- two mentions are the same address and `===` says so, exactly as it does
  -- in an interpreted run.  The value is also applicable.
  , ("native-value", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  val f = neg;"
      , "  sayn (=== f neg);"
      , "  sayn (f 7);"
      , "  val p = fst;"
      , "  sayn (=== p fst);"
      , "  sayn (p (1, 'x'))"
      ])
  -- The cell can also be forced by returning it: the tail expression is a
  -- local that holds the postponed call.
  , ("span-forced-tail", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  val a = assert false 'x';"
      , "  sayn 'before';"
      , "  a"
      ])
  ]

-- | Programs split over two modules.  @Main@ imports every declaration of
--   @Numbers@, so the compiled code has to cross the unit boundary: a
--   compiled callee becomes a block of the linked image, an interpreted one
--   goes through the AB8 adapter, and a delayed call keeps the interpreter's
--   call-by-need order.
modules :: [(String, [(FilePath, T.Text)])]
modules =
  [ ("forced-import", twoModules numbersForced mainForced)
  , ("delayed-import", twoModules numbersDelayed mainDelayed)
  , ("delayed-operation", twoModules numbersDelayed mainOperationArgument)
  , ("deferred-argument", twoModules numbersDelayed mainDeferredArgument)
  -- The recursive callee is called through an import; its own self calls
  -- stay inside its unit's image.
  , ("recursive-import", twoModules numbersRecursive mainRecursive)
  , ("mutual-modules", mutualModules)
  , ("deferred-alias", twoModules numbersTaint mainTaintAlias)
  , ("deferred-value", twoModules numbersTaint mainTaintValue)
  , ("deferred-branch", twoModules numbersTaint mainTaintBranch)
  , ("deferred-condition", twoModules numbersTaint mainTaintCondition)
  , ("deferred-snapshot", twoModules numbersSnapshot mainSnapshot)
  , ("closure-import", twoModules numbersClosure mainClosure)
  , ("closure-snapshot", twoModules numbersSnapshotClosure mainSnapshotClosure)
  , ("deferred-closure-snapshot", twoModules numbersDeferredClosure mainDeferredClosure)
  -- Each unit has its own record types, so the linker has to merge the two
  -- @TYPE@ tables into one sorted table and rewrite every constructor's index.
  , ("record-import", twoModules recordNumbers recordMain)
  -- Each unit declares an enumeration of its own, so the linker has to merge
  -- the @ENUM@ tables as well, and a constructor of the imported declaration
  -- reaches the compiled caller through the AB8 boundary.
  , ("enum-import", twoModules enumShapes enumMain)
  -- Both units compile a `match`, so the linker has to concatenate the two
  -- @PAT@ tables and rewrite every @MATCH@ operand to its entry in the merged
  -- one; each unit also has its own enumeration for the merged @ENUM@ table.
  , ("match-import", twoModules matchNumbers matchMain)
  -- An array pattern puts a jump target in an instruction of its own, so the
  -- linker has to rebase @ARRAYTEST@'s failure label like any other target
  -- when the unit's code lands at a later offset in the merged image.
  , ("array-import", twoModules arrayNumbers arrayMain)
  -- The effect is declared in one unit, performed by an interpreted function
  -- in another, and handled by compiled code in the entry unit.  The handler's
  -- unit never performs one of its operations itself, so the effect has to
  -- reach its @EFF@ table from the handler's clauses.
  , ("handler-import", [ ("Effects.marr", effectsAsk)
                       , ("Helper.marr", helperInterpreted)
                       , ("Main.marr", mainHandlerImport) ])
  -- The built-in `Error` effect crosses the unit boundary too: one unit
  -- performs `error`, divides and uses `try`, and the entry unit catches the
  -- operations with its own handler.  The linker has to merge the two @EFF@
  -- entries for `Error` and rebase the flat operation index of every
  -- `PERFORM`.
  , ("error-import", [ ("Errors.marr", errorsPerforming)
                     , ("Main.marr", mainErrorImport) ])
  -- The type argument names an enumeration another unit declares.  This unit
  -- cannot write that declaration's fields into its own @ENUM@ table, so the
  -- entry unit has to stay interpreted and the run falls back whole.
  , ("parse-import", [ ("Shapes.marr", parseShapes)
                     , ("Main.marr", parseImportMain) ])
  -- The failing division lives in another compiled unit.  The linked image
  -- has to carry the unit's @FILE@ and @SPAN@ tables, rebased to the merged
  -- instruction and file indices, or the machine reports the caller's call
  -- instead of the division.
  , ("span-import", twoModules spanNumbers spanMain)
  -- The failing call is in the second unit, so its span names the second
  -- @FILE@ entry: both the span's file index and the entry's path string are
  -- rebased when the image is linked.
  , ("span-import-entry", twoModules spanNumbers spanEntryMain)
  -- An imported declaration named as a value is the boundary's own closure:
  -- the linker keeps the import even when the callee was compiled, so both
  -- mentions are the interpreter's single binding and `===` agrees with it.
  , ("value-import", twoModules numbersForced mainValueImport)
  -- A declaration of the same unit named as a value: a private helper and a
  -- constructor are the one binding the interpreter made, reached through the
  -- unit's own name even though the header publishes only `main`.
  , ("own-value", [("Main.marr", ownUnitValue)])
  ]

twoModules :: T.Text -> T.Text -> [(FilePath, T.Text)]
twoModules numbers main = [("Numbers.marr", numbers), ("Main.marr", main)]

entryOf :: [(FilePath, T.Text)] -> T.Text
entryOf files = case [ s | (p, s) <- files, p == "Main.marr" ] of
  (s : _) -> s
  [] -> error "the module list has no Main.marr"

lookupModule :: String -> [(String, [(FilePath, T.Text)])] -> [(FilePath, T.Text)]
lookupModule name = \case
  ((n, files) : rest)
    | n == name -> files
    | otherwise -> lookupModule name rest
  [] -> error ("no module program " <> name)

numbersForced :: T.Text
numbersForced = T.unlines
  [ "module Numbers [one twice]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct one (x Int) : Int = + x 1"
  , ""
  , "funct twice (x Int) : Int = one (one x)"
  ]

-- | A unit that names its own private function and its own constructors as
--   values.  The header publishes only `main`, so the helper is reachable
--   only through the unit's self-import.
ownUnitValue :: T.Text
ownUnitValue = T.unlines
  [ "module Main [main]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Maybe[a]"
  , "  | None"
  , "  | Some (val value a)"
  , ""
  , "funct inc (x Int) : Int = + x 1"
  , ""
  , "funct main () : {Output} () ="
  , "  val f = inc;"
  , "  sayn (=== f inc);"
  , "  sayn (=== inc inc);"
  , "  sayn (f 1);"
  , "  val g = Some;"
  , "  sayn (=== g Some);"
  , "  sayn (=== Some Some);"
  , "  sayn (g 3);"
  , "  val n = None;"
  , "  sayn (=== n None);"
  , "  sayn (=== None None);"
  , "  match (g 3) to"
  , "  | #Some x => sayn x"
  , "  | #None => sayn 0;"
  , "  ()"
  ]

mainValueImport :: T.Text
mainValueImport = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [one twice]"
  , ""
  , "funct main () : {Output} () ="
  , "  val f = twice;"
  , "  sayn (=== f twice);"
  , "  sayn (f 20);"
  , "  val g = one;"
  , "  sayn (=== g one);"
  , "  sayn (g 1);"
  , "  val h = neg;"
  , "  sayn (=== h neg);"
  , "  sayn (h 3)"
  ]

mainForced :: T.Text
mainForced = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [one twice]"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (one 1);"
  , "  sayn (twice 40);"
  , "  ()"
  ]

numbersDelayed :: T.Text
numbersDelayed = T.unlines
  [ "module Numbers [noisy]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisy () : {Output} Int ="
  , "  sayn 'noisy';"
  , "  7"
  ]

-- | The import is bound to a @val@, so the interpreter defers the call until
--   the binding is forced.  A compiled caller that performed it eagerly would
--   print @noisy@ before @before@.
mainDelayed :: T.Text
mainDelayed = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy]"
  , ""
  , "funct main () : {Output} () ="
  , "  val x = noisy ();"
  , "  sayn 'before';"
  , "  sayn x;"
  , "  sayn x"
  ]

numbersRecursive :: T.Text
numbersRecursive = T.unlines
  [ "module Numbers [fact]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct fact (n Int) : Int ="
  , "  if < n 1 then 1 else * n (fact (- n 1))"
  ]

mainRecursive :: T.Text
mainRecursive = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [fact]"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (fact 5);"
  , "  sayn (+ (fact 0) (fact 3))"
  ]

-- | A delayed call is forced by an operation, which happens when the
--   operation is performed and not when the image is linked.  The import is
--   evaluated before @after@ in both engines.
mainOperationArgument :: T.Text
mainOperationArgument = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy]"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (noisy ());"
  , "  sayn 'after'"
  ]

-- | The interpreter delays the right-hand sides of @a@ and @b@, so neither
--   imported call is performed.  The applications that consume them take the
--   delayed form and run only when the bindings are forced, after @before@.
mainDeferredArgument :: T.Text
mainDeferredArgument = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy]"
  , ""
  , "funct inc (x Int) : Int = + x 1"
  , ""
  , "funct main () : {Output} () ="
  , "  val a = + (noisy ()) 1;"
  , "  val b = inc (noisy ());"
  , "  sayn 'before';"
  , "  sayn a;"
  , "  sayn b"
  ]

-- | The interpreter delays the cell an imported call produces and forces it
--   only when the value that needs it is forced.  A compiled declaration that
--   consumes such a cell makes the application take the delayed form, so the
--   effect still happens when the result is forced.  Each of these programs
--   is a different way to reach the cell: through an alias, through a native
--   application, through the value of a block, and through the condition of
--   an @if@.  The first three compile; the condition has no deferred form and
--   keeps its declaration with the interpreter.
numbersTaint :: T.Text
numbersTaint = T.unlines
  [ "module Numbers [noisy noisyBool]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisy () : {Output} Int ="
  , "  sayn 'noisy';"
  , "  7"
  , ""
  , "funct noisyBool () : {Output} Boolean ="
  , "  sayn 'cond';"
  , "  true"
  ]

mainTaintAlias :: T.Text
mainTaintAlias = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy]"
  , ""
  , "funct main () : {Output} () ="
  , "  val x = noisy ();"
  , "  val y = x;"
  , "  val z = + y 1;"
  , "  sayn 'before';"
  , "  sayn z"
  ]

mainTaintValue :: T.Text
mainTaintValue = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy]"
  , ""
  , "funct main () : {Output} () ="
  , "  val y = (val q = noisy (); q);"
  , "  val z = + y 2;"
  , "  sayn 'before';"
  , "  sayn z"
  ]

mainTaintBranch :: T.Text
mainTaintBranch = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy]"
  , ""
  , "funct main () : {Output} () ="
  , "  val x = noisy ();"
  , "  val y = if true then x else 1;"
  , "  val z = + y 2;"
  , "  sayn 'before';"
  , "  sayn z"
  ]

mainTaintCondition :: T.Text
mainTaintCondition = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisyBool]"
  , ""
  , "funct main () : {Output} () ="
  , "  val c = noisyBool ();"
  , "  val d = if c then 1 else 2;"
  , "  sayn 'before';"
  , "  sayn d"
  ]

-- | An @imm@ binding in an interpreted declaration copies the thunk, so
--   forcing the copy runs the imported call again.  When the argument is the
--   delayed cell compiled code built, the snapshot has to copy that cell the
--   same way instead of sharing the one force.
numbersSnapshot :: T.Text
numbersSnapshot = T.unlines
  [ "module Numbers [noisy store]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisy () : {Output} Int ="
  , "  sayn 'noisy';"
  , "  7"
  , ""
  , "funct store (x Int) : {Output} Int ="
  , "  imm y = x;"
  , "  sayn y;"
  , "  y"
  ]

mainSnapshot :: T.Text
mainSnapshot = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [noisy store]"
  , ""
  , "funct main () : {Output} () ="
  , "  val a = noisy ();"
  , "  sayn 'before';"
  , "  sayn (store a)"
  ]

-- | Closures cross the unit boundary in both directions: a compiled caller
--   passes a lambda to an imported function and applies the closure the
--   imported function returns.  The imported function itself compiles too, so
--   the call is patched to its block when the image is linked.
numbersClosure :: T.Text
numbersClosure = T.unlines
  [ "module Numbers [plus apply twice make]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct plus (a Int) (b Int) : Int = + a b"
  , ""
  , "funct apply (f Int -> Int) (x Int) : Int = f x"
  , ""
  , "funct twice (f Int -> Int) (x Int) : Int = f (f x)"
  , ""
  , "funct make (a Int) : (Int -> Int) = {x = + x a}"
  ]

mainClosure :: T.Text
mainClosure = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [plus apply twice make]"
  , ""
  , "funct main () : {Output} () ="
  , "  val inc = plus 1;"
  , "  sayn (inc 5);"
  , "  val dbl = {x = * 2 x};"
  , "  sayn (apply dbl 21);"
  , "  sayn (twice dbl 3);"
  , "  val plus10 = make 10;"
  , "  sayn (plus10 5);"
  , "  ()"
  ]

-- | The imported function keeps an @imm@, so it stays with the interpreter.
--   The compiled caller still passes it a lambda and applies the closure it
--   returns; the snapshot copies the compiled closure when the binding is
--   made, exactly as it copies the interpreter's own.
numbersSnapshotClosure :: T.Text
numbersSnapshotClosure = T.unlines
  [ "module Numbers [snap make]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct snap (f Int -> Int) (x Int) : {Output} Int ="
  , "  imm g = f;"
  , "  sayn (f x);"
  , "  g x"
  , ""
  , "funct make (a Int) : (Int -> Int) = {x = + x a}"
  ]

mainSnapshotClosure :: T.Text
mainSnapshotClosure = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [snap make]"
  , ""
  , "funct main () : {Output} () ="
  , "  val f = {x = * 2 x};"
  , "  sayn (snap f 4);"
  , "  val g = make 10;"
  , "  sayn (g 5);"
  , "  ()"
  ]

-- | The deferred application of a closure captures a cell that still holds a
--   deferred call.  The snapshot of the application must freeze the capture,
--   so each copy forces its own call, exactly as the interpreter's copied
--   thunk and its environment do.
numbersDeferredClosure :: T.Text
numbersDeferredClosure = T.unlines
  [ "module Numbers [snap]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct snap (x Int) : {Output} Int ="
  , "  imm y = x;"
  , "  sayn x;"
  , "  y"
  ]

mainDeferredClosure :: T.Text
mainDeferredClosure = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [snap]"
  , ""
  , "funct noisy (x Int) : {Output} Int ="
  , "  sayn 'noisy';"
  , "  + x 1"
  , ""
  , "funct main () : {Output} () ="
  , "  val d = noisy 5;"
  , "  val f = {z = + z d};"
  , "  val a = f 1;"
  , "  sayn (snap a);"
  , "  ()"
  ]

-- | Two modules that import each other.  The loader groups them into one
--   unit, so the call crosses a module inside the unit and the generator
--   emits a local block reference rather than a symbol import.
mutualModules :: [(FilePath, T.Text)]
mutualModules =
  [ ("Even.marr", T.unlines
      [ "module Even [even]"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import Odd [odd]"
      , ""
      , "funct even (n Int) : Int ="
      , "  if < n 1 then 1 else odd (- n 1)"
      ])
  , ("Odd.marr", T.unlines
      [ "module Odd [odd]"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import Even [even]"
      , ""
      , "funct odd (n Int) : Int ="
      , "  if < n 1 then 0 else even (- n 1)"
      ])
  , ("Main.marr", T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import Even [even]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (even 10);"
      , "  sayn (even 7)"
      ])
  ]

-- | Run a multi-module program in a fresh directory.  The loader reads the
--   imported files from the entry file's directory, and the plan is computed
--   against the same working directory the CLI uses, so relative paths in the
--   archive match what @build@ writes.
runModules :: Backend -> [(FilePath, T.Text)] -> IO (Either String String)
runModules backend files = withModules files $ \_ ->
  runSourceOnWithArgs backend "Main.marr" "" [] (entryOf files)

-- | The same program, but the TROLL run reads the artifacts @build@ wrote
--   instead of planning them in memory.
runBuilt :: [(FilePath, T.Text)] -> IO (Either String String)
runBuilt files = withModules files $ \_ -> do
  let mainSource = entryOf files
  prepared <- prepareInterfaces "Main.marr" mainSource
  typed <- prepareTyped "Main.marr" mainSource
  case (prepared, typed) of
    (Right elaborated, Right inferred) ->
      case planBuild "." defaultCompilerVersion builtinVersion
                     elaborated inferred of
        Left err -> pure (Left (T.unpack (bamseMessage err)))
        Right plan -> do
          written <- writeBuild "." plan
          case written of
            Left err -> pure (Left (T.unpack (bamseMessage err)))
            Right () -> runSourceOnWithArgs ViaTrollBuilt "Main.marr" "" []
                                        mainSource
    (Left failure, _) -> pure (Left (failureText failure))
    (_, Left failure) -> pure (Left (failureText failure))

withModules :: [(FilePath, T.Text)] -> (FilePath -> IO a) -> IO a
withModules files action = do
  dir <- freshDirectory
  bracket_
    (do createDirectoryIfMissing True dir
        mapM_ (\(p, s) -> TIO.writeFile (dir </> p) s) files)
    (removePathForcibly dir)
    (withCurrentDirectory dir (action dir))

freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "marran-troll-"
  hClose handle
  removePathForcibly path
  pure path

-- | A unit that builds and reads a record in its own layout.
recordNumbers :: T.Text
recordNumbers = T.unlines
  [ "module Numbers"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct point (a Int) (b Int) : #{val x Int; val y Int} ="
  , "  #{val x = a; val y = b}"
  , ""
  , "funct sum (r : #{val x Int; val y Int}) : Int ="
  , "  + r@x r@y"
  ]

-- | A different record type of its own, next to the imported one.  The two
--   entries do not share a sort position, so a constant that still pointed at
--   its unit's index would read the wrong layout.
recordMain :: T.Text
recordMain = T.unlines
  [ "module Main"
  , "import Numbers [point sum]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output} () ="
  , "  val only = #{val a = 5};"
  , "  sayn only@a;"
  , "  sayn (sum (point 2 3))"
  ]

-- | A unit that declares an enumeration another unit's type argument names.
parseShapes :: T.Text
parseShapes = T.unlines
  [ "module Shapes [Maybe None Some]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Maybe[a]"
  , "  | None"
  , "  | Some (val value a)"
  ]

-- | The type argument reaches an enumeration this unit does not declare, so
--   the declaration cannot be written here and the whole run stays
--   interpreted.
parseImportMain :: T.Text
parseImportMain = T.unlines
  [ "module Main"
  , "import Shapes [Maybe None Some]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (parse with [Maybe#[Int]] 'Some 5');"
  , "  sayn (Some 6);"
  , "  sayn None"
  ]

-- | A unit that declares its own enumeration and builds it.
enumShapes :: T.Text
enumShapes = T.unlines
  [ "module Shapes [Maybe None Some wrap none]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Maybe[a]"
  , "  | None"
  , "  | Some (val value a)"
  , ""
  , "funct wrap (x Int) : Maybe#[Int] = Some x"
  , ""
  , "funct none () : Maybe#[Int] = None"
  ]

-- | A second declaration of its own next to the imported one.  Both units fill
--   an @ENUM@ table, so the linker has to merge them; the imported constructor
--   reaches this unit through the AB8 boundary.
enumMain :: T.Text
enumMain = T.unlines
  [ "module Main"
  , "import Shapes [Maybe None Some wrap none]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Colour"
  , "  | Red"
  , "  | Green (val level Int)"
  , ""
  , "funct paint (c Colour) : Colour = c"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (Some 5);"
  , "  sayn None;"
  , "  sayn (wrap 2);"
  , "  sayn (none ());"
  , "  sayn Red;"
  , "  sayn (Green 3);"
  , "  sayn (paint (Green 4));"
  , "  ()"
  ]

-- | An enumeration and a compiled `match` over it.  @score@ is compiled in
--   this unit, so the caller reaches it as a block of the linked image.
matchNumbers :: T.Text
matchNumbers = T.unlines
  [ "module Numbers [Option None Some score]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Option[a]"
  , "  | None"
  , "  | Some (val value a)"
  , ""
  , "funct score (o Option#[Int]) : Int ="
  , "  match (o) to"
  , "  | #Some n if > n 10 => 100"
  , "  | #Some n => n"
  , "  | #None => 0"
  ]

-- | The caller has a compiled `match` of its own and also matches over the
--   imported declaration, so both @PAT@ tables end up in one archive.
matchMain :: T.Text
matchMain = T.unlines
  [ "module Main"
  , "import Numbers [Option None Some score]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct label (o Option#[Int]) : String ="
  , "  match (o) to"
  , "  | #Some n => 'some'"
  , "  | #None => 'none'"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (score (Some 5));"
  , "  sayn (score (Some 50));"
  , "  sayn (score None);"
  , "  sayn (label (Some 1));"
  , "  sayn (label None);"
  , "  ()"
  ]

-- | The first unit destructures arrays with a tail, so its compiled match
--   carries @ARRAYTEST@ instructions of its own.
arrayNumbers :: T.Text
arrayNumbers = T.unlines
  [ "module Numbers [shape total]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct shape (xs [Int]) : String ="
  , "  match (xs) to"
  , "  | [] => 'empty'"
  , "  | [a] => 'one'"
  , "  | [a b] => 'two'"
  , "  | [a; rest] => 'many'"
  , ""
  , "funct total (xs [Int]) : Int ="
  , "  match (xs) to"
  , "  | [] => 0"
  , "  | [a; rest] => + a (total rest)"
  ]

-- | The caller matches an imported array argument of its own, so both units
--   put their pattern tests into the merged image.
arrayMain :: T.Text
arrayMain = T.unlines
  [ "module Main"
  , "import Numbers [shape total]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct first_or (fallback Int) (xs [Int]) : Int ="
  , "  match (xs) to"
  , "  | [] => fallback"
  , "  | [a; _] => a"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (shape []);"
  , "  sayn (shape [1]);"
  , "  sayn (shape [1, 2]);"
  , "  sayn (shape [1, 2, 3]);"
  , "  sayn (total [1, 2, 3, 4]);"
  , "  sayn (first_or 0 [7, 8]);"
  , "  sayn (first_or 0 []);"
  , "  ()"
  ]

-- | A declared effect, shared by the two units that follow.
effectsAsk :: T.Text
effectsAsk = T.unlines
  [ "module Effects"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "effect Ask"
  , "  ask : String -> Int;"
  , "  abort : Int -> Int"
  , "end"
  ]

-- | The mutation keeps this declaration with the interpreter.  Its operation
--   therefore reaches the handler through the interpreter's own name lookup.
helperInterpreted :: T.Text
helperInterpreted = T.unlines
  [ "module Helper [helper]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Effects"
  , ""
  , "funct helper () : {Ask; Read; Rebind; Var} Int ="
  , "  var n = 0;"
  , "  n := ask 'x';"
  , "  + n 1"
  ]

-- | The entry unit compiles and installs the handler; the operation is
--   performed by the interpreted unit it calls.
mainHandlerImport :: T.Text
mainHandlerImport = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Helper [helper]"
  , "import Effects"
  , ""
  , "funct main () : {Output; Read; Rebind; Var} () ="
  , "  sayn (under Ask to helper ()"
  , "    handle"
  , "    | ask label => 41"
  , "    | abort n => n"
  , "    | then x => * x 2)"
  ]

-- | A unit that performs `Error` itself, divides, and handles the effect once
--   with `try`.  Every declaration here compiles on its own.
errorsPerforming :: T.Text
errorsPerforming = T.unlines
  [ "module Errors [boom safe guarded]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct boom () : {Error} Int = + 1 (error 'boom')"
  , ""
  , "funct safe (a Int) (b Int) : {Error} Int = a `/` b"
  , ""
  , "funct guarded () : {Error} Int ="
  , "  try {u = safe 1 0} {e = 42}"
  ]

spanNumbers :: T.Text
spanNumbers = T.unlines
  [ "module Numbers [blow]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct blow () : {Error} Int = 1 `/` 0"
  ]

spanMain :: T.Text
spanMain = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [blow]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (blow ())"
  ]

spanEntryMain :: T.Text
spanEntryMain = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [blow]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (1 `/` 0)"
  ]

-- | The entry unit installs the handler; the performed operation is compiled
--   in another unit, so the two @EFF@ entries for `Error` have to merge.
mainErrorImport :: T.Text
mainErrorImport = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Errors [boom safe guarded]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (guarded ());"
  , "  sayn (try {u = boom ()} {e = length e});"
  , "  sayn (under Error to (safe 8 2)"
  , "    handle"
  , "    | error e => neg 1);"
  , "  sayn (under Error to (safe 8 0)"
  , "    handle"
  , "    | error e => neg 2)"
  ]
