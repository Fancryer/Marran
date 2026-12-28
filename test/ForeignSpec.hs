{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Foreign declarations and the C boundary: what a module may declare, which
--   types may cross, how a call is typed, and what imports carry.
module ForeignSpec (foreignSpec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory,
                         removePathForcibly)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import ForeignPolicy (ForeignLibrary(..), ForeignPolicy(..), ffiAbiVersion)
import Suite (frontendSourceInPolicy, FrontendFailure(..))

-- | A policy that lets the test modules name their mock libraries.  The static
--   check never touches the files, so placeholder paths are enough.
testPolicy :: ForeignPolicy
testPolicy = ForeignPolicy
  { fpAllowed = allowed
  , fpLibraries = Map.fromList
      [ (name, ForeignLibrary ("lib" <> T.unpack name <> ".so") ffiAbiVersion)
      | name <- Set.toList allowed
      ]
  }
  where
    allowed = Set.fromList ["db", "lib", "other", "sqlite"]

-- | Run the front end on one module and keep only the rendered failure.
checkSource :: T.Text -> IO (Either String ())
checkSource src = checkSourceWithPolicy testPolicy src

checkSourceWithPolicy :: ForeignPolicy -> T.Text -> IO (Either String ())
checkSourceWithPolicy policy src = do
  r <- frontendSourceInPolicy policy [] "test.marr" src
  pure $ either (Left . frontFailureText) (const (Right ())) r

-- | Run the front end on a program whose imports live in temporary files.
checkFiles :: [(FilePath, T.Text)] -> T.Text -> IO (Either String ())
checkFiles files mainSrc = do
  tmp <- getTemporaryDirectory
  dir <- freshDirectory tmp
  forM_ files $ \(path, text) -> do
    let full = dir </> path
    createDirectoryIfMissing True (takeDirectory full)
    TIO.writeFile full text
  let mainPath = dir </> "Main.marr"
  TIO.writeFile mainPath mainSrc
  r <- frontendSourceInPolicy testPolicy [dir] mainPath mainSrc
  removePathForcibly dir
  pure $ either (Left . frontFailureText) (const (Right ())) r

freshDirectory :: FilePath -> IO FilePath
freshDirectory tmp = go (0 :: Int)
  where
    go n = do
      let dir = tmp </> ("marran-foreign-" <> show n)
      exists <- doesDirectoryExist dir
      if exists then go (n + 1) else do
        createDirectoryIfMissing True dir
        pure dir

-- | A complete module with a foreign effect, its type and one wrapper.
foreignBase :: T.Text
foreignBase = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "foreign 'sqlite' effect Sqlite"
  , "  'sqlite3_open' as open : String -> Db;"
  , "  'sqlite3_exec' as exec : (Db, String) -> CInt32;"
  , "  'sqlite3_close' as close : Db -> CInt32"
  , "end"
  , ""
  , "foreign 'sqlite' type Db close"
  ]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

expectOk :: IO (Either String ()) -> Expectation
expectOk r = r >>= \case
  Right () -> pure ()
  Left err -> expectationFailure ("unexpected failure:\n" ++ err)

expectError :: T.Text -> IO (Either String ()) -> Expectation
expectError needle r = r >>= \case
  Left err
    | T.unpack needle `isInfixOf` err -> pure ()
    | otherwise -> expectationFailure $ "expected `" ++ T.unpack needle
        ++ "` in:\n" ++ err
  Right () -> expectationFailure $ "expected error containing `"
    ++ T.unpack needle ++ "`"

foreignSpec :: Spec
foreignSpec = describe "foreign declarations and boundary typing" $ do
  describe "declarations" $ do
    it "accepts a foreign effect and type with scalar, tuple and callback operations" $
      expectOk $ checkSource $ T.unlines
        [ foreignBase
        , ""
        , "funct run (db Db) : {Sqlite} CInt32 ="
        , "  exec (db, 'select 1')"
        ]

    it "accepts a foreign type declared before its foreign effect" $
      expectOk $ checkSource $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "foreign 'db' type Db close"
        , ""
        , "foreign 'db' effect DbEffect"
        , "  'db_call' as call : Db -> CInt32;"
        , "  'db_close' as close : Db -> CInt32"
        , "end"
        ]

    it "rejects two foreign effect blocks for one logical library" $
      expectError "more than one foreign effect block declares library `db`" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect First"
          , "  'a' as f : String -> CInt32"
          , "end"
          , "foreign 'db' effect Second"
          , "  'b' as g : String -> CInt32"
          , "end"
          ]

    it "rejects a duplicate operation name" $
      expectError "declares the operation `f` twice" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : String -> CInt32;"
          , "  'b' as f : String -> CInt32"
          , "end"
          ]

    it "rejects a duplicate C symbol" $
      expectError "declares the C symbol `a` twice" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : String -> CInt32;"
          , "  'a' as g : String -> CInt32"
          , "end"
          ]

    it "rejects an effect row on a foreign operation" $
      expectError "cannot have an effect row" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : String -> {Error} CInt32"
          , "end"
          ]

    it "rejects a release operation that no foreign effect provides" $
      expectError "is not an operation of a foreign effect of library `db`" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as open : String -> CInt32"
          , "end"
          , "foreign 'db' type Db close"
          ]

    it "rejects a release operation from another library" $
      expectError "no foreign effect of library `db` is in scope" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'other' effect E"
          , "  'a' as close : String -> CInt32"
          , "end"
          , "foreign 'db' type Db close"
          ]

    it "rejects a release operation with the wrong parameter type" $
      expectError "must take exactly one parameter of type `Db`" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as close : String -> CInt32"
          , "end"
          , "foreign 'db' type Db close"
          ]

    it "rejects a release operation with a tuple parameter" $
      expectError "must take exactly one parameter of type `Db`" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as close : (Db, String) -> CInt32"
          , "end"
          , "foreign 'db' type Db close"
          ]

    it "rejects an ambiguous release operation from two effects of one library" $ do
      let provider = T.unlines
            [ "module Provider [type H effect First funct make_h]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "foreign 'db' effect First"
            , "  'p_open' as open_h : String -> H;"
            , "  'p_close' as close : H -> CInt32"
            , "end"
            , ""
            , "foreign 'db' type H close"
            , ""
            , "funct make_h () : {First} H = open_h 'x'"
            ]
          second = T.unlines
            [ "module Second [effect Second]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , "import Provider [type H]"
            , ""
            , "foreign 'db' effect Second"
            , "  's_close' as close : H -> CInt32"
            , "end"
            ]
      expectError "ambiguous release operation `close`" $
        checkFiles [("Provider.marr", provider), ("Second.marr", second)] $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import Provider [type H effect First funct make_h]"
          , "import Second [effect Second]"
          , ""
          , "funct run () : {First; Second} H ="
          , "  using h = make_h () in h"
          ]

    it "rejects a type parameter on a foreign declaration" $ do
      r1 <- checkSource $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "foreign 'db' effect E[T]"
        , "  'a' as f : String -> CInt32"
        , "end"
        ]
      r1 `shouldSatisfy` isLeft
      r2 <- checkSource $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "foreign 'db' type Db[T] close"
        ]
      r2 `shouldSatisfy` isLeft

  describe "boundary types" $ do
    it "accepts every C scalar, Boolean, String, Bytes, handles, opaque aliases and pure callbacks" $
      expectOk $ checkSource $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "opaque type Wrapped = CInt32"
        , ""
        , "foreign 'lib' effect Lib"
        , "  'c1'  as c1 : CInt8 -> CInt8;"
        , "  'c2'  as c2 : CInt16 -> CInt16;"
        , "  'c3'  as c3 : CInt32 -> CInt32;"
        , "  'c4'  as c4 : CInt64 -> CInt64;"
        , "  'c5'  as c5 : CUInt8 -> CUInt8;"
        , "  'c6'  as c6 : CUInt16 -> CUInt16;"
        , "  'c7'  as c7 : CUInt32 -> CUInt32;"
        , "  'c8'  as c8 : CUInt64 -> CUInt64;"
        , "  'c9'  as c9 : CSize -> CSize;"
        , "  'cf'  as cf : CFloat -> CFloat;"
        , "  'cd'  as cd : CDouble -> CDouble;"
        , "  'b'   as b : Boolean -> Boolean;"
        , "  's'   as s : String -> String;"
        , "  'bs'  as bs : Bytes -> Bytes;"
        , "  'w'   as w : Wrapped -> Wrapped;"
        , "  'h'   as h : Handle -> Handle;"
        , "  'cb'  as cb : (CInt32 -> CInt32) -> CInt32;"
        , "  'cl'  as close : Handle -> CInt32"
        , "end"
        , ""
        , "foreign 'lib' type Handle close"
        ]

    it "rejects Int and Float and points at the conversion builtins" $ do
      expectError "`Int`, which cannot cross the foreign boundary; convert it to a C scalar first (for example with `cint32_of_int`)" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : Int -> CInt32"
          , "end"
          ]
      expectError "`Float`, which cannot cross the foreign boundary; convert it to a C scalar first (for example with `cdouble_of_float`)" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : String -> Float"
          , "end"
          ]

    it "rejects records, enums, arrays, unit, Nothing and pair results" $ do
      let cases =
            [ ("#{val x : CInt32} -> CInt32", "is a record")
            , ("Colour -> CInt32", "is the enumeration `Colour`")
            , ("[CInt32] -> CInt32", "is an array")
            , ("() -> CInt32", "is `()`, which cannot cross the foreign boundary")
            , ("String -> Nothing", "is `Nothing`, which cannot cross")
            , ("String -> (CInt32, CInt32)", "is a pair; a pair is allowed only as the operation's tuple argument")
            ]
      forM_ cases $ \(sig, needle) ->
        expectError needle $ checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Colour | Red | Blue"
          , "foreign 'db' effect E"
          , "  'a' as f : " <> sig
          , "end"
          ]

    it "rejects an effectful callback" $
      expectError "a callback at the foreign boundary must be pure" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : (Int -> {E} Int) -> CInt32"
          , "end"
          ]

    it "rejects an unknown type name at the boundary" $
      expectError "names the type `Nope`, which is not a boundary type" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'db' effect E"
          , "  'a' as f : Nope -> CInt32"
          , "end"
          ]

    it "follows an opaque alias to its representation" $ do
      expectOk $ checkSource $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "opaque type Good = String"
        , "foreign 'db' effect E"
        , "  'a' as f : Good -> CInt32"
        , "end"
        ]
      expectError "`Int`, which cannot cross the foreign boundary" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "opaque type Bad = Int"
          , "foreign 'db' effect E"
          , "  'a' as f : Bad -> CInt32"
          , "end"
          ]

    it "substitutes the representation of a parameterised opaque alias" $ do
      expectOk $ checkSource $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "opaque type Box [T] = T"
        , "foreign 'db' effect E"
        , "  'a' as f : Box#[CInt32] -> CInt32"
        , "end"
        ]
      expectError "`Int`, which cannot cross the foreign boundary" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "opaque type Box [T] = T"
          , "foreign 'db' effect E"
          , "  'a' as f : Box#[Int] -> CInt32"
          , "end"
          ]

    it "rejects a recursive opaque alias" $
      expectError "mentions the recursive opaque type `Loop`" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "opaque type Loop = Loop"
          , "foreign 'db' effect E"
          , "  'a' as f : Loop -> CInt32"
          , "end"
          ]

  describe "foreign policy" $ do
    it "rejects a library that is not in the allowlist" $
      expectError "is denied" $
        checkSourceWithPolicy
          (ForeignPolicy (Set.empty) (fpLibraries testPolicy))
          foreignBase

    it "rejects a library that is missing from the manifest" $
      expectError "missing from the manifest" $
        checkSourceWithPolicy
          (ForeignPolicy (Set.singleton "sqlite") Map.empty)
          foreignBase

    it "rejects a manifest ABI version that differs from the compiler" $
      expectError "declares ABI version 2, but this compiler implements FFI ABI version 1" $
        checkSourceWithPolicy
          (ForeignPolicy (Set.singleton "sqlite")
            (Map.fromList
              [("sqlite", ForeignLibrary "libsqlite3.so" (ffiAbiVersion + 1))]))
          foreignBase

    it "accepts a library allowed by the command line and present in the manifest" $
      expectOk $ checkSourceWithPolicy
        (ForeignPolicy (Set.singleton "sqlite")
          (Map.fromList
            [("sqlite", ForeignLibrary "libsqlite3.so" ffiAbiVersion)]))
        (T.unlines
          [ foreignBase
          , ""
          , "funct run (db Db) : {Sqlite} CInt32 ="
          , "  exec (db, 'select 1')"
          ])

    it "checks every library the program declares" $
      expectError "`other` is denied" $
        checkSourceWithPolicy
          (ForeignPolicy (Set.singleton "db")
            (Map.fromList
              [ ("db", ForeignLibrary "libdb.so" ffiAbiVersion)
              , ("other", ForeignLibrary "libother.so" ffiAbiVersion)
              ]))
          (T.unlines
            [ "module Main"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "foreign 'db' effect Db"
            , "  'db_close' as close : DbHandle -> CInt32"
            , "end"
            , "foreign 'db' type DbHandle close"
            , ""
            , "foreign 'other' effect Other"
            , "  'other_close' as close : OtherHandle -> CInt32"
            , "end"
            , "foreign 'other' type OtherHandle close"
            ])

  describe "calls" $ do
    it "calls an operation with a tuple value and returns its raw C result" $
      expectOk $ checkSource $ T.unlines
        [ foreignBase
        , ""
        , "funct run (db Db) : {Sqlite} CInt32 ="
        , "  exec (db, 'select 1')"
        ]

    it "calls a single-argument operation directly" $
      expectOk $ checkSource $ T.unlines
        [ foreignBase
        , ""
        , "funct run () : {Sqlite} Db ="
        , "  open 'file'"
        ]

    it "rejects curried tuple components" $
      expectError "cannot unify" $
        checkSource $ T.unlines
          [ foreignBase
          , ""
          , "funct run (db Db) : {Sqlite} CInt32 ="
          , "  exec db 'select 1'"
          ]

    it "requires the operation's effect in the caller's row" $
      expectError "the body performs effects that the declared row does not allow: Sqlite" $
        checkSource $ T.unlines
          [ foreignBase
          , ""
          , "funct run (db Db) : CInt32 ="
          , "  exec (db, 'select 1')"
          ]

    it "does not add an Error effect to a foreign call" $
      expectOk $ checkSource $ T.unlines
        [ foreignBase
        , ""
        , "funct run (db Db) : {Sqlite} CInt32 ="
        , "  close db"
        ]

  describe "handlers" $ do
    it "rejects a Mårran handler around a foreign effect" $
      expectError "the foreign effect `Sqlite` cannot be handled by a Mårran handler" $
        checkSource $ T.unlines
          [ foreignBase
          , ""
          , "funct run () : CInt32 ="
          , "  under Sqlite to open 'file' handle"
          , "  | open s => 0"
          , "  | close db => 0"
          , "  | then x => x"
          ]

  describe "imports and renames" $ do
    let libraryModule = T.unlines
          [ "module Db [type Handle effect Sqlite funct open_db funct use_op]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "foreign 'sqlite' effect Sqlite"
          , "  'sqlite3_open' as open : String -> Handle;"
          , "  'sqlite3_close' as close : Handle -> CInt32"
          , "end"
          , ""
          , "foreign 'sqlite' type Handle close"
          , ""
          , "funct open_db () : {Sqlite} Handle = open 'file'"
          , ""
          , "funct use_op (h Handle) : {Sqlite} CInt32 = close h"
          ]

    it "imports a foreign effect and type and resolves renamed bindings" $
      expectOk $ checkFiles [("Db.marr", libraryModule)] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import Db [type Handle as Connection effect Sqlite as DB funct open_db]"
        , ""
        , "funct touch (h Connection) : {DB} CInt32 = close h"
        , ""
        , "funct both () : {DB} CInt32 ="
        , "  touch (open_db ())"
        , ""
        , "funct main () : () = ()"
        ]

    it "carries a renamed opaque type inside an imported foreign operation" $ do
      let provider = T.unlines
            [ "module Provider [type Wrapped effect Lib funct wrap]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "opaque type Wrapped = String"
            , ""
            , "foreign 'lib' effect Lib"
            , "  'c_call' as call : Wrapped -> CInt32"
            , "end"
            , ""
            , "funct wrap (x String) : Wrapped = x"
            ]
      expectOk $ checkFiles [("Provider.marr", provider)] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import Provider [type Wrapped as W effect Lib as L funct wrap]"
        , ""
        , "funct use (w W) : {L} CInt32 = call w"
        , ""
        , "funct make () : {L} CInt32 = use (wrap 'x')"
        , ""
        , "funct main () : () = ()"
        ]

  describe "using" $ do
    it "binds a foreign handle and closes it on exit from the body" $
      expectOk $ checkSource $ T.unlines
        [ foreignBase
        , ""
        , "funct run () : {Sqlite} CInt32 ="
        , "  using db = open 'file' in exec (db, 'select 1')"
        ]

    it "rejects acquiring a value that is not a foreign handle" $
      expectError "must acquire a foreign handle" $
        checkSource $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct run () : Int ="
          , "  using x = 1 in x"
          ]

    it "charges the close operation's effect even when the body is pure" $
      expectError "the body performs effects that the declared row does not allow: Sqlite" $
        checkSource $ T.unlines
          [ foreignBase
          , ""
          , "funct release_only (db Db) (n CInt32) : CInt32 ="
          , "  using h = db in n"
          ]

    it "allows the close operation's effect in the declared row" $
      expectOk $ checkSource $ T.unlines
        [ foreignBase
        , ""
        , "funct release_only (db Db) (n CInt32) : {Sqlite} CInt32 ="
        , "  using h = db in n"
        ]

    it "charges the local name of a renamed imported effect" $ do
      let libraryModule = T.unlines
            [ "module Db [type Handle effect Sqlite funct open_db]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "foreign 'sqlite' effect Sqlite"
            , "  'sqlite3_open' as open : String -> Handle;"
            , "  'sqlite3_close' as close : Handle -> CInt32"
            , "end"
            , ""
            , "foreign 'sqlite' type Handle close"
            , ""
            , "funct open_db () : {Sqlite} Handle = open 'file'"
            ]
      expectError "the body performs effects that the declared row does not allow: DB" $
        checkFiles [("Db.marr", libraryModule)] $ T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import Db [type Handle as Connection effect Sqlite as DB funct open_db]"
          , ""
          , "funct run (n CInt32) : CInt32 ="
          , "  using h = open_db () in n"
          ]
      expectOk $ checkFiles [("Db.marr", libraryModule)] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import Db [type Handle as Connection effect Sqlite as DB funct open_db]"
        , ""
        , "funct run () : {DB} Connection ="
        , "  using h = open_db () in h"
        ]
