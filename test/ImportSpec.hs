{-# LANGUAGE OverloadedStrings #-}

-- | Imports: what a module sees, what it offers, and what it hides.
--
--   The loader is the part of the front end that reads more than one file, so
--   its tests write a small program on disk and run it through 'runSource', the
--   same way @--run@ does.  A fixture is a map from a relative path to its
--   source, written into a fresh directory for every test, so no test can see
--   another's files and the repository keeps no library of its own.
module ImportSpec (iSpec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory,
                         removePathForcibly)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Morko.Lock (Lock(..), LockPackage(..), LockSource(..), renderLock)
import Version (mkVersion)
import Strict (runSource, runSourceWithInput)

-- | Run a program whose files are given as a map from a relative path to its
--   source.  The program itself is the file called @main.marr@.
--
--   The files are written under a directory of their own in the system
--   temporary directory, which is removed afterwards: a fixture must not leak
--   into the repository, and no two tests may see each other's modules.
runFiles :: [(FilePath, T.Text)] -> T.Text -> IO (Either String String)
runFiles files src = do
  tmp <- getTemporaryDirectory
  dir <- freshDirectory tmp
  forM_ files $ \(path, text) -> do
    let full = dir </> path
    createDirectoryIfMissing True (takeDirectory full)
    TIO.writeFile full text
  result <- runSource (dir </> "main.marr") "" src
  removePathForcibly dir
  pure result

-- | A directory name that does not exist yet.
freshDirectory :: FilePath -> IO FilePath
freshDirectory tmp = go (0 :: Int)
  where
    go n = do
      let dir = tmp </> ("marran-imports-" <> show n)
      exists <- doesDirectoryExist dir
      if exists then go (n + 1) else do
        createDirectoryIfMissing True dir
        pure dir

-- | The output of a run that must succeed, without the event reports the
--   interpreter may print.
printed :: Either String String -> Either String [String]
printed = fmap (filter (not . isReport) . lines)
  where
    isReport l = "EVENTS:" `isInfixOf` l || "EVENT-VIOLATION" `isInfixOf` l

-- | A fixture module: the names it exports and the names it keeps.
numbers :: T.Text
numbers = T.unlines
  [ "module Numbers [funct one]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct hidden (x Int) : Int = + x 100"
  , ""
  , "funct one (x Int) : Int = hidden x"
  ]

-- | A module that offers an enumeration and nothing else.  Naming a type whose
--   values cannot be written would be an export nobody could use, so the
--   constructors travel with it.
palette :: T.Text
palette = T.unlines
  [ "module Palette [enum Colour]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Colour | Red | Green"
  ]

-- | A module that imports 'numbers' and offers its own name.
doubler :: T.Text
doubler = T.unlines
  [ "module Doubler [funct two]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import numbers [_]"
  , ""
  , "funct two (x Int) : Int = one (one x)"
  ]

iSpec :: Spec
iSpec = describe "imports" $ do
  it "sees a name the imported module exports" $ do
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "keeps same-named exports of mutually importing modules apart" $ do
    let a = T.unlines
          [ "module A [funct value funct from_b]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import b [value as b_value]"
          , ""
          , "funct value () : Int = 10"
          , ""
          , "funct from_b () : Int = b_value ()"
          ]
        b = T.unlines
          [ "module B [funct value funct from_a]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import a [value as a_value]"
          , ""
          , "funct value () : Int = 20"
          , ""
          , "funct from_a () : Int = a_value ()"
          ]
    r <- runFiles [ ("a.marr", a), ("b.marr", b) ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import a [value as a_value from_b]"
      , "import b [value as b_value from_a]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (a_value ());"
      , "  sayn (b_value ());"
      , "  sayn (from_b ());"
      , "  sayn (from_a ())"
      ]
    printed r `shouldBe` Right ["10", "20", "20", "10"]

  it "imports and re-exports module constants" $ do
    let library = T.unlines
          [ "module Library [val answer val doubled]"
          , "import @native Numbers [+]"
          , ""
          , "module val answer : Int = + 20 22"
          , "funct twice (x Int) : Int = + x x"
          , "module val doubled : Int = twice answer"
          ]
        middle = T.unlines
          [ "module Middle [Library [val answer as ans]]"
          , "import library"
          ]
    r <- runFiles [ ("library.marr", library), ("middle.marr", middle) ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @native Numbers [+]"
      , "import middle [val ans]"
      , ""
      , "module val total : Int = + ans 1"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn total"
      ]
    printed r `shouldBe` Right ["43"]

  it "reports a missing module, naming where it looked" $ do
    r <- runFiles [] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import nowhere"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("cannot find the module `nowhere`" `isInfixOf`)
        err `shouldSatisfy` ("looked for:" `isInfixOf`)
      Right _ -> expectationFailure "a missing module must be a diagnostic"

  it "takes the whole export list when the import lists no names" $ do
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "suggests the module whose name the import misspells" $ do
    -- The candidates are the modules actually on disk beside the file; the
    -- paths that were tried would only repeat the spelling that failed.
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbrs"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("did you mean `numbers`?" `isInfixOf`)
      Right _ -> expectationFailure "a misspelled module must be a diagnostic"

  it "says a value the import brought is private, not misspelled" $ do
    -- `numbers` is imported whole, so `hidden` is a name the module has and
    -- its export list leaves out.  A did-you-mean for another name would send
    -- the reader looking for a typo that is not there.
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [_]"
      , ""
      , "funct main () : {Output} () = sayn (hidden 1)"
      ]
    case r of
      Left err -> err `shouldSatisfy`
        ("`hidden` is declared in `Numbers` but not exported" `isInfixOf`)
      Right _ -> expectationFailure "a private name must not be reachable"

  it "reports a native module that does not exist" $ do
    r <- runFiles [] $ T.unlines
      [ "module Main"
      , "import @native Nosuch"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("there is no native module `Nosuch`" `isInfixOf`)
        err `shouldSatisfy` ("native modules:" `isInfixOf`)
      Right _ -> expectationFailure "an unknown native module must be a diagnostic"

  it "hides a name the module did not export" $ do
    -- `numbers` exports `one` and keeps `hidden`, so the name is not in its
    -- table.  The import is where the mistake is, so the loader reports it
    -- there and says the name exists but is private: waiting for an `E0007`
    -- at a use three functions later would hide the cause.
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [hidden]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (hidden 1)"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`hidden` is not offered by the module `numbers.marr`" `isInfixOf`)
        err `shouldSatisfy` ("declared in numbers.marr but not exported" `isInfixOf`)
      Right out -> expectationFailure $
        "an unexported name must not be importable, got: " ++ take 300 out

  it "reports a name the source never had, listing the ones it has" $ do
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [nosuch]"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`nosuch` is not offered by the module `numbers.marr`" `isInfixOf`)
        err `shouldSatisfy` ("it offers: one" `isInfixOf`)
      Right _ -> expectationFailure "a name the source lacks must be a diagnostic"

  it "imports a single name from a bracketed list" $ do
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [one]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "renames an imported name with `as`" $ do
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [funct one as inc]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (inc 1);"
      , "  sayn (one 1)"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("E0007" `isInfixOf`)
      Right out -> expectationFailure $
        "an alias must replace the declared name, got: " ++ take 300 out

  it "reads a chain of imports in dependency order" $ do
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("doubler.marr", doubler)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import doubler [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (two 1)"
      ]
    printed r `shouldBe` Right ["201"]

  it "lets a module re-export a name it imported" $ do
    let middle = T.unlines
          [ "module Middle [funct one]"
          , "import numbers [funct one]"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import middle [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "re-exports a declaration from a qualified import with a group and an alias" $ do
    let middle = T.unlines
          [ "module Middle [numbers [funct one as uno]]"
          , "import numbers"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import middle [uno]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (uno 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "does not put a qualified re-export into the module's own scope" $ do
    let middle = T.unlines
          [ "module Middle [numbers [funct one]]"
          , "import numbers"
          , ""
          , "funct use (x Int) : Int = one x"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import middle [_]"
      , ""
      , "funct main () : Int = use 1"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("`one` is not in scope" `isInfixOf`)
      Right out -> expectationFailure $
        "a qualified re-export must not add an unqualified name: " ++ take 300 out

  it "brings enum constructors through a qualified re-export" $ do
    let middle = T.unlines
          [ "module Middle [palette [enum Colour]]"
          , "import palette"
          ]
    r <- runFiles
      [ ("palette.marr", palette)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import middle [enum Colour]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (match (Red) to | #Red => 1 | #Green => 2)"
      ]
    printed r `shouldBe` Right ["1"]

  it "reports a clash between two qualified re-exports" $ do
    let other = T.unlines
          [ "module Other [funct one]"
          , "funct one (x Int) : Int = x"
          ]
        middle = T.unlines
          [ "module Middle [numbers [funct one] other [funct one]]"
          , "import numbers"
          , "import other"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("other.marr", other)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import middle [_]"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`one` is exported more than once" `isInfixOf`)
        err `shouldSatisfy` ("rename one of them with `as`" `isInfixOf`)
      Right _ -> expectationFailure "a re-export clash must be a diagnostic"

  it "reports a qualified re-export of a module that was not imported qualified" $ do
    let middle = T.unlines
          [ "module Middle [numbers [funct one]]"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import middle [_]"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> err `shouldSatisfy`
        ("the module `numbers` is not imported by a qualified import" `isInfixOf`)
      Right _ -> expectationFailure "a missing qualified import must be a diagnostic"

  it "re-exports a native declaration from a qualified import" $ do
    let middle = T.unlines
          [ "module Middle [Output [sayn as shout]]"
          , "import @native Output"
          ]
    r <- runFiles [ ("middle.marr", middle) ] $ T.unlines
      [ "module Main"
      , "import middle [shout]"
      , ""
      , "funct main () : {Output} () = shout 'ok'"
      ]
    printed r `shouldBe` Right ["ok"]

  it "does not leak a private name through a re-export" $ do
    -- `Middle` re-exports `one` and has a private `hidden` of its own; the name
    -- resolves to the module that declared it, so `hidden` of `Numbers` stays
    -- invisible even though `Middle` imports it.
    let middle = T.unlines
          [ "module Middle [funct one]"
          , "import numbers [funct one]"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("middle.marr", middle)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import middle [hidden]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (hidden 1)"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`hidden` is not offered by the module `middle.marr`" `isInfixOf`)
        err `shouldSatisfy` ("it offers: one" `isInfixOf`)
      Right out -> expectationFailure $
        "a re-export must not carry a name the middle module did not have, got: " ++ take 300 out

  it "reports two imports that bring one name" $ do
    let other = T.unlines
          [ "module Other [funct one]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct one (x Int) : Int = + x 2"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("other.marr", other)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [_]"
      , "import other [_]"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("two imports bring `one`" `isInfixOf`)
      Right _ -> expectationFailure "a clash of two imports must be a diagnostic"

  it "keeps both names when one of them is renamed" $ do
    let other = T.unlines
          [ "module Other [funct one]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct one (x Int) : Int = + x 2"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("other.marr", other)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [_]"
      , "import other [funct one as two]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1);"
      , "  sayn (two 1)"
      ]
    printed r `shouldBe` Right ["101", "3"]

  it "lets the module's own declaration win over an import" $ do
    r <- runFiles [ ("numbers.marr", numbers) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import numbers [_]"
      , ""
      , "funct one (x Int) : Int = x"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["1"]

  it "exports its own name, not a shadowed import the export list names" $ do
    -- The module declares `concat` and imports the native one of the same
    -- name.  Its export list asks for `concat`: that is the declaration, and
    -- the import must not be published beside it.
    let shadowing = T.unlines
          [ "module Shadow [funct concat]"
          , "import @native Arrays [concat]"
          , "import @native Numbers [+]"
          , ""
          , "funct concat (x Int) : Int = + x 1"
          ]
    r <- runFiles [("shadow.marr", shadowing)] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import shadow [funct concat]"
      , ""
      , "funct main () : {Output} () = sayn (concat 1)"
      ]
    printed r `shouldBe` Right ["2"]

  it "keeps two private helpers of two modules apart" $ do
    let left = T.unlines
          [ "module Left [funct left]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct helper (x Int) : Int = + x 1"
          , ""
          , "funct left (x Int) : Int = helper x"
          ]
        right = T.unlines
          [ "module Right [funct right]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct helper (x Int) : Int = + x 100"
          , ""
          , "funct right (x Int) : Int = helper x"
          ]
    r <- runFiles
      [ ("left.marr", left)
      , ("right.marr", right)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import left [_]"
      , "import right [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (left 1);"
      , "  sayn (right 1)"
      ]
    printed r `shouldBe` Right ["2", "101"]

  it "checks a cycle as one block and runs it" $ do
    let x = T.unlines
          [ "module X [funct evenX]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import y [_]"
          , ""
          , "funct evenX (n Int) : Boolean ="
          , "  if == n 0 then true else oddY (- n 1)"
          ]
        y = T.unlines
          [ "module Y [funct oddY]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import x [_]"
          , ""
          , "funct oddY (n Int) : Boolean ="
          , "  if == n 0 then false else evenX (- n 1)"
          ]
    r <- runFiles
      [ ("x.marr", x)
      , ("y.marr", y)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import x [_]"
      , "import y [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (evenX 4);"
      , "  sayn (oddY 4)"
      ]
    printed r `shouldBe` Right ["true", "false"]

  it "finds the units of a directory import under its path" $ do
    r <- runFiles
      [ ("lib/numbers.marr", numbers) ]
      $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import 'lib/' [numbers [_]]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "accepts a directory import without a trailing slash" $ do
    r <- runFiles
      [ ("lib/numbers.marr", numbers) ]
      $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import 'lib' [numbers [_]]"
      , ""
      , "funct main () : {Output} () = sayn (one 1)"
      ]
    printed r `shouldBe` Right ["101"]

  it "joins nested directory units with or without a trailing slash" $ do
    let deeper = T.unlines
          [ "module Deeper [funct three]"
          , "import @native Numbers [+]"
          , ""
          , "funct three (x Int) : Int = + x 2"
          ]
        files = [ ("lib/sub/deeper.marr", deeper) ]
    forM_ ["'lib/sub/' [deeper [_]]", "'lib/sub' [deeper [_]]"] $ \line -> do
      r <- runFiles files $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import " <> line
        , ""
        , "funct main () : {Output} () = sayn (three 1)"
        ]
      printed r `shouldBe` Right ["3"]

  it "runs a package module through @package, aliases and a wildcard" $ do
    let lock = renderLock (Lock
          [ LockPackage
              { lockName = "tui"
              , lockVersion = mkVersion 0 1 0 []
              , lockSource = RegistryLock
                  "https://example.test/tui.tar.gz"
                  ("sha256:" <> T.replicate 64 "a")
              , lockModules = "."
              , lockDeps = []
              }
          ])
        widgets = T.unlines
          [ "module Widgets [funct draw]"
          , "funct draw (x Int) : Int = x"
          ]
    r <- runFiles
      [ ("morko.lock", lock)
      , (".marran/packages/tui/Widgets.marr", widgets)
      ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import @tui as T Widgets as W [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (draw 3);"
      , "  sayn (W::draw 4);"
      , "  sayn (T::W::draw 5)"
      ]
    printed r `shouldBe` Right ["3", "4", "5"]

  it "names the module after its header, not after its file" $ do
    -- The file is `odd_name.marr` and the header says `Renamed`; an import
    -- finds the file by path and the diagnostic would quote the header.  The
    -- check here is that the two need not agree.
    let renamed = T.unlines
          [ "module Renamed [funct one]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct one (x Int) : Int = + x 1"
          ]
    r <- runFiles [ ("odd_name.marr", renamed) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import odd_name [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["2"]

  it "runs only the entry module's `main`" $ do
    -- A library may have a `main` of its own; importing it must not call it.
    let library = T.unlines
          [ "module Library [funct one]"
          , "import @native Output [sayn]"
          , "import @native Numbers [+]"
          , ""
          , "funct main () : {Output} () = sayn 'library main'"
          , ""
          , "funct one (x Int) : Int = + x 1"
          ]
    r <- runFiles [ ("library.marr", library) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import library [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (one 1)"
      ]
    printed r `shouldBe` Right ["2"]

  it "reports an export the module does not have" $ do
    let broken = T.unlines
          [ "module Broken [funct missing]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          ]
    r <- runFiles [ ("broken.marr", broken) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import broken [_]"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("cannot be exported" `isInfixOf`)
      Right _ -> expectationFailure "an export of an unknown name must be a diagnostic"

  it "gives a module the native names only of the modules it imported" $ do
    let narrow = T.unlines
          [ "module Narrow [funct run]"
          , "import @native Output [sayn]"
          , ""
          , "funct run () : {Output} () = sayn 'ok'"
          ]
    r <- runFiles [ ("narrow.marr", narrow) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import narrow [_]"
      , ""
      , "funct main () : {Output} () = run ()"
      ]
    printed r `shouldBe` Right ["ok"]

  it "offers a native name its export list names" $ do
    -- The valve for the rule below: a module that wants an importer to see a
    -- builtin writes it in the export list, and it travels with the rest of
    -- the interface.  The rename makes the point: `Main` calls `m`, and only
    -- `Loud` can have offered it under that spelling.
    let loud = T.unlines
          [ "module Loud [funct run funct map]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct run () : [Int] = map {x = + x 1} [1, 2]"
          ]
    r <- runFiles [ ("loud.marr", loud) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import loud [funct run funct map as m]"
      , ""
      , "funct main () : {Output} () = sayn (m {x = * x 2} (run ()))"
      ]
    printed r `shouldBe` Right ["[4, 6]"]

  it "does not re-export native names without an export list" $ do
    -- There are no implicit re-exports: a file without an export list offers
    -- only its own declarations.  `import @native` is how a file gets `sayn`
    -- for itself, not a promise to offer it, so an importer that asks for the
    -- name is told the source does not have it.
    let quiet = T.unlines
          [ "module Quiet"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct one () : Int = 1"
          ]
    r <- runFiles [ ("quiet.marr", quiet) ] $ T.unlines
      [ "module Main"
      , "import quiet [funct sayn]"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> err `shouldSatisfy`
        ("is not offered by the module `quiet.marr`" `isInfixOf`)
      Right _ -> expectationFailure "a native name must not be re-exported by default"

  it "does not re-export a source import without an export list" $ do
    -- The same rule for a source module: importing `one` here does not pass
    -- it on unless the export list names it.
    let quiet = T.unlines
          [ "module Quiet"
          , "import numbers [one]"
          , ""
          , "funct two (x Int) : Int = one x"
          ]
    r <- runFiles
      [ ("numbers.marr", numbers)
      , ("quiet.marr", quiet)
      ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import quiet [one]"
      , ""
      , "funct main () : {Output} () = sayn (one 1)"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`one` is not offered by the module `quiet.marr`" `isInfixOf`)
        err `shouldSatisfy` ("it offers:" `isInfixOf`)
        err `shouldSatisfy` ("two" `isInfixOf`)
      Right _ -> expectationFailure "a source import must not be re-exported without an export list"

  it "brings the constructors of an enumeration with its name" $ do
    -- `Colour` in a signature and `#Red` in a pattern are not enough: an
    -- expression has to be able to write `Red`, so the export list names the
    -- type and the import receives its values too.
    r <- runFiles [ ("palette.marr", palette) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import palette [_]"
      , ""
      , "funct describe (c Colour) : String ="
      , "  match c to"
      , "  | #Red => 'red'"
      , "  | #Green => 'green'"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (describe Green)"
      ]
    printed r `shouldBe` Right ["green"]

  it "brings constructors through an export list that names only the enum" $ do
    -- The module has an export list and `Red` is not in it by name; the type it
    -- belongs to is, and a type arrives with its values.
    let explicit = T.unlines
          [ "module Explicit [enum Colour]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Colour | Red | Green"
          ]
    r <- runFiles [ ("explicit.marr", explicit) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import explicit [enum Colour]"
      , ""
      , "funct main () : {Output} () = sayn Red"
      ]
    printed r `shouldBe` Right ["Red"]

  it "renames an enumerated type and keeps its constructors" $ do
    -- `as` renames the type this file writes; the constructors keep their
    -- declared names, because a constructor's name is not a type's.
    r <- runFiles [ ("palette.marr", palette) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import palette [enum Colour as Shade]"
      , ""
      , "funct describe (c Shade) : String ="
      , "  match c to"
      , "  | #Red => 'red'"
      , "  | #Green => 'green'"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (describe Red)"
      ]
    printed r `shouldBe` Right ["red"]

  it "takes a constructor named twice in one list as one name" $ do
    -- `Colour` already brings `Red`; naming it again is a second spelling of
    -- one declaration, not a second declaration.
    r <- runFiles [ ("palette.marr", palette) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import palette [enum Colour funct Red]"
      , ""
      , "funct main () : {Output} () = sayn Red"
      ]
    printed r `shouldBe` Right ["Red"]

  it "lets an export list rename one constructor and keep the others" $ do
    -- `enum Colour` alone would export `Red` as well; the explicit entry says
    -- `Crimson` instead, so the list has one spelling per value.
    let renamed = T.unlines
          [ "module Renamed [enum Colour funct Red as Crimson]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Colour | Red | Green"
          ]
    r <- runFiles [ ("renamed.marr", renamed) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import renamed [_]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn Crimson;"
      , "  sayn Green"
      ]
    printed r `shouldBe` Right ["Red", "Green"]

  it "reports two enums of one constructor name" $ do
    -- Two enumerations in one namespace cannot both own `Red`: a pattern
    -- `#Red` would name a type the checker cannot decide.
    let other = T.unlines
          [ "module Other [enum Shade]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Shade | Red | Blue"
          ]
    r <- runFiles
      [ ("palette.marr", palette)
      , ("other.marr", other)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import palette [_]"
      , "import other [_]"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("two imports bring `Red`" `isInfixOf`)
      Right _ -> expectationFailure "two constructors of one name must clash"

  it "keeps two enums of one constructor name apart when it is renamed" $ do
    -- A rename of the *type* leaves the constructor's name alone, and two
    -- `Red`s are still one name in one namespace.  The valve is naming the
    -- constructor itself and renaming it: the enum still arrives, its `Red`
    -- does not.
    let other = T.unlines
          [ "module Other [enum Shade]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Shade | Red | Blue"
          ]
    r <- runFiles
      [ ("palette.marr", palette)
      , ("other.marr", other)
      ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import palette [enum Colour]"
      , "import other [enum Shade funct Red as Crimson]"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn Red;"
      , "  sayn Blue;"
      , "  sayn Crimson"
      ]
    printed r `shouldBe` Right ["Red", "Blue", "Red"]

  it "renames a type inside the operation of an imported effect" $ do
    -- `effect Writer out : Mode -> ()` names `Mode` in its signature, so a
    -- file that writes `Mode` as `Speed` must see the operation at `Speed`
    -- too; otherwise the handler clause would bind a type the file cannot name.
    let lib = T.unlines
          [ "module Lib [effect Writer enum Mode]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Mode | Fast | Slow"
          , ""
          , "effect Writer"
          , "  out : Mode -> ()"
          , "end"
          ]
    r <- runFiles [ ("lib.marr", lib) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import lib [effect Writer as Save enum Mode as Speed]"
      , ""
      , "funct label (m Speed) : String ="
      , "  match m to"
      , "  | #Fast => 'fast'"
      , "  | #Slow => 'slow'"
      , ""
      , "funct main () : {Output} () ="
      , "  under Save to"
      , "    out Fast"
      , "  handle"
      , "  | out m => sayn (label m); resume ()"
      , "  | then x => x"
      ]
    printed r `shouldBe` Right ["fast"]

  it "renames a type inside an imported type alias" $ do
    let lib = T.unlines
          [ "module Lib [enum Colour type Colours]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "enum Colour | Red | Green"
          , ""
          , "type Colours = [Colour]"
          ]
    r <- runFiles [ ("lib.marr", lib) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import lib [enum Colour as Shade type Colours as Tones]"
      , ""
      , "funct first (xs Tones) : {Error} Shade = head xs"
      , ""
      , "funct main () : {Output; Error} () = sayn (first [Red, Green])"
      ]
    printed r `shouldBe` Right ["Red"]

  it "brings both namespaces when a name is a function and a type" $ do
    -- A module may declare `funct cell` and `type cell`; the two are one
    -- spelling in two namespaces, and a bare import of the module brings both,
    -- just as a bare import of a file brings everything it declares.
    r <- runFiles [ ("cell.marr", cellModule) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import cell [_]"
      , ""
      , "funct pick (x cell) : Int = x"
      , ""
      , "funct main () : {Output} () = sayn (pick (cell ()))"
      ]
    printed r `shouldBe` Right ["5"]

  it "keeps the namespace a name list writes" $ do
    let prog = T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import cell [type cell]"
          , ""
          , "funct pick (x cell) : Int = x"
          , ""
          , "funct main () : {Output} () = sayn (pick 3)"
          ]
    out <- runFiles [ ("cell.marr", cellModule) ] prog
    printed out `shouldBe` Right ["3"]

  it "reports the kind an import asked for against the kind the source has" $ do
    -- `[type cell]` in a module whose `cell` is a function is a wrong kind,
    -- not a typo: the note says which kind it is.
    let source = T.unlines
          [ "module Func [funct cell]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct cell () : Int = 5"
          ]
    r <- runFiles [ ("func.marr", source) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import func [type cell]"
      , ""
      , "funct main () : () = ()"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`cell` is not offered by the module `func.marr`" `isInfixOf`)
        err `shouldSatisfy` ("is a function in func.marr, not a type" `isInfixOf`)
      Right _ -> expectationFailure "a wrong kind in an import must be a diagnostic"

  it "reports the kind an export list asked for against the kind the file has" $ do
    r <- runFiles [] $ T.unlines
      [ "module Main [type run]"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , ""
      , "funct run () : () = ()"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("`run` is a function here, not a type" `isInfixOf`)
        err `shouldSatisfy` ("drop the kind" `isInfixOf`)
      Right _ -> expectationFailure "a wrong kind in an export list must be a diagnostic"

  it "keeps a local value beside an imported type of the same name" $ do
    -- Shadowing is per namespace: the file's own `funct cell` wins over the
    -- imported function, but the imported `type cell` is still the type, and
    -- the run must call the local function.
    r <- runFiles [ ("cell.marr", cellModule) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import cell [type cell]"
      , ""
      , "funct cell () : Int = 9"
      , ""
      , "funct pick (x cell) : Int = x"
      , ""
      , "funct main () : {Output} () = sayn (cell ())"
      ]
    printed r `shouldBe` Right ["9"]

  it "brings a function from one module and a type from another under one name" $ do
    let fun = T.unlines
          [ "module Fun [funct cell]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "funct cell () : Int = 4"
          ]
        typ = T.unlines
          [ "module Typ [type cell]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "type cell = Int"
          ]
    r <- runFiles [ ("fun.marr", fun), ("typ.marr", typ) ] $ T.unlines
      [ "module Main"
      , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
      , "import fun [_]"
      , "import typ [_]"
      , ""
      , "funct pick (x cell) : cell = x"
      , ""
      , "funct main () : {Output} () = sayn (pick (cell ()))"
      ]
    printed r `shouldBe` Right ["4"]

  it "passes the caller's type argument to a type-directed function in another module" $ do
    let lib = T.unlines
          [ "module Lib [funct parse_text]"
          , "import @native Conv [parse]"
          , ""
          , "funct parse_text [T] (s String) : {Error} T ="
          , "  parse with [T] s"
          ]
    r <- runFiles [ ("lib.marr", lib) ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import lib [funct parse_text]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (parse_text with [Int] '42')"
      ]
    printed r `shouldBe` Right ["42"]

  it "rejects a type-directed function called without its type argument" $ do
    let lib = T.unlines
          [ "module Lib [funct parse_text]"
          , "import @native Conv [parse]"
          , ""
          , "funct parse_text [T] (s String) : {Error} T ="
          , "  parse with [T] s"
          ]
    r <- runFiles [ ("lib.marr", lib) ] $ T.unlines
      [ "module Main"
      , "import @native Output [sayn]"
      , "import lib [funct parse_text]"
      , ""
      , "funct main () : {Output; Error} () ="
      , "  sayn (parse_text '42')"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("needs a type argument" `isInfixOf`)
      Right _ -> expectationFailure "a type-directed call without `with` must be rejected"

  it "lets a bound lambda use its own type parameter at run time" $ do
    r <- runSourceWithInput "typed_lambda.marr" "" $ T.unlines
      [ "funct main () : {Output; Error} () ="
      , "  imm read = {[T] (s String) : T = parse with [T] s};"
      , "  sayn (read with [Int] '42')"
      ]
    printed r `shouldBe` Right ["42"]

  describe "opaque types" $ do
    let opaqueModule = T.unlines
          [ "module A [type Id funct make funct in_show funct same funct parsed]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , ""
          , "opaque type Id = Int"
          , ""
          , "funct make (n Int) : Id = n"
          , "funct in_show (x Id) : String = show x"
          , "funct same (a Id) (b Id) : Boolean = == a b"
          , "funct parsed () : {Error} Id = parse with [Id] '42'"
          ]
        consumerModule = T.unlines
          [ "module B [funct report]"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import a [_]"
          , ""
          , "funct report () : {Output; Error} () ="
          , "  val x = make 5;"
          , "  sayn (show x);"
          , "  sayn (in_show x);"
          , "  sayn (same x (make 5));"
          , "  sayn (in_show (parsed ()));"
          , "  sayn x;"
          , "  sayn (same (trace 'v' x) x);"
          , "  sayn (show (parsed ()))"
          ]

    it "prints a placeholder outside its module and the representation inside" $ do
      r <- runFiles [ ("a.marr", opaqueModule), ("b.marr", consumerModule) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import b [_]"
        , ""
        , "funct main () : {Output; Error} () = report ()"
        ]
      printed r `shouldBe` Right
        ["<Id>", "5", "true", "42", "<Id>", "v: <Id>", "true", "<Id>"]

    it "rejects structural equality on a hidden opaque type outside its module" $ do
      r <- runFiles [ ("a.marr", opaqueModule) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import a [_]"
        , ""
        , "funct main () : {Output} () = sayn (== (make 1) (make 2))"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("`==` cannot compare a value of the opaque type `Id` outside the module that defines it" `isInfixOf`)
        Right _ -> expectationFailure "hidden opaque equality must be rejected"

    it "rejects equality through a nested opaque alias" $ do
      let wrapper = T.unlines
            [ "module B [type B funct makeB funct eqB]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , "import a [_]"
            , ""
            , "opaque type B = Id"
            , "funct makeB (n Int) : B = make n"
            , "funct eqB (x B) (y B) : Boolean = == x y"
            ]
      r <- runFiles [ ("a.marr", opaqueModule), ("b.marr", wrapper) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import b [_]"
        , ""
        , "funct main () : {Output} () = sayn (eqB (makeB 1) (makeB 2))"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("`Id` outside the module that defines it" `isInfixOf`)
        Right _ -> expectationFailure "equality on a nested hidden opaque must be rejected"

    it "rejects `parse with` on an opaque type outside its module" $ do
      r <- runFiles [ ("a.marr", opaqueModule) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import a [_]"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  sayn (parse with [Id] '5')"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("`parse` cannot build a value of the opaque type `Id` outside the module that defines it" `isInfixOf`)
        Right _ -> expectationFailure "hidden opaque parse must be rejected"

    it "rejects `parse with` on a recursive opaque type" $ do
      let recursive = T.unlines
            [ "module Loop [type Loop funct build]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "opaque type Loop = Loop"
            , "funct build () : {Error} Loop = parse with [Loop] '1'"
            ]
      r <- runFiles [ ("loop.marr", recursive) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import loop [_]"
        , ""
        , "funct main () : {Output} () = ()"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("recursive opaque type `Loop`" `isInfixOf`)
        Right _ -> expectationFailure "recursive opaque parse must be rejected"

    it "keeps type arguments on parameterised opaque types out of placeholders" $ do
      let box = T.unlines
            [ "module Box [type Box funct wrap funct unwrap funct show_inside]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "opaque type Box [T] = [T]"
            , "funct wrap [T] (xs [T]) : Box#[T] = xs"
            , "funct unwrap [T] (b Box#[T]) : [T] = b"
            , "funct show_inside [T] (b Box#[T]) : String = show b"
            ]
          consumer = T.unlines
            [ "module Use [funct report]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , "import box [_]"
            , ""
            , "funct report () : {Output} () ="
            , "  sayn (show (wrap [1, 2, 3]));"
            , "  sayn (show_inside (wrap [1, 2, 3]));"
            , "  sayn (show [wrap [1, 2, 3]]);"
            , "  sayn (unwrap (wrap [1, 2, 3]))"
            ]
      r <- runFiles [ ("box.marr", box), ("use.marr", consumer) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import use [_]"
        , ""
        , "funct main () : {Output} () = report ()"
        ]
      printed r `shouldBe` Right
        ["<Box>", "[1, 2, 3]", "[<Box>]", "[1, 2, 3]"]

    it "exposes the opaque representation inside the defining module" $ do
      let local = T.unlines
            [ "module Local [type Wrap type Colour funct make funct get funct extend"
            , "  funct update funct colour funct is_red funct show_wrap funct show_colour"
            , "  funct report]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "opaque type Wrap = #{val x Int}"
            , "enum Raw | Red | Green"
            , "opaque type Colour = Raw"
            , ""
            , "funct make (n Int) : Wrap = #{val x = n}"
            , "funct get (w Wrap) : Int = w@x"
            , "funct extend (w Wrap) (n Int) : Wrap = #{w | val x = + w@x n}"
            , "funct update (w Wrap) (n Int) : Wrap = #{w | val x = n}"
            , "funct colour () : Colour = Red"
            , "funct is_red (c Colour) : Boolean = match c to | #Red => true | #Green => false"
            , "funct show_wrap (w Wrap) : String = show w"
            , "funct show_colour (c Colour) : String = show c"
            , "funct report () : {Output} () ="
            , "  sayn (get (extend (make 5) 3));"
            , "  sayn (get (update (make 5) 9));"
            , "  sayn (show_wrap (make 5));"
            , "  sayn (is_red (colour ()));"
            , "  sayn (show_colour (colour ()));"
            , "  sayn (show (colour ()));"
            , "  ()"
            ]
          use = T.unlines
            [ "module UseLocal [funct report_out]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , "import local [_]"
            , ""
            , "funct report_out () : {Output} () ="
            , "  sayn (show (colour ()))"
            ]
      r <- runFiles [ ("local.marr", local), ("use.marr", use) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import local [_]"
        , "import use [_]"
        , ""
        , "funct main () : {Output} () ="
        , "  report ();"
        , "  report_out ()"
        ]
      printed r `shouldBe` Right
        ["8", "9", "#{val x = 5}", "true", "Red", "Red", "<Colour>"]

    it "freezes a snapshot of a local opaque representation" $ do
      let bad = T.unlines
            [ "module Bad [type Id funct make funct bad]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "opaque type Id = #{var x Int}"
            , "funct make (n Int) : {Cell} Id = #{var x = n}"
            , "funct bad (v Id) : {Var; Read; Rebind} Id ="
            , "  imm c = v; c@x := 4; c"
            ]
      r <- runFiles [ ("bad.marr", bad) ] $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , "import bad [_]"
        , ""
        , "funct main () : {Output} () = ()"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("cannot assign to `c@x`" `isInfixOf`)
        Right _ -> expectationFailure "a snapshot of a local opaque must stay frozen"

-- | A module that declares one spelling twice: a function and a type under
--   `cell`, which is legal because a use tells the two apart by position.
cellModule :: T.Text
cellModule = T.unlines
  [ "module Cell [type cell funct cell]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type cell = Int"
  , ""
  , "funct cell () : Int = 5"
  ]

