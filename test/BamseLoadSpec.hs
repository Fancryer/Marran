{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module BamseLoadSpec (bamseLoadSpec) where

import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Word (Word32, Word8)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec

import Bamse
import BamseBuild
import BamseLoad
import Ilyn (defaultCompilerVersion)
import Suite (Failure(..), prepareInterfaces, prepareTyped)

bamseLoadSpec :: Spec
bamseLoadSpec = describe "BAMSE loader" $ do

  it "orders a unit after the units it imports" $ do
    let deps = Map.fromList [("Main.marr", ["Numbers.marr"]), ("Numbers.marr", [])]
    orderUnits deps ["Main.marr", "Numbers.marr"]
      `shouldBe` Right ["Numbers.marr", "Main.marr"]

  it "rejects an import cycle" $ do
    let deps = Map.fromList [("A", ["B"]), ("B", ["A"])]
    orderUnits deps ["A", "B"] `shouldSatisfy` isLeft

  it "links two units and resolves the import" $ do
    dir <- freshDirectory
    Right plan <- planOf dir
    Right linked <- pure (linkArchives (unitTriples plan))
    map linkedUnitKey (linkedUnits linked) `shouldBe`
      ["Numbers.marr", "Main.marr"]
    Map.keys (linkedSymbols linked) `shouldSatisfy`
      \keys -> and
        [ (T.pack unit, 1 :: Word8, T.pack unit, T.pack name) `elem` keys
        | (unit, name) <- [("Numbers.marr", "one"), ("Main.marr", "main")]
        ]
    removePathForcibly dir

  it "reads back a tree that build wrote" $ do
    dir <- freshDirectory
    Right plan <- planOf dir
    writeBuild dir plan >>= (`shouldBe` Right ())
    result <- loadTree dir
    case result of
      Left err -> expectationFailure (T.unpack (bamseMessage err))
      Right linked -> do
        map linkedUnitKey (linkedUnits linked) `shouldBe`
          ["Numbers.marr", "Main.marr"]
        Map.member ("Numbers.marr", 1, "Numbers.marr", "one") (linkedSymbols linked)
          `shouldBe` True
    removePathForcibly dir

  it "reports an import from a unit that is missing" $ do
    dir <- freshDirectory
    Right plan <- planOf dir
    let withoutNumbers =
          [ u | u <- unitTriples plan, first u /= "Numbers.marr" ]
    linkArchives withoutNumbers `shouldSatisfy` isLeft
    removePathForcibly dir

  it "reports an imported name the exporter does not have" $ do
    dir <- freshDirectory
    Right plan <- planOf dir
    let mainUnit = archiveOf plan "Main.marr"
        broken = mainUnit
          { arcImports =
              [ i { importName = stringIndex mainUnit "main" }
              | i <- arcImports mainUnit
              ]
          }
    linkArchives (replace "Main.marr" broken (unitTriples plan))
      `shouldSatisfy` isLeft
    removePathForcibly dir

  it "reports an import whose kind does not match the export" $ do
    dir <- freshDirectory
    Right plan <- planOf dir
    let mainUnit = archiveOf plan "Main.marr"
        broken = mainUnit
          { arcImports = [ i { importKind = 3 } | i <- arcImports mainUnit ] }
    linkArchives (replace "Main.marr" broken (unitTriples plan))
      `shouldSatisfy` isLeft
    removePathForcibly dir

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

unitTriples :: BuildPlan -> [(Text, Text, Archive)]
unitTriples plan =
  [ (builtUnitKey u, builtUnitFile u, archiveOf plan (builtUnitKey u))
  | u <- planUnits plan
  ]

archiveOf :: BuildPlan -> Text -> Archive
archiveOf plan key = case
  [ u | u <- planUnits plan, builtUnitKey u == key ] of
    [u] -> case parseArchive (builtUnitPayload u) of
      Left err -> error (T.unpack (bamseMessage err))
      Right arc -> arc
    _ -> error ("no unit " <> T.unpack key)

replace :: Text -> Archive -> [(Text, Text, Archive)] -> [(Text, Text, Archive)]
replace key arc =
  map (\(k, f, a) -> if k == key then (k, f, arc) else (k, f, a))

stringIndex :: Archive -> Text -> Word32
stringIndex arc wanted = case lookup wanted (zip (arcStrings arc) [0 :: Word32 ..]) of
  Just i -> i
  Nothing -> error ("no string " <> T.unpack wanted)

first :: (a, b, c) -> a
first (a, _, _) = a

program :: T.Text
program = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Numbers [one]"
  , ""
  , "funct main () : {Output} () = sayn (one 1)"
  ]

numbers :: T.Text
numbers = T.unlines
  [ "module Numbers [one]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct one (x Int) : Int = + x 1"
  ]

planOf :: FilePath -> IO (Either String BuildPlan)
planOf dir = do
  TIO.writeFile (dir </> "Numbers.marr") numbers
  TIO.writeFile (dir </> "Main.marr") program
  prepareInterfaces (dir </> "Main.marr") program >>= \case
    Left failure -> pure (Left (failureText failure))
    Right prepared ->
      prepareTyped (dir </> "Main.marr") program >>= \case
        Left failure -> pure (Left (failureText failure))
        Right typed -> pure $ either (Left . T.unpack . bamseMessage) Right
          (planBuild dir defaultCompilerVersion builtinVersion prepared typed)

freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      let dir = tmp </> ("marran-bamse-load-" <> show n)
      exists <- doesDirectoryExist dir
      if exists
        then go tmp (n + 1)
        else do
          createDirectoryIfMissing True dir
          pure dir
