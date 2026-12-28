{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module BamseBuildSpec (bamseBuildSpec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Either (isLeft)
import Data.List (sortOn)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory
  , removePathForcibly, withCurrentDirectory
  )
import System.FilePath ((</>))
import qualified Data.Text.IO as TIO
import Test.Hspec

import Bamse
import BamseBuild
import BamseIndex (Index(..), IndexUnit(..), parseIndex, renderIndex)
import Ilyn (defaultCompilerVersion, sha256Hex)
import Suite (Failure(..), prepareInterfaces, prepareTyped)

bamseBuildSpec :: Spec
bamseBuildSpec = describe "BAMSE build" $ do

  it "writes one symbol-only unit for a program" $ do
    Right plan <- planOf program
    map builtUnitFile (planUnits plan) `shouldBe` ["Main.bamse"]
    map builtUnitKey (planUnits plan) `shouldBe` ["src/Main.marr"]
    map planCompilerVersion [plan] `shouldBe` [defaultCompilerVersion]
    map planBuiltinVersion [plan] `shouldBe` [builtinVersion]

  it "compiles main and leaves the rest not compiled" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    length (arcBlocks archive) `shouldBe` 1
    map (nameAt archive . blockName) (arcBlocks archive) `shouldBe` ["main"]
    arcInstructions archive `shouldSatisfy` (not . null)
    [ (exportKind e, nameAt archive (exportName e)) | e <- arcExports archive ]
      `shouldBe`
        [ (1, "Green"), (1, "Red"), (1, "main")
        , (3, "Point"), (4, "Doubt"), (7, "Colour"), (8, "Console")
        ]
    let mainExports =
          [ (exportTarget e, exportFlags e)
          | e <- arcExports archive
          , exportKind e == 1
          , nameAt archive (exportName e) == "main"
          ]
        otherExports =
          [ (exportTarget e, exportFlags e)
          | e <- arcExports archive
          , not (exportKind e == 1
                  && nameAt archive (exportName e) == "main")
          ]
    mainExports `shouldBe` [(0, 0)]
    otherExports `shouldSatisfy` all (== (noEntry, 1))
    metaFlags (arcMeta archive) `shouldBe` 2
    metaEntryBlock (arcMeta archive) `shouldBe` 0

  it "names a row export in the disassembly" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    disassemble archive
      `shouldSatisfy` T.isInfixOf "row Console -> #4294967295 (not compiled)"

  it "rejects a row export that claims a runtime target" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    let broken = archive
          { arcExports =
              [ if exportKind e == 8
                  then e { exportFlags = 0, exportTarget = 0 }
                  else e
              | e <- arcExports archive
              ]
          }
    renderArchive broken `shouldSatisfy` isLeft

  it "lists the declarations it left to the interpreter" $ do
    Right plan <- planOf program
    buildNotice plan `shouldBe`
      [ "interpreted src/Main.marr funct Green"
      , "interpreted src/Main.marr funct Red"
      , "interpreted src/Main.marr type Point"
      , "interpreted src/Main.marr effect Doubt"
      , "interpreted src/Main.marr enum Colour"
      , "interpreted src/Main.marr row Console"
      , "declarations: 6 interpreted, 1 compiled"
      ]

  it "keeps the string table sorted by UTF-8 bytes" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    let strings = arcStrings archive
        bytes = map TE.encodeUtf8 strings
    bytes `shouldBe` sortOn id bytes
    length strings `shouldBe` length (dedup strings)

  it "embeds the normalized source and hashes it" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    map (sourceOf archive) (arcFiles archive) `shouldBe` ["src/Main.marr"]
    verifyArchive archive `shouldBe` Right ()
    map (BC.unpack . BS.take 12 . fileSlice archive) (arcFiles archive)
      `shouldBe` ["module Main\n"]

  -- A `FILE` entry names a module, so a unit that holds a cycle has to name
  -- both of its files.  The unit key of such a unit is `A+B`, which is not a
  -- path: a diagnostic printed from the table would name a file that does not
  -- exist.  The table spells a module with `/` on every platform, so a unit
  -- built on Windows names the same file a unit built on Linux names.
  it "names every module of a cycle in the FILE table" $ do
    dir <- freshDirectory
    createDirectoryIfMissing True (dir </> "src")
    TIO.writeFile (dir </> "src" </> "Even.marr") cycleEven
    TIO.writeFile (dir </> "src" </> "Odd.marr") cycleOdd
    TIO.writeFile (dir </> "src" </> "Main.marr") cycleMain
    withCurrentDirectory dir $ do
      Right plan <- planOf cycleMain
      [ sourceOf (builtUnitArchive u) f
        | u <- planUnits plan
        , f <- arcFiles (builtUnitArchive u)
        ] `shouldMatchList` ["src/Even.marr", "src/Odd.marr", "src/Main.marr"]

  it "records the hashes the index needs" $ do
    Right plan <- planOf program
    case planUnits plan of
      [u] -> do
        builtUnitSourceHash u `shouldSatisfy` ("sha256:" `T.isPrefixOf`)
        builtUnitInterfaceHash u `shouldSatisfy` ("sha256:" `T.isPrefixOf`)
      _ -> expectationFailure "expected one unit"

  it "plans identical bytes twice" $ do
    Right a <- planOf program
    Right b <- planOf program
    map builtUnitPayload (planUnits a)
      `shouldBe` map builtUnitPayload (planUnits b)

  it "round-trips the index it writes" $ do
    Right plan <- planOf program
    let rendered = either (const "") id (renderIndex (planIndex plan))
    rendered `shouldSatisfy` not . T.null
    parseIndex "marr.bamse" rendered `shouldBe` Right (planIndex plan)

  it "writes a tree that validates, and rejects a changed hash" $ do
    dir <- freshDirectory
    let root = dir
    Right plan <- planOf program
    writeBuild root plan >>= (`shouldBe` Right ())
    verifyBuiltIndex root >>= (`shouldBe` Right ())
    Right idx <- readIndexAt (bamseDirectory root)
    let bad = idx { indexUnits =
                      [ u { iuPayloadHash = "sha256:" <> T.replicate 64 "0" }
                      | u <- indexUnits idx ] }
    verifyUnitsAt (bamseDirectory root) bad >>= (`shouldSatisfy` isLeft)
    removePathForcibly dir

  it "rejects a unit written for another compiler" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    verifyArchive archive `shouldBe` Right ()
    let stale = archive { arcMeta = (arcMeta archive)
                            { metaCompilerVersion = "9.9.9" } }
    verifyArchive stale `shouldSatisfy` isLeft

  it "detects an embedded source that no longer matches its hash" $ do
    Right plan <- planOf program
    Right archive <- archiveOf plan
    let broken = archive { arcSource = BS.map (+ 1) (arcSource archive) }
    verifyUnit broken `shouldSatisfy` isLeft

-- ---------------------------------------------------------------------------
-- A program that exercises every symbol kind the builder writes
-- ---------------------------------------------------------------------------

program :: T.Text
program = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Colour"
  , "  | Red"
  , "  | Green"
  , ""
  , "type Point = #{val x Int; val y Int}"
  , ""
  , "effect Doubt"
  , "  ask : Int -> Int"
  , "end"
  , ""
  , "row Console = {Output}"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn 'ok'"
  ]

-- | Two modules that import each other are one unit, so its @FILE@ table has
--   to name both paths.
cycleEven :: T.Text
cycleEven = T.unlines
  [ "module Even [even]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Odd [odd]"
  , ""
  , "funct even (n Int) : Int ="
  , "  if < n 1 then 1 else odd (- n 1)"
  ]

cycleOdd :: T.Text
cycleOdd = T.unlines
  [ "module Odd [odd]"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Even [even]"
  , ""
  , "funct odd (n Int) : Int ="
  , "  if < n 1 then 0 else even (- n 1)"
  ]

cycleMain :: T.Text
cycleMain = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , "import Even [even]"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (even 4)"
  ]

planOf :: T.Text -> IO (Either String BuildPlan)
planOf src =
  prepareInterfaces "src/Main.marr" src >>= \case
    Left failure -> pure (Left (failureText failure))
    Right prepared ->
      prepareTyped "src/Main.marr" src >>= \case
        Left failure -> pure (Left (failureText failure))
        Right typed ->
          pure $ either (Left . T.unpack . bamseMessage) Right
            (planBuild "/project" defaultCompilerVersion builtinVersion
              prepared typed)

archiveOf :: BuildPlan -> IO (Either String Archive)
archiveOf plan = case planUnits plan of
  [u] -> pure $ either (Left . T.unpack . bamseMessage) Right
                     (parseArchive (builtUnitPayload u))
  _ -> pure (Left "expected one unit")

nameAt :: Archive -> Word32 -> T.Text
nameAt arc i = case drop (fromIntegral i) (arcStrings arc) of
  (s : _) -> s
  [] -> "#" <> T.pack (show i)

sourceOf :: Archive -> FileEntry -> T.Text
sourceOf arc f = nameAt arc (filePath f)

fileSlice :: Archive -> FileEntry -> BS.ByteString
fileSlice arc f = BS.take (fromIntegral (fileSourceLength f))
  (BS.drop (fromIntegral (fileSourceOffset f)) (arcSource arc))

planIndex :: BuildPlan -> Index
planIndex plan = Index
  { indexCompilerVersion = planCompilerVersion plan
  , indexBuiltinVersion = planBuiltinVersion plan
  , indexUnits =
      [ IndexUnit
          { iuUnit = builtUnitKey u
          , iuFile = builtUnitFile u
          , iuSourceHash = builtUnitSourceHash u
          , iuInterfaceHash = builtUnitInterfaceHash u
          , iuPayloadHash = sha256Hex (builtUnitPayload u)
          }
      | u <- planUnits plan
      ]
  }

dedup :: Eq a => [a] -> [a]
dedup (a : b : rest)
  | a == b = dedup (b : rest)
  | otherwise = a : dedup (b : rest)
dedup xs = xs

freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      let dir = tmp </> ("marran-bamse-" <> show n)
      exists <- doesDirectoryExist dir
      if exists
        then go tmp (n + 1)
        else do
          createDirectoryIfMissing True dir
          pure dir
