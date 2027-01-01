{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module IlynSpec (ilynSpec) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec

import Av (parseInterface)
import Ilyn
import Suite (Failure(..), prepareInterfaces)

ilynSpec :: Spec
ilynSpec = describe "ilyn writer" $ do

  it "writes a map one entry per line with explicit colons" $ do
    renderDocument (obj
      [ ("format", text "ilyn")
      , ("formatVersion", int 1)
      , ("names", list [text "Base", text "Lib"])
      ]) `shouldBe` T.unlines
        [ "{"
        , "  format: \"ilyn\""
        , "  formatVersion: 1"
        , "  names: [\"Base\", \"Lib\"]"
        , "}"
        ]

  it "writes a list of maps one item per line" $ do
    renderDocument (obj
      [ ("units", list
          [ obj
              [ ("key", text "src/Base.marr")
              , ("deps", list [])
              ]
          ])
      ]) `shouldBe` T.unlines
        [ "{"
        , "  units: ["
        , "    {"
        , "      key: \"src/Base.marr\""
        , "      deps: []"
        , "    }"
        , "  ]"
        , "}"
        ]

  it "escapes the reserved characters and control characters" $ do
    renderDocument (text "a\"b\\c\nd\1e") `shouldBe`
      "\"a\\\"b\\\\c\\nd\\u0001e\"\n"

  it "round-trips through the interface parser" $ do
    let doc = obj
          [ ("format", text "ilyn")
          , ("formatVersion", int 1)
          , ("units", list
              [ obj
                  [ ("key", text "src/Base.marr")
                  , ("publicHash", text (hashText "x"))
                  , ("names", list [text "Base"])
                  ]
              ])
          ]
    case parseInterface "test.ilyn" (renderDocument doc) of
      Left err -> expectationFailure (show err)
      Right parsed -> renderDocument parsed `shouldBe` renderDocument doc

  it "round-trips documentation fields through the interface parser" $ do
    let doc = obj
          [ ("format", text "ilyn")
          , ("formatVersion", int 4)
          , ("compilerVersion", text "0.3.0.8")
          , ("units", list
              [ obj
                  [ ("key", text "src/Base.marr")
                  , ("doc", text "Line `one`\nsecond *line*")
                  ]
              ])
          ]
    case parseInterface "test.ilyn" (renderDocument doc) of
      Left err -> expectationFailure (show err)
      Right parsed -> do
        renderDocument parsed `shouldBe` renderDocument doc
        renderDocument parsed `shouldSatisfy` T.isInfixOf "doc: \"Line `one`\\nsecond *line*\""

  it "is deterministic and ends with one newline" $ do
    let doc = obj [("a", int 1)]
        once = renderDocument doc
    once `shouldBe` renderDocument doc
    T.isSuffixOf "\n" once `shouldBe` True
    T.isSuffixOf "\n\n" once `shouldBe` False

  it "hashes the empty string and abc with SHA-256" $ do
    hashText "" `shouldBe`
      "sha256:e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    hashText "abc" `shouldBe`
      "sha256:ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

  it "normalizes a BOM and line endings before hashing a source" $ do
    sourceHash "\xFEFF\&a\r\nb" `shouldBe` sourceHash "a\nb"
    sourceHash "a\rb" `shouldBe` sourceHash "a\nb"
    sourceHash "a\r\n" `shouldBe` sourceHash "a\n"

  it "keeps comments and whitespace in the source hash" $ do
    sourceHash "a\n" `shouldSatisfy` (/= sourceHash "a")

  describe "emitting a project" $ do
    it "writes a unit per module and a working index" $ do
      dir <- freshDirectory
      let numbers = T.unlines
            [ "module Numbers [funct one]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "funct one (x Int) : Int = + x 1"
            ]
          mainSrc = T.unlines
            [ "module Main"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , "import Numbers [one]"
            , ""
            , "funct main () : {Output} () = sayn (one 1)"
            ]
      TIO.writeFile (dir </> "Numbers.marr") numbers
      TIO.writeFile (dir </> "Main.marr") mainSrc
      prepareInterfaces (dir </> "Main.marr") mainSrc >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          numbersDoc <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "Numbers.ilyn")
          numbersDoc `shouldSatisfy` T.isInfixOf "format: \"ilyn\""
          numbersDoc `shouldSatisfy` T.isInfixOf "key: \"Numbers.marr\""
          numbersDoc `shouldSatisfy` T.isInfixOf "name: \"one\""
          numbersDoc `shouldSatisfy` T.isInfixOf
            ("sourceHash: \"" <> sourceHash numbers <> "\"")
          indexDoc <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "marr.ilyn")
          indexDoc `shouldSatisfy` T.isInfixOf "module: \"Numbers.marr\""
          indexDoc `shouldSatisfy` T.isInfixOf "module: \"Main.marr\""
          indexDoc `shouldSatisfy` T.isInfixOf "unit: \"Numbers.ilyn\""
          indexDoc `shouldSatisfy` (not . T.isInfixOf "units:")
      removePathForcibly dir

    it "puts a private enumeration used by a public scheme into support" $ do
      dir <- freshDirectory
      let source = T.unlines
            [ "module Main"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "enum Secret | MkSecret"
            , ""
            , "funct pick (x Secret) : Int ="
            , "  match (x) to"
            , "  | #MkSecret => 1"
            ]
      TIO.writeFile (dir </> "Secretive.marr") source
      prepareInterfaces (dir </> "Secretive.marr") source >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          doc <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "Secretive.ilyn")
          doc `shouldSatisfy` T.isInfixOf "support:"
          doc `shouldSatisfy` T.isInfixOf "name: \"Secret\""
          doc `shouldSatisfy` T.isInfixOf "kind: \"enum\""
      removePathForcibly dir

    it "writes a Bytes type as the `bytes` tag" $ do
      dir <- freshDirectory
      let source = T.unlines
            [ "module Main [funct size]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "funct size (b Bytes) : Int = 0"
            ]
      TIO.writeFile (dir </> "Main.marr") source
      prepareInterfaces (dir </> "Main.marr") source >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          doc <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "Main.ilyn")
          doc `shouldSatisfy` T.isInfixOf "formatVersion: 4"
          doc `shouldSatisfy` T.isInfixOf "tag: \"bytes\""
      removePathForcibly dir

    it "writes the same bytes for the same program" $ do
      dir <- freshDirectory
      let source = T.unlines
            [ "module Main"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "funct id[T] (x T) : T = x"
            ]
      TIO.writeFile (dir </> "Main.marr") source
      prepareInterfaces (dir </> "Main.marr") source >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          once <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "Main.ilyn")
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          twice <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "Main.ilyn")
          twice `shouldBe` once
      removePathForcibly dir

    it "publishes an opaque type without its representation" $ do
      dir <- freshDirectory
      let lib = T.unlines
            [ "module Lib [type Id]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "opaque type Id = Int"
            ]
          mainSrc = T.unlines
            [ "module Main [funct main]"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , "import Lib"
            , ""
            , "funct main () : () = ()"
            ]
      TIO.writeFile (dir </> "Lib.marr") lib
      TIO.writeFile (dir </> "Main.marr") mainSrc
      prepareInterfaces (dir </> "Main.marr") mainSrc >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          doc <- TIO.readFile
            (dir </> ".marran" </> "ilyn" </> "Lib.ilyn")
          doc `shouldSatisfy` T.isInfixOf "formatVersion: 4"
          doc `shouldSatisfy` T.isInfixOf "kind: \"opaque\""
          doc `shouldSatisfy` T.isInfixOf "name: \"Id\""
          doc `shouldNotSatisfy` T.isInfixOf "body:"
      removePathForcibly dir

    it "bundles the units into marr.ilyn when asked" $ do
      dir <- freshDirectory
      let source = T.unlines
            [ "module Main"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "funct id[T] (x T) : T = x"
            ]
      TIO.writeFile (dir </> "Main.marr") source
      prepareInterfaces (dir </> "Main.marr") source >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir True) program
          doc <- TIO.readFile (dir </> ".marran" </> "ilyn" </> "marr.ilyn")
          doc `shouldSatisfy` T.isInfixOf "index:"
          doc `shouldSatisfy` T.isInfixOf "units:"
          doc `shouldSatisfy` T.isInfixOf "module: \"Main.marr\""
      removePathForcibly dir

    it "writes declaration documentation and omits absent docs" $ do
      dir <- freshDirectory
      let imports = "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          source = T.unlines
            [ "//| Module doc."
            , "module Main"
            , imports
            , ""
            , "//| Value doc."
            , "funct documented () : Int = 1"
            , ""
            , "funct plain () : Int = 2"
            , ""
            , "//| Enum doc."
            , "enum Color"
            , "//| Red doc."
            , "| Red"
            , "| Blue"
            , ""
            , "//| Effect doc."
            , "effect Ping"
            , "//| ping doc."
            , "ping : () -> ()"
            , "end"
            , ""
            , "//| Record doc."
            , "type Point = #{"
            , "  //| X doc."
            , "  val x : Int;"
            , "  val y : Int;"
            , "}"
            ]
      TIO.writeFile (dir </> "Main.marr") source
      prepareInterfaces (dir </> "Main.marr") source >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          doc <- TIO.readFile (dir </> ".marran" </> "ilyn" </> "Main.ilyn")
          mapM_ (\d -> doc `shouldSatisfy` T.isInfixOf ("doc: \"" <> d <> "\""))
            [ "Module doc.", "Value doc.", "Enum doc.", "Red doc."
            , "Effect doc.", "ping doc.", "Record doc.", "X doc." ]
          doc `shouldSatisfy` T.isInfixOf "formatVersion: 4"
      removePathForcibly dir

    it "omits doc when there is none" $ do
      dir <- freshDirectory
      let source = T.unlines
            [ "module Main"
            , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
            , ""
            , "funct plain () : Int = 1"
            ]
      TIO.writeFile (dir </> "Main.marr") source
      prepareInterfaces (dir </> "Main.marr") source >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          doc <- TIO.readFile (dir </> ".marran" </> "ilyn" </> "Main.ilyn")
          doc `shouldNotSatisfy` T.isInfixOf "doc:"
      removePathForcibly dir

    it "excludes doc from publicHash" $ do
      dir <- freshDirectory
      let imports = "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          mk doc = T.unlines
            [ doc
            , "module Main"
            , imports
            , ""
            , doc <> " value"
            , "funct f () : Int = 1"
            ]
          hashes src = do
            TIO.writeFile (dir </> "Main.marr") src
            prepareInterfaces (dir </> "Main.marr") src >>= \case
              Left failure -> expectationFailure (failureText failure) >> error "unreachable"
              Right program -> pure
                [ miPublicHash m
                | u <- interfaceUnits dir program
                , m <- uiModules u
                , miKey m == "Main.marr"
                ]
      h1 <- hashes (mk "//| First")
      h2 <- hashes (mk "//| Second")
      h1 `shouldBe` h2
      h1 `shouldSatisfy` (not . null)
      removePathForcibly dir

    it "keeps re-export docs at the declaring module" $ do
      dir <- freshDirectory
      let imports = "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          lib = T.unlines
            [ "module Lib [funct f]"
            , imports
            , ""
            , "//| f doc."
            , "funct f () : Int = 1"
            ]
          mainSrc = T.unlines
            [ "module Main [funct f]"
            , imports
            , "import Lib [f]"
            , ""
            , "funct main () : Int = f ()"
            ]
      TIO.writeFile (dir </> "Lib.marr") lib
      TIO.writeFile (dir </> "Main.marr") mainSrc
      prepareInterfaces (dir </> "Main.marr") mainSrc >>= \case
        Left failure -> expectationFailure (failureText failure)
        Right program -> do
          emitProgram (EmitOptions defaultCompilerVersion dir False) program
          libDoc <- TIO.readFile (dir </> ".marran" </> "ilyn" </> "Lib.ilyn")
          libDoc `shouldSatisfy` T.isInfixOf "doc: \"f doc.\""
          let mainModule = head
                [ m | u <- interfaceUnits dir program, m <- uiModules u
                    , miKey m == "Main.marr" ]
              pubs = [ p | p <- miPublished mainModule, pubName p == "f" ]
          map pubTarget pubs `shouldBe` ["f"]
          map pubOrigin pubs `shouldBe` ["Lib.marr"]
          map pubOriginPath pubs `shouldBe` [Just (dir </> "Lib.marr")]
      removePathForcibly dir

  describe "reading an envelope" $ do
    it "accepts a well-formed document" $ do
      let doc = obj
            [ ("format", text "ilyn")
            , ("formatVersion", int 1)
            , ("compilerVersion", text "0.2.4.2")
            ]
      fmap envFormatVersion (readEnvelope "test.ilyn" (renderDocument doc))
        `shouldBe` Right 1

    it "rejects a foreign document with E0023" $ do
      let doc = obj
            [ ("format", text "not-ilyn")
            , ("formatVersion", int 1)
            , ("compilerVersion", text "0.2.4.2")
            ]
      either ieCode (const "") (readEnvelope "test.ilyn" (renderDocument doc))
        `shouldBe` "E0023"

    it "accepts formatVersion 2" $ do
      let doc = obj
            [ ("format", text "ilyn")
            , ("formatVersion", int 2)
            , ("compilerVersion", text "0.2.8.3")
            ]
      fmap envFormatVersion (readEnvelope "test.ilyn" (renderDocument doc))
        `shouldBe` Right 2

    it "accepts formatVersion 3" $ do
      let doc = obj
            [ ("format", text "ilyn")
            , ("formatVersion", int 3)
            , ("compilerVersion", text "0.3.0")
            ]
      fmap envFormatVersion (readEnvelope "test.ilyn" (renderDocument doc))
        `shouldBe` Right 3

    it "accepts formatVersion 4" $ do
      let doc = obj
            [ ("format", text "ilyn")
            , ("formatVersion", int 4)
            , ("compilerVersion", text "0.3.0.8")
            ]
      fmap envFormatVersion (readEnvelope "test.ilyn" (renderDocument doc))
        `shouldBe` Right 4

    it "rejects a newer formatVersion with E0023" $ do
      let doc = obj
            [ ("format", text "ilyn")
            , ("formatVersion", int 5)
            , ("compilerVersion", text "9.9.9")
            ]
      either ieCode (const "") (readEnvelope "test.ilyn" (renderDocument doc))
        `shouldBe` "E0023"

    it "rejects formatVersion 0 and negative versions with E0023" $ do
      let check v = either ieCode (const "") (readEnvelope "test.ilyn"
            (renderDocument (obj
              [ ("format", text "ilyn")
              , ("formatVersion", int v)
              , ("compilerVersion", text "0.2.9.9")
              ])))
      check 0 `shouldBe` "E0023"
      check (-1) `shouldBe` "E0023"

freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      let dir = tmp </> ("marran-ilyn-" <> show n)
      exists <- doesDirectoryExist dir
      if exists
        then go tmp (n + 1)
        else do
          createDirectoryIfMissing True dir
          pure dir
