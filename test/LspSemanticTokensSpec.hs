{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module LspSemanticTokensSpec (lspSemanticTokensSpec) where

import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (
    createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory,
    removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec

import Loader (loadText)
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..), renderLock)
import Version (mkVersion)
import Suite (Frontend(..), FrontendFailure(..), elaborateProgramDiagnostics, frontendSource)
import Lsp.Analysis
import Lsp.Position (Position(..), lineText, utf16Length)
import Lsp.SemanticTokens

lspSemanticTokensSpec :: Spec
lspSemanticTokensSpec = describe "lsp semantic tokens" $ do
  it "colours a declaration and its uses as functions" $ do
    analysis <- analysisOfSource functionSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens functionSource "add"
      `shouldBe` [ (TokenFunction, [ModifierDeclaration])
                 , (TokenFunction, [])
                 ]

  it "tells a parameter, a readonly binding and a function-valued val apart" $ do
    analysis <- analysisOfSource localsSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens localsSource "a"
      `shouldBe` [(TokenParameter, [ModifierDeclaration]), (TokenParameter, [])]
    tokensOf tokens localsSource "v"
      `shouldBe` [ (TokenVariable, [ModifierDeclaration, ModifierReadonly])
                 , (TokenVariable, [ModifierReadonly])
                 , (TokenVariable, [ModifierReadonly])
                 ]
    tokensOf tokens localsSource "f"
      `shouldBe` [(TokenFunction, [ModifierDeclaration])
                 , (TokenFunction, [])
                 ]
    tokensOf tokens localsSource "q"
      `shouldBe` [(TokenParameter, [ModifierDeclaration]), (TokenParameter, [])]

  it "colours a constructor at its case and at its use" $ do
    analysis <- analysisOfSource constructorSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens constructorSource "Red"
      `shouldBe` [ (TokenEnumMember, [ModifierDeclaration])
                 , (TokenEnumMember, [])
                 ]
    tokensOf tokens constructorSource "Green"
      `shouldBe` [ (TokenEnumMember, [ModifierDeclaration])
                 , (TokenEnumMember, [])
                 ]

  it "colours every record field as a property of its shape" $ do
    analysis <- analysisOfSource recordSource
    let tokens = tokensFor analysis "main.marr"
        fields = tokensOf tokens recordSource "x"
    length fields `shouldBe` 3
    map fst fields `shouldBe` replicate 3 TokenProperty
    -- The type, the literal and the projection are all declarations of the
    -- field: the shape, not the place, is what the name belongs to.
    map snd fields `shouldBe` replicate 3 [ModifierDeclaration]

  it "colours a type variable at its binder and its uses" $ do
    analysis <- analysisOfSource variableSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens variableSource "A"
      `shouldBe` [ (TokenTypeParameter, [ModifierDeclaration])
                 , (TokenTypeParameter, [])
                 , (TokenTypeParameter, [])
                 ]

  it "colours an effect, a declared row and a builtin effect" $ do
    analysis <- analysisOfSource effectSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens effectSource "Ask"
      `shouldBe` [ (TokenType, [ModifierDeclaration])
                 , (TokenType, [])
                 , (TokenType, [])
                 ]
    tokensOf tokens effectSource "Output"
      `shouldBe` [ (TokenNamespace, [ModifierDeclaration])
                 , (TokenType, [ModifierDefaultLibrary])
                 , (TokenType, [ModifierDefaultLibrary])
                 ]
    tokensOf tokens effectSource "Console"
      `shouldBe` [(TokenTypeParameter, [ModifierDeclaration])]

  it "colours a built-in row alias as a default-library type" $ do
    analysis <- analysisOfSource builtinRowSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens builtinRowSource "Mutation"
      `shouldBe` [(TokenType, [ModifierDefaultLibrary])]
    tokensOf tokens builtinRowSource "Main"
      `shouldBe` [ (TokenType, [ModifierDefaultLibrary])
                 , (TokenType, [ModifierDefaultLibrary])
                 ]

  it "colours a builtin type as a default-library type" $ do
    analysis <- analysisOfSource functionSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens functionSource "Int"
      `shouldSatisfy` (not . null)
    tokensOf tokens functionSource "Int"
      `shouldSatisfy` all ((== [ModifierDefaultLibrary]) . snd)

  it "colours an imported Bytes as the native type it elaborates to" $ do
    -- `std.text` declares `type Bytes = Bytes`, but the elaborator reads the
    -- spelling as the built-in byte string.  The colour follows the checker,
    -- not the file that happened to introduce the alias.
    analysis <- analysisOfSource bytesSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens bytesSource "Bytes"
      `shouldSatisfy` (not . null)
    tokensOf tokens bytesSource "Bytes"
      `shouldSatisfy` all ((== [ModifierDefaultLibrary]) . snd)

  it "colours Nothing as a builtin type" $ do
    analysis <- analysisOfSource nothingSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens nothingSource "Nothing"
      `shouldBe` [(TokenType, [ModifierDefaultLibrary])]

  it "colours the network and process effects the language provides" $ do
    analysis <- analysisOfSource nativeEffectSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens nativeEffectSource "Net"
      `shouldBe` [(TokenType, [ModifierDefaultLibrary])]
    tokensOf tokens nativeEffectSource "Process"
      `shouldBe` [(TokenType, [ModifierDefaultLibrary])]

  it "colours an import and a qualifier as namespaces" $ do
    let mainFile = T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import a"
          , ""
          , "funct main () : Int = A::helper 1"
          ]
        files =
          [ ("a.marr", T.unlines
              [ "module A"
              , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
              , ""
              , "funct helper (x Int) : Int = + x 1"
              ])
          , ("main.marr", mainFile)
          ]
    dir <- freshDirectory
    mapM_ (\(name, source) -> TIO.writeFile (dir </> name) source) files
    analysis <- analysisOfSourceAt (dir </> "main.marr") mainFile
    let tokens = tokensFor analysis (dir </> "main.marr")
    tokensOf tokens mainFile "a"
      `shouldBe` [(TokenNamespace, [ModifierDeclaration])]
    tokensOf tokens mainFile "A"
      `shouldBe` [(TokenNamespace, [])]
    tokensOf tokens mainFile "helper"
      `shouldBe` [(TokenFunction, [])]
    removePathForcibly dir

  it "colours package aliases, module aliases and three-segment qualifiers" $ do
    let widgetsSrc = T.unlines
          [ "module Widgets [funct draw]"
          , "funct draw () : Int = 3"
          ]
        mainFile = T.unlines
          [ "module Main"
          , "import @native Output [sayn]"
          , "import @tui as T Widgets as W [_]"
          , ""
          , "funct main () : {Output} () ="
          , "  sayn (draw ());"
          , "  sayn (W::draw ());"
          , "  sayn (T::W::draw ())"
          ]
    dir <- freshDirectory
    writeTuiPackage dir widgetsSrc
    analysis <- analysisOfSourceAt (dir </> "main.marr") mainFile
    let tokens = tokensFor analysis (dir </> "main.marr")
    tokensOf tokens mainFile "tui"
      `shouldBe` [(TokenNamespace, [ModifierDeclaration])]
    tokensOf tokens mainFile "T"
      `shouldBe` [ (TokenNamespace, [ModifierDeclaration])
                 , (TokenNamespace, [])
                 ]
    tokensOf tokens mainFile "W"
      `shouldBe` [ (TokenNamespace, [ModifierDeclaration])
                 , (TokenNamespace, [])
                 , (TokenNamespace, [])
                 ]
    tokensOf tokens mainFile "draw"
      `shouldBe` replicate 3 (TokenFunction, [])
    removePathForcibly dir

  it "colours opaque, foreign and using declarations and leaves keywords alone" $ do
    analysis <- analysisOfSource foreignSyntaxSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens foreignSyntaxSource "Id"
      `shouldBe` [(TokenType, [ModifierDeclaration])]
    tokensOf tokens foreignSyntaxSource "Handle"
      `shouldSatisfy` (\ts -> not (null ts) && all ((== TokenType) . fst) ts)
    tokensOf tokens foreignSyntaxSource "Db"
      `shouldSatisfy` (\ts -> not (null ts) && all ((== TokenType) . fst) ts)
    tokensOf tokens foreignSyntaxSource "CInt32"
      `shouldSatisfy` (\ts -> not (null ts) && all ((== [ModifierDefaultLibrary]) . snd) ts)
    tokensOf tokens foreignSyntaxSource "x"
      `shouldSatisfy` (\ts -> not (null ts) && all ((== TokenVariable) . fst) ts)
    map (tokensOf tokens foreignSyntaxSource) ["foreign", "opaque", "using"]
      `shouldBe` [[], [], []]

  it "keeps the names of a file that does not check" $ do
    analysis <- elaboratedAnalysis "main.marr" failingSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens failingSource "add"
      `shouldBe` [ (TokenFunction, [ModifierDeclaration])
                 , (TokenFunction, [])
                 ]
    tokens `shouldSatisfy` (not . null)

  it "renames a record field in its type, its literal and its projection" $ do
    -- The three spellings belong to one shape, so a rename reaches all of
    -- them; a token that only knew the spelling would rename one and leave
    -- the others behind.
    analysis <- analysisOfSource recordSource
    let tokens = tokensFor analysis "main.marr"
    case lastToken recordSource "x" tokens of
      Nothing -> expectationFailure "no field token"
      Just token -> case renameAt analysis "main.marr" (tokenPosition token) "width" of
        Left message -> expectationFailure (T.unpack message)
        Right edits -> do
          length edits `shouldBe` 3
          map renameNewText edits `shouldBe` ["width", "width", "width"]

  it "expands a renamed shorthand record field and renames the variable half" $ do
    analysis <- analysisOfSource shorthandSource
    -- Renaming the field from the literal keeps the variable half.
    case renameAt analysis "main.marr"
      (positionAfter "#{foo}" 2 shorthandSource) "bar" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        length edits `shouldBe` 2
        map renameNewText edits `shouldBe` ["bar = foo", "bar"]
    -- Renaming the variable keeps the field name and expands the shorthand.
    case renameAt analysis "main.marr"
      (positionAfter "val foo" 4 shorthandSource) "qux" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        length edits `shouldBe` 2
        map renameNewText edits `shouldBe` ["qux", "foo = qux"]

  it "colours a shorthand record field once, as a field" $ do
    analysis <- analysisOfSource shorthandSource
    let tokens = tokensFor analysis "main.marr"
        fooTokens = filter ((== "foo") . tokenText shorthandSource) tokens
        positions = map positionOfToken fooTokens
    map semanticTokenKind fooTokens
      `shouldBe` [TokenVariable, TokenProperty, TokenProperty]
    positions `shouldBe` sortOn id positions
    length positions `shouldBe` length (dedupe positions)

  it "renames a constructor at its case and its use" $ do
    analysis <- analysisOfSource constructorSource
    let tokens = tokensFor analysis "main.marr"
    case firstToken constructorSource "Red" tokens of
      Nothing -> expectationFailure "no constructor token"
      Just token -> case renameAt analysis "main.marr" (tokenPosition token) "Crimson" of
        Left message -> expectationFailure (T.unpack message)
        Right edits -> do
          length edits `shouldBe` 2
          map renameNewText edits `shouldBe` ["Crimson", "Crimson"]

  it "sends every token once, in source order" $ do
    analysis <- analysisOfSource functionSource
    let tokens = tokensFor analysis "main.marr"
        positions = map positionOfToken tokens
    positions `shouldBe` sortOn id positions
    length positions `shouldBe` length (dedupe positions)

  it "colours a qualified infix operator and its module qualifier" $ do
    analysis <- analysisOfSource qualifiedInfixTokenSource
    let tokens = tokensFor analysis "main.marr"
    tokensOf tokens qualifiedInfixTokenSource "+"
      `shouldBe` [(TokenFunction, [ModifierDefaultLibrary])]
    tokensOf tokens qualifiedInfixTokenSource "Numbers"
      `shouldSatisfy` ((TokenNamespace, []) `elem`)

  it "hashes the source it read, so a client can tell a recomputation" $ do
    sourceHash "module Main\n" `shouldBe` sourceHash "module Main\n"
    sourceHash "module Main\n" `shouldSatisfy` (/= sourceHash "module Main")
    T.length (sourceHash "module Main\n") `shouldBe` 64

-- ---------------------------------------------------------------------------
-- Fixtures

functionSource :: T.Text
functionSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : Int = add 1 2"
  ]

localsSource :: T.Text
localsSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : {Output} () ="
  , "  val v = add 1 2;"
  , "  val f = {q = + q v};"
  , "  sayn (f v)"
  ]

constructorSource :: T.Text
constructorSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Colour | Red | Green (val n : Int)"
  , ""
  , "funct pick (c Colour) : Int ="
  , "  match c to | #Red => 1 | #Green n => n"
  ]

qualifiedInfixTokenSource :: T.Text
qualifiedInfixTokenSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_]"
  , ""
  , "funct total () : Int = 1 `Numbers::+` 2"
  ]

shorthandSource :: T.Text
shorthandSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output} () ="
  , "  val foo = 1;"
  , "  val r = #{foo};"
  , "  sayn r@foo"
  ]

recordSource :: T.Text
recordSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Point = #{val x : Int; val y : Int}"
  , ""
  , "funct main () : {Output} () ="
  , "  val p = #{val x = 1; val y = 2};"
  , "  sayn p@x"
  ]

variableSource :: T.Text
variableSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct pick [A B] (a `A) (b `B) : `A = a"
  ]

bytesSource :: T.Text
bytesSource = T.unlines
  [ "module Main"
  , "import bytes [Bytes]"
  , ""
  , "funct keep (b Bytes) : Bytes = b"
  ]

nothingSource :: T.Text
nothingSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct ignore (x Nothing) : Int = 1"
  ]

nativeEffectSource :: T.Text
nativeEffectSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Net; Process} () = ()"
  ]

effectSource :: T.Text
effectSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "effect Ask"
  , "  ask : String -> Int"
  , "end"
  , ""
  , "row Console = {Output}"
  , ""
  , "funct use () : {Ask} Int = ask 'x'"
  , ""
  , "funct main () : {Ask; Output} () ="
  , "  sayn (use ())"
  ]

-- | The checker rejects this, but the elaborator still produced the names.
failingSource :: T.Text
failingSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : Int = add 1 true"
  ]

-- ---------------------------------------------------------------------------
-- Helpers

analysisOfSource :: T.Text -> IO Analysis
analysisOfSource = analysisOfSourceAt "main.marr"

analysisOfSourceAt :: FilePath -> T.Text -> IO Analysis
analysisOfSourceAt path src = frontendSource path src >>= \case
  Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
  Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))

elaboratedAnalysis :: FilePath -> T.Text -> IO Analysis
elaboratedAnalysis path src = loadText path src >>= \case
  Left err -> expectationFailure (show err) >> fail "no program"
  Right program -> case elaborateProgramDiagnostics program of
    Left ds -> expectationFailure (show ds) >> fail "no program"
    Right elaborated -> pure (analysisOfElaborated elaborated Nothing)

-- | The kind and modifiers of every token whose text is the wanted spelling.
tokensOf :: [SemanticToken] -> T.Text -> T.Text -> [(TokenKind, [TokenModifier])]
tokensOf tokens source wanted =
  [ (semanticTokenKind token, semanticTokenModifiers token)
  | token <- tokens
  , tokenText source token == wanted
  ]

tokenText :: T.Text -> SemanticToken -> T.Text
tokenText source token =
  T.take (semanticTokenLength token)
    (T.drop (semanticTokenStart token) (lineText source (semanticTokenLine token)))

firstToken :: T.Text -> T.Text -> [SemanticToken] -> Maybe SemanticToken
firstToken source wanted = listToMaybe . filter ((== wanted) . tokenText source)

lastToken :: T.Text -> T.Text -> [SemanticToken] -> Maybe SemanticToken
lastToken source wanted = listToMaybe . reverse . filter ((== wanted) . tokenText source)

positionOf :: T.Text -> T.Text -> Position
positionOf needle src = go 0 (T.lines src)
  where
    go _ [] = Position 0 0
    go line (l : ls) = case T.breakOn needle l of
      (prefix, rest)
        | not (T.null rest) -> Position line (utf16Length prefix)
        | otherwise -> go (line + 1) ls

positionAfter :: T.Text -> Int -> T.Text -> Position
positionAfter needle offset src =
  let Position line column = positionOf needle src
  in Position line (column + offset)

positionOfToken :: SemanticToken -> (Int, Int)
positionOfToken token = (semanticTokenLine token, semanticTokenStart token)

tokenPosition :: SemanticToken -> Position
tokenPosition token = Position (semanticTokenLine token) (semanticTokenStart token)

dedupe :: Eq a => [a] -> [a]
dedupe = foldr (\x seen -> if x `elem` seen then seen else x : seen) []

-- | A temporary package project pinning `tui` and holding one module.
writeTuiPackage :: FilePath -> T.Text -> IO ()
writeTuiPackage dir widgets = do
  let root = dir </> ".marran" </> "packages" </> "tui"
  createDirectoryIfMissing True root
  TIO.writeFile (root </> "Widgets.marr") widgets
  TIO.writeFile (dir </> "morko.lock") (renderLock (Lock [tuiPackage]))

tuiPackage :: LockPackage
tuiPackage =
  LockPackage
    { lockName = "tui"
    , lockVersion = mkVersion 0 1 0 []
    , lockSource =
        RegistryLock
          "https://example.test/tui.tar.gz"
          ("sha256:" <> T.replicate 64 "a")
    , lockModules = "."
    , lockDeps = []
    }

-- | A directory of its own, removed by the caller.
freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      let dir = tmp </> ("marran-lsp-tokens-" <> show n)
      exists <- doesDirectoryExist dir
      if exists then go tmp (n + 1) else do
        createDirectoryIfMissing True dir
        pure dir


foreignSyntaxSource :: T.Text
foreignSyntaxSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "opaque type Id = Int"
  , "foreign 'db' type Handle close"
  , "foreign 'db' effect Db"
  , "  'db_close' as close : Handle -> CInt32"
  , "end"
  , ""
  , "funct run (h Handle) : {Db} CInt32 ="
  , "  using x = h in close x"
  ]

builtinRowSource :: T.Text
builtinRowSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct mutate () : Mutation () ="
  , "  var x = 0;"
  , "  x := 1;"
  , "  ()"
  , ""
  , "funct main () : Main () ="
  , "  mutate ();"
  , "  sayn 'ok'"
  ]
