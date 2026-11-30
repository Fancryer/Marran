{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module LspAnalysisSpec (lspAnalysisSpec) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Test.Hspec

import Module (Program(..))
import Suite (Frontend(..), FrontendFailure(..), frontendSource)
import Lsp.Analysis
import Lsp.Position

lspAnalysisSpec :: Spec
lspAnalysisSpec = describe "lsp analysis" $ do
  it "reports a type error as a located diagnostic" $ do
    result <- frontendSource "main.marr" errorSource
    case result of
      Right _ -> expectationFailure "the type error was accepted"
      Left failure -> do
        frontFailureDiagnostics failure `shouldSatisfy` (not . null)
        let located = [ loc | d <- frontFailureDiagnostics failure
                            , Just loc <- [diagnosticLocation failureAnalysis d] ]
        located `shouldSatisfy` (not . null)
        map locationFile located `shouldBe` ["main.marr"]

  it "hovers the type of a typed expression" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    hoverAt analysis "main.marr" position `shouldSatisfy` \case
      Just hover -> "Int" `T.isInfixOf` hoverText hover
      Nothing -> False

  it "finds the declaration a name refers to" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    case definitionAt analysis "main.marr" position of
      Nothing -> expectationFailure "no definition"
      Just loc -> do
        locationFile loc `shouldBe` "main.marr"
        posLine (rangeStart (locationRange loc)) `shouldBe` 3

  it "offers the declarations and builtins a file can see" $ do
    analysis <- successfulAnalysis goodSource
    let labels = maybe [] (map completionLabel) (completionsAt analysis "main.marr")
    labels `shouldContain` ["add"]
    labels `shouldContain` ["main"]
    labels `shouldContain` ["say"]

  it "lists the top-level declarations as document symbols" $ do
    analysis <- successfulAnalysis goodSource
    map symbolName (documentSymbols analysis "main.marr")
      `shouldBe` ["add", "main"]

-- The error is about `+`: its first argument is Int and the second Boolean.
errorSource :: T.Text
errorSource = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct main () : Int = + 1 true"
  ]

goodSource :: T.Text
goodSource = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : Int = add 1 2"
  ]

successfulAnalysis :: T.Text -> IO Analysis
successfulAnalysis src = frontendSource "main.marr" src >>= \case
  Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
  Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))

-- | A failure has no checked programs, but its diagnostic still needs the
--   source map to turn a compiler span into a range.
failureAnalysis :: Analysis
failureAnalysis = Analysis
  (Program [] [("main.marr", errorSource)] "main.marr")
  (Program [] [("main.marr", errorSource)] "main.marr")
  (Map.singleton "main.marr" errorSource)

-- | The zero-based position of the first occurrence of a substring.
positionOf :: T.Text -> T.Text -> Position
positionOf needle src = go 0 (T.lines src)
  where
    go _ [] = Position 0 0
    go line (l : ls) = case T.breakOn needle l of
      (before, rest)
        | not (T.null rest) -> Position line (utf16Length before)
        | otherwise -> go (line + 1) ls
