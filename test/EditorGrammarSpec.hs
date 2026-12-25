{-# LANGUAGE OverloadedStrings #-}

-- | The VS Code TextMate grammar carries the import surface of the release:
--   a package marker, module aliases and the wildcard, and no removed `#`
--   selector.
module EditorGrammarSpec (editorGrammarSpec) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Test.Hspec

import Morko.Json (parseJson)

editorGrammarSpec :: Spec
editorGrammarSpec = describe "editor grammar" $
  it "is valid JSON and covers the 0.3.0.2 import forms" $ do
    src <- TIO.readFile "editors/vscode/syntaxes/marr.tmLanguage.json"
    case parseJson src of
      Left err -> expectationFailure (T.unpack err)
      Right _ -> pure ()
    src `shouldSatisfy` T.isInfixOf "\"entity.name.namespace.package.marr\""
    src `shouldSatisfy` T.isInfixOf "\"variable.language.native.marr\""
    src `shouldSatisfy` T.isInfixOf "import @tui Widgets"
    src `shouldSatisfy` (not . T.isInfixOf "punctuation.separator.selector.marr")
    src `shouldSatisfy` (not . T.isInfixOf "(?<=#)")
