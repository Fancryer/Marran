{-# LANGUAGE OverloadedStrings #-}

module LspPositionSpec (lspPositionSpec) where

import Test.Hspec

import Lsp.Position
import Span (Span(..), noSpan)

lspPositionSpec :: Spec
lspPositionSpec = describe "lsp positions" $ do
  it "counts a non-BMP character as two UTF-16 code units" $
    utf16Length "a\128512b" `shouldBe` 4

  it "maps an ASCII span to a zero-based range" $
    rangeOfSpan "hello\nworld" (Span "x.marr" 1 1 1 6)
      `shouldBe` Range (Position 0 0) (Position 0 5)

  it "maps a span on a later line" $
    rangeOfSpan "hello\nworld" (Span "x.marr" 2 3 2 6)
      `shouldBe` Range (Position 1 2) (Position 1 5)

  it "widens a span that covers a non-BMP character" $
    rangeOfSpan "a\128512b" (Span "x.marr" 1 2 1 3)
      `shouldBe` Range (Position 0 1) (Position 0 3)

  it "keeps CRLF line endings out of the columns" $
    rangeOfSpan "a\r\nb" (Span "x.marr" 2 1 2 2)
      `shouldBe` Range (Position 1 0) (Position 1 1)

  it "clamps a column past the end of its line" $
    rangeOfSpan "ab" (Span "x.marr" 1 99 1 100)
      `shouldBe` Range (Position 0 2) (Position 0 2)

  it "clamps a line past the end of the text" $
    rangeOfSpan "a\nb" (Span "x.marr" 9 1 9 2)
      `shouldBe` Range (Position 1 0) (Position 1 1)

  it "turns a missing span into the origin" $
    rangeOfSpan "abc" noSpan `shouldBe` Range (Position 0 0) (Position 0 0)

  it "turns a UTF-16 column back into a character column" $ do
    columnOfPosition "a\128512b" (Position 0 0) `shouldBe` 1
    columnOfPosition "a\128512b" (Position 0 1) `shouldBe` 2
    columnOfPosition "a\128512b" (Position 0 3) `shouldBe` 3

  it "clamps a UTF-16 column past the end of the line" $
    columnOfPosition "ab" (Position 0 99) `shouldBe` 3

  it "reports the character offset of a position" $
    positionOffset "hello\nworld" (Position 1 0) `shouldBe` 6

  it "reads one line without its newline" $ do
    lineText "hello\nworld" 1 `shouldBe` "world"
    lineText "hello" 4 `shouldBe` ""

  it "includes the end of a range" $ do
    let r = Range (Position 0 1) (Position 0 3)
    containsPosition r (Position 0 1) `shouldBe` True
    containsPosition r (Position 0 3) `shouldBe` True
    containsPosition r (Position 0 4) `shouldBe` False
