{-# LANGUAGE OverloadedStrings #-}

module AvSpec (avSpec) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Av
import Span (noSpan)

avSpec :: Spec
avSpec = describe "Av data core" $ do

  it "reads bare entries with an optional colon and comma" $ do
    parseOk (parseConfig "x.av" "inputFile \"src/Main.marr\"\nargs [\"--x\", \"y\"]\n")
      `shouldBe` VMap
        [ entry "inputFile" (VString "src/Main.marr")
        , entry "args" (VList [val (VString "--x"), val (VString "y")])
        ]

  it "reads one top-level map" $ do
    parseOk (parseConfig "x.av" "{ inputFile: \"src/Main.marr\", args: [] }")
      `shouldBe` VMap
        [ entry "inputFile" (VString "src/Main.marr")
        , entry "args" (VList [])
        ]

  it "skips comments and a leading BOM" $ do
    parseOk (parseConfig "x.av" "\xFEFF; a comment\ninputFile \"x\" ; tail\n")
      `shouldBe` VMap [entry "inputFile" (VString "x")]

  it "decodes the Av string escapes" $ do
    parseOk (parseConfig "x.av" "s: \"a\\n\\t\\u0041\"")
      `shouldBe` VMap [entry "s" (VString "a\n\tA")]

  it "reads nested lists and maps" $ do
    parseOk (parseConfig "x.av" "a: [1, { b: true }]")
      `shouldBe` VMap
        [ entry "a" (VList [ val (VInt 1)
                           , val (VMap [entry "b" (VAtom "true")])
                           ])
        ]

  it "accepts a trailing comma" $ do
    parseOk (parseConfig "x.av" "a: [1, 2,]")
      `shouldBe` VMap [entry "a" (VList [val (VInt 1), val (VInt 2)])]

  it "rejects floats" $
    parseConfig "x.av" "a: 1.5" `failsWith` "floats"

  it "rejects hexadecimal and bytes" $
    parseConfig "x.av" "a: #ff" `failsWith` "bytes"

  it "rejects references" $
    parseConfig "x.av" "a: 'x" `failsWith` "references"

  it "rejects string interpolation" $
    parseConfig "x.av" "a: \"x\\(y)\"" `failsWith` "interpolation"

  it "reports an unterminated string" $
    parseConfig "x.av" "a: \"x" `failsWith` "unterminated string"

  it "reports an unterminated list" $
    parseConfig "x.av" "a: [1" `failsWith` "unterminated list"

  it "requires the colon in the interface profile" $
    parseInterface "x.ilyn" "{ a 1 }" `failsWith` "expected `:`"

  it "requires one top-level map in the interface profile" $
    parseInterface "x.ilyn" "a: 1" `failsWith` "must be one map"

  it "rejects tokens after the document" $
    parseConfig "x.av" "{ a: 1 } b" `failsWith` "after the document"

parseOk :: Either AvError Value -> ValueNode
parseOk = either (error . show) plain

plain :: Value -> ValueNode
plain (Value _ n) = case n of
  VAtom t -> VAtom t
  VString s -> VString s
  VInt i -> VInt i
  VList xs -> VList (map (Value noSpan . plain) xs)
  VMap es -> VMap [Entry k noSpan (Value noSpan (plain v)) | Entry k _ v <- es]

entry :: Text -> ValueNode -> Entry
entry k n = Entry k noSpan (val n)

val :: ValueNode -> Value
val = Value noSpan

failsWith :: Either AvError Value -> Text -> Expectation
failsWith result needle = case result of
  Left e -> aeMessage e `shouldSatisfy` T.isInfixOf needle
  Right _ -> expectationFailure "expected a parse error"
