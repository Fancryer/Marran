{-# LANGUAGE OverloadedStrings #-}

-- | The JSON reader and writer the GitHub calls are built on.  The shapes are
--   small, but a quote or a surrogate pair in a description must not turn into
--   a second field in a request body.
module MorkoJsonSpec (morkoJsonSpec) where

import Test.Hspec

import Morko.Json

morkoJsonSpec :: Spec
morkoJsonSpec = describe "JSON" $ do
  describe "reading" $ do
    it "reads an object and keeps the field order" $ do
      parseJson "{\"b\":1,\"a\":true}"
        `shouldBe` Right (JObject [("b", JNumber "1"), ("a", JBool True)])

    it "reads an empty object and an empty array" $ do
      parseJson "{}" `shouldBe` Right (JObject [])
      parseJson "[]" `shouldBe` Right (JArray [])

    it "reads escapes" $ do
      parseJson "\"a\\\"b\\\\c\\nd\\te\""
        `shouldBe` Right (JString "a\"b\\c\nd\te")

    it "reads a surrogate pair as one character" $ do
      parseJson "\"\\ud83d\\ude00\"" `shouldBe` Right (JString "\128512")

    it "rejects a lone surrogate" $ do
      parseJson "\"\\ud83d\"" `shouldSatisfy` isLeft

    it "rejects trailing text" $ do
      parseJson "{} {}" `shouldSatisfy` isLeft

    it "rejects a trailing comma" $ do
      parseJson "{\"a\":1,}" `shouldSatisfy` isLeft
      parseJson "[1,]" `shouldSatisfy` isLeft

    it "rejects a raw control character in a string" $ do
      parseJson "\"a\nb\"" `shouldSatisfy` isLeft

    it "rejects a number without digits" $ do
      parseJson "-" `shouldSatisfy` isLeft
      parseJson "1." `shouldSatisfy` isLeft
      parseJson "1e" `shouldSatisfy` isLeft

    it "reads a number as an integer only when it is one" $ do
      asInteger (JNumber "12") `shouldBe` Just 12
      asInteger (JNumber "-12") `shouldBe` Just (-12)
      asInteger (JNumber "1.0") `shouldBe` Nothing
      asInteger (JNumber "1e3") `shouldBe` Nothing
      asInteger (JString "12") `shouldBe` Nothing

    it "reads fields and their types" $ do
      let value = JObject [("name", JString "tui"), ("push", JBool True), ("n", JNumber "3")]
      (field "name" value >>= asText) `shouldBe` Just "tui"
      (field "push" value >>= asBool) `shouldBe` Just True
      (field "n" value >>= asInteger) `shouldBe` Just 3
      field "missing" value `shouldBe` Nothing

  describe "writing" $ do
    it "writes a canonical object with no spaces" $ do
      renderJson (JObject [("a", JNumber "1"), ("b", JArray [JBool True, JNull])])
        `shouldBe` "{\"a\":1,\"b\":[true,null]}"

    it "escapes a quote and a backslash, so a value cannot become a field" $ do
      renderJson (JString "a\"b\\c")
        `shouldBe` "\"a\\\"b\\\\c\""

    it "escapes a control character" $ do
      renderJson (JString "a\nb") `shouldBe` "\"a\\nb\""

    it "writes a non-ASCII character as a `\\u` escape and reads it back" $ do
      let text = "caf\233 \1055\1088\1080\1074\1077\1090"
          written = renderJson (JString text)
      written `shouldBe` "\"caf\\u00e9 \\u041f\\u0440\\u0438\\u0432\\u0435\\u0442\""
      parseJson written `shouldBe` Right (JString text)

    it "writes an astral character as a surrogate pair and reads it back" $ do
      let text = "\128512"
          written = renderJson (JString text)
      written `shouldBe` "\"\\ud83d\\ude00\""
      parseJson written `shouldBe` Right (JString text)

    it "round-trips every value it writes" $ do
      let value =
            JObject
              [ ("name", JString "a\"b")
              , ("list", JArray [JNumber "-1", JNull, JBool False])
              , ("text", JString "caf\233")
              ]
      parseJson (renderJson value) `shouldBe` Right value

    it "renders an object whose text contains the object's own syntax" $ do
      let value = JObject [("description", JString "a\", \"admin\": true, \"x")]
      parseJson (renderJson value) `shouldBe` Right value

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
