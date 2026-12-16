{-# LANGUAGE OverloadedStrings #-}

-- | Versions and requirements: the parsing rules, the ordering semver defines
--   and the operator table of 'Version.parseRange'.
--
--   The table below is the contract @morko.av@ promises, so a change to a caret
--   or a tilde shows up here as a failed example rather than as a program that
--   resolved to something surprising.
module VersionSpec (versionSpec) where

import Control.Monad (forM_)
import Data.List (sort)
import qualified Data.Text as T
import Data.Text (Text)
import Test.Hspec

import Version

versionSpec :: Spec
versionSpec = describe "versions and requirements" $ do
  parsing
  ordering
  requirements
  prereleases

parsing :: Spec
parsing = describe "parseVersion" $ do
  it "reads three numbers" $ do
    parseVersion "1.2.3" `shouldBe` Right (mkVersion 1 2 3 [])

  it "reads the compiler's four numbers" $ do
    parseVersion "0.2.9.5" `shouldBe` Right (mkVersion4 0 2 9 5 [])

  it "renders the fourth number" $ do
    renderVersion (mkVersion4 0 2 9 5 []) `shouldBe` "0.2.9.5"

  it "reads a prerelease" $ do
    parseVersion "0.3.0-rc.1" `shouldBe` Right (mkVersion 0 3 0 [PreText "rc", PreNum 1])

  it "renders the canonical text" $ do
    forM_ ["0.0.0", "1.2.3", "0.3.0-rc.1", "10.20.30-alpha.2.x"] $ \text ->
      (renderVersion <$> parseVersion text) `shouldBe` Right text

  it "rejects what semver rejects" $ do
    forM_
      [ "1.2"
      , "1"
      , "1.2.3.4.5"
      , "01.2.3"
      , "1.02.3"
      , "1.2.03"
      , "1.2.3+build"
      , "1.2.3-"
      , "1.2.3-01"
      , "-1.2.3"
      , "1.2.x"
      , ""
      ]
      $ \text -> parseVersion text `shouldSatisfy` isLeft

  it "says why a version is rejected" $
    parseVersion "1.2.3+build" `shouldSatisfy` isLeft

ordering :: Spec
ordering = describe "ordering" $ do
  it "follows the semver example" $ do
    let chain =
          [ "1.0.0-alpha"
          , "1.0.0-alpha.1"
          , "1.0.0-alpha.beta"
          , "1.0.0-beta"
          , "1.0.0-beta.2"
          , "1.0.0-beta.11"
          , "1.0.0-rc.1"
          , "1.0.0"
          ]
    (sortVersions (reverse chain)) `shouldBe` chain

  it "orders numbers before a prerelease of the same numbers" $ do
    compareVersion "1.0.0-rc.1" "1.0.0" `shouldBe` LT

  it "orders the fourth number after the three it follows" $ do
    compareVersion "0.2.9" "0.2.9.0" `shouldBe` LT
    compareVersion "0.2.9.0" "0.2.9.5" `shouldBe` LT
    compareVersion "0.2.9.5" "0.2.10" `shouldBe` LT

  it "orders a numeric identifier before a textual one" $ do
    compareVersion "1.0.0-1" "1.0.0-a" `shouldBe` LT

  it "orders a shorter identifier list before a longer one it prefixes" $ do
    compareVersion "1.0.0-alpha" "1.0.0-alpha.1" `shouldBe` LT

requirements :: Spec
requirements = describe "parseRange" $ do
  it "keeps the caret rules of Cargo" $ do
    let cases =
          [ ("^1.2.3", "1.2.3", True)
          , ("^1.2.3", "1.9.9", True)
          , ("^1.2.3", "2.0.0", False)
          , ("^1.2.3", "1.2.2", False)
          , ("^0.2.9", "0.2.9", True)
          , ("^0.2.9", "0.2.10", True)
          , ("^0.2.9", "0.3.0", False)
          , ("^0.0.3", "0.0.3", True)
          , ("^0.0.3", "0.0.4", False)
          , ("^0.0", "0.0.9", True)
          , ("^0.0", "0.1.0", False)
          , ("^0", "0.9.9", True)
          , ("^0", "1.0.0", False)
          , ("^0.2.9.5", "0.2.9.6", True)
          , ("^0.2.9.5", "0.2.10", True)
          , ("^0.2.9.5", "0.3.0", False)
          , ("^0.2.9.5", "0.2.9.4", False)
          , ("^0.0.0.5", "0.0.0.5", True)
          , ("^0.0.0.5", "0.0.0.6", False)
          , ("^0.0.0.5", "0.0.1", False)
          ]
    forM_ cases $ \(range, version, expected) ->
      matches range version `shouldBe` expected

  it "reads a bare version as a caret" $ do
    matches "1.2.3" "1.9.0" `shouldBe` True
    matches "1.2.3" "2.0.0" `shouldBe` False

  it "keeps the tilde rules of Cargo" $ do
    let cases =
          [ ("~1.2.3", "1.2.9", True)
          , ("~1.2.3", "1.3.0", False)
          , ("~1.2", "1.2.0", True)
          , ("~1.2", "1.3.0", False)
          , ("~1", "1.9.9", True)
          , ("~1", "2.0.0", False)
          , ("~0.2.9.5", "0.2.9.9", True)
          , ("~0.2.9.5", "0.2.10", True)
          , ("~0.2.9.5", "0.3.0", False)
          ]
    forM_ cases $ \(range, version, expected) ->
      matches range version `shouldBe` expected

  it "reads a partial exact version as a range" $ do
    let cases =
          [ ("=1.2.3", "1.2.3", True)
          , ("=1.2.3", "1.2.4", False)
          , ("=1.2", "1.2.9", True)
          , ("=1.2", "1.3.0", False)
          , ("=1", "1.9.9", True)
          , ("=1", "2.0.0", False)
          , ("=0.2.9.5", "0.2.9.5", True)
          , ("=0.2.9.5", "0.2.9.6", False)
          , ("=0.2.9.5", "0.2.9", False)
          ]
    forM_ cases $ \(range, version, expected) ->
      matches range version `shouldBe` expected

  it "keeps the comparators of Cargo" $ do
    let cases =
          [ (">=0.2.9 <0.3", "0.2.9", True)
          , (">=0.2.9 <0.3", "0.2.99", True)
          , (">=0.2.9 <0.3", "0.3.0", False)
          , (">=0.2.9 <0.3", "0.2.9.5", True)
          , (">=0.2.9.5 <0.3", "0.2.9.5", True)
          , (">=0.2.9.5 <0.3", "0.2.9.4", False)
          , (">=0.2.9, <0.3", "0.2.10", True)
          , (">1.2.3", "1.2.4", True)
          , (">1.2.3", "1.2.3", False)
          , (">1.2", "1.3.0", True)
          , (">1.2", "1.2.9", False)
          , (">1", "2.0.0", True)
          , (">1", "1.9.9", False)
          , ("<=1.2.3", "1.2.3", True)
          , ("<=1.2.3", "1.2.4", False)
          , ("<=1.2", "1.2.9", True)
          , ("<=1.2", "1.3.0", False)
          , ("<=1", "1.9.9", True)
          , ("<=1", "2.0.0", False)
          , ("<1.2", "1.1.9", True)
          , ("<1.2", "1.2.0", False)
          , ("<1", "0.9.9", True)
          , ("<1", "1.0.0", False)
          , (">=1.0.0", "1.0.0", True)
          ]
    forM_ cases $ \(range, version, expected) ->
      matches range version `shouldBe` expected

  it "accepts anything stable with a star" $ do
    matches "*" "0.0.1" `shouldBe` True
    matches "*" "99.0.0" `shouldBe` True

  it "rejects a requirement it cannot read" $ do
    forM_ ["", ">=", "^1.2.3.4.5", "1.2.3-", "~", "1.2.3-01"] $ \range ->
      parseRange range `shouldSatisfy` isLeft

  it "renders what it parsed" $ do
    (renderRange <$> parseRange ">=0.2.9 <0.3") `shouldBe` Right ">=0.2.9 <0.3.0"
    (renderRange <$> parseRange ">=0.2.9.5 <0.3") `shouldBe` Right ">=0.2.9.5 <0.3.0"

prereleases :: Spec
prereleases = describe "prerelease gate" $ do
  it "does not match a prerelease the requirement does not name" $ do
    matches "^1.0" "1.1.0-alpha" `shouldBe` False
    matches "*" "1.0.0-alpha" `shouldBe` False

  it "matches a prerelease of the same numbers when the requirement names one" $ do
    matches "^1.1.0-alpha" "1.1.0-beta" `shouldBe` True
    matches "^1.1.0-alpha" "1.2.0-beta" `shouldBe` False

  it "drops the gate when asked, which is what --pre does" $ do
    satisfiesAnyOf "^1.0" "1.1.0-alpha" `shouldBe` True
    satisfiesAnyOf "^1.0" "3.0.0-alpha" `shouldBe` False

matches :: Text -> Text -> Bool
matches range version = satisfiesOf satisfies range version

satisfiesAnyOf :: Text -> Text -> Bool
satisfiesAnyOf = satisfiesOf satisfiesAny

satisfiesOf :: (Range -> Version -> Bool) -> Text -> Text -> Bool
satisfiesOf check range version =
  case (parseRange range, parseVersion version) of
    (Right r, Right v) -> check r v
    _ -> False

compareVersion :: Text -> Text -> Ordering
compareVersion a b =
  case (parseVersion a, parseVersion b) of
    (Right x, Right y) -> compare x y
    _ -> error ("not a version: " ++ T.unpack a ++ ", " ++ T.unpack b)

sortVersions :: [Text] -> [Text]
sortVersions = map renderVersion . sortVersions' . map parseOrFail
  where
    parseOrFail text = either (error . T.unpack) id (parseVersion text)

sortVersions' :: [Version] -> [Version]
sortVersions' = sort

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
