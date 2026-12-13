{-# LANGUAGE OverloadedStrings #-}

-- | The @morko.av@ reader (design §4): the schema, the required metadata and
--   the rule that one name is one dependency.
module MorkoManifestSpec (morkoManifestSpec) where

import Control.Monad (forM_)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Manifest
import Version (mkVersion)

morkoManifestSpec :: Spec
morkoManifestSpec = describe "morko.av" $ do
  it "reads the required keys" $ do
    manifest <- parseOk $ T.unlines
      [ "name \"tui\""
      , "version \"0.3.0\""
      , "marr \">=0.2.9 <0.3\""
      ]
    manifestName manifest `shouldBe` "tui"
    manifestVersion manifest `shouldBe` mkVersion 0 3 0 []
    manifestDependencies manifest `shouldBe` []

  it "leaves the metadata optional" $ do
    manifest <- parseOk $ T.unlines
      [ "name \"tui\""
      , "version \"0.3.0\""
      , "marr \"^0.2.9\""
      ]
    manifestDescription manifest `shouldBe` Nothing
    manifestLicense manifest `shouldBe` Nothing
    manifestRepository manifest `shouldBe` Nothing

  it "reads the metadata when it is there" $ do
    manifest <- parseOk $ T.unlines
      [ "name \"tui\""
      , "version \"0.3.0\""
      , "description \"widgets\""
      , "license \"MIT\""
      , "repository \"https://example.test/tui\""
      , "marr \"^0.2.9\""
      ]
    manifestDescription manifest `shouldBe` Just "widgets"
    manifestLicense manifest `shouldBe` Just "MIT"
    manifestRepository manifest `shouldBe` Just "https://example.test/tui"

  it "reads a registry dependency" $ do
    manifest <- parseOk $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps {"
      , "  registry { tui \"^0.3\" core \"=1.2.3\" }"
      , "}"
      ]
    map dependencyName (manifestDependencies manifest) `shouldBe` ["tui", "core"]
    case manifestDependencies manifest of
      [Dependency "tui" (RegistrySource _), Dependency "core" (RegistrySource _)] -> pure ()
      other -> expectationFailure ("unexpected dependencies: " <> show other)

  it "reads a git dependency and a path dependency" $ do
    manifest <- parseOk $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps {"
      , "  git [ { name \"tui\" url \"https://example.test/tui\" rev \"abc123\" } ]"
      , "  path [ { name \"local\" path \"../local\" } ]"
      , "}"
      ]
    manifestDependencies manifest `shouldMatchList`
      [ Dependency "tui" (GitSource "https://example.test/tui" "abc123")
      , Dependency "local" (PathSource "../local")
      ]

  it "rejects a git url that is not https" $ do
    err <- parseErr $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps { git [ { name \"tui\" url \"ssh://example.test/tui\" rev \"v1\" } ] }"
      ]
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`url` is an `https://` address"

  it "rejects a name declared in two tables" $ do
    err <- parseErr $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps {"
      , "  registry { tui \"^0.3\" }"
      , "  path [ { name \"tui\" path \"../tui\" } ]"
      , "}"
      ]
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "declared twice"

  it "rejects a duplicate inside one registry map" $ do
    err <- parseErr $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps { registry { tui \"^0.3\" tui \"^0.4\" } }"
      ]
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "written twice"

  it "rejects an unknown key and names the ones it knows" $ do
    err <- parseErr $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "author \"someone\""
      ]
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`author` is not a key here"

  it "rejects an unknown key inside deps" $ do
    err <- parseErr $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps { registry { tui \"^0.3\" } github { } }"
      ]
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`github` is not a key here"

  it "rejects a missing required key" $ do
    err <- parseErr "name \"app\"\nversion \"0.1.0\"\n"
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`marr`"

  it "rejects a key whose value is an atom rather than a string" $ do
    err <- parseErr "name tui\nversion \"0.1.0\"\nmarr \"^0.2.9\"\n"
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`name` is a string"

  it "rejects a version it cannot read" $ do
    err <- parseErr "name \"app\"\nversion \"1.2\"\nmarr \"^0.2.9\"\n"
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`version`"

  it "rejects a requirement it cannot read" $ do
    err <- parseErr "name \"app\"\nversion \"0.1.0\"\nmarr \"^\"\n"
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "`marr`"

  it "rejects a dependency name that is not a package name" $ do
    err <- parseErr $ T.unlines
      [ "name \"app\""
      , "version \"0.1.0\""
      , "marr \"^0.2.9\""
      , "deps { registry { Tui \"^0.3\" } }"
      ]
    manifestErrorMessage err `shouldSatisfy` T.isInfixOf "lowercase ASCII letter"

  it "rejects a manifest that is not a map" $
    parseManifest "morko.av" "[]" `shouldSatisfy` isLeft

  it "rejects malformed Av" $
    parseManifest "morko.av" "name \"app" `shouldSatisfy` isLeft

  it "reports the file it read" $ do
    err <- parseErr "name \"app\"\n"
    manifestErrorFile err `shouldBe` "morko.av"

  it "keeps every dependency of a larger manifest" $
    forM_ [1 :: Int .. 5] $ \count -> do
      let names = ["dep" <> T.pack (show n) | n <- [1 .. count]]
          lines_ =
            [ "name \"app\""
            , "version \"0.1.0\""
            , "marr \"^0.2.9\""
            , "deps { registry {"
            , "  " <> T.intercalate " " [name <> " \"^0.1\"" | name <- names]
            , "} }"
            ]
      manifest <- parseOk (T.unlines lines_)
      map dependencyName (manifestDependencies manifest) `shouldBe` names

parseOk :: Text -> IO Manifest
parseOk source = case parseManifest "morko.av" source of
  Left err -> do
    expectationFailure ("expected a manifest, got: " <> T.unpack (renderManifestError err))
    fail "unreachable"
  Right manifest -> pure manifest

parseErr :: Text -> IO ManifestError
parseErr source = case parseManifest "morko.av" source of
  Left err -> pure err
  Right manifest -> do
    expectationFailure ("expected an error, got: " <> show manifest)
    fail "unreachable"
