{-# LANGUAGE OverloadedStrings #-}

-- | What @morko publish@ decides before it touches the network: the entry, the
--   tarball name, its digest and the URL the index will point at.  The archive
--   itself is covered by "MorkoTarSpec".
module MorkoPublishSpec (morkoPublishSpec) where

import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec

import GitRepository (withTemporary)
import Ilyn (hashBytes)
import Morko.Index (IndexEntry(..), parseEntry, renderEntry)
import Morko.Manifest (Manifest, parseManifest, renderManifestError)
import Morko.Publish
import Version (Range, Version, parseRange, parseVersion)
import Morko.Tar (archiveBytes, archiveEntries)

morkoPublishSpec :: Spec
morkoPublishSpec = describe "publish" $ do
  describe "the plan" $ do
    it "reads the manifest metadata into the entry" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest fullManifest
      result <- preparePublish directory manifest
      plan <- expectPlan result
      let entry = planEntry plan
      entryName entry `shouldBe` "tui"
      entryVersion entry `shouldBe` version "0.1.0"
      entryMarr entry `shouldBe` range ">=0.2.9 <0.3.0"
      entryDescription entry `shouldBe` "Widgets and a terminal driver"
      entryLicense entry `shouldBe` "MIT"
      entryRepository entry `shouldBe` "https://github.com/Fancryer/marran-tui"
      entryDeps entry `shouldBe` [("map", range ">=1.2.0 <2.0.0")]
      entryYanked entry `shouldBe` False

    it "names the asset and the release URL the author will host" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest fullManifest
      plan <- expectPlan =<< preparePublish directory manifest
      planAsset plan `shouldBe` "tui-0.1.0.tar.gz"
      planDownloadUrl plan
        `shouldBe` "https://github.com/Fancryer/marran-tui/releases/download/v0.1.0/tui-0.1.0.tar.gz"

    it "pins the digest of the bytes it carries" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest fullManifest
      plan <- expectPlan =<< preparePublish directory manifest
      entrySha256 (planEntry plan) `shouldBe` hashBytes (archiveBytes (planArchive plan))
      archiveEntries (planArchive plan) `shouldSatisfy` elem "morko.av"

    it "writes an entry the index reader accepts unchanged" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest fullManifest
      plan <- expectPlan =<< preparePublish directory manifest
      parseEntry "entries/tui/0.1.0.av" (renderEntry (planEntry plan))
        `shouldBe` Right (planEntry plan)

    it "prints the archive, the release and the index in a dry run" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest fullManifest
      plan <- expectPlan =<< preparePublish directory manifest
      let lines' = renderPublishPlan plan "https://github.com/Fancryer/marran-index"
      lines' `shouldSatisfy` any (T.isInfixOf "publish tui 0.1.0 (dry run)")
      lines' `shouldSatisfy` any (T.isInfixOf "tarball tui-0.1.0.tar.gz")
      lines' `shouldSatisfy` any (T.isInfixOf "entries/tui/0.1.0.av")
      lines' `shouldSatisfy` any (T.isInfixOf "sha256:")
      lines' `shouldSatisfy` any (T.isInfixOf "morko.av")

  describe "what it refuses" $ do
    it "needs a description" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest (without "description" fullManifest)
      result <- preparePublish directory manifest
      result `shouldSatisfy` hasProblem "description"

    it "needs a license" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest (without "license" fullManifest)
      result <- preparePublish directory manifest
      result `shouldSatisfy` hasProblem "license"

    it "needs a repository" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest (without "repository" fullManifest)
      result <- preparePublish directory manifest
      result `shouldSatisfy` hasProblem "repository"

    it "needs a GitHub repository" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest (replaceRepository "https://example.com/tui" fullManifest)
      result <- preparePublish directory manifest
      result `shouldSatisfy` hasProblem "github.com"

    it "refuses a path dependency" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest (withDependency "path: [ { name: \"local\" path: \"../local\" } ]")
      result <- preparePublish directory manifest
      result `shouldSatisfy` hasProblem "path"

    it "refuses a git dependency" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <-
        expectManifest
          (withDependency "git: [ { name: \"shared\" url: \"https://github.com/x/y\" rev: \"abc\" } ]")
      result <- preparePublish directory manifest
      result `shouldSatisfy` hasProblem "git"

    it "will not publish without a token unless it is a dry run" $ withTemporary $ \directory -> do
      writeProject directory
      manifest <- expectManifest fullManifest
      result <-
        publishPackage
          PublishRequest
            { publishRoot = directory
            , publishManifest = manifest
            , publishToken = Nothing
            , publishIndex = "https://github.com/Fancryer/marran-index"
            , publishDryRun = False
            }
      result `shouldSatisfy` hasProblem "GITHUB_TOKEN"

  describe "resuming a run" $ do
    let digest = "sha256:" <> T.replicate 64 "a"
        asset name value = Asset {assetName = name, assetDigest = value}

    it "uploads when the release has no such asset" $
      assetOutcome [] "tui-0.1.0.tar.gz" digest `shouldBe` AssetAbsent

    it "skips the upload when the release already has those bytes" $
      assetOutcome
        [asset "tui-0.1.0.tar.gz" (Just digest)]
        "tui-0.1.0.tar.gz"
        digest
        `shouldBe` AssetMatches

    it "refuses an asset with a different digest" $
      assetOutcome
        [asset "tui-0.1.0.tar.gz" (Just "sha256:bbb")]
        "tui-0.1.0.tar.gz"
        digest
        `shouldBe` AssetDiffers "sha256:bbb"

    it "refuses an asset it cannot verify" $
      assetOutcome
        [asset "tui-0.1.0.tar.gz" Nothing]
        "tui-0.1.0.tar.gz"
        digest
        `shouldBe` AssetUnverifiable

    it "spells the slashes of a branch in an API path" $
      encodeBranchName "morko/publish/tui-0.1.0"
        `shouldBe` "morko%2Fpublish%2Ftui-0.1.0"

-- ---------------------------------------------------------------------------

version :: Text -> Version
version text = case parseVersion text of
  Left problem -> error (T.unpack problem)
  Right parsed -> parsed

range :: Text -> Range
range text = case parseRange text of
  Left problem -> error (T.unpack problem)
  Right parsed -> parsed

fullManifest :: Text
fullManifest =
  T.unlines
    [ "name: \"tui\""
    , "version: \"0.1.0\""
    , "marr: \"^0.2.9\""
    , "description: \"Widgets and a terminal driver\""
    , "license: \"MIT\""
    , "repository: \"https://github.com/Fancryer/marran-tui\""
    , "deps: {"
    , "  registry: { map: \"^1.2\" }"
    , "}"
    ]

without :: Text -> Text -> Text
without key source =
  T.unlines [line | line <- T.lines source, not ((key <> ":") `T.isPrefixOf` T.strip line)]

replaceRepository :: Text -> Text -> Text
replaceRepository repository source =
  T.unlines
    [ if "repository:" `T.isPrefixOf` T.strip line
        then "repository: \"" <> repository <> "\""
        else line
    | line <- T.lines source
    ]

withDependency :: Text -> Text
withDependency dependency =
  T.unlines
    [ "name: \"tui\""
    , "version: \"0.1.0\""
    , "marr: \"^0.2.9\""
    , "description: \"Widgets and a terminal driver\""
    , "license: \"MIT\""
    , "repository: \"https://github.com/Fancryer/marran-tui\""
    , "deps: {"
    , "  " <> dependency
    , "}"
    ]

writeProject :: FilePath -> IO ()
writeProject directory = do
  createDirectoryIfMissing True (directory </> "src")
  writeFile (directory </> "morko.av") "name: \"tui\"\nversion: \"0.1.0\"\n"
  writeFile (directory </> "src" </> "Widgets.marr") "module Widgets where\n"

expectManifest :: Text -> IO Manifest
expectManifest source = case parseManifest "morko.av" source of
  Left err -> do
    expectationFailure (T.unpack (renderManifestError err))
    fail "no manifest"
  Right manifest -> pure manifest

expectPlan :: Either [Text] PublishPlan -> IO PublishPlan
expectPlan result = case result of
  Left problems -> do
    expectationFailure (T.unpack (T.unlines problems))
    fail "no plan"
  Right plan -> pure plan

hasProblem :: Text -> Either [Text] a -> Bool
hasProblem needle (Left problems) = any (T.isInfixOf needle) problems
hasProblem _ (Right _) = False
