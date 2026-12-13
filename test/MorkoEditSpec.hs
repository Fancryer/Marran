{-# LANGUAGE OverloadedStrings #-}

-- | @morko add@ and @morko remove@ edit the manifest as text: one dependency
--   changes and every other byte stays, because the comments and the layout a
--   person wrote are part of the file.
module MorkoEditSpec (morkoEditSpec) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Edit
import Morko.Manifest
  ( DepSource(..)
  , Dependency(..)
  , Manifest(..)
  , dependencyName
  , parseManifest
  )

morkoEditSpec :: Spec
morkoEditSpec = describe "manifest editing" $ do
  describe "add" $ do
    it "adds to a registry on one line and keeps the comment" $
      expect
        (addRegistry oneLine "map" "^1.2")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "; everything this project needs"
        , "deps {"
        , "  registry { tui \"^0.1\" map \"^1.2\" }"
        , "}"
        ]

    it "adds a line to a registry that spans lines" $
      expect
        (addRegistry multiLine "map" "^1.2")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry {"
        , "    tui \"^0.1\""
        , "    map \"^1.2\""
        , "  }"
        , "}"
        ]

    it "quotes a name that is not an Av atom" $
      expect
        (addRegistry oneLine "my-pkg" "^0.3")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "; everything this project needs"
        , "deps {"
        , "  registry { tui \"^0.1\" \"my-pkg\" \"^0.3\" }"
        , "}"
        ]

    it "adds the table when deps has no registry" $
      expect
        (addRegistry onlyPath "tui" "^0.1")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  path [ { name \"local\"  path \"../local\" } ]"
        , "  registry { tui \"^0.1\" }"
        , "}"
        ]

    it "fills an empty deps table without collapsing it" $
      expect
        (addRegistry emptyDeps "tui" "^0.1")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry { tui \"^0.1\" }"
        , "}"
        ]

    it "adds deps when the manifest has none" $
      expect
        (addRegistry noDeps "tui" "^0.1")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry { tui \"^0.1\" }"
        , "}"
        ]

    it "adds a path dependency next to another" $
      expect
        (addPathDependency onlyPath "other" "../other")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  path [ { name \"local\"  path \"../local\" } { name \"other\"  path \"../other\" } ]"
        , "}"
        ]

    it "adds a path dependency as a line of a list that spans lines" $
      expect
        (addPathDependency multiPath "other" "../other")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  path ["
        , "    { name \"local\"  path \"../local\" }"
        , "    { name \"other\"  path \"../other\" }"
        , "  ]"
        , "}"
        ]

    it "adds a git dependency" $
      expect
        (addGitDependency noDeps "shared" "https://example.test/shared" "v1.2")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  git [ { name \"shared\"  url \"https://example.test/shared\"  rev \"v1.2\" } ]"
        , "}"
        ]

    it "adds a git dependency next to a path dependency" $
      expect
        (addGitDependency onlyPath "shared" "https://example.test/shared" "v1.2")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  path [ { name \"local\"  path \"../local\" } ]"
        , "  git [ { name \"shared\"  url \"https://example.test/shared\"  rev \"v1.2\" } ]"
        , "}"
        ]

    it "refuses a name that is already a git dependency" $
      messageOf (addRegistry onlyGit "shared" "^0.4")
        `shouldBe` "`shared` is already a dependency in `git`; run `morko remove shared` first"

    it "refuses a name that is already a registry dependency" $
      messageOf (addRegistry oneLine "tui" "^0.2")
        `shouldBe` "`tui` is already a dependency in `registry`; run `morko remove tui` first"

    it "refuses a name that is already a path dependency" $
      messageOf (addRegistry onlyPath "local" "^0.2")
        `shouldBe` "`local` is already a dependency in `path`; run `morko remove local` first"

  describe "remove" $ do
    it "cuts a pair from a registry on one line" $
      expect
        (removeDependency oneLine "tui")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "; everything this project needs"
        , "deps {"
        , "  registry { }"
        , "}"
        ]

    it "cuts a whole line from a registry that spans lines" $
      expect
        (removeDependency multiLine "tui")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry {"
        , "  }"
        , "}"
        ]

    it "keeps the other pair of a one-line registry" $
      expect
        (removeDependency twoPairs "tui")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry { map \"^1.2\" }"
        , "}"
        ]

    it "cuts a path table from a list on one line" $
      expect
        (removeDependency onlyPath "local")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  path [ ]"
        , "}"
        ]

    it "cuts a line from a list that spans lines" $
      expect
        (removeDependency multiPath "local")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  path ["
        , "  ]"
        , "}"
        ]

    it "cuts a git table from a list on one line" $
      expect
        (removeDependency onlyGit "shared")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  git [ ]"
        , "}"
        ]

    it "refuses a name the manifest does not declare" $
      messageOf (removeDependency oneLine "absent")
        `shouldBe` "`absent` is not a dependency of this project"

  describe "replaceRegistryRange" $ do
    it "rewrites one range and leaves the neighbours alone" $
      expect
        (replaceRegistryRange twoPairs "map" "^2.0")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry { tui \"^0.1\" map \"^2.0\" }"
        , "}"
        ]

    it "rewrites the placeholder on the line it was written to" $
      expect
        (replaceRegistryRange (T.unlines
          [ "name \"app\""
          , "version \"0.1.0\""
          , "marr \"^0.2.9\""
          , ""
          , "deps {"
          , "  registry {"
          , "    tui \"*\""
          , "  }"
          , "}"
          ]) "tui" "^0.3.1")
        [ "name \"app\""
        , "version \"0.1.0\""
        , "marr \"^0.2.9\""
        , ""
        , "deps {"
        , "  registry {"
        , "    tui \"^0.3.1\""
        , "  }"
        , "}"
        ]

    it "refuses a name that is not a registry dependency" $
      messageOf (replaceRegistryRange onlyPath "local" "^1.0")
        `shouldBe` "`local` is not a dependency of this project"

  describe "the result reads back" $ do
    it "parses after an add, with the name where it was put" $ do
      case addRegistry oneLine "map" "^1.2" of
        Left err -> expectationFailure (T.unpack (renderEditError err))
        Right edited ->
          case parseManifest "morko.av" edited of
            Left err -> expectationFailure (show err)
            Right manifest ->
              map dependencyName (manifestDependencies manifest)
                `shouldBe` ["tui", "map"]

    it "parses after a git dependency is added" $ do
      case addGitDependency onlyPath "shared" "https://example.test/shared" "v1.2" of
        Left err -> expectationFailure (T.unpack (renderEditError err))
        Right edited ->
          case parseManifest "morko.av" edited of
            Left err -> expectationFailure (show err)
            Right manifest ->
              manifestDependencies manifest
                `shouldMatchList`
                  [ Dependency "local" (PathSource "../local")
                  , Dependency "shared" (GitSource "https://example.test/shared" "v1.2")
                  ]

    it "parses after a removal" $ do
      case removeDependency onlyPath "local" of
        Left err -> expectationFailure (T.unpack (renderEditError err))
        Right edited ->
          case parseManifest "morko.av" edited of
            Left err -> expectationFailure (show err)
            Right manifest -> manifestDependencies manifest `shouldBe` []

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

oneLine :: Text
oneLine = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "; everything this project needs"
  , "deps {"
  , "  registry { tui \"^0.1\" }"
  , "}"
  ]

twoPairs :: Text
twoPairs = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "deps {"
  , "  registry { tui \"^0.1\" map \"^1.2\" }"
  , "}"
  ]

multiLine :: Text
multiLine = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "deps {"
  , "  registry {"
  , "    tui \"^0.1\""
  , "  }"
  , "}"
  ]

onlyPath :: Text
onlyPath = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "deps {"
  , "  path [ { name \"local\"  path \"../local\" } ]"
  , "}"
  ]

onlyGit :: Text
onlyGit = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "deps {"
  , "  git [ { name \"shared\"  url \"https://example.test/shared\"  rev \"v1.2\" } ]"
  , "}"
  ]

multiPath :: Text
multiPath = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "deps {"
  , "  path ["
  , "    { name \"local\"  path \"../local\" }"
  , "  ]"
  , "}"
  ]

emptyDeps :: Text
emptyDeps = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  , ""
  , "deps {"
  , "}"
  ]

noDeps :: Text
noDeps = T.unlines
  [ "name \"app\""
  , "version \"0.1.0\""
  , "marr \"^0.2.9\""
  ]

-- ---------------------------------------------------------------------------
-- Assertions
-- ---------------------------------------------------------------------------

expect :: Either EditError Text -> [Text] -> Expectation
expect result expected = case result of
  Left err -> expectationFailure (T.unpack (renderEditError err))
  Right edited -> T.lines edited `shouldBe` expected

messageOf :: Either EditError Text -> Text
messageOf result = case result of
  Left err -> renderEditError err
  Right edited -> "the edit succeeded instead of failing:\n" <> edited
