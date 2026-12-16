{-# LANGUAGE OverloadedStrings #-}

-- | The lockfile: the canonical bytes, the reader's closed schema and the four
--   conditions under which a lock no longer describes a manifest.
module MorkoLockSpec (morkoLockSpec) where

import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Error (MorkoError(..))
import Morko.Lock
import Morko.Manifest
  ( Dependency(..)
  , DepSource(..)
  , Manifest
  , manifestDependencies
  , parseManifest
  )
import Version (PreId(..), Range, Version, mkVersion)

morkoLockSpec :: Spec
morkoLockSpec = describe "morko.lock" $ do
  writing
  reading
  staleness

writing :: Spec
writing = describe "renderLock" $ do
  it "writes one canonical document" $
    renderLock sample `shouldBe` golden

  it "does not depend on the order of the package list" $ do
    let unsorted =
          Lock
            [ LockPackage "map" (mkVersion 1 0 0 []) (PathLock "x") "." ["z", "a"]
            , LockPackage "core" (mkVersion 1 0 0 []) (PathLock "y") "." []
            ]
    renderLock unsorted `shouldBe` renderLock (Lock (reverse (lockPackages unsorted)))

  it "sorts a dependency list" $ do
    T.isInfixOf "deps: [\"a\", \"z\"]" (renderLock (Lock [LockPackage "map" (mkVersion 1 0 0 []) (PathLock "x") "." ["z", "a"]]))
      `shouldBe` True

  it "writes the module directory of every package" $
    T.isInfixOf "modules: \"src\"" (renderLock sample) `shouldBe` True

reading :: Spec
reading = describe "parseLock" $ do
  it "round-trips its own output" $
    parseLock "morko.lock" (renderLock sample) `shouldBe` Right (sortedSample)

  it "reads an empty lock" $
    parseLock "morko.lock" minimalLock `shouldBe` Right (Lock [])

  it "accepts an unsorted lock, since only the writer promises order" $ do
    let text =
          lockWith
            (packageBlock "b" "1.0.0" (pathSource "b") [] <> packageBlock "a" "1.0.0" (pathSource "a") [])
    fmap (length . lockPackages) (parseLock "morko.lock" text) `shouldBe` Right 2

  it "rejects another format" $ do
    let text = T.replace "morko-lock" "other-lock" minimalLock
    messageOf text `shouldSatisfy` T.isInfixOf "`format`"

  it "rejects a format version it does not read" $ do
    let text = T.replace "formatVersion: 1" "formatVersion: 3" minimalLock
    messageOf text `shouldSatisfy` T.isInfixOf "format version 3"

  it "reads version 1 and keeps the modules at the package root" $ do
    fmap (map lockModules . lockPackages) (parseLock "morko.lock" goldenV1)
      `shouldBe` Right [".", ".", ".", "."]

  it "reads a built-in source" $ do
    let text = lockWith (packageBlock "std.core" "0.2.9.5" builtinSource [])
    fmap (map lockSource . lockPackages) (parseLock "morko.lock" text)
      `shouldBe` Right [BuiltinLock]

  it "rejects an extra key on a built-in source" $ do
    let text = lockWith (packageBlock "std.core" "0.2.9.5" "{ kind: \"builtin\" url: \"x\" }" [])
    messageOf text `shouldSatisfy` T.isInfixOf "`url` is not a key here"

  it "rejects an unknown key" $ do
    let text = T.replace "packages: []" "packages: []\n  resolver: \"new\"" minimalLock
    messageOf text `shouldSatisfy` T.isInfixOf "`resolver` is not a key here"

  it "rejects two packages with one name" $ do
    let text = lockWith (packageBlock "a" "1.0.0" (pathSource "a") [] <> packageBlock "a" "0.9.0" (pathSource "a") [])
    messageOf text `shouldSatisfy` T.isInfixOf "pinned twice"

  it "rejects a dependency the lock does not pin" $ do
    let text = lockWith (packageBlock "a" "1.0.0" (pathSource "a") ["b"])
    messageOf text `shouldSatisfy` T.isInfixOf "does not pin"

  it "rejects a digest that is not a sha256" $ do
    let text = lockWith (packageBlock "a" "1.0.0" (registrySource "https://example.test/a.tar.gz" "sha256:xyz") [])
    messageOf text `shouldSatisfy` T.isInfixOf "64 lowercase hex"

  it "rejects a commit that is not 40 hex digits" $ do
    let text = lockWith (packageBlock "a" "1.0.0" (gitSource "https://example.test/a" "v1" "abc") [])
    messageOf text `shouldSatisfy` T.isInfixOf "40-hex"

  it "rejects a source kind it does not know" $ do
    let text = lockWith (packageBlock "a" "1.0.0" "{ kind: \"vendor\" }" [])
    messageOf text `shouldSatisfy` T.isInfixOf "`kind` is"

  it "rejects a package name that is not a package name" $ do
    let text = lockWith (packageBlock "Tui" "1.0.0" (pathSource "a") [])
    messageOf text `shouldSatisfy` T.isInfixOf "lowercase ASCII letter"

  it "rejects a dependency that is not a name" $ do
    let text = lockWith (packageBlock "a" "1.0.0" (pathSource "a") ["9b"])
    messageOf text `shouldSatisfy` T.isInfixOf "lowercase ASCII letter"

  it "rejects a dependency that is not a string" $ do
    let text =
          lockWith
            (T.replace "deps: [\"1\"]" "deps: [1]" (packageBlock "a" "1.0.0" (pathSource "a") ["1"]))
    messageOf text `shouldSatisfy` T.isInfixOf "as a string"

  it "rejects malformed Av" $
    parseLock "morko.lock" "{ format: \"morko-lock\"" `shouldSatisfy` isLeft

staleness :: Spec
staleness = describe "checkStale" $ do
  it "says nothing when the lock matches" $
    checkStale manifest sample pathVersions `shouldBe` []

  it "reports a direct dependency the lock lacks" $
    checkStale manifest lockWithoutTui pathVersions `shouldBe` [StaleMissing "tui"]

  it "reports a locked version outside the range" $
    checkStale manifest (lockWithTui (mkVersion 0 2 5 [])) pathVersions
      `shouldBe` [StaleOutsideRange "tui" (mkVersion 0 2 5 []) (rangeOf "tui")]

  it "reports a prerelease the range does not name" $
    checkStale manifest (lockWithTui (mkVersion 0 3 0 [PreText "rc"])) pathVersions
      `shouldBe` [StaleOutsideRange "tui" (mkVersion 0 3 0 [PreText "rc"]) (rangeOf "tui")]

  it "reports a git source that moved" $
    checkStale manifest (lockWithShared (GitLock "https://github.com/Fancryer/shared" "v1.3" commit)) pathVersions
      `shouldBe` [StaleSourceMismatch "shared"]

  it "reports a path dependency that moved" $
    checkStale manifest (lockWithLocal (PathLock "../elsewhere") (mkVersion 0 1 0 [])) pathVersions
      `shouldBe` [StaleSourceMismatch "local"]

  it "reports a path package whose manifest changed version" $
    checkStale manifest sample (const (Just (mkVersion 0 2 0 [])))
      `shouldBe` [StalePathVersion "local" (mkVersion 0 2 0 []) (mkVersion 0 1 0 [])]

  it "reports a pinned package nothing leads to" $
    checkStale manifest (Lock (lockPackages sample <> [extra])) pathVersions
      `shouldBe` [StaleUnreachable "orphan"]

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

golden :: Text
golden =
  T.unlines
    [ "{"
    , "  format: \"morko-lock\""
    , "  formatVersion: 2"
    , "  packages: ["
    , "    {"
    , "      name: \"local\""
    , "      version: \"0.1.0\""
    , "      source: {"
    , "        kind: \"path\""
    , "        path: \"../local\""
    , "      }"
    , "      modules: \".\""
    , "      deps: [\"map\"]"
    , "    }"
    , "    {"
    , "      name: \"map\""
    , "      version: \"1.2.0\""
    , "      source: {"
    , "        kind: \"registry\""
    , "        url: \"https://example.test/map-1.2.0.tar.gz\""
    , "        sha256: \"" <> digest <> "\""
    , "      }"
    , "      modules: \"src\""
    , "      deps: []"
    , "    }"
    , "    {"
    , "      name: \"shared\""
    , "      version: \"0.4.1\""
    , "      source: {"
    , "        kind: \"git\""
    , "        url: \"https://github.com/Fancryer/shared\""
    , "        rev: \"v1.2\""
    , "        commit: \"" <> commit <> "\""
    , "      }"
    , "      modules: \".\""
    , "      deps: []"
    , "    }"
    , "    {"
    , "      name: \"tui\""
    , "      version: \"0.3.1\""
    , "      source: {"
    , "        kind: \"registry\""
    , "        url: \"https://example.test/tui-0.3.1.tar.gz\""
    , "        sha256: \"" <> digest <> "\""
    , "      }"
    , "      modules: \"src\""
    , "      deps: [\"map\"]"
    , "    }"
    , "  ]"
    , "}"
    ]

-- | The same lock as version 1 wrote it, before @modules@ and @builtin@.
goldenV1 :: Text
goldenV1 =
  T.unlines
    [ "{"
    , "  format: \"morko-lock\""
    , "  formatVersion: 1"
    , "  packages: ["
    , "    {"
    , "      name: \"local\""
    , "      version: \"0.1.0\""
    , "      source: { kind: \"path\", path: \"../local\" }"
    , "      deps: [\"map\"]"
    , "    }"
    , "    {"
    , "      name: \"map\""
    , "      version: \"1.2.0\""
    , "      source: { kind: \"registry\", url: \"https://example.test/map-1.2.0.tar.gz\", sha256: \"" <> digest <> "\" }"
    , "      deps: []"
    , "    }"
    , "    {"
    , "      name: \"shared\""
    , "      version: \"0.4.1\""
    , "      source: { kind: \"git\", url: \"https://github.com/Fancryer/shared\", rev: \"v1.2\", commit: \"" <> commit <> "\" }"
    , "      deps: []"
    , "    }"
    , "    {"
    , "      name: \"tui\""
    , "      version: \"0.3.1\""
    , "      source: { kind: \"registry\", url: \"https://example.test/tui-0.3.1.tar.gz\", sha256: \"" <> digest <> "\" }"
    , "      deps: [\"map\"]"
    , "    }"
    , "  ]"
    , "}"
    ]

digest :: Text
digest = "sha256:" <> T.replicate 64 "a"

commit :: Text
commit = "9f2b91e000000000000000000000000000000000"

sample :: Lock
sample =
  Lock
    [ LockPackage "map" (mkVersion 1 2 0 []) (RegistryLock "https://example.test/map-1.2.0.tar.gz" digest) "src" []
    , LockPackage "local" (mkVersion 0 1 0 []) (PathLock "../local") "." ["map"]
    , LockPackage "shared" (mkVersion 0 4 1 []) (GitLock "https://github.com/Fancryer/shared" "v1.2" commit) "." []
    , LockPackage "tui" (mkVersion 0 3 1 []) (RegistryLock "https://example.test/tui-0.3.1.tar.gz" digest) "src" ["map"]
    ]

sortedSample :: Lock
sortedSample =
  Lock
    [ LockPackage "local" (mkVersion 0 1 0 []) (PathLock "../local") "." ["map"]
    , LockPackage "map" (mkVersion 1 2 0 []) (RegistryLock "https://example.test/map-1.2.0.tar.gz" digest) "src" []
    , LockPackage "shared" (mkVersion 0 4 1 []) (GitLock "https://github.com/Fancryer/shared" "v1.2" commit) "." []
    , LockPackage "tui" (mkVersion 0 3 1 []) (RegistryLock "https://example.test/tui-0.3.1.tar.gz" digest) "src" ["map"]
    ]

manifest :: Manifest
manifest =
  case
      parseManifest
        "morko.av"
        ( T.unlines
            [ "name \"app\""
            , "version \"0.1.0\""
            , "marr \"^0.2.9\""
            , "deps {"
            , "  registry { tui \"^0.3\" }"
            , "  git [ { name \"shared\" url \"https://github.com/Fancryer/shared\" rev \"v1.2\" } ]"
            , "  path [ { name \"local\" path \"../local\" } ]"
            , "}"
            ]
        ) of
    Right parsed -> parsed
    Left err -> error ("the manifest fixture does not parse: " <> show err)

rangeOf :: Text -> Range
rangeOf name =
  case filter ((== name) . dependencyName) (manifestDependencies manifest) of
    Dependency _ (RegistrySource range) : _ -> range
    _ -> error "the fixture does not depend on that name"

pathVersions :: FilePath -> Maybe Version
pathVersions directory
  | directory == "../local" = Just (mkVersion 0 1 0 [])
  | otherwise = Nothing

lockWithTui :: Version -> Lock
lockWithTui version = Lock (map replace (lockPackages sample))
  where
    replace package
      | lockName package == "tui" = package {lockVersion = version}
      | otherwise = package

lockWithoutTui :: Lock
lockWithoutTui = Lock [package | package <- lockPackages sample, lockName package /= "tui"]

lockWithShared :: LockSource -> Lock
lockWithShared source = Lock (map replace (lockPackages sample))
  where
    replace package
      | lockName package == "shared" = package {lockSource = source}
      | otherwise = package

lockWithLocal :: LockSource -> Version -> Lock
lockWithLocal source version = Lock (map replace (lockPackages sample))
  where
    replace package
      | lockName package == "local" = package {lockSource = source, lockVersion = version}
      | otherwise = package

extra :: LockPackage
extra = LockPackage "orphan" (mkVersion 0 0 1 []) (PathLock "../orphan") "." []

builtinSource :: Text
builtinSource = "{ kind: \"builtin\" }"

minimalLock :: Text
minimalLock =
  T.unlines
    [ "{"
    , "  format: \"morko-lock\""
    , "  formatVersion: 1"
    , "  packages: []"
    , "}"
    ]

lockWith :: Text -> Text
lockWith packages =
  T.unlines
    [ "{"
    , "  format: \"morko-lock\""
    , "  formatVersion: 1"
    , "  packages: ["
    , packages
    , "  ]"
    , "}"
    ]

packageBlock :: Text -> Text -> Text -> [Text] -> Text
packageBlock name version source deps =
  T.unlines
    [ "    {"
    , "      name: \"" <> name <> "\""
    , "      version: \"" <> version <> "\""
    , "      source: " <> source
    , "      deps: [" <> T.intercalate ", " (map quote deps) <> "]"
    , "    }"
    ]
  where
    quote dep = "\"" <> dep <> "\""

pathSource :: Text -> Text
pathSource directory = "{ kind: \"path\", path: \"" <> directory <> "\" }"

registrySource :: Text -> Text -> Text
registrySource url digestText =
  "{ kind: \"registry\", url: \"" <> url <> "\", sha256: \"" <> digestText <> "\" }"

gitSource :: Text -> Text -> Text -> Text
gitSource url rev commitText =
  "{ kind: \"git\", url: \"" <> url <> "\", rev: \"" <> rev <> "\", commit: \"" <> commitText <> "\" }"

messageOf :: Text -> Text
messageOf text = case parseLock "morko.lock" text of
  Left err -> meMessage err
  Right lock -> error ("expected an error, got: " <> show lock)
