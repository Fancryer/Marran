{-# LANGUAGE OverloadedStrings #-}

-- | The resolver: preference for the lock, merged ranges, backtracking, yanked
--   versions and the prerelease gate.
module MorkoResolveSpec (morkoResolveSpec) where

import Data.Either (isLeft)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Index (IndexEntry(..))
import Morko.Lock
import Morko.Manifest (Dependency(..), DepSource(..), Manifest(..))
import Morko.Resolve
import Version (PreId(..), Range, Version, mkVersion, parseRange)

morkoResolveSpec :: Spec
morkoResolveSpec = describe "resolver" $ do
  preference
  ranges
  backtracking
  yanked
  prereleases
  pins
  failures

preference :: Spec
preference = describe "the lock" $ do
  it "takes the highest version when there is no lock" $
    names (resolveWith [] emptyLock noPagesWithTui) `shouldBe` Right [("tui", v 0 3 1)]

  it "keeps the locked version while it satisfies the range" $
    names (resolveWith [] (lock [( "tui", v 0 3 0, src)]) noPagesWithTui)
      `shouldBe` Right [("tui", v 0 3 0)]

  it "drops a locked version outside the range" $
    names (resolveWith [] (lock [("tui", v 0 2 0, src)]) noPagesWithTui)
      `shouldBe` Right [("tui", v 0 3 1)]

  it "drops the preference when the package is updated" $ do
    let options = defaultResolveOptions {optionUpdateAll = True}
    names
      ( resolve
          options
          (root [reg "tui" "^0.3"])
          (lock [("tui", v 0 3 0, src)])
          (pageLookup (Map.fromList [("tui", [tuiEntry, tuiOldEntry])]))
          Map.empty
      )
      `shouldBe` Right [("tui", v 0 3 1)]

  it "keeps the preference when another package is updated" $
    names (resolveUpdating (Set.singleton "other") [tuiEntry, tuiOldEntry])
      `shouldBe` Right [("tui", v 0 3 0)]

ranges :: Spec
ranges = describe "merged ranges" $ do
  it "chooses the highest version in range" $
    names (resolveOn (Map.fromList [("a", [aEntry 1 0 0 [], aEntry 1 1 0 [], aEntry 2 0 0 []])]) (root [reg "a" "^1"]) emptyLock)
      `shouldBe` Right [("a", v 1 1 0)]

  it "merges the ranges of two dependents" $ do
    let manifest = root [reg "a" "^1", reg "b" "^1"]
        entries =
          Map.fromList
            [ ("a", [aEntry 1 0 0 [], aEntry 1 1 0 [], aEntry 2 0 0 []])
            , ("b", [entry "b" (v 1 0 0) [("a", "~1.0")]])
            ]
    names (resolveOn entries manifest emptyLock) `shouldBe` Right [("a", v 1 0 0), ("b", v 1 0 0)]

  it "names both dependents when the intersection is empty" $ do
    let manifest = root [reg "a" "^1", reg "b" "^1"]
        entries =
          Map.fromList
            [ ("a", [aEntry 1 0 0 [], aEntry 2 0 0 []])
            , ("b", [entry "b" (v 1 0 0) [("a", "^2")]])
            ]
    case resolveOn entries manifest emptyLock of
      Left (ResolveEmpty "a" reqs _) -> do
        map reqFrom reqs `shouldMatchList` ["app", "b"]
      Left err -> expectationFailure ("unexpected error: " <> T.unpack (renderResolveError err))
      Right resolution -> expectationFailure ("expected an error, got: " <> show (resolutionPackages resolution))

backtracking :: Spec
backtracking = describe "backtracking" $ do
  it "drops a version whose dependency cannot be satisfied" $ do
    let manifest = root [reg "map" "^1"]
        entries =
          Map.fromList
            [ ( "map"
              , [ entry "map" (v 1 0 0) [("core", "^1")]
                , entry "map" (v 1 1 0) [("core", "^2")]
                ]
              )
            , ("core", [entry "core" (v 1 0 0) []])
            ]
    names (resolveOn entries manifest emptyLock) `shouldBe` Right [("core", v 1 0 0), ("map", v 1 0 0)]

yanked :: Spec
yanked = describe "yanked versions" $ do
  it "is not a candidate" $ do
    let entries = [entry "tui" (v 0 3 0) [], (entry "tui" (v 0 3 1) []) {entryYanked = True}]
    names (resolveOn (Map.fromList [("tui", entries)]) (root [reg "tui" "^0.3"]) emptyLock)
      `shouldBe` Right [("tui", v 0 3 0)]

  it "is a candidate when the lock pins exactly it" $ do
    let entries = [entry "tui" (v 0 3 0) [], (entry "tui" (v 0 3 1) []) {entryYanked = True}]
        locked = lock [("tui", v 0 3 0, src)]
    names (resolveOn (Map.fromList [("tui", entries)]) (root [reg "tui" "^0.3"]) locked)
      `shouldBe` Right [("tui", v 0 3 0)]

  it "warns when offline and nothing else is left" $ do
    let entries = [(entry "tui" (v 0 3 1) []) {entryYanked = True}]
        options = defaultResolveOptions {optionOffline = True}
    case resolve options (root [reg "tui" "^0.3"]) emptyLock (pageLookup (Map.fromList [("tui", entries)])) Map.empty of
      Left err -> expectationFailure ("unexpected error: " <> T.unpack (renderResolveError err))
      Right resolution -> do
        map lockName (resolutionPackages resolution) `shouldBe` ["tui"]
        resolutionWarnings resolution `shouldBe`
          ["warning: using yanked version 0.3.1 of `tui` because --offline"]

  it "fails offline when even the yanked versions do not fit" $ do
    let entries = [(entry "tui" (v 0 2 0) []) {entryYanked = True}]
        options = defaultResolveOptions {optionOffline = True}
    resolve options (root [reg "tui" "^0.3"]) emptyLock (pageLookup (Map.fromList [("tui", entries)])) Map.empty
      `shouldSatisfy` isLeft

prereleases :: Spec
prereleases = describe "prereleases" $ do
  it "is not a candidate unless a range names one" $ do
    let entries = [entry "tui" (v 0 3 0) [], entry "tui" (mkVersion 0 4 0 [PreText "rc", PreNum 1]) []]
    names (resolveOn (Map.fromList [("tui", entries)]) (root [reg "tui" "*"]) emptyLock)
      `shouldBe` Right [("tui", v 0 3 0)]

  it "is not a candidate when it is not in range at all" $
    names (resolveOn (Map.fromList [("tui", [entry "tui" (mkVersion 1 0 0 [PreText "rc"]) []])]) (root [reg "tui" "^0.3"]) emptyLock)
      `shouldSatisfy` isLeft

  it "says that a prerelease would have matched" $ do
    let entries = [entry "tui" (mkVersion 0 4 0 [PreText "rc"]) []]
    case resolveOn (Map.fromList [("tui", entries)]) (root [reg "tui" "*"]) emptyLock of
      Left (ResolveEmpty "tui" _ withPre) -> withPre `shouldBe` True
      Left err -> expectationFailure ("unexpected error: " <> T.unpack (renderResolveError err))
      Right resolution -> expectationFailure ("expected an error, got: " <> show (resolutionPackages resolution))

  it "matches with --pre" $ do
    let entries = [entry "tui" (v 0 3 0) [], entry "tui" (mkVersion 0 4 0 [PreText "rc"]) []]
        options = defaultResolveOptions {optionPrerelease = True}
    names (resolve options (root [reg "tui" "*"]) emptyLock (pageLookup (Map.fromList [("tui", entries)])) Map.empty)
      `shouldBe` Right [("tui", mkVersion 0 4 0 [PreText "rc"])]

pins :: Spec
pins = describe "git and path dependencies" $ do
  it "takes the single candidate the caller read" $ do
    let pinned = Map.fromList [("shared", Candidate (v 0 4 1) (PathLock "../shared") [] "." False)]
    names (resolve defaultResolveOptions (root [pathDep "shared" "../shared"]) emptyLock noPages pinned)
      `shouldBe` Right [("shared", v 0 4 1)]

  it "checks the declared version against a range" $ do
    let pinned = Map.fromList [("shared", Candidate (v 0 4 1) (PathLock "../shared") [] "." False)]
        manifest = root [pathDep "shared" "../shared", reg "shared" "^0.5"]
    resolve defaultResolveOptions manifest emptyLock noPages pinned
      `shouldSatisfy` isLeft

  it "fails when the pinned source was not read" $ do
    resolve defaultResolveOptions (root [pathDep "shared" "../shared"]) emptyLock noPages Map.empty
      `shouldSatisfy` isLeft

failures :: Spec
failures = describe "failures" $ do
  it "reports a package the index does not have" $ do
    case resolve defaultResolveOptions (root [reg "nope" "^1"]) emptyLock noPages Map.empty of
      Left (ResolveNoPage "nope" dependents) -> dependents `shouldBe` ["app"]
      Left err -> expectationFailure ("unexpected error: " <> T.unpack (renderResolveError err))
      Right resolution -> expectationFailure ("expected an error, got: " <> show (resolutionPackages resolution))

  it "says which ranges and which dependents emptied the intersection" $ do
    let entries = Map.fromList [("a", [aEntry 1 0 0 [], aEntry 2 0 0 []])]
        manifest = root [reg "a" "^3"]
    case resolveOn entries manifest emptyLock of
      Left err -> renderResolveError err `shouldBe` "no version of `a` satisfies `>=3.0.0 <4.0.0` from `app`"
      Right resolution -> expectationFailure ("expected an error, got: " <> show (resolutionPackages resolution))

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

root :: [(Text, DepSource)] -> Manifest
root deps =
  Manifest
    { manifestName = "app"
    , manifestVersion = v 0 1 0
    , manifestMarr = range "^0.2.9"
    , manifestDescription = Nothing
    , manifestLicense = Nothing
    , manifestRepository = Nothing
    , manifestDependencies = [Dependency name source | (name, source) <- deps]
    }

reg :: Text -> Text -> (Text, DepSource)
reg name rangeText = (name, RegistrySource (range rangeText))

pathDep :: Text -> FilePath -> (Text, DepSource)
pathDep name directory = (name, PathSource directory)

entry :: Text -> Version -> [(Text, Text)] -> IndexEntry
entry name version deps =
  IndexEntry
    { entryName = name
    , entryVersion = version
    , entryMarr = range "^0.2.9"
    , entryUrl = "https://example.test/" <> name <> "/" <> T.pack (show version) <> ".tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "a"
    , entryDescription = name
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/" <> name
    , entryModules = "."
    , entryDeps = [(dep, range rangeText) | (dep, rangeText) <- deps]
    , entryYanked = False
    }

aEntry :: Int -> Int -> Int -> [(Text, Text)] -> IndexEntry
aEntry major minor patch = entry "a" (v major minor patch)

tuiEntry :: IndexEntry
tuiEntry = entry "tui" (v 0 3 1) []

tuiOldEntry :: IndexEntry
tuiOldEntry = entry "tui" (v 0 3 0) []

pageLookup :: Map Text [IndexEntry] -> Text -> Either Text [IndexEntry]
pageLookup pages name = case Map.lookup name pages of
  Just entries -> Right entries
  Nothing -> Left ("no page for " <> name)

resolveOn :: Map Text [IndexEntry] -> Manifest -> Lock -> Either ResolveError Resolution
resolveOn pages manifest locked =
  resolve defaultResolveOptions manifest locked (pageLookup pages) Map.empty

resolveWith :: [IndexEntry] -> Lock -> (Text -> Either Text [IndexEntry]) -> Either ResolveError Resolution
resolveWith _ locked lookupPage =
  resolve defaultResolveOptions (root [reg "tui" "^0.3"]) locked lookupPage Map.empty

resolveUpdating :: Set Text -> [IndexEntry] -> Either ResolveError Resolution
resolveUpdating namesToUpdate entries =
  let options = defaultResolveOptions {optionUpdate = namesToUpdate}
  in resolve options (root [reg "tui" "^0.3"]) (lock [("tui", v 0 3 0, src)]) (pageLookup (Map.fromList [("tui", entries)])) Map.empty

noPages :: Text -> Either Text [IndexEntry]
noPages name = Left ("no page for " <> name)

noPagesWithTui :: Text -> Either Text [IndexEntry]
noPagesWithTui = pageLookup (Map.fromList [("tui", [tuiEntry, tuiOldEntry])])

pagesForA :: Text -> Either Text [IndexEntry]
pagesForA = pageLookup (Map.fromList [("a", [aEntry 1 0 0 [], aEntry 1 1 0 [], aEntry 2 0 0 []])])

names :: Either ResolveError Resolution -> Either String [(Text, Version)]
names result = case result of
  Left err -> Left (T.unpack (renderResolveError err))
  Right resolution -> Right [(lockName package, lockVersion package) | package <- resolutionPackages resolution]

lock :: [(Text, Version, LockSource)] -> Lock
lock packages =
  Lock
    [ LockPackage name version source "." []
    | (name, version, source) <- packages
    ]

src :: LockSource
src = RegistryLock "https://example.test/tui.tar.gz" ("sha256:" <> T.replicate 64 "a")

v :: Int -> Int -> Int -> Version
v major minor patch = mkVersion major minor patch []

range :: Text -> Range
range = either (error . T.unpack) id . parseRange
