{-# LANGUAGE OverloadedStrings #-}

-- | The resolver (design §7).
--
--   Inputs: the manifest, the previous lock, the index pages of the packages
--   reached and the candidates of git and path dependencies.  Nothing else —
--   not the running compiler, not the network — so the same inputs write the
--   same lock.  Names are visited in ascending order and versions in
--   descending order, and a name has exactly one version (D2).
--
--   The resolver never downloads and never reads a tarball: an index entry
--   already carries the dependency list (D8).  A git or path dependency has a
--   single candidate, supplied by the caller, and its declared version faces
--   the same requirements as a registry version.
module Morko.Resolve (
  Builtin(..),
  Candidate(..),
  ResolveOptions(..),
  defaultResolveOptions,
  Resolution(..),
  ResolveError(..),
  Pin(..),
  Req(..),
  reqOfSource,
  pinOfLockSource,
  resolve,
  renderResolveError
) where

import Control.Monad (foldM)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down(..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Morko.Index (IndexEntry(..))
import Morko.Lock (Lock, LockPackage(..), LockSource(..), findLockPackage)
import Morko.Manifest (DepSource(..), Manifest(..), dependencyName, dependencySource)
import Version
  ( Range
  , Version
  , renderRange
  , renderVersion
  , satisfies
  , satisfiesAny
  )

-- | A pinned source, as a manifest spells it.  A git pin is what the author
--   wrote (a tag or a commit); the commit it resolves to belongs to the
--   candidate, because only a checkout knows it.
data Pin
  = PinGit Text Text
  | PinPath FilePath
  deriving (Eq, Show)

-- | One candidate version of one package.
data Candidate = Candidate
  { candidateVersion :: Version
  , candidateSource :: LockSource
  , candidateDeps :: [(Text, DepSource)]
  , candidateModules :: FilePath
  , candidateYanked :: Bool
  } deriving (Eq, Show)

-- | What this compiler carries: the snapshot version and, per package, the
--   dependencies the package's own manifest declares.  A standard-library
--   package at this version needs no page and no download, which is what lets
--   @morko check@ and @morko init@ answer offline (P9, P17).
data Builtin = Builtin
  { builtinVersion :: Version
  , builtinDeps :: Map Text [(Text, DepSource)]
  , builtinModules :: Map Text FilePath
  } deriving (Eq, Show)

-- | What the caller allows.  @--offline@ is what brings the yanked fallback
--   into play; @--pre@ drops the prerelease gate; an update drops the lock's
--   preference for the named names (or for all of them, when the set is
--   empty and the option is present).
data ResolveOptions = ResolveOptions
  { optionOffline :: Bool
  , optionPrerelease :: Bool
  , optionUpdateAll :: Bool
  , optionUpdate :: Set Text
  , optionBuiltin :: Maybe Builtin
  } deriving (Eq, Show)

defaultResolveOptions :: ResolveOptions
defaultResolveOptions = ResolveOptions False False False Set.empty Nothing

data Resolution = Resolution
  { resolutionPackages :: [LockPackage]
  , resolutionWarnings :: [Text]
  } deriving (Eq, Show)

-- | A requirement on one name: who asked, and what they asked for.  Exactly
--   one of the last two fields is present.
data Req = Req
  { reqFrom :: Text
  , reqRange :: Maybe Range
  , reqPin :: Maybe Pin
  } deriving (Eq, Show)

-- | The requirement a dependency declares.
reqOfSource :: Text -> DepSource -> Req
reqOfSource from source = case source of
  RegistrySource range -> Req from (Just range) Nothing
  GitSource url rev -> Req from Nothing (Just (PinGit url rev))
  PathSource directory -> Req from Nothing (Just (PinPath directory))

-- | The pin a locked source spells, for comparing a requirement with a
--   candidate.
pinOfLockSource :: LockSource -> Pin
pinOfLockSource source = case source of
  RegistryLock _ _ -> error "a registry source has no pin"
  GitLock url rev _ -> PinGit url rev
  PathLock directory -> PinPath directory
  BuiltinLock -> error "a builtin source has no pin"

-- ---------------------------------------------------------------------------
-- Errors
-- ---------------------------------------------------------------------------

data ResolveError
  = -- | The index has no page for the name; the list is who needs it.
    ResolveNoPage Text [Text]
  | -- | No version satisfies the merged ranges; the 'Bool' says whether
    --   allowing prereleases would have found one.
    ResolveEmpty Text [Req] Bool
  | -- | Two dependencies pin one name to two different sources.
    ResolveSourceConflict Text Req Req
  | -- | A pinned source was required but the caller supplied no candidate.
    ResolveMissingPin Text Pin
  | -- | The pinned candidate's declared version falls outside a range.
    ResolvePinOutside Text Version [Req]
  deriving (Eq, Show)

renderResolveError :: ResolveError -> Text
renderResolveError err = case err of
  ResolveNoPage name dependents ->
    "the registry has no package `" <> name <> "`, required by " <> names dependents
  ResolveEmpty name reqs withPre ->
    "no version of `" <> name <> "` satisfies " <> requirements reqs
      <> (if withPre then "; a prerelease would, so name one or pass `--pre`" else "")
  ResolveSourceConflict name first second ->
    "`" <> name <> "` is required from two different sources: "
      <> describe first <> " and " <> describe second
  ResolveMissingPin name pin ->
    "`" <> name <> "` is pinned to " <> renderPin pin <> ", but that source was not read"
  ResolvePinOutside name version reqs ->
    "`" <> name <> "` is pinned at " <> renderVersion version <> ", which does not satisfy "
      <> requirements reqs

names :: [Text] -> Text
names = T.intercalate " and " . map quoted . dedupe

requirements :: [Req] -> Text
requirements = T.intercalate " and " . map describe

describe :: Req -> Text
describe req = case (reqPin req, reqRange req) of
  (Just pin, _) -> renderPin pin <> " from `" <> reqFrom req <> "`"
  (_, Just range) -> "`" <> renderRange range <> "` from `" <> reqFrom req <> "`"
  _ -> "`" <> reqFrom req <> "`"

renderPin :: Pin -> Text
renderPin pin = case pin of
  PinGit url rev -> "git `" <> url <> "` at `" <> rev <> "`"
  PinPath directory -> "path `" <> T.pack directory <> "`"

quoted :: Text -> Text
quoted name = "`" <> name <> "`"

dedupe :: [Text] -> [Text]
dedupe = foldl (\acc x -> if x `elem` acc then acc else acc <> [x]) []

-- ---------------------------------------------------------------------------
-- Resolution
-- ---------------------------------------------------------------------------

-- | Resolve the manifest against the lock and the index.
--
--   The page lookup returns the entries of a name, or a reason there is no
--   page.  The candidate map holds the already-read git and path packages,
--   keyed by name; a name that is only pinned as a dependency and was not read
--   fails with 'ResolveMissingPin'.
resolve ::
  ResolveOptions ->
  Manifest ->
  Lock ->
  (Text -> Either Text [IndexEntry]) ->
  Map Text Candidate ->
  Either ResolveError Resolution
resolve options manifest lock lookupPage pinned =
  fmap finish (search options lock lookupPage pinned Map.empty rootWants)
  where
    rootWants =
      Map.fromListWith (++)
        [ (dependencyName dependency, [reqOfSource (manifestName manifest) (dependencySource dependency)])
        | dependency <- manifestDependencies manifest
        ]

    finish (done, warnings) =
      Resolution
        { resolutionPackages = [package | (_, package) <- Map.toAscList done]
        , resolutionWarnings = warnings
        }

-- | Depth-first search: take the smallest unresolved name, try its candidates
--   in order, and recurse.  A candidate that makes a later requirement
--   impossible is abandoned, not repaired.
search ::
  ResolveOptions ->
  Lock ->
  (Text -> Either Text [IndexEntry]) ->
  Map Text Candidate ->
  Map Text LockPackage ->
  Map Text [Req] ->
  Either ResolveError (Map Text LockPackage, [Text])
search options lock lookupPage pinned done wants =
  case unresolved of
    [] -> Right (done, [])
    name : _ -> case candidatesFor options lock lookupPage pinned name (wants Map.! name) of
      Left err -> Left err
      Right [] -> Left (ResolveEmpty name (wants Map.! name) False)
      Right candidates -> attempt name candidates
  where
    unresolved = [name | name <- Map.keys wants, name `Map.notMember` done]

    attempt _ [] = error "candidatesFor returned nothing after a non-empty list"
    attempt name ((candidate, warning) : rest) =
      case place done wants name candidate of
        Left err
          | not (null rest) -> attempt name rest
          | otherwise -> Left err
        Right (done', wants') ->
          case search options lock lookupPage pinned done' wants' of
            Left err
              | not (null rest) -> attempt name rest
              | otherwise -> Left err
            Right (final, warnings) -> Right (final, maybe warnings (: warnings) warning)

-- | Put one candidate in the graph and record what it requires.
place ::
  Map Text LockPackage ->
  Map Text [Req] ->
  Text ->
  Candidate ->
  Either ResolveError (Map Text LockPackage, Map Text [Req])
place done wants name candidate =
  foldM addDep (Map.insert name package done, wants) (candidateDeps candidate)
  where
    package =
      LockPackage
        { lockName = name
        , lockVersion = candidateVersion candidate
        , lockSource = candidateSource candidate
        , lockModules = candidateModules candidate
        , lockDeps = map fst (candidateDeps candidate)
        }

    addDep (done', wants') (depName, source) =
      let req = reqOfSource name source
      in case Map.lookup depName done' of
          Just existing
            | holds existing req -> Right (done', wants')
            | otherwise ->
                Left (ResolveEmpty depName (req : Map.findWithDefault [] depName wants') False)
          Nothing -> Right (done', Map.insertWith (++) depName [req] wants')

-- | Does an already-chosen package satisfy a requirement?
holds :: LockPackage -> Req -> Bool
holds package req = case (reqRange req, reqPin req) of
  (Just range, _) -> satisfies range (lockVersion package)
  (_, Just pin) -> pinOfLockSource (lockSource package) == pin
  _ -> True

-- | The candidates of one name, best first, each with an optional warning.
--
--   A pinned name has exactly one candidate.  A registry name takes the
--   versions that satisfy every range, prefers the locked one, and hides
--   yanked versions unless the lock pins exactly that version — or the
--   resolution is offline and nothing else is left.
candidatesFor ::
  ResolveOptions ->
  Lock ->
  (Text -> Either Text [IndexEntry]) ->
  Map Text Candidate ->
  Text ->
  [Req] ->
  Either ResolveError [(Candidate, Maybe Text)]
candidatesFor options lock lookupPage pinned name reqs = case pins of
  (_, pin) : _ -> pinnedCandidate pin
  [] -> registryCandidates
  where
    ranges = mapMaybe reqRange reqs
    pins = [(req, pin) | req <- reqs, Just pin <- [reqPin req]]

    conflicting =
      case pins of
        [] -> Nothing
        (firstReq, firstPin) : rest ->
          case [(req, pin) | (req, pin) <- rest, pin /= firstPin] of
            (req, pin) : _ -> Just ((firstReq, firstPin), (req, pin))
            [] -> Nothing

    pinnedCandidate pin = case (conflicting, Map.lookup name pinned) of
      (Just ((firstReq, _), (secondReq, _)), _) -> Left (ResolveSourceConflict name firstReq secondReq)
      (_, Nothing) -> Left (ResolveMissingPin name pin)
      (_, Just candidate)
        | pinOfLockSource (candidateSource candidate) /= pin -> Left (ResolveMissingPin name pin)
        | all (`satisfies` candidateVersion candidate) ranges -> Right [(candidate, Nothing)]
        | otherwise -> Left (ResolvePinOutside name (candidateVersion candidate) reqs)

    registryCandidates = case builtinCandidate of
      Just candidate -> Right [(candidate, Nothing)]
      Nothing -> fromIndex

    builtinCandidate = do
      builtin <- optionBuiltin options
      deps <- Map.lookup name (builtinDeps builtin)
      modules <- Map.lookup name (builtinModules builtin)
      let version = builtinVersion builtin
      if all (`satisfies` version) ranges
        then Just (Candidate version BuiltinLock deps modules False)
        else Nothing

    fromIndex = do
      entries <- case lookupPage name of
        Left _ -> Left (ResolveNoPage name (map reqFrom reqs))
        Right page -> Right page
      let candidates = map entryCandidate entries
          matching = filter (allowedVersion options ranges) candidates
          fresh = filter (not . candidateYanked) matching
          lockedVersion = lockVersion <$> findLockPackage name lock
          yankedAllowed =
            [candidate | candidate <- matching, lockedVersion == Just (candidateVersion candidate)]
          usable = orderByLock options name lock (sortOn (Down . candidateVersion) (fresh <> yankedAllowed))
      case usable of
        _ : _ -> Right [(candidate, Nothing) | candidate <- usable]
        []
          | optionOffline options -> case sortOn (Down . candidateVersion) matching of
              best : _ -> Right [(best, Just (offlineWarning name (candidateVersion best)))]
              [] -> Left (ResolveEmpty name reqs (wouldPreHelp))
          | otherwise -> Left (ResolveEmpty name reqs wouldPreHelp)

    wouldPreHelp =
      any
        (\entry -> not (candidateYanked (entryCandidate entry)) && all (`satisfiesAny` entryVersion entry) ranges)
        (case lookupPage name of Right page -> page; Left _ -> [])

offlineWarning :: Text -> Version -> Text
offlineWarning name version =
  "warning: using yanked version " <> renderVersion version <> " of `" <> name <> "` because --offline"

-- | A candidate satisfies every range.  'satisfies' encodes the prerelease
--   gate, so an unnaming range excludes a prerelease even when its numbers
--   fit; @--pre@ is what swaps the gate for the bare comparison.
allowedVersion :: ResolveOptions -> [Range] -> Candidate -> Bool
allowedVersion options ranges candidate
  | optionPrerelease options = all (`satisfiesAny` version) ranges
  | otherwise = all (`satisfies` version) ranges
  where
    version = candidateVersion candidate

-- | The lock's version goes first while it is a candidate and the name is not
--   being updated.
orderByLock :: ResolveOptions -> Text -> Lock -> [Candidate] -> [Candidate]
orderByLock options name lock candidates = case findLockPackage name lock of
  Just package
    | not updating -> preferred package <> rest package
    | otherwise -> candidates
  Nothing -> candidates
  where
    updating = optionUpdateAll options || name `Set.member` optionUpdate options
    preferred package = filter ((== lockVersion package) . candidateVersion) candidates
    rest package = filter ((/= lockVersion package) . candidateVersion) candidates

-- | An index entry as a candidate: its dependencies are registry requirements
--   only (D8), and its lock source is the tarball the entry pins.
entryCandidate :: IndexEntry -> Candidate
entryCandidate entry =
  Candidate
    { candidateVersion = entryVersion entry
    , candidateSource = RegistryLock (entryUrl entry) (entrySha256 entry)
    , candidateDeps = [(name, RegistrySource range) | (name, range) <- entryDeps entry]
    , candidateModules = entryModules entry
    , candidateYanked = entryYanked entry
    }
