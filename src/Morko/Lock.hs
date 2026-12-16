{-# LANGUAGE OverloadedStrings #-}

-- | The lockfile, @morko.lock@ (design §5).
--
--   The lock is data-only Av in the @ilyn@ profile, so the same graph always
--   produces the same bytes: packages are sorted by name and every list is
--   sorted.  It pins the resolved graph and nothing else — not the compiler
--   version (D6) and not a hash of the manifest — so a comment edit in
--   @morko.av@ cannot make it stale.
--
--   Whether the lock still describes the manifest is a separate question,
--   answered by 'checkStale' from the manifest, the lock and the manifests of
--   path dependencies.  It never reads the index, which is why @--offline@ can
--   answer it.
module Morko.Lock (
  Lock(..),
  LockPackage(..),
  LockSource(..),
  LockError,
  emptyLock,
  builtinSatisfied,
  findLockPackage,
  parseLock,
  renderLock,
  Stale(..),
  checkStale,
  renderStale
) where

import Control.Monad (forM, forM_, unless)
import Data.Char (isHexDigit)
import Data.List (sort, sortOn)
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (normalise)

import Av (Entry(..), Value(..), ValueNode(..))
import qualified Av
import Ilyn (decodeHash, int, list, obj, renderDocument, text)
import Morko.Av (asList, asMap, entryInt, entryString, findEntry, knownKeys, noDuplicateKeys)
import Morko.Error (MorkoError, morkoErrorAt, morkoErrorNoSpan)
import Morko.Manifest (Dependency(..), DepSource(..), Manifest(..))
import Morko.Name (packageNameProblem)
import Span (Span, noSpan)
import Version
  ( Range
  , Version
  , parseVersion
  , renderRange
  , renderVersion
  , satisfies
  )

data Lock = Lock
  { lockPackages :: [LockPackage]
  } deriving (Eq, Show)

data LockPackage = LockPackage
  { lockName :: Text
  , lockVersion :: Version
  , lockSource :: LockSource
  , lockModules :: FilePath
  , lockDeps :: [Text]
  } deriving (Eq, Show)

-- | Where a pinned package comes from.  A registry package is pinned by the
--   URL and the digest of its tarball; a git package by the written revision
--   and the commit it resolved to, so a moved tag shows up as a lock change; a
--   path package by the directory and the version its manifest declared.  A
--   builtin package is one this compiler carries at its own version: the
--   binary is the source, so there is no URL and no digest to verify.
data LockSource
  = RegistryLock Text Text
  | GitLock Text Text Text
  | PathLock FilePath
  | BuiltinLock
  deriving (Eq, Show)

type LockError = MorkoError

emptyLock :: Lock
emptyLock = Lock []

-- | Whether this compiler's built-in set answers the lock (P9).
--
--   Each standard-library package the lock names is pinned as @builtin@ at
--   @version@, the snapshot the binary carries.  A lock that names one of them
--   at another version, or from the registry, turns the set off for the whole
--   library: the program then reads every standard module from the lock's
--   trees, so two versions of the library never meet.
builtinSatisfied :: (Text -> Bool) -> Version -> Lock -> Bool
builtinSatisfied isStd version lock =
  all agrees [package | package <- lockPackages lock, isStd (lockName package)]
  where
    agrees package =
      lockSource package == BuiltinLock && lockVersion package == version

findLockPackage :: Text -> Lock -> Maybe LockPackage
findLockPackage name = go . lockPackages
  where
    go [] = Nothing
    go (package : rest)
      | lockName package == name = Just package
      | otherwise = go rest

-- ---------------------------------------------------------------------------
-- Writing
-- ---------------------------------------------------------------------------

-- | The canonical text: one map, sorted packages, sorted dependency names.
renderLock :: Lock -> Text
renderLock lock = renderDocument (lockValue lock)

lockValue :: Lock -> Value
lockValue lock =
  obj
    [ ("format", text "morko-lock")
    , ("formatVersion", int 2)
    , ("packages", list (map packageValue (sortOn lockName (lockPackages lock))))
    ]

packageValue :: LockPackage -> Value
packageValue package =
  obj
    [ ("name", text (lockName package))
    , ("version", text (renderVersion (lockVersion package)))
    , ("source", sourceValue (lockSource package))
    , ("modules", text (T.pack (lockModules package)))
    , ("deps", list (map text (sort (lockDeps package))))
    ]

sourceValue :: LockSource -> Value
sourceValue source = case source of
  RegistryLock url digest ->
    obj [("kind", text "registry"), ("url", text url), ("sha256", text digest)]
  GitLock url rev commit ->
    obj [("kind", text "git"), ("url", text url), ("rev", text rev), ("commit", text commit)]
  PathLock directory -> obj [("kind", text "path"), ("path", text (T.pack directory))]
  BuiltinLock -> obj [("kind", text "builtin")]

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

parseLock :: FilePath -> Text -> Either LockError Lock
parseLock file source = do
  value <- case Av.parseDocument Av.InterfaceProfile file source of
    Left err -> Left (morkoErrorAt file source (Av.aeSpan err) (Av.aeMessage err))
    Right parsed -> Right parsed
  entries <- asMap file source "`morko.lock`" value
  noDuplicateKeys file source entries
  knownKeys file source lockKeys entries
  checkFormat file source entries
  packagesEntry <- requiredEntry file source "packages" entries
  values <- asList file source "`packages`" (entryValue packagesEntry)
  packages <- forM values (parsePackage file source)
  uniquePackages file source packages
  checkDepsPresent file source packages
  pure (Lock packages)

lockKeys :: [Text]
lockKeys = ["format", "formatVersion", "packages"]

checkFormat :: FilePath -> Text -> [Entry] -> Either LockError ()
checkFormat file source entries = do
  formatEntry <- requiredEntry file source "format" entries
  format <- entryString file source formatEntry
  unless (format == "morko-lock") $
    Left
      ( morkoErrorAt file source (valueSpan (entryValue formatEntry))
          ("`format` is `\"morko-lock\"`, not `\"" <> format <> "\"`")
      )
  versionEntry <- requiredEntry file source "formatVersion" entries
  version <- entryInt file source versionEntry
  unless (version `elem` [1, 2]) $
    Left
      ( morkoErrorAt file source (valueSpan (entryValue versionEntry))
          ( "`morko.lock` is format version " <> T.pack (show version)
              <> "; this `morko` reads versions 1 and 2"
          )
      )

parsePackage :: FilePath -> Text -> Value -> Either LockError LockPackage
parsePackage file source value = do
  fields <- asMap file source "a `packages` entry" value
  noDuplicateKeys file source fields
  knownKeys file source ["name", "version", "source", "modules", "deps"] fields
  name <- requiredString file source "name" fields
  checkName file source (keySpan "name" fields) name
  versionText <- requiredString file source "version" fields
  version <- case parseVersion versionText of
    Left problem -> Left (badValue file source (keySpan "version" fields) "version" problem)
    Right parsed -> Right parsed
  sourceEntry <- requiredEntry file source "source" fields
  origin <- parseSource file source sourceEntry
  -- Version 1 has no `modules`; a package written before the key existed kept
  -- its modules at its root, which is exactly the default.
  modules <- case findEntry "modules" fields of
    Nothing -> Right "."
    Just entry -> T.unpack <$> entryString file source entry
  depsEntry <- requiredEntry file source "deps" fields
  depValues <- asList file source "`deps`" (entryValue depsEntry)
  deps <- forM depValues $ \depValue -> case valueNode depValue of
    VString dep -> do
      checkName file source (valueSpan depValue) dep
      pure dep
    _ -> Left (morkoErrorAt file source (valueSpan depValue) "a dependency is a package name as a string")
  uniqueNames file source deps
  pure (LockPackage name version origin modules deps)

parseSource :: FilePath -> Text -> Entry -> Either LockError LockSource
parseSource file source entry = do
  fields <- asMap file source "`source`" (entryValue entry)
  noDuplicateKeys file source fields
  kindEntry <- requiredEntry file source "kind" fields
  kind <- entryString file source kindEntry
  case kind of
    "registry" -> do
      knownKeys file source ["kind", "url", "sha256"] fields
      url <- requiredString file source "url" fields
      digest <- requiredString file source "sha256" fields
      unless (isJust (decodeHash digest)) $
        Left
          ( morkoErrorAt file source (keySpan "sha256" fields)
              ("`sha256` is `sha256:` and 64 lowercase hex digits")
          )
      pure (RegistryLock url digest)
    "git" -> do
      knownKeys file source ["kind", "url", "rev", "commit"] fields
      url <- requiredString file source "url" fields
      rev <- requiredString file source "rev" fields
      commit <- requiredString file source "commit" fields
      unless (isCommit commit) $
        Left
          ( morkoErrorAt file source (keySpan "commit" fields)
              ("`commit` is the 40-hex commit a `rev` resolved to")
          )
      pure (GitLock url rev commit)
    "path" -> do
      knownKeys file source ["kind", "path"] fields
      directory <- requiredString file source "path" fields
      unless (not (T.null directory)) $
        Left (morkoErrorAt file source (keySpan "path" fields) "`path` is empty")
      pure (PathLock (T.unpack directory))
    "builtin" -> do
      knownKeys file source ["kind"] fields
      pure BuiltinLock
    _ ->
      Left
        ( morkoErrorAt file source (valueSpan (entryValue kindEntry))
            ("`kind` is `registry`, `git`, `path` or `builtin`, not `" <> kind <> "`")
        )

isCommit :: Text -> Bool
isCommit commit = T.length commit == 40 && T.all isHexDigit commit

-- | A package name is one identity, so two entries for one name cannot both
--   describe the graph.
uniquePackages :: FilePath -> Text -> [LockPackage] -> Either LockError ()
uniquePackages file source packages =
  forM_ [(first, second) | (index, first) <- zip [0 :: Int ..] packages, second <- drop (index + 1) packages] $
    \(first, second) ->
      if lockName first == lockName second
        then
          Left
            ( morkoErrorNoSpan file source
                ("`" <> lockName second <> "` is pinned twice in `morko.lock`")
            )
        else Right ()

-- | The lock is the whole graph: a dependency that is not pinned there means
--   the lock was edited or written by a resolver that failed.
checkDepsPresent :: FilePath -> Text -> [LockPackage] -> Either LockError ()
checkDepsPresent file source packages =
  forM_ packages $ \package ->
    forM_ (lockDeps package) $ \dep ->
      unless (dep `elem` map lockName packages) $
        Left
          ( morkoErrorNoSpan file source
              ("`" <> lockName package <> "` depends on `" <> dep <> "`, which `morko.lock` does not pin")
          )

checkName :: FilePath -> Text -> Span -> Text -> Either LockError ()
checkName file source span_ name = case packageNameProblem name of
  Nothing -> Right ()
  Just problem -> Left (morkoErrorAt file source span_ problem)

uniqueNames :: FilePath -> Text -> [Text] -> Either LockError ()
uniqueNames file source names =
  forM_ [(first, second) | (index, first) <- zip [0 :: Int ..] names, second <- drop (index + 1) names] $
    \(first, second) ->
      unless (first /= second) $
        Left (morkoErrorNoSpan file source ("`" <> second <> "` is named twice in one `deps` list"))

requiredEntry :: FilePath -> Text -> Text -> [Entry] -> Either LockError Entry
requiredEntry file source key entries = case findEntry key entries of
  Just entry -> Right entry
  Nothing -> Left (morkoErrorNoSpan file source ("`morko.lock` has no `" <> key <> "`"))

requiredString :: FilePath -> Text -> Text -> [Entry] -> Either LockError Text
requiredString file source key fields = entryString file source =<< requiredEntry file source key fields

keySpan :: Text -> [Entry] -> Span
keySpan key fields = case findEntry key fields of
  Just entry -> entryKeySpan entry
  Nothing -> noSpan

badValue :: FilePath -> Text -> Span -> Text -> Text -> LockError
badValue file source span_ key problem =
  morkoErrorAt file source span_ ("`" <> key <> "` cannot be read: " <> problem)

-- ---------------------------------------------------------------------------
-- Staleness
-- ---------------------------------------------------------------------------

-- | Why the lock no longer describes the manifest.  Each constructor is one of
--   the four conditions of §5.
data Stale
  = StaleMissing Text
  | StaleOutsideRange Text Version Range
  | StaleSourceMismatch Text
  | StalePathVersion Text Version Version
  | StaleUnreachable Text
  deriving (Eq, Show)

-- | Compare the manifest and the lock.  The second argument answers \"what
--   version does the manifest in this path directory declare\"; it is the only
--   thing the check reads beyond the two files, and it is what keeps the check
--   off the network.
checkStale :: Manifest -> Lock -> (FilePath -> Maybe Version) -> [Stale]
checkStale manifest lock pathVersion = directProblems <> unreachableProblems
  where
    directProblems = concatMap directProblem (manifestDependencies manifest)

    directProblem (Dependency name (RegistrySource range)) =
      case findLockPackage name lock of
        Nothing -> [StaleMissing name]
        Just package -> case lockSource package of
          RegistryLock _ _ -> outsideRange name package range
          BuiltinLock -> outsideRange name package range
          _ -> [StaleSourceMismatch name]
    directProblem (Dependency name (GitSource url rev)) =
      case findLockPackage name lock of
        Nothing -> [StaleMissing name]
        Just package -> case lockSource package of
          GitLock url' rev' _ | url' == url && rev' == rev -> []
          _ -> [StaleSourceMismatch name]
    directProblem (Dependency name (PathSource directory)) =
      case findLockPackage name lock of
        Nothing -> [StaleMissing name]
        Just package -> case lockSource package of
          PathLock lockedDirectory
            | normalise lockedDirectory /= normalise directory -> [StaleSourceMismatch name]
            | otherwise -> case pathVersion directory of
                Just onDisk | onDisk /= lockVersion package ->
                  [StalePathVersion name onDisk (lockVersion package)]
                _ -> []
          _ -> [StaleSourceMismatch name]

    outsideRange name package range =
      if satisfies range (lockVersion package)
        then []
        else [StaleOutsideRange name (lockVersion package) range]

    unreachableProblems =
      [ StaleUnreachable (lockName package)
      | package <- lockPackages lock
      , lockName package `Set.notMember` reachable
      ]

    reachable = closure (directNames manifest)
    closure start = go (Set.fromList [name | name <- start, findLockPackage name lock /= Nothing]) Set.empty
      where
        go todo done
          | Set.null todo = done
          | otherwise =
              let name = Set.findMin todo
                  rest = Set.delete name todo
              in if name `Set.member` done
                   then go rest done
                   else
                     let package = findLockPackage name lock
                         next = case package of
                           Nothing -> []
                           Just pinned -> lockDeps pinned
                     in go (foldr Set.insert rest next) (Set.insert name done)

directNames :: Manifest -> [Text]
directNames = map dependencyName . manifestDependencies

renderStale :: Stale -> Text
renderStale stale = case stale of
  StaleMissing name -> "`" <> name <> "` is not in `morko.lock`"
  StaleOutsideRange name version range ->
    "`" <> name <> "` is locked at " <> renderVersion version <> ", which is outside " <> renderRange range
  StaleSourceMismatch name ->
    "`" <> name <> "` comes from a different source than `morko.lock` records"
  StalePathVersion name onDisk locked ->
    "`" <> name <> "` is " <> renderVersion onDisk <> " on disk, but `morko.lock` pins " <> renderVersion locked
  StaleUnreachable name ->
    "`" <> name <> "` is in `morko.lock`, but no dependency leads to it"
