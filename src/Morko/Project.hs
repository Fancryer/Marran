{-# LANGUAGE OverloadedStrings #-}

-- | A project on disk: its manifest, its lock, and the trees under
--   @.marran/packages/@ (design §5, §8).
--
--   This module is the part of @morko@ that decides.  It reads @morko.av@ and
--   @morko.lock@, asks the resolver when the lock cannot answer, writes the
--   lock and copies the selected packages into the project.  It never runs the
--   compiler and never parses a command line.
--
--   A path dependency is read where it lives; a git dependency is cloned and
--   checked out before the resolver sees it, because a revision names a commit
--   only in the repository itself.  Both are direct: a package that arrives
--   through one may still depend on the registry, but its own path and git
--   dependencies are not read, and the resolver says so by name.
--
--   The resolver is pure, so a missing page is discovered as a
--   'ResolveNoPage'; this module fetches that page and resolves again.  Each
--   round trip adds exactly one page, so the walk is deterministic even though
--   it touches the network.
module Morko.Project (
  Project(..),
  ProjectError(..),
  renderProjectError,
  renderProjectErrorWith,
  loadProject,
  resolveProject,
  fetchProject,
  materialise,
  packageTrees,
  missingTrees
) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))

import ErrorContext (Style(..))
import Morko.Cache (projectPackagesDir)
import Morko.Error (MorkoError, renderMorkoErrorWith)
import Morko.Fetch
  ( FetchError
  , Fetcher(..)
  , fetchGitCommit
  , fetchPage
  , fetchTarball
  , renderFetchError
  , resolveGitRev
  )
import Morko.Index (IndexEntry(..))
import Morko.Lock
  ( Lock(..)
  , LockPackage(..)
  , LockSource(..)
  , Stale
  , checkStale
  , emptyLock
  , parseLock
  , renderLock
  , renderStale
  )
import qualified Morko.Modules as Modules
import Morko.Manifest
  ( DepSource(..)
  , Manifest(..)
  , dependencyName
  , dependencySource
  , parseManifest
  )
import Morko.Resolve
  ( Builtin(..)
  , Candidate(..)
  , Resolution(..)
  , ResolveError(..)
  , ResolveOptions(..)
  , defaultResolveOptions
  , renderResolveError
  , resolve
  )
import qualified StdlibSources
import Version (Version, parseRange, parseVersion, renderVersion)

-- | What a project directory holds.
data Project = Project
  { projectRoot :: FilePath
  , projectManifest :: Manifest
  , projectLock :: Maybe Lock
  } deriving (Eq, Show)

data ProjectError
  = ProjectNoManifest FilePath
  | ProjectManifestError MorkoError
  | ProjectNoLock FilePath
  | ProjectLockError MorkoError
  | ProjectStale [Stale]
  | ProjectResolveError ResolveError
  | ProjectFetchError FetchError
  | -- | A git dependency's own manifest names another package.
    ProjectForeignManifest Text Text
  | -- | The lock names packages whose trees the project does not hold.
    ProjectNotMaterialised [Text]
  | -- | A path dependency has no readable manifest of its own name.
    ProjectPathMissing Text
  | -- | A package's @marr.av@ names a module directory that cannot be used.
    ProjectPackageLayout Text Text
  | -- | A lock pins a built-in package at a version this compiler does not
    --   carry, and the index has no such version to materialise.
    ProjectNoIndexedVersion Text Version
  | ProjectIo FilePath Text
  deriving (Eq, Show)

renderProjectError :: ProjectError -> Text
renderProjectError = renderProjectErrorWith Plain

-- | The same in a style.  The manifest and lock errors are diagnostics and are
--   painted; every other project error is one line of prose, which has no
--   severity, code or source line to paint.
renderProjectErrorWith :: Style -> ProjectError -> Text
renderProjectErrorWith style err = case err of
  ProjectNoManifest path -> "no `morko.av` in " <> T.pack path
  ProjectManifestError morkoError -> renderMorkoErrorWith style morkoError
  ProjectNoLock path ->
    "no lock at " <> T.pack (path </> "morko.lock") <> "; run `morko build` to resolve the graph"
  ProjectLockError morkoError -> renderMorkoErrorWith style morkoError
  ProjectStale problems -> T.intercalate "\n" (map renderStale problems)
  ProjectResolveError resolveError -> renderResolveError resolveError
  ProjectFetchError fetchError -> renderFetchError fetchError
  ProjectForeignManifest name found ->
    "`" <> name <> "` comes from a repository whose manifest names `" <> found <> "`"
  ProjectNotMaterialised names ->
    "`.marran/packages/` is missing "
      <> T.intercalate ", " [ "`" <> name <> "`" | name <- names ]
      <> "; run `morko fetch`"
  ProjectPathMissing name ->
    "`" <> name <> "` is a path dependency, but its `morko.av` is missing or names another package"
  ProjectPackageLayout name problem ->
    "`" <> name <> "` does not say where its modules are: " <> problem
  ProjectNoIndexedVersion name version ->
    "`" <> name <> "` " <> renderVersion version
      <> " is not built into this compiler, and the index has no such version"
  ProjectIo path reason -> "cannot use " <> T.pack path <> ": " <> reason

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | Read the manifest and, when it exists, the lock.
loadProject :: FilePath -> IO (Either ProjectError Project)
loadProject root = do
  let manifestPath = root </> "morko.av"
      lockPath = root </> "morko.lock"
  exists <- doesFileExist manifestPath
  if not exists
    then pure (Left (ProjectNoManifest root))
    else do
      manifestSource <- readFileText manifestPath
      case manifestSource of
        Left err -> pure (Left err)
        Right source -> case parseManifest manifestPath source of
          Left morkoError -> pure (Left (ProjectManifestError morkoError))
          Right manifest -> do
            lockExists <- doesFileExist lockPath
            if not lockExists
              then pure (Right (Project root manifest Nothing))
              else do
                lockText <- readFileText lockPath
                pure $ case lockText of
                  Left err -> Left err
                  Right source -> case parseLock lockPath source of
                    Left morkoError -> Left (ProjectLockError morkoError)
                    Right lock -> Right (Project root manifest (Just lock))

readFileText :: FilePath -> IO (Either ProjectError Text)
readFileText path = do
  read <- try (BS.readFile path) :: IO (Either IOException ByteString)
  pure $ case read of
    Left ioError -> Left (ProjectIo path (T.pack (show ioError)))
    Right bytes -> case TE.decodeUtf8' bytes of
      Left _ -> Left (ProjectIo path "the file is not UTF-8")
      Right source -> Right source

-- ---------------------------------------------------------------------------
-- Resolving
-- ---------------------------------------------------------------------------

-- | The lock this project should have.
--
--   @locked@ forbids resolution: the lock must exist and describe the manifest.
--   Without it, a fresh lock is kept and a missing or stale one is resolved.
--   A name in @update@ (or every name, when @updateAll@ and @update@ is empty)
--   drops the lock's preference, so the resolution may move it.
resolveProject ::
  Fetcher ->
  Bool ->
  Set Text ->
  Project ->
  IO (Either ProjectError (Lock, [Text]))
resolveProject fetcher locked update project = do
  pathVersions <- readPathVersions (projectRoot project) (projectManifest project)
  case pathVersions of
    Left err -> pure (Left err)
    Right versions -> do
      let manifest = projectManifest project
          existing = projectLock project
          problems =
            maybe [] (\lock -> checkStale manifest lock (\directory -> lookup directory versions)) existing
          updating = not (null update)
      if locked
        then case existing of
          Nothing -> pure (Left (ProjectNoLock (projectRoot project)))
          Just lock
            | null problems -> pure (Right (lock, []))
            | otherwise -> pure (Left (ProjectStale problems))
        else case existing of
          Just lock
            | null problems && not updating -> pure (Right (lock, []))
          _ -> resolveFresh fetcher project update versions

resolveFresh ::
  Fetcher ->
  Project ->
  Set Text ->
  [(FilePath, Version)] ->
  IO (Either ProjectError (Lock, [Text]))
resolveFresh fetcher project update versions = do
  paths <- pathCandidates (projectRoot project) (projectManifest project) versions
  case paths of
    Left err -> pure (Left err)
    Right pathPins -> do
      gits <- gitCandidates fetcher (projectManifest project)
      case gits of
        Left err -> pure (Left err)
        Right gitPins -> do
          let candidates = Map.union pathPins gitPins
              options =
                defaultResolveOptions
                  { optionOffline = fetcherOffline fetcher
                  , optionUpdateAll = null update
                  , optionUpdate = update
                  , optionBuiltin = builtinSet
                  }
              lock = maybe emptyLock id (projectLock project)
          resolved <- walk fetcher options (projectManifest project) lock candidates Map.empty
          case resolved of
            Left err -> pure (Left err)
            Right resolution -> do
              let newLock = Lock (resolutionPackages resolution)
                  lockPath = projectRoot project </> "morko.lock"
              written <- writeText lockPath (renderLock newLock)
              pure $ case written of
                Left err -> Left err
                Right () -> Right (newLock, resolutionWarnings resolution)

-- | Resolve until every page the graph reaches is available.
walk ::
  Fetcher ->
  ResolveOptions ->
  Manifest ->
  Lock ->
  Map Text Candidate ->
  Map Text [IndexEntry] ->
  IO (Either ProjectError Resolution)
walk fetcher options manifest lock pinned pages =
  case resolve options manifest lock (lookupIn pages) pinned of
    Right resolution -> pure (Right resolution)
    Left (ResolveNoPage name _) -> do
      fetched <- fetchPage fetcher name
      case fetched of
        Left err -> pure (Left (ProjectFetchError err))
        Right entries -> walk fetcher options manifest lock pinned (Map.insert name entries pages)
    Left err -> pure (Left (ProjectResolveError err))
  where
    lookupIn known name = case Map.lookup name known of
      Just entries -> Right entries
      Nothing -> Left ("no page for `" <> name <> "`")

writeText :: FilePath -> Text -> IO (Either ProjectError ())
writeText path text = do
  written <- try (BS.writeFile path (TE.encodeUtf8 text)) :: IO (Either IOException ())
  pure $ case written of
    Left ioError -> Left (ProjectIo path (T.pack (show ioError)))
    Right () -> Right ()

-- | The snapshot this compiler carries, as the resolver needs it: the version,
--   and for each standard-library package the dependencies its manifest
--   declares.  A version that is not a package version leaves the set absent,
--   and resolution reads the registry like any other package.
builtinSet :: Maybe Builtin
builtinSet = case parseVersion StdlibSources.version of
  Left _ -> Nothing
  Right version -> case traverse one StdlibSources.builtin of
    Left _ -> Nothing
    Right entries ->
      Just
        Builtin
          { builtinVersion = version
          , builtinDeps = Map.fromList entries
          , builtinModules = StdlibSources.packageModules
          }
  where
    one (name, _, declared) = do
      deps <- traverse rangeOf declared
      pure (name, [(dep, RegistrySource range) | (dep, range) <- deps])
    rangeOf (dep, text) = fmap (\range -> (dep, range)) (parseRange text)

-- | Where a package keeps its modules, read from its own @marr.av@.
readPackageModules :: FilePath -> IO (Either Text FilePath)
readPackageModules root = do
  layout <- Modules.readModules root
  pure $ case layout of
    Left problem -> Left problem
    Right dir -> Right dir

-- | The version a path dependency declares, keyed by the directory the
--   manifest names.
readPathVersions :: FilePath -> Manifest -> IO (Either ProjectError [(FilePath, Version)])
readPathVersions root manifest = do
  versions <- forM pathDeps $ \dependency -> do
    let directory = case dependencySource dependency of
          PathSource dir -> dir
          _ -> ""
        manifestPath = root </> directory </> "morko.av"
    exists <- doesFileExist manifestPath
    if not exists
      then pure []
      else do
        source <- readFileText manifestPath
        pure $ case source of
          Left _ -> []
          Right text -> case parseManifest manifestPath text of
            Left _ -> []
            Right parsed
              | manifestName parsed == dependencyName dependency -> [(directory, manifestVersion parsed)]
              | otherwise -> []
  pure (Right (concat versions))
  where
    pathDeps =
      [ dependency
      | dependency <- manifestDependencies manifest
      , PathSource _ <- [dependencySource dependency]
      ]

-- | One candidate per path dependency: the checkout, read in place.
pathCandidates ::
  FilePath ->
  Manifest ->
  [(FilePath, Version)] ->
  IO (Either ProjectError (Map Text Candidate))
pathCandidates root manifest versions = do
  entries <- forM pathDeps $ \dependency -> do
    let directory = case dependencySource dependency of
          PathSource dir -> dir
          _ -> ""
        manifestPath = root </> directory </> "morko.av"
    source <- readFileText manifestPath
    case (source, lookup directory versions) of
      (Right text, Just version) -> case parseManifest manifestPath text of
        Right parsed -> do
          modules <- readPackageModules (root </> directory)
          pure $ case modules of
            Left problem -> Left (ProjectPackageLayout (dependencyName dependency) problem)
            Right dir ->
              Right
                ( manifestName parsed
                , Candidate
                    { candidateVersion = version
                    , candidateSource = PathLock directory
                    , candidateDeps = [(dependencyName item, dependencySource item) | item <- manifestDependencies parsed]
                    , candidateModules = dir
                    , candidateYanked = False
                    }
                )
        Left morkoError -> pure (Left (ProjectManifestError morkoError))
      (Left err, _) -> pure (Left err)
      (_, Nothing) -> pure (Left (ProjectPathMissing (dependencyName dependency)))
  pure (fmap Map.fromList (sequence entries))
  where
    pathDeps =
      [ dependency
      | dependency <- manifestDependencies manifest
      , PathSource _ <- [dependencySource dependency]
      ]

-- | One candidate per git dependency: the tree its revision resolves to, read
--   from the clone.  A clone is the only way to learn which commit a tag or a
--   branch names, so this is where an offline run stops.
gitCandidates :: Fetcher -> Manifest -> IO (Either ProjectError (Map Text Candidate))
gitCandidates fetcher manifest = do
  entries <- forM gitDeps $ \dependency -> do
    let (url, rev) = case dependencySource dependency of
          GitSource source url' -> (source, url')
          _ -> ("", "")
    fetched <- resolveGitRev fetcher url rev
    case fetched of
      Left err -> pure (Left (ProjectFetchError err))
      Right (tree, commit) -> do
        let manifestPath = tree </> "morko.av"
        source <- readFileText manifestPath
        case source of
          Left err -> pure (Left err)
          Right text -> case parseManifest manifestPath text of
            Left morkoError -> pure (Left (ProjectManifestError morkoError))
            Right parsed
              | manifestName parsed /= dependencyName dependency ->
                  pure (Left (ProjectForeignManifest (dependencyName dependency) (manifestName parsed)))
              | otherwise -> do
                  modules <- readPackageModules tree
                  pure $ case modules of
                    Left problem -> Left (ProjectPackageLayout (dependencyName dependency) problem)
                    Right dir ->
                      Right
                        ( dependencyName dependency
                        , Candidate
                            { candidateVersion = manifestVersion parsed
                            , candidateSource = GitLock url rev commit
                            , candidateDeps =
                                [ (dependencyName item, dependencySource item)
                                | item <- manifestDependencies parsed
                                ]
                            , candidateModules = dir
                            , candidateYanked = False
                            }
                        )
  pure (fmap Map.fromList (sequence entries))
  where
    gitDeps =
      [ dependency
      | dependency <- manifestDependencies manifest
      , GitSource _ _ <- [dependencySource dependency]
      ]

-- ---------------------------------------------------------------------------
-- Materialising
-- ---------------------------------------------------------------------------

-- | The lock's packages, fetched and copied into @.marran/packages/@.
--
--   A registry package is installed into the content-addressed cache and then
--   copied, so the project holds real files and the cache holds the verified
--   ones.  A path package is not copied: the loader reads it where it lives.
fetchProject :: Fetcher -> Project -> IO (Either ProjectError ())
fetchProject fetcher project = case projectLock project of
  Nothing -> pure (Left (ProjectNoLock (projectRoot project)))
  Just lock -> materialise fetcher (projectRoot project) lock

builtinVersionOf :: Maybe Version
builtinVersionOf = builtinVersion <$> builtinSet

materialise :: Fetcher -> FilePath -> Lock -> IO (Either ProjectError ())
materialise fetcher root lock =
  foldl step (pure (Right ())) (lockPackages lock)
  where
    step previous package = do
      done <- previous
      case done of
        Left err -> pure (Left err)
        Right () -> install package

    install package = case lockSource package of
      RegistryLock url digest -> do
        tree <- fetchTarball fetcher url digest
        case tree of
          Left err -> pure (Left (ProjectFetchError err))
          Right source -> copyInto (projectPackagesDir root </> T.unpack (lockName package)) source
      PathLock _ -> pure (Right ())
      GitLock url _ commit -> do
        tree <- fetchGitCommit fetcher url commit
        case tree of
          Left err -> pure (Left (ProjectFetchError err))
          Right source -> copyInto (projectPackagesDir root </> T.unpack (lockName package)) source
      -- The binary is the source while it carries exactly this version (P9).
      -- A newer compiler reading an older lock has to unpack the version the
      -- lock pins, and the index is the only place that can say which bytes
      -- those are: the lock carries no digest for a built-in entry (P17).
      BuiltinLock
        | carriesVersion package -> pure (Right ())
        | otherwise -> fetchIndexed package

    carriesVersion package = builtinVersionOf == Just (lockVersion package)

    fetchIndexed package = do
      page <- fetchPage fetcher (lockName package)
      case page of
        Left err -> pure (Left (ProjectFetchError err))
        Right entries ->
          case [entry | entry <- entries, entryVersion entry == lockVersion package] of
            entry : _ -> do
              tree <- fetchTarball fetcher (entryUrl entry) (entrySha256 entry)
              case tree of
                Left err -> pure (Left (ProjectFetchError err))
                Right source ->
                  copyInto (projectPackagesDir root </> T.unpack (lockName package)) source
            [] -> pure (Left (ProjectNoIndexedVersion (lockName package) (lockVersion package)))

-- | The packages the lock expects to find in the project but does not.  This is
--   what separates @check@ from @fetch@: a build server with a cold cache is
--   told to fetch instead of having the download happen behind its back.  A
--   path dependency lives outside the project and is never missing.
missingTrees :: FilePath -> Lock -> IO [Text]
missingTrees root lock = do
  gone <- forM (lockPackages lock) $ \package -> case lockSource package of
    PathLock _ -> pure False
    BuiltinLock
      | carriesVersion package -> pure False
    _ -> not <$> doesDirectoryExist (projectPackagesDir root </> T.unpack (lockName package))
  pure [lockName package | (package, missing) <- zip (lockPackages lock) gone, missing]
  where
    carriesVersion package = builtinVersionOf == Just (lockVersion package)

-- | A copy, not a link, so Windows behaves and a package stays inside the
--   project.  The destination is replaced whole: a package that dropped a file
--   must not keep it.
copyInto :: FilePath -> FilePath -> IO (Either ProjectError ())
copyInto target source = do
  exists <- doesDirectoryExist target
  removed <-
    if exists
      then try (removePathForcibly target) :: IO (Either IOException ())
      else pure (Right ())
  case removed of
    Left ioError -> pure (Left (ProjectIo target (T.pack (show ioError))))
    Right () -> do
      created <- try (createDirectoryIfMissing True target) :: IO (Either IOException ())
      case created of
        Left ioError -> pure (Left (ProjectIo target (T.pack (show ioError))))
        Right () -> copyEntries target source

copyEntries :: FilePath -> FilePath -> IO (Either ProjectError ())
copyEntries target source = do
  listed <- try (listDirectory source) :: IO (Either IOException [FilePath])
  case listed of
    Left ioError -> pure (Left (ProjectIo source (T.pack (show ioError))))
    Right names -> go names
  where
    go [] = pure (Right ())
    go (name : rest) = do
      let from = source </> name
          to = target </> name
      directory <- doesDirectoryExist from
      copied <-
        if directory
          then do
            created <- try (createDirectoryIfMissing True to) :: IO (Either IOException ())
            case created of
              Left ioError -> pure (Left (ProjectIo to (T.pack (show ioError))))
              Right () -> copyEntries to from
          else do
            result <- try (copyFile from to) :: IO (Either IOException ())
            pure $ case result of
              Left ioError -> Left (ProjectIo from (T.pack (show ioError)))
              Right () -> Right ()
      case copied of
        Left err -> pure (Left err)
        Right () -> go rest

-- | The packages that the project has materialised, by name.
packageTrees :: FilePath -> Lock -> IO [Text]
packageTrees root lock = do
  present <- filterM hasTree (map lockName (lockPackages lock))
  pure present
  where
    hasTree name = doesFileExist (projectPackagesDir root </> T.unpack name </> "morko.av")
