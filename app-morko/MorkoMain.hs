{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @morko@: the package manager (design §8.3, D10).
--
--   It reads @morko.av@, @morko.lock@ and the registry, and it never compiles
--   Mårran.  A command that needs the compiler runs it as a child process, so
--   the two binaries stay independent and a package problem is never reported
--   as a type error.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode(ExitFailure), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hIsTerminalDevice, stderr)

import Cli (CliOptions(..), Command(CommandCheck), Engine(..))
import Color (ColorChoice(..), styleOf)
import Completions (completionScript)
import Config (Config(..), ConfigError, renderConfigErrorWith, resolveConfig)
import ErrorContext (Style)
import Morko.Cache (cacheRoot)
import Morko.Cli (Add(..), Index(..), List(..), MorkoCommand(..), Options(..), morkoCompletion, parseMorkoOptions, usageLines)
import Morko.Edit
  ( EditError
  , addGitDependency
  , addPathDependency
  , addRegistry
  , removeDependency
  , renderEditError
  , replaceRegistryRange
  )
import Morko.Fetch
  ( Fetcher(..)
  , FetchError
  , fetchCatalog
  , fetchCatalogText
  , fetchPage
  , fetchPageText
  , renderFetchError
  )
import Morko.List
  ( ListRow(..)
  , projectRows
  , renderCatalogTable
  , renderProjectDocument
  , renderProjectTable
  , renderVersionsTable
  )
import Morko.IndexRepo (buildIndex, buildSite, checkIndex)
import Morko.Init (initProject, renderInitError)
import Morko.Lock (Lock, LockPackage(..), findLockPackage)
import Morko.Manifest (Manifest(..))
import Morko.Name (packageNameProblem)
import Morko.Publish
  ( PublishRequest(..)
  , YankRequest(..)
  , publishPackage
  , yankVersion
  )
import Morko.Project
  ( Project(..)
  , ProjectError(..)
  , fetchProject
  , loadProject
  , materialise
  , missingTrees
  , renderProjectErrorWith
  , resolveProject
  )
import Morko.Registry (registryFrom)
import qualified Morko.Tool as Tool
import Release (releaseVersion)
import Version (parseRange, parseVersion, renderVersion)

main :: IO ()
main = do
  args <- getArgs
  terminal <- hIsTerminalDevice stderr
  automatic <- styleOf terminal ColorAuto
  case parseMorkoOptions args of
    Left problem -> usage automatic problem
    Right options -> do
      style <- styleOf terminal (optionColor options)
      run style options

run :: Style -> Options -> IO ()
run style options = case optionCommand options of
  -- The version needs neither a project nor a configuration: it answers the
  -- same question anywhere, which is what a script that picks a binary asks.
  MorkoVersion -> printVersion
  MorkoIndex request -> runIndex options request
  MorkoYank name version -> runYank options name version
  MorkoInit name -> withFetcher style options $ \fetcher -> do
    outcome <- initProject fetcher name
    case outcome of
      Left err -> failMessage (renderInitError err)
      Right () -> pure ()
  MorkoCompletions shell ->
    TIO.putStr (completionScript morkoCompletion shell)
  -- The registry list needs a configuration and a cache, but no manifest: the
  -- question is about packages, not about this project.
  MorkoList request
    | listRegistry request ->
        withFetcher style options (runRegistryList request)
  _ -> withProject style options

-- | @morko list --registry@ and @morko list <name>@.
runRegistryList :: List -> Fetcher -> IO ()
runRegistryList request fetcher
  | fetcherOffline fetcher =
      failMessage (T.concat [
          "`morko list` reads the registry at ", fetcherRegistry fetcher,
          ", and the run is offline"
        ])
  | otherwise = case listName request of
      Just name -> versions name
      Nothing -> catalog
  where
    versions name
      | listAv request =
          fetchPageText fetcher name >>= report >>= \(_, source) -> TIO.putStr source
      | otherwise = fetchPage fetcher name >>= report >>= \entries -> do
          TIO.putStrLn name
          TIO.putStr (indent (renderVersionsTable entries))

    catalog
      | listAv request =
          fetchCatalogText fetcher >>= report >>= \(_, source) -> TIO.putStr source
      | otherwise =
          fetchCatalog fetcher >>= report >>= TIO.putStr . renderCatalogTable

    -- The versions of one package sit under its name, the way the design
    -- draws them.
    indent = T.unlines . map ("  " <>) . T.lines

    report :: Either FetchError a -> IO a
    report outcome = case outcome of
      Left err -> failMessage (renderFetchError err)
      Right value -> pure value

-- | The configuration and the registry a command works with.  @init@ needs
--   them but no manifest, so they are separated from the project.
withFetcher :: Style -> Options -> (Fetcher -> IO ()) -> IO ()
withFetcher style options action = do
  configResult <- resolveConfig (CliOptions Nothing Nothing EngineTroll False ColorAuto (CommandCheck Nothing) [] [])
  case configResult of
    Left configError -> failConfig style configError
    Right config -> do
      environment <- lookupEnv "MORKO_REGISTRY"
      root <- cacheRoot
      let registry = registryFrom (T.pack <$> environment) (cfgRegistry config)
          fetcher =
            Fetcher
              { fetcherCacheRoot = root
              , fetcherRegistry = registry
              , fetcherOffline = optionOffline options
              }
      action fetcher

-- | Everything but the version needs a manifest, a lock and a configuration.
withProject :: Style -> Options -> IO ()
withProject style options = do
  let projectDir = takeDirectory (optionManifest options)
  withFetcher style options $ \fetcher -> do
    loaded <- loadProject projectDir
    case loaded of
      Left err -> failWith style err
      Right project -> dispatch style fetcher options project

dispatch :: Style -> Fetcher -> Options -> Project -> IO ()
dispatch style fetcher options project = case optionCommand options of
  MorkoVersion -> printVersion
  MorkoCheck -> check
  MorkoList request -> list request
  MorkoDoc name -> doc name
  MorkoDocs out -> docs out
  MorkoFetch -> fetch
  MorkoBuild -> build
  MorkoUpdate name -> update name
  MorkoAdd request -> add request
  MorkoRemove name -> remove name
  MorkoPublish -> publish
  MorkoYank {} -> failMessage "`yank` does not read a project"
  MorkoIndex _ -> failMessage "`index` does not read a project"
  MorkoInit _ -> failMessage "`init` does not read a project"
  MorkoCompletions _ -> failMessage "`completions` does not read a project"
  where
    root = projectRoot project
    manifestPath = root </> "morko.av"

    -- | Freshness, then whether the trees are already here: @check@ never
    --   resolves and never downloads, so a build server with a cold cache is
    --   told to run @fetch@ rather than have the network touched.
    check = case projectLock project of
      Nothing -> failWith style (ProjectNoLock root)
      Just lock -> do
        report <- resolveProject fetcher True Set.empty project
        case report of
          Left err -> failWith style err
          Right _ -> do
            missing <- missingTrees root lock
            case missing of
              [] -> runCompiler root ["check"]
              _ -> failWith style (ProjectNotMaterialised missing)

    -- The lock's rows and whether each tree is on disk.  Nothing is resolved,
    -- fetched or written, so this works offline and cannot change the lock.
    list request = case projectLock project of
      Nothing -> failWith style (ProjectNoLock root)
      Just lock -> do
        rows <- projectRows root lock
        let chosen = case listName request of
              Just name | listLocal request ->
                filter ((== name) . lockName . rowPackage) rows
              _ -> rows
        if listAv request
          then TIO.putStr (renderProjectDocument chosen)
          else TIO.putStr (renderProjectTable chosen)

    doc name = runCompiler root ["doc", T.unpack name]

    docs out = do
      docText <- captureCompiler root ["docs"]
      let manifest = projectManifest project
          path = out </> T.unpack (manifestName manifest)
            </> T.unpack (renderVersion (manifestVersion manifest)) <> ".av"
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path (TE.encodeUtf8 docText)

    fetch = do
      outcome <- fetchProject fetcher project
      case outcome of
        Left err -> failWith style err
        Right () -> pure ()

    build = do
      resolved <- resolveProject fetcher (optionLocked options) Set.empty project
      case resolved of
        Left err -> failWith style err
        Right (lock, warnings) -> do
          settle lock warnings
          runCompiler root ["build"]

    update name = do
      let names = maybe Set.empty Set.singleton name
      resolved <- resolveProject fetcher (optionLocked options) names project
      case resolved of
        Left err -> failWith style err
        Right (lock, warnings) -> settle lock warnings

    -- | Write the lock and the trees, printing whatever the resolver warned
    --   about.  Every command that resolves ends here.
    settle lock warnings = do
      mapM_ (TIO.putStrLn . ("warning: " <>)) warnings
      fetched <- materialise fetcher root lock
      case fetched of
        Left err -> failWith style err
        Right () -> pure ()

    -- | Change the manifest, then resolve as @build@ would.  A manifest that
    --   cannot be satisfied is restored: the command failed, so it leaves the
    --   project as it found it (design §8.3).
    editManifest
      :: (Text -> Either EditError Text)
      -> (Text -> Lock -> IO ())
      -> IO ()
    editManifest change thenUse = do
      original <- readManifestText manifestPath
      edited <- either (failMessage . renderEditError) pure (change original)
      writeManifestText manifestPath edited
      -- The project in hand was read before the edit, so the resolver would
      -- see the old dependency list.  What is on disk now is the truth.
      reloaded <- loadProject root
      resolved <- case reloaded of
        Left err -> do
          writeManifestText manifestPath original
          failWith style err
        Right project' -> resolveProject fetcher (optionLocked options) Set.empty project'
      case resolved of
        Left err -> do
          writeManifestText manifestPath original
          failWith style err
        Right (lock, warnings) -> do
          thenUse edited lock
          settle lock warnings

    add request = case request of
      AddRegistry name range -> do
        checkRequirement name range
        editManifest (\source -> addRegistry source name (fromMaybe "*" range)) $ \edited lock ->
          case range of
            Just _ -> pure ()
            Nothing -> pinRange name edited lock
      AddPath directory wanted -> do
        name <- case wanted of
          Just given -> pure given
          Nothing -> dependencyName directory
        case packageNameProblem name of
          Just problem -> failMessage problem
          Nothing ->
            editManifest (\source -> addPathDependency source name directory) (\_ _ -> pure ())
      AddGit url rev name -> do
        case packageNameProblem name of
          Just problem -> failMessage problem
          Nothing -> pure ()
        -- The manifest reader checks this too, but it checks it after the
        -- splice; the run should fail before the file is touched.
        if T.isPrefixOf "https://" url
          then pure ()
          else failMessage ("a git dependency needs an `https://` url, not `" <> url <> "`")
        if T.null (T.strip rev)
          then failMessage "`--rev` needs a revision"
          else pure ()
        editManifest (\source -> addGitDependency source name url rev) (\_ _ -> pure ())

    remove name =
      editManifest (\source -> removeDependency source name) (\_ _ -> pure ())

    -- | The author's release and one index pull request.  Nothing is resolved:
    --   the archive is the project as it is and the manifest's metadata is
    --   what the entry says, so the two commands cannot disagree about what
    --   was published.
    publish = do
      token <- githubToken options
      outcome <-
        publishPackage
          PublishRequest
            { publishRoot = root
            , publishManifest = projectManifest project
            , publishToken = token
            , publishIndex = optionIndex options
            , publishDryRun = optionDryRun options
            }
      case outcome of
        Left problems -> failProblems problems
        Right output -> mapM_ TIO.putStrLn output

    -- | The name and the requirement are checked before the file is touched,
    --   so a typo leaves the manifest alone.
    checkRequirement name range = do
      case packageNameProblem name of
        Just problem -> failMessage problem
        Nothing -> pure ()
      case parseRange (fromMaybe "*" range) of
        Left problem ->
          failMessage ("`" <> fromMaybe "*" range <> "` is not a version range: " <> problem)
        Right _ -> pure ()

    -- | @morko add tui@ resolved with a wildcard; record the version it found,
    --   so the manifest names a range a reader can understand.
    pinRange name edited lock = case findLockPackage name lock of
      Just locked ->
        case replaceRegistryRange edited name ("^" <> renderVersion (lockVersion locked)) of
          Right final -> writeManifestText manifestPath final
          Left _ -> pure ()
      Nothing -> pure ()

    -- | The name of a path dependency, read from its own manifest.
    dependencyName directory = do
      loaded <- loadProject (root </> directory)
      case loaded of
        Left err -> failWith style err
        Right dependency -> pure (manifestName (projectManifest dependency))

-- | Run the compiler and return what it wrote to standard output, for the
--   commands whose output is data (the documentation document).
captureCompiler :: FilePath -> [String] -> IO Text
captureCompiler root arguments = do
  outcome <- tryPrograms compilerNames
  case outcome of
    Right out -> pure out
    Left (Tool.ToolFailed _ code _) -> exitWith (ExitFailure code)
    Left toolError -> do
      TIO.hPutStrLn stderr (renderToolError toolError)
      exitWith (ExitFailure 2)
  where
    tryPrograms [] = pure (Left unavailable)
    tryPrograms (name : rest) = do
      outcome <- withCurrentDirectory root $ Tool.runCommand (command name)
      case outcome of
        Left Tool.ToolUnavailable{} -> tryPrograms rest
        _ -> pure outcome
    command name =
      Tool.Command
        { Tool.commandName = name <> " " <> T.pack (unwords arguments)
        , Tool.commandExecutable = T.unpack name
        , Tool.commandArguments = arguments
        }
    unavailable =
      Tool.ToolUnavailable (command preferredCompiler) "it is not on PATH"
    renderToolError toolError = case toolError of
      Tool.ToolUnavailable _ _ ->
        "cannot run the compiler: tried "
          <> T.intercalate " and " (map (\name -> "`" <> name <> "`") compilerNames)
          <> ".  Put the compiler on PATH, or name it `" <> preferredCompiler <> "`."
      _ -> Tool.renderToolError toolError

-- | Run the compiler in the project directory.
--
--   The entry file is the compiler's own business (@inputFile@ in its
--   configuration, @main.marr@ by default), so @morko@ passes no target and
--   does not re-implement the rule.  The child's exit code becomes ours: a
--   failed build must fail the package manager with the same status, after the
--   diagnostics the compiler already printed.
runCompiler :: FilePath -> [String] -> IO ()
runCompiler root arguments = do
  result <- tryPrograms compilerNames
  case result of
    Right _ -> pure ()
    Left (Tool.ToolFailed _ code _) -> exitWith (ExitFailure code)
    Left toolError -> do
      TIO.hPutStrLn stderr (renderCompilerError toolError)
      exitWith (ExitFailure 2)
  where
    tryPrograms [] = pure (Left unavailable)
    tryPrograms (name : rest) = do
      outcome <- withCurrentDirectory root $ Tool.runProgram (command name)
      case outcome of
        Left Tool.ToolUnavailable{} -> tryPrograms rest
        _ -> pure outcome

    command name =
      Tool.Command
        { Tool.commandName = name <> " " <> T.pack (unwords arguments)
        , Tool.commandExecutable = T.unpack name
        , Tool.commandArguments = arguments
        }

    unavailable =
      Tool.ToolUnavailable (command preferredCompiler) "it is not on PATH"

    renderCompilerError toolError = case toolError of
      Tool.ToolUnavailable _ _ ->
        "cannot run the compiler: tried "
          <> T.intercalate " and " (map (\name -> "`" <> name <> "`") compilerNames)
          <> ".  Put the compiler on PATH, or name it `" <> preferredCompiler <> "`."
      _ -> Tool.renderToolError toolError

-- | The registry commands read a repository, not a project: they need no
--   @morko.av@, no lock and no configuration, and they run where the tool was
--   started.
runIndex :: Options -> Index -> IO ()
runIndex options request = do
  environment <- lookupEnv "MORKO_REGISTRY"
  root <- cacheRoot
  let fetcher =
        Fetcher
          { fetcherCacheRoot = root
          , fetcherRegistry = registryFrom (T.pack <$> environment) Nothing
          , fetcherOffline = optionOffline options
          }
  outcome <- case request of
    IndexBuild -> buildIndex ""
    IndexCheck withBuild -> checkIndex fetcher "" withBuild
    IndexSite out -> buildSite "" out
  case outcome of
    Left problems -> failProblems problems
    Right () -> pure ()

-- | @yank@ reads the index, not a project, so it runs without a manifest and
--   without the user configuration.  The version is checked before the network
--   is touched; the entry is checked once it is read.
runYank :: Options -> Text -> Text -> IO ()
runYank options name versionText = do
  version <- case parseVersion versionText of
    Left problem -> failMessage ("`" <> versionText <> "` is not a version: " <> problem)
    Right parsed -> pure parsed
  case packageNameProblem name of
    Just problem -> failMessage problem
    Nothing -> pure ()
  token <- githubToken options
  outcome <-
    yankVersion
      YankRequest
        { yankName = name
        , yankTarget = version
        , yankToken = token
        , yankIndex = optionIndex options
        , yankDryRun = optionDryRun options
        }
  case outcome of
    Left problems -> failProblems problems
    Right output -> mapM_ TIO.putStrLn output

-- | The token is read once, from the flag or the environment.  It is never
--   printed and never written anywhere; @--token@ exists for a one-off run,
--   and @GITHUB_TOKEN@ is what a script uses.
githubToken :: Options -> IO (Maybe Text)
githubToken options = case optionToken options of
  Just token -> pure (Just token)
  Nothing -> do
    environment <- lookupEnv "GITHUB_TOKEN"
    pure (T.pack <$> environment)

failProblems :: [Text] -> IO a
failProblems problems = do
  mapM_ (TIO.hPutStrLn stderr . ("morko: " <>)) problems
  exitWith (ExitFailure 1)

printVersion :: IO ()
printVersion = TIO.putStrLn ("morko " <> releaseVersion)

-- | What the compiler is called.  From @0.3.0.1@ the executable is @marran@,
--   with no legacy alias; look up only the current name.
compilerNames :: [Text]
compilerNames = [preferredCompiler]

preferredCompiler :: Text
preferredCompiler = "marran"

-- | The manifest as text, byte for byte: the editor splices it and writes it
--   back, and UTF-8 is the encoding on every platform, which the locale is
--   not.
readManifestText :: FilePath -> IO Text
readManifestText path = TE.decodeUtf8 <$> BS.readFile path

writeManifestText :: FilePath -> Text -> IO ()
writeManifestText path = BS.writeFile path . TE.encodeUtf8

failConfig :: Style -> ConfigError -> IO a
failConfig style configError = do
  TIO.hPutStrLn stderr (renderConfigErrorWith style configError)
  exitWith (ExitFailure 2)

failWith :: Style -> ProjectError -> IO a
failWith style err = do
  TIO.hPutStrLn stderr (renderProjectErrorWith style err)
  exitWith (ExitFailure 1)

failMessage :: Text -> IO a
failMessage message = do
  TIO.hPutStrLn stderr ("morko: " <> message)
  exitWith (ExitFailure 1)

-- | A command line that cannot be read prints the problem and every form the
--   tool accepts, and exits with 2 — the same status a shell reports for a
--   usage error.
usage :: Style -> Text -> IO a
usage _ problem = do
  TIO.hPutStrLn stderr ("morko: " <> problem)
  mapM_ (TIO.hPutStrLn stderr) usageLines
  exitWith (ExitFailure 2)
