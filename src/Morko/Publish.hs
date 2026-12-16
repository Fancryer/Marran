{-# LANGUAGE OverloadedStrings #-}

-- | @morko publish@ and @morko yank@: one version leaves the author's machine
--   and becomes an index pull request (design §6.2, §8.3, D15).
--
--   The two commands are deliberately the only ones that write to somebody
--   else's repository.  They never merge: the tarball goes to the author's
--   release and the entry goes to a branch, and a person reviews the pull
--   request.  The token is one @curl@ header and one @git@ configuration
--   value; it is not written to the clone, the entry, the lock or a log.
--
--   The tarball itself is built by "Morko.Tar" rather than by the @tar@ on
--   @PATH@, so the same tree has the same bytes and therefore the same
--   @sha256@ on every machine.  A published version is immutable: an asset
--   with a different digest is an error, not an overwrite.  A run that stopped
--   after uploading or after pushing the branch finishes on the next run
--   instead of refusing: the asset is compared by its digest, and the branch is
--   reused when it carries the same entry.
module Morko.Publish (
  PublishRequest(..),
  YankRequest(..),
  PublishPlan(..),
  Asset(..),
  AssetOutcome(..),
  assetOutcome,
  encodeBranchName,
  publishPackage,
  yankVersion,
  preparePublish,
  renderPublishPlan
) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isAscii)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import Text.Read (readMaybe)

import Ilyn (hashBytes)
import Morko.Error (renderMorkoError)
import Morko.Index (IndexEntry(..), parseEntry, renderEntry)
import Morko.IndexRepo (buildIndex)
import Morko.Json
  ( Json(..)
  , asArray
  , asBool
  , asInteger
  , asText
  , field
  , parseJson
  , renderJson
  )
import Morko.Manifest
  ( DepSource(..)
  , Dependency(..)
  , Manifest(..)
  )
import qualified Morko.Modules as Modules
import Morko.Name (isStdPackageName, publishesStd, stdRepository)
import Morko.Tar (Archive(..), buildArchive, renderTarError)
import qualified Morko.Tool as Tool
import Morko.Tool (Command(..), renderToolError, runCommand)
import Release (releaseVersion)
import Version (Range, Version, isPrerelease, renderVersion)

-- ---------------------------------------------------------------------------
-- Requests and plans
-- ---------------------------------------------------------------------------

data PublishRequest = PublishRequest
  { publishRoot :: FilePath
  , publishManifest :: Manifest
  , publishToken :: Maybe Text
  , publishIndex :: Text
  , publishDryRun :: Bool
  } deriving (Eq, Show)

data YankRequest = YankRequest
  { yankName :: Text
  , yankTarget :: Version
  , yankToken :: Maybe Text
  , yankIndex :: Text
  , yankDryRun :: Bool
  } deriving (Eq, Show)

-- | Everything @publish@ can decide without the network: the canonical entry,
--   the bytes it will upload and the names they will have.
data PublishPlan = PublishPlan
  { planRepository :: Repository
  , planEntry :: IndexEntry
  , planArchive :: Archive
  , planAsset :: Text
  , planDownloadUrl :: Text
  } deriving (Eq, Show)

-- | @github.com/<owner>/<repo>@, the only address the GitHub API and a pull
--   request can name.
data Repository = Repository
  { repositoryOwner :: Text
  , repositoryName :: Text
  } deriving (Eq, Show)

repositoryUrl :: Repository -> Text
repositoryUrl repo =
  "https://github.com/" <> repositoryOwner repo <> "/" <> repositoryName repo

-- ---------------------------------------------------------------------------
-- Publishing
-- ---------------------------------------------------------------------------

publishPackage :: PublishRequest -> IO (Either [Text] [Text])
publishPackage request = do
  prepared <- preparePublish (publishRoot request) (publishManifest request)
  case prepared of
    Left problems -> pure (Left problems)
    Right plan
      | publishDryRun request ->
          case parseRepository (publishIndex request) of
            Left problem -> pure (Left [problem])
            Right _ -> pure (Right (renderPublishPlan plan (publishIndex request)))
      | otherwise -> case requireToken (publishToken request) of
          Left problems -> pure (Left problems)
          Right token -> do
            outcome <- runExceptT (executePublish token (publishIndex request) plan)
            pure $ case outcome of
              Left problems -> Left problems
              Right pullRequest ->
                Right
                  [ "published `" <> entryName (planEntry plan) <> "` "
                      <> renderVersion (entryVersion (planEntry plan))
                  , "tarball " <> planDownloadUrl plan
                  , "pull request " <> pullRequest
                  ]

executePublish :: Text -> Text -> PublishPlan -> ExceptT [Text] IO Text
executePublish token indexUrl plan = do
  indexRepository <- either (throwError . pure) pure (parseRepository indexUrl)
  withTemporaryDirectoryE "morko-index" $ \directory -> do
    cloneIndex indexUrl directory
    -- The index is asked first: an entry that is already there means this
    --   version was published, and uploading would leave an orphan asset.
    ensureEntryAbsent directory change
    let repository = planRepository plan
        version = entryVersion (planEntry plan)
    release <- ensureRelease token repository version
    ensureAsset token repository release plan
    submitChange token indexRepository directory change
  where
    change = publishChange plan

publishChange :: PublishPlan -> Change
publishChange plan =
  Change
    { changePath = entriesPath name version
    , changeEntry = entry
    , changeBranch = "morko/publish/" <> name <> "-" <> renderVersion version
    , changeMessage = "Publish " <> name <> " " <> renderVersion version
    , changeTitle = "Publish " <> name <> " " <> renderVersion version
    , changeBody =
        "Publishes `" <> name <> " " <> renderVersion version <> "`.\n\n"
          <> "Tarball: " <> planDownloadUrl plan <> "\n"
          <> "sha256: `" <> entrySha256 entry <> "`\n\n"
          <> "Opened by `morko publish`."
    }
  where
    entry = planEntry plan
    name = entryName entry
    version = entryVersion entry

-- | Read the manifest as a package to publish.  The archive is built here so
--   that a dry run and a real run describe the same bytes.
preparePublish :: FilePath -> Manifest -> IO (Either [Text] PublishPlan)
preparePublish root manifest = runExceptT $ do
  let problems = publishProblems manifest
  unless (null problems) (throwError problems)
  repositoryText <- pure (fromMaybe "" (manifestRepository manifest))
  repository <- either (throwError . pure) pure (parseRepository repositoryText)
  modules <- either (throwError . pure) pure =<< liftIO (Modules.readModules root)
  archive <- either (throwError . pure . renderTarError) pure =<< liftIO (buildArchive root)
  let name = manifestName manifest
      version = manifestVersion manifest
      versionText = renderVersion version
      asset = name <> "-" <> versionText <> ".tar.gz"
      downloadUrl =
        repositoryUrl repository <> "/releases/download/v" <> versionText <> "/" <> asset
      entry =
        IndexEntry
          { entryName = name
          , entryVersion = version
          , entryMarr = manifestMarr manifest
          , entryUrl = downloadUrl
          , entrySha256 = hashBytes (archiveBytes archive)
          , entryDescription = fromMaybe "" (manifestDescription manifest)
          , entryLicense = fromMaybe "" (manifestLicense manifest)
          , entryRepository = repositoryUrl repository
          , entryModules = modules
          , entryDeps = registryDeps manifest
          , entryYanked = False
          }
  unless ("morko.av" `elem` archiveEntries archive) $
    throwError ["the tarball has no `morko.av` at its root"]
  case parseEntry "the generated entry" (renderEntry entry) of
    Left err -> throwError ["the generated entry cannot be read back: " <> renderMorkoError err]
    Right parsed
      | parsed /= entry -> throwError ["the generated entry cannot be read back unchanged"]
      | otherwise -> pure ()
  pure
    PublishPlan
      { planRepository = repository
      , planEntry = entry
      , planArchive = archive
      , planAsset = asset
      , planDownloadUrl = downloadUrl
      }

-- | The three metadata fields an index entry cannot do without, and the rule
--   that a published dependency comes from the registry.
publishProblems :: Manifest -> [Text]
publishProblems manifest =
  [ "`morko.av` needs a non-empty `description` to publish"
  | blank (manifestDescription manifest)
  ]
    <> [ "`morko.av` needs a non-empty `license` to publish"
       | blank (manifestLicense manifest)
       ]
    <> [ "`morko.av` needs a non-empty `repository` to publish"
       | blank (manifestRepository manifest)
       ]
    <> [ "`" <> dependencyName dependency <> "` comes from " <> sourceName (dependencySource dependency)
           <> "; a published package may depend only on the registry"
       | dependency <- manifestDependencies manifest
       , not (isRegistry (dependencySource dependency))
       ]
    <> [ "`" <> manifestName manifest
           <> "` is a standard-library name; only `" <> stdRepository <> "` may publish it"
       | isStdPackageName (manifestName manifest)
       , maybe False (not . publishesStd) (manifestRepository manifest)
       ]
  where
    blank = maybe True (T.null . T.strip)
    sourceName (RegistrySource _) = "the registry"
    sourceName (GitSource _ _) = "a git repository"
    sourceName (PathSource _) = "a path"
    isRegistry (RegistrySource _) = True
    isRegistry _ = False

registryDeps :: Manifest -> [(Text, Range)]
registryDeps manifest =
  sortOn fst
    [ (dependencyName dependency, range)
    | dependency <- manifestDependencies manifest
    , RegistrySource range <- [dependencySource dependency]
    ]

-- ---------------------------------------------------------------------------
-- Yanking
-- ---------------------------------------------------------------------------

yankVersion :: YankRequest -> IO (Either [Text] [Text])
yankVersion request = case tokenResult of
  Left problems -> pure (Left problems)
  Right maybeToken -> do
    outcome <-
      withTemporaryDirectory "morko-index" $ \directory ->
        runExceptT $ do
          repository <- either (throwError . pure) pure (parseRepository (yankIndex request))
          cloneIndex (yankIndex request) directory
          let path = entriesPath (yankName request) (yankTarget request)
              label = directory </> path
          there <- liftIO (doesFileExist label)
          unless there $
            throwError
              [ "the index has no `" <> T.pack path <> "`"
              ]
          source <- liftIO (TE.decodeUtf8 <$> BS.readFile label)
          entry <-
            either
              (throwError . pure . renderMorkoError)
              pure
              (parseEntry path source)
          when (entryYanked entry) $
            throwError
              [ "`" <> yankName request <> "` " <> renderVersion (yankTarget request) <> " is already yanked"
              ]
          let changed = entry {entryYanked = True}
              change =
                Change
                  { changePath = path
                  , changeEntry = changed
                  , changeBranch =
                      "morko/yank/" <> yankName request <> "-" <> renderVersion (yankTarget request)
                  , changeMessage =
                      "Yank " <> yankName request <> " " <> renderVersion (yankTarget request)
                  , changeTitle =
                      "Yank " <> yankName request <> " " <> renderVersion (yankTarget request)
                  , changeBody =
                      "Marks `" <> yankName request <> " " <> renderVersion (yankTarget request)
                        <> "` as yanked.\n\n"
                        <> "Existing locks keep working; new resolutions avoid it.\n\n"
                        <> "Opened by `morko yank`."
                  }
          if yankDryRun request
            then pure (renderYankPlan changed (yankIndex request))
            else do
              token <-
                maybe
                  (throwError ["a GitHub token is needed: set `GITHUB_TOKEN` or pass `--token`"])
                  pure
                  maybeToken
              pullRequest <- submitChange token repository directory change
              pure
                [ "yanked `" <> yankName request <> "` " <> renderVersion (yankTarget request)
                , "pull request " <> pullRequest
                ]
    pure outcome
  where
    tokenResult
      | yankDryRun request = Right Nothing
      | otherwise = Just <$> requireToken (yankToken request)

-- ---------------------------------------------------------------------------
-- What a dry run prints
-- ---------------------------------------------------------------------------

renderPublishPlan :: PublishPlan -> Text -> [Text]
renderPublishPlan plan indexUrl =
  [ "publish " <> name <> " " <> version <> " (dry run)"
  , "  tarball " <> planAsset plan <> " (" <> T.pack (show (BS.length (archiveBytes (planArchive plan)))) <> " bytes)"
  , "  sha256 " <> entrySha256 entry
  , "  release " <> repositoryUrl repository <> "/releases/tag/v" <> version
  , "  upload " <> planAsset plan <> " to the release assets"
  , "  index " <> indexUrl
  , "  branch " <> changeBranch (publishChange plan) <> " -> main"
  , "  entry " <> T.pack (changePath (publishChange plan)) <> ":"
  ]
    <> map ("    " <>) (T.lines (renderEntry entry))
    <> [ "  archive entries (" <> T.pack (show (length (archiveEntries (planArchive plan)))) <> "):"
       ]
    <> map ("    " <>) (archiveEntries (planArchive plan))
  where
    entry = planEntry plan
    name = entryName entry
    version = renderVersion (entryVersion entry)
    repository = planRepository plan

renderYankPlan :: IndexEntry -> Text -> [Text]
renderYankPlan entry indexUrl =
  [ "yank " <> entryName entry <> " " <> renderVersion (entryVersion entry) <> " (dry run)"
  , "  index " <> indexUrl
  , "  branch morko/yank/" <> entryName entry <> "-" <> renderVersion (entryVersion entry) <> " -> main"
  , "  entry " <> T.pack (entriesPath (entryName entry) (entryVersion entry)) <> ":"
  ]
    <> map ("    " <>) (T.lines (renderEntry entry))

-- ---------------------------------------------------------------------------
-- The index change
-- ---------------------------------------------------------------------------

data Change = Change
  { changePath :: FilePath
  , changeEntry :: IndexEntry
  , changeBranch :: Text
  , changeMessage :: Text
  , changeTitle :: Text
  , changeBody :: Text
  } deriving (Eq, Show)

-- | A version is immutable: the release asset is protected by its name, and
--   the entry is protected here.  Without this check a second `publish` of the
--   same version would rewrite an entry a person already reviewed.
ensureEntryAbsent :: FilePath -> Change -> ExceptT [Text] IO ()
ensureEntryAbsent directory change = do
  let path = directory </> changePath change
  there <- liftIO (doesFileExist path)
  when there $
    throwError
      [ "`" <> T.pack (changePath change) <> "` is already in the index; a published version cannot be replaced"
      ]

-- | Branch, entry, generated pages, commit, then the pull request.  The order
--   matters: a page that does not match @entries/@ would fail the index check,
--   so @buildIndex@ runs before the commit, and the commit is what a push
--   carries.
--
--   A second run resumes instead of refusing: an open pull request for the
--   branch is the answer, and a branch an earlier run pushed is reused when it
--   carries the same entry.  The pages are rebuilt on top of it, so a branch
--   that waited while the index moved does not stay stale.
submitChange :: Text -> Repository -> FilePath -> Change -> ExceptT [Text] IO Text
submitChange token repository directory change = do
  info <- repositoryInfo token repository
  publication <- publicationFor token repository info change
  open <- findOpenPullRequest token publication
  case open of
    Just url -> pure url
    Nothing -> do
      let base = repoDefaultBranch info
      known <- branchExists token publication (changeBranch change)
      if known
        then do
          same <- branchCarries token directory publication change
          unless same (throwError [branchConflict change publication])
          runGit (Tool.gitCheckoutAt directory (changeBranch change) "FETCH_HEAD")
          applyChange directory change
          changed <- hasChanges directory
          when changed $ do
            runGit (Tool.gitAddAll directory)
            runGit (Tool.gitCommit directory (changeMessage change))
            runGit (Tool.gitPush directory (publicationRemote publication) (changeBranch change) (Just (authorizationHeader token)))
          createPullRequest token repository (publicationHead publication) base change
        else do
          runGit (Tool.gitCreateBranch directory (changeBranch change))
          applyChange directory change
          runGit (Tool.gitAddAll directory)
          runGit (Tool.gitCommit directory (changeMessage change))
          runGit (Tool.gitPush directory (publicationRemote publication) (changeBranch change) (Just (authorizationHeader token)))
          createPullRequest token repository (publicationHead publication) base change

-- | Where the branch of this change lives: the index itself when the token
--   can push there, and a fork otherwise, because a pull request from a fork
--   is the only thing such a token can open.
data Publication = Publication
  { publicationOwner :: Text
  , publicationName :: Text
  , publicationRemote :: Text
  , publicationHead :: Text
  , publicationQuery :: Text
  }

publicationFor :: Text -> Repository -> RepoInfo -> Change -> ExceptT [Text] IO Publication
publicationFor token repository info change
  | repoCanPush info =
      pure
        Publication
          { publicationOwner = repositoryOwner repository
          , publicationName = repositoryName repository
          , publicationRemote = repositoryUrl repository
          , publicationHead = changeBranch change
          , publicationQuery = repositoryOwner repository <> ":" <> changeBranch change
          }
  | otherwise = do
      login <- userLogin token
      ensureFork token repository login
      pure
        Publication
          { publicationOwner = login
          , publicationName = repositoryName repository
          , publicationRemote =
              "https://github.com/" <> login <> "/" <> repositoryName repository
          , publicationHead = login <> ":" <> changeBranch change
          , publicationQuery = login <> ":" <> changeBranch change
          }

branchConflict :: Change -> Publication -> Text
branchConflict change publication =
  "the branch `"
    <> changeBranch change
    <> "` already exists in "
    <> publicationOwner publication
    <> "/"
    <> publicationName publication
    <> " and carries a different `"
    <> T.pack (changePath change)
    <> "`; delete the branch and run again"

-- | Does the branch an earlier run pushed carry exactly this entry?  The
--   branch is fetched into @FETCH_HEAD@; the entry is compared after parsing,
--   so a reformatted file is still the same entry.
branchCarries :: Text -> FilePath -> Publication -> Change -> ExceptT [Text] IO Bool
branchCarries token directory publication change = do
  runGit
    ( Tool.gitFetch
        directory
        (publicationRemote publication)
        (changeBranch change)
        (Just (authorizationHeader token))
    )
  let path = T.pack (changePath change)
  outcome <- liftIO (runCommand (Tool.gitShowFile directory ("FETCH_HEAD:" <> path)))
  case outcome of
    Left err ->
      throwError
        ["cannot read `" <> path <> "` from that branch: " <> renderToolError err]
    Right source -> case parseEntry (changePath change) source of
      Left problem ->
        throwError
          ["the branch's `" <> path <> "` cannot be read: " <> renderMorkoError problem]
      Right entry -> pure (entry == changeEntry change)

-- | Whether the working tree has anything to commit.  A resumed branch that
--   still has the right entry and up-to-date pages has nothing to push.
hasChanges :: FilePath -> ExceptT [Text] IO Bool
hasChanges directory = do
  outcome <- liftIO (runCommand (Tool.gitStatus directory))
  case outcome of
    Left err -> throwError [renderToolError err]
    Right out -> pure (not (T.null (T.strip out)))

applyChange :: FilePath -> Change -> ExceptT [Text] IO ()
applyChange directory change = do
  let path = directory </> changePath change
  liftIO (createDirectoryIfMissing True (takeDirectory path))
  liftIO (BS.writeFile path (TE.encodeUtf8 (renderEntry (changeEntry change))))
  built <- liftIO (buildIndex directory)
  case built of
    Left problems -> throwError (problems <> ["the index was not changed"])
    Right () -> pure ()

cloneIndex :: Text -> FilePath -> ExceptT [Text] IO ()
cloneIndex indexUrl directory = do
  outcome <- liftIO (runCommand (Tool.gitClone indexUrl directory))
  case outcome of
    Right _ -> pure ()
    Left err -> throwError ["cannot clone the index: " <> renderToolError err]

runGit :: Command -> ExceptT [Text] IO ()
runGit command = do
  outcome <- liftIO (runCommand command)
  case outcome of
    Right _ -> pure ()
    Left err -> throwError [renderToolError err]

-- ---------------------------------------------------------------------------
-- The GitHub API
-- ---------------------------------------------------------------------------

data Release = Release
  { releaseId :: Integer
  , releaseAssets :: [Asset]
  }

-- | One asset of a release.  @digest@ is GitHub's own @sha256:@ of the bytes,
--   and it is what makes a repeated publish safe: an asset without one cannot
--   be accepted as the same file.
data Asset = Asset
  { assetName :: Text
  , assetDigest :: Maybe Text
  } deriving (Eq, Show)

-- | What an asset that already carries the planned name means for this run.
data AssetOutcome
  = AssetAbsent
  | AssetMatches
  | AssetDiffers Text
  | AssetUnverifiable
  deriving (Eq, Show)

assetOutcome :: [Asset] -> Text -> Text -> AssetOutcome
assetOutcome assets name digest =
  case [ asset | asset <- assets, assetName asset == name ] of
    [] -> AssetAbsent
    asset : _ -> case assetDigest asset of
      Just existing | existing == digest -> AssetMatches
      Just existing -> AssetDiffers existing
      Nothing -> AssetUnverifiable

-- | Upload the tarball unless the release already has these exact bytes.
--
--   A run that stopped after uploading has to be able to finish, and a
--   published version has to stay immutable: the digest is what tells the two
--   apart.
ensureAsset :: Text -> Repository -> Release -> PublishPlan -> ExceptT [Text] IO ()
ensureAsset token repository release plan =
  case assetOutcome (releaseAssets release) (planAsset plan) digest of
    AssetAbsent -> uploadAsset token repository (releaseId release) plan
    AssetMatches -> pure ()
    AssetDiffers existing ->
      throwError
        [ "the release `v"
            <> renderVersion version
            <> "` already has `"
            <> planAsset plan
            <> "` with a different digest (`"
            <> existing
            <> "`, not `"
            <> digest
            <> "`); a published version cannot be replaced.  Delete the asset on GitHub and run again"
        ]
    AssetUnverifiable ->
      throwError
        [ "the release `v"
            <> renderVersion version
            <> "` already has `"
            <> planAsset plan
            <> "`, and GitHub reported no digest for it, so morko cannot tell whether it is the same tarball.  Delete the asset on GitHub and run again"
        ]
  where
    digest = entrySha256 (planEntry plan)
    version = entryVersion (planEntry plan)

data RepoInfo = RepoInfo
  { repoCanPush :: Bool
  , repoDefaultBranch :: Text
  }

ensureRelease :: Text -> Repository -> Version -> ExceptT [Text] IO Release
ensureRelease token repository version = do
  let path =
        "/repos/" <> repositoryOwner repository <> "/" <> repositoryName repository
          <> "/releases/tags/v"
          <> renderVersion version
  (status, body) <- api token "GET" path Nothing
  case status of
    200 -> parseRelease body
    404 -> createRelease token repository version
    _ -> unexpected "looking up the release" status body

createRelease :: Text -> Repository -> Version -> ExceptT [Text] IO Release
createRelease token repository version = do
  let tag = "v" <> renderVersion version
      payload =
        JObject
          [ ("tag_name", JString tag)
          , ("name", JString tag)
          , ("draft", JBool False)
          , ("prerelease", JBool (isPrerelease version))
          ]
  (status, body) <-
    api
      token
      "POST"
      ("/repos/" <> repositoryOwner repository <> "/" <> repositoryName repository <> "/releases")
      (Just payload)
  case status of
    201 -> parseRelease body
    _ -> unexpected "creating the release" status body

parseRelease :: Text -> ExceptT [Text] IO Release
parseRelease body = do
  value <- jsonBody body
  identifier <- integerField "id" value
  assets <- case field "assets" value >>= asArray of
    Just items -> mapM assetOf items
    Nothing -> throwError ["the GitHub release has no `assets` array"]
  pure Release {releaseId = identifier, releaseAssets = assets}
  where
    assetOf item = do
      name <- textField "name" item
      pure Asset {assetName = name, assetDigest = field "digest" item >>= asText}

uploadAsset :: Text -> Repository -> Integer -> PublishPlan -> ExceptT [Text] IO ()
uploadAsset token repository identifier plan =
  withTemporaryFileE "morko-tarball" (archiveBytes (planArchive plan)) $ \path -> do
    let url =
          "https://uploads.github.com/repos/"
            <> repositoryOwner repository
            <> "/"
            <> repositoryName repository
            <> "/releases/"
            <> T.pack (show identifier)
            <> "/assets?name="
            <> planAsset plan
        command =
          Command
            { commandName = "curl upload " <> planAsset plan
            , commandExecutable = "curl"
            , commandArguments =
                [ "--silent"
                , "--show-error"
                , "--location"
                , "--request"
                , "POST"
                , "--header"
                , "Accept: application/vnd.github+json"
                , "--header"
                , "X-GitHub-Api-Version: 2022-11-28"
                , "--header"
                , "User-Agent: morko/" <> T.unpack releaseVersion
                , "--header"
                , "Authorization: Bearer " <> T.unpack token
                , "--header"
                , "Content-Type: application/gzip"
                , "--upload-file"
                , path
                , "--write-out"
                , "\n%{http_code}"
                , T.unpack url
                ]
            }
    outcome <- liftIO (runCommand command)
    case outcome of
      Left err -> throwError ["the tarball was not uploaded: " <> renderToolError err]
      Right output -> case splitResponse output of
        Just (201, _) -> pure ()
        Just (status, body) -> unexpected "uploading the tarball" status body
        Nothing -> throwError ["the upload sent an answer without a status code"]

repositoryInfo :: Text -> Repository -> ExceptT [Text] IO RepoInfo
repositoryInfo token repository = do
  let path = "/repos/" <> repositoryOwner repository <> "/" <> repositoryName repository
  (status, body) <- api token "GET" path Nothing
  case status of
    200 -> do
      value <- jsonBody body
      let canPush = (field "permissions" value >>= field "push" >>= asBool) == Just True
          branch = case field "default_branch" value >>= asText of
            Just name | not (T.null name) -> name
            _ -> "main"
      pure RepoInfo {repoCanPush = canPush, repoDefaultBranch = branch}
    _ -> unexpected "looking up the index repository" status body

userLogin :: Text -> ExceptT [Text] IO Text
userLogin token = do
  (status, body) <- api token "GET" "/user" Nothing
  case status of
    200 -> do
      value <- jsonBody body
      textField "login" value
    _ -> unexpected "looking up the token's user" status body

-- | A fork appears asynchronously; the push waits for it rather than racing
--   the API.  A fork that already exists is found by the same poll.
ensureFork :: Text -> Repository -> Text -> ExceptT [Text] IO ()
ensureFork token repository login = do
  let path = "/repos/" <> repositoryOwner repository <> "/" <> repositoryName repository <> "/forks"
  (status, body) <-
    api
      token
      "POST"
      path
      (Just (JObject [("default_branch_only", JBool True)]))
  case status of
    200 -> poll (60 :: Int)
    202 -> poll (60 :: Int)
    -- 422 is "the fork already exists" on some API versions; the poll still
    -- answers the question we care about.
    422 -> poll (60 :: Int)
    _ -> unexpected "creating the fork" status body
  where
    poll attempts = do
      let path = "/repos/" <> login <> "/" <> repositoryName repository
      (status, body) <- api token "GET" path Nothing
      case status of
        200 -> pure ()
        404
          | attempts > 0 -> do
              liftIO (threadDelay 1000000)
              poll (attempts - 1)
        _ -> unexpected "waiting for the fork" status body

createPullRequest ::
  Text ->
  Repository ->
  Text ->
  Text ->
  Change ->
  ExceptT [Text] IO Text
createPullRequest token repository headRef base change = do
  let payload =
        JObject
          [ ("title", JString (changeTitle change))
          , ("head", JString headRef)
          , ("base", JString base)
          , ("body", JString (changeBody change))
          ]
      path = "/repos/" <> repositoryOwner repository <> "/" <> repositoryName repository <> "/pulls"
  (status, body) <- api token "POST" path (Just payload)
  case status of
    201 -> do
      value <- jsonBody body
      textField "html_url" value
    _ -> unexpected "opening the pull request" status body

-- | Is there already an open pull request for this head?  A repeated publish
--   asks before it touches anything, because the pull request is the whole
--   result of the command.
findOpenPullRequest :: Text -> Publication -> ExceptT [Text] IO (Maybe Text)
findOpenPullRequest token publication = do
  let path =
        "/repos/"
          <> publicationOwner publication
          <> "/"
          <> publicationName publication
          <> "/pulls?state=open&head="
          <> publicationQuery publication
  (status, body) <- api token "GET" path Nothing
  case status of
    200 -> do
      value <- jsonBody body
      case asArray value of
        Just [] -> pure Nothing
        Just (item : _) -> Just <$> textField "html_url" item
        Nothing -> throwError ["GitHub's answer is not a list of pull requests"]
    _ -> unexpected "looking for an open pull request" status body

-- | Does the branch already exist where the change would be pushed?  The name
--   contains `/`, which a path segment spells @%2F@; GitHub decodes it before
--   it looks the ref up.
branchExists :: Text -> Publication -> Text -> ExceptT [Text] IO Bool
branchExists token publication branch = do
  let path =
        "/repos/"
          <> publicationOwner publication
          <> "/"
          <> publicationName publication
          <> "/branches/"
          <> encodeBranchName branch
  (status, body) <- api token "GET" path Nothing
  case status of
    200 -> pure True
    404 -> pure False
    _ -> unexpected "looking up the branch a publish uses" status body

encodeBranchName :: Text -> Text
encodeBranchName = T.replace "/" "%2F"

-- | One API request.  The status is returned rather than thrown because 404
--   is a question ("is there a release yet?") and not a failure.
api :: Text -> Text -> Text -> Maybe Json -> ExceptT [Text] IO (Int, Text)
api token method path payload = do
  outcome <- liftIO (runCommand (apiCommand token method path payload))
  case outcome of
    Left err -> throwError ["the GitHub API could not be reached: " <> renderToolError err]
    Right output -> case splitResponse output of
      Just answer -> pure answer
      Nothing -> throwError ["the GitHub API sent an answer without a status code"]

apiCommand :: Text -> Text -> Text -> Maybe Json -> Command
apiCommand token method path payload =
  Command
    { commandName = "curl " <> method <> " " <> path
    , commandExecutable = "curl"
    , commandArguments =
        [ "--silent"
        , "--show-error"
        , "--location"
        , "--request"
        , T.unpack method
        , "--header"
        , "Accept: application/vnd.github+json"
        , "--header"
        , "X-GitHub-Api-Version: 2022-11-28"
        , "--header"
        , "User-Agent: morko/" <> T.unpack releaseVersion
        , "--header"
        , "Authorization: Bearer " <> T.unpack token
        ]
          <> case payload of
            Nothing -> []
            Just value ->
              [ "--header"
              , "Content-Type: application/json"
              , "--data-binary"
              , T.unpack (renderJson value)
              ]
          <> ["--write-out", "\n%{http_code}", T.unpack ("https://api.github.com" <> path)]
    }

-- | The response body and the status curl wrote after it.  curl appends the
--   status to stdout, so the last line is the status and everything before it
--   is the body.
splitResponse :: Text -> Maybe (Int, Text)
splitResponse output =
  case readMaybe (T.unpack (T.strip statusText)) of
    Just status -> Just (status, body)
    Nothing -> Nothing
  where
    trimmed = T.dropWhileEnd (== '\n') output
    (before, statusText) = T.breakOnEnd "\n" trimmed
    body = T.dropWhileEnd (== '\n') before

jsonBody :: Text -> ExceptT [Text] IO Json
jsonBody body = case parseJson body of
  Left problem -> throwError ["cannot read GitHub's answer: " <> problem]
  Right value -> pure value

integerField :: Text -> Json -> ExceptT [Text] IO Integer
integerField key value = case field key value >>= asInteger of
  Just number -> pure number
  Nothing -> throwError ["GitHub's answer has no `" <> key <> "`"]

textField :: Text -> Json -> ExceptT [Text] IO Text
textField key value = case field key value >>= asText of
  Just text -> pure text
  Nothing -> throwError ["GitHub's answer has no `" <> key <> "`"]

unexpected :: Text -> Int -> Text -> ExceptT [Text] IO a
unexpected what status body =
  throwError [what <> ": GitHub answered " <> T.pack (show status) <> detail]
  where
    trimmed = T.strip body
    detail
      | T.null trimmed = ""
      | otherwise = ": " <> T.take 300 (T.replace "\n" " " trimmed)

-- ---------------------------------------------------------------------------
-- Small pieces
-- ---------------------------------------------------------------------------

requireToken :: Maybe Text -> Either [Text] Text
requireToken provided = case T.strip <$> provided of
  Just token | not (T.null token) -> Right token
  _ -> Left ["a GitHub token is needed: set `GITHUB_TOKEN` or pass `--token`"]

parseRepository :: Text -> Either Text Repository
parseRepository raw
  | not (T.isPrefixOf "https://github.com/" trimmed) =
      Left ("`" <> trimmed <> "` is not a `https://github.com/<owner>/<repo>` address")
  | otherwise = case T.splitOn "/" withoutGit of
      [owner, name]
        | valid owner, valid name -> Right (Repository owner name)
      _ -> Left ("`" <> trimmed <> "` is not a `https://github.com/<owner>/<repo>` address")
  where
    trimmed = T.strip raw
    base = fromMaybe "" (T.stripPrefix "https://github.com/" trimmed)
    withoutSlash = T.dropWhileEnd (== '/') base
    withoutGit = fromMaybe withoutSlash (T.stripSuffix ".git" withoutSlash)
    valid part =
      not (T.null part)
        && part /= "."
        && part /= ".."
        && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-_." :: String))) part

-- | The entry's path inside the index repository.  A path in a repository is
--   spelled with `/` on every platform: that is the name the pull request's
--   diff shows, the name `createDirectoryIfMissing` gets, and the name the
--   index reader looks for.
entriesPath :: Text -> Version -> FilePath
entriesPath name version =
  "entries/" <> T.unpack name <> "/" <> T.unpack (renderVersion version) <> ".av"

authorizationHeader :: Text -> Text
authorizationHeader token =
  "Authorization: Basic " <> base64 (TE.encodeUtf8 ("x-access-token:" <> token))

base64 :: ByteString -> Text
base64 bytes = T.pack (go (BS.unpack bytes))
  where
    alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    digit :: Int -> Char
    digit value = alphabet !! (value `mod` 64)
    go :: [Word8] -> String
    go (a : b : c : rest) = four a b c <> go rest
    go [a, b] = take 3 (four a b 0) <> "="
    go [a] = take 2 (four a 0 0) <> "=="
    go [] = []
    four :: Word8 -> Word8 -> Word8 -> String
    four a b c =
      let first = fromIntegral a :: Int
          second = fromIntegral b :: Int
          third = fromIntegral c :: Int
      in [ digit (first `div` 4)
         , digit ((first `mod` 4) * 16 + second `div` 16)
         , digit ((second `mod` 16) * 4 + third `div` 64)
         , digit (third `mod` 64)
         ]

withTemporaryDirectory :: String -> (FilePath -> IO a) -> IO a
withTemporaryDirectory label action = bracket acquire removePathForcibly action
  where
    acquire = do
      temporary <- getTemporaryDirectory
      (path, handle) <- openTempFile temporary label
      hClose handle
      removeFile path
      createDirectory path
      pure path

withTemporaryDirectoryE :: String -> (FilePath -> ExceptT [Text] IO a) -> ExceptT [Text] IO a
withTemporaryDirectoryE label action = do
  outcome <- liftIO (withTemporaryDirectory label (runExceptT . action))
  either throwError pure outcome

withTemporaryFileE :: String -> ByteString -> (FilePath -> ExceptT [Text] IO a) -> ExceptT [Text] IO a
withTemporaryFileE label bytes action = do
  outcome <- liftIO (withTemporaryFile label bytes (runExceptT . action))
  either throwError pure outcome

withTemporaryFile :: String -> ByteString -> (FilePath -> IO a) -> IO a
withTemporaryFile label bytes action = bracket acquire removeFile action
  where
    acquire = do
      temporary <- getTemporaryDirectory
      (path, handle) <- openTempFile temporary label
      BS.hPut handle bytes
      hClose handle
      pure path
