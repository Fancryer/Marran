{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | The wire adapter: @marran lsp@ speaks JSON-RPC on stdin and stdout, and
--   every question is answered from the pure layer in "Lsp.Analysis".
--
--   A change notification schedules a check on a short timer.  A newer change
--   cancels the pending one, and a generation number makes a check that has
--   already started publish nothing when its document has moved on.  The
--   compiler is run on the whole program every time, which is the honest
--   answer for a language whose type checking is not incremental yet.
module Lsp.Server (runLanguageServer) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Exception (AsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forM, forM_, join, void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as J
import qualified Data.Aeson.Types as JT
import Data.Proxy (Proxy(..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, makeAbsolute, setCurrentDirectory)
import System.FilePath (isAbsolute, normalise, (</>))

import qualified Language.LSP.Diagnostics as Diagnostics
import qualified Language.LSP.Protocol.Message as M
import qualified Language.LSP.Protocol.Types as L
import Language.LSP.Server
import Language.LSP.VFS (virtualFileText)

import ErrorContext (Diagnostic(..))
import Config (Config(..), ConfigPatch(..), WarningSettings(..),
               allWarningsOff, applyPatch, parseConfigLayer)
import ForeignPolicy (ForeignPolicy, emptyForeignPolicy)
import qualified Config as Cfg
import qualified Format
import qualified Lsp.Analysis as A
import qualified HoverInteractive
import qualified Lsp.Position as P
import qualified Lsp.SemanticTokens as ST
import qualified Lsp.StdlibCache as StdlibCache
import Loader (diskModulesIn, loadModuleTextIn)
import Release (releaseBanner)
import Suite (
    Frontend(..), FrontendFailure(..), elaborateProgramDiagnostics,
    frontendSourceInPolicy
  )
import qualified Warnings

-- ---------------------------------------------------------------------------
-- State

-- | What the server knows about one open document.
data DocState = DocState
  { docPath      :: FilePath
  , docAnalysis  :: Maybe A.Analysis
  , docPublished :: [L.NormalizedUri]
  }

-- | The server's own state.  It lives in the config so every handler reaches
--   it with 'getConfig'; the config is never sent by the client, so
--   'parseConfig' keeps the old value.
data ServerConfig = ServerConfig
  { serverDocs        :: TVar (Map.Map FilePath DocState)
  , serverJobs        :: TVar (Map.Map FilePath ThreadId)
  , serverGenerations :: TVar (Map.Map FilePath Int)
  , serverRoot        :: TVar (Maybe FilePath)
  , serverModules     :: TVar [FilePath]
  , serverWarnings    :: TVar WarningSettings
  , serverForeign     :: TVar ForeignPolicy
  , serverCache       :: TVar (Map.Map FilePath CachedAnalysis)
  , serverInteractive :: TVar Bool
  }

-- | One whole-program result kept for a document whose text and imports have
--   not changed.  The checker is not incremental, so this only avoids checking
--   the same text twice (a save, a revert, a reopen); it does not make a change
--   cheaper.  Every imported source is stored so a lookup can verify that the
--   program it was computed from is still the program on disk.
data CachedAnalysis = CachedAnalysis
  { cachedSource             :: Text
  , cachedImports            :: [(FilePath, Text)]
  , cachedAnalysis           :: A.Analysis
  , cachedWarnings           :: WarningSettings
  , cachedWarningDiagnostics :: [Diagnostic]
  , cachedWarningSources     :: [(FilePath, Text)]
  }

-- | How many documents the cache keeps.  An editor has only a few files open,
--   and a stale entry is worse than a miss.
cacheSize :: Int
cacheSize = 8

-- ---------------------------------------------------------------------------
-- Running

runLanguageServer :: IO Int
runLanguageServer = do
  docs <- newTVarIO Map.empty
  jobs <- newTVarIO Map.empty
  generations <- newTVarIO Map.empty
  root <- newTVarIO Nothing
  modules <- newTVarIO []
  warnings <- newTVarIO allWarningsOff
  foreignPolicy <- newTVarIO emptyForeignPolicy
  cache <- newTVarIO Map.empty
  interactive <- newTVarIO False
  runServer (definition
    (ServerConfig docs jobs generations root modules warnings foreignPolicy cache interactive))

definition :: ServerConfig -> ServerDefinition ServerConfig
definition config = ServerDefinition
  { defaultConfig = config
  , configSection = "marr"
  , parseConfig = \old _ -> Right old
  , onConfigChange = \_ -> pure ()
  , doInitialize = initialize
  , staticHandlers = \_capabilities -> handlers
  , interpretHandler = \env -> Iso (runLspT env) liftIO
  , options = defaultOptions
      { optTextDocumentSync = Just syncOptions
      , optServerInfo = Just (L.ServerInfo "marran" (Just (T.pack releaseBanner)))
      }
  }
  where
    syncOptions = L.TextDocumentSyncOptions
      { L._openClose = Just True
      , L._change = Just L.TextDocumentSyncKind_Full
      , L._willSave = Just False
      , L._willSaveWaitUntil = Just False
      , L._save = Just (L.InL True)
      }

initialize :: LanguageContextEnv ServerConfig -> M.TMessage M.Method_Initialize
           -> IO (Either (M.TResponseError M.Method_Initialize) (LanguageContextEnv ServerConfig))
initialize env request = do
  config <- runLspT env getConfig
  let interactive = case request of
        M.TRequestMessage _ _ _ L.InitializeParams { L._initializationOptions = initOptions } ->
          initializationInteractive initOptions
  atomically $ writeTVar (serverInteractive config) interactive
  root <- runLspT env getRootPath
  case root of
    Nothing -> pure ()
    Just dir -> do
      atomically $ writeTVar (serverRoot config) (Just dir)
      -- The loader looks for bundled modules and `marr.av` relative to the
      -- process, so the process should stand where the project is.
      setCurrentDirectory dir
      (modules, warnings, foreignPolicy) <- projectConfig dir
      atomically $ do
        writeTVar (serverModules config) modules
        writeTVar (serverWarnings config) warnings
        writeTVar (serverForeign config) foreignPolicy
  pure (Right env)

newtype InitializationOptions = InitializationOptions
  { ioInteractiveHover :: Bool
  }

instance J.FromJSON InitializationOptions where
  parseJSON = J.withObject "initializationOptions" $ \o ->
    InitializationOptions <$> o J..:? "interactiveHover" J..!= False

initializationInteractive :: Maybe J.Value -> Bool
initializationInteractive Nothing = False
initializationInteractive (Just value) =
  case J.fromJSON value of
    JT.Success parsed -> ioInteractiveHover parsed
    JT.Error _ -> False

-- | The module directories and unused-warning settings from @marr@.  A
--   missing or unreadable configuration means the root and warnings off,
--   which the loader already searches; a broken configuration is reported by
--   the command line, not by the editor.
projectConfig :: FilePath -> IO ([FilePath], WarningSettings, ForeignPolicy)
projectConfig dir = do
  let path = dir </> "marr.av"
      fallback = ([], allWarningsOff, emptyForeignPolicy)
  exists <- doesFileExist path
  if exists
    then parseConfigLayer path >>= \case
      Right patch ->
        let cfg = applyPatch Cfg.defaultConfig patch
        in pure
          ( maybe [] pure (cpModules patch)
          , cfgWarnings cfg
          , cfgForeign cfg
          )
      Left _ -> pure fallback
    else pure fallback

-- ---------------------------------------------------------------------------
-- Handlers

handlers :: Handlers (LspM ServerConfig)
handlers = mconcat
  [ notificationHandler M.SMethod_TextDocumentDidOpen $ \note ->
      withNotification note $ \case
        L.DidOpenTextDocumentParams item -> scheduleUri (itemUri item)
  , notificationHandler M.SMethod_TextDocumentDidChange $ \note ->
      withNotification note $ \case
        L.DidChangeTextDocumentParams document _ -> scheduleUri (versionedUri document)
  , notificationHandler M.SMethod_TextDocumentDidSave $ \note ->
      withNotification note $ \case
        L.DidSaveTextDocumentParams document _ -> scheduleUri (identifierUri document)
  , notificationHandler M.SMethod_TextDocumentDidClose $ \note ->
      withNotification note $ \case
        L.DidCloseTextDocumentParams document -> closeUri (identifierUri document)
  , notificationHandler M.SMethod_CancelRequest $ \_ -> cancelPending
  , requestHandler M.SMethod_TextDocumentHover hoverHandler
  , requestHandler M.SMethod_TextDocumentDefinition definitionHandler
  , requestHandler M.SMethod_TextDocumentCompletion completionHandler
  , requestHandler M.SMethod_TextDocumentDocumentSymbol symbolsHandler
  , requestHandler M.SMethod_TextDocumentReferences referencesHandler
  , requestHandler M.SMethod_TextDocumentPrepareRename prepareRenameHandler
  , requestHandler M.SMethod_TextDocumentRename renameHandler
  , requestHandler M.SMethod_TextDocumentCodeAction codeActionHandler
  , requestHandler M.SMethod_TextDocumentFormatting formattingHandler
  , requestHandler M.SMethod_TextDocumentSemanticTokensFull semanticTokensHandler
  , requestHandler
      (M.SMethod_CustomMethod (Proxy :: Proxy "marr/interactiveHover"))
      interactiveHoverHandler
  ]

withNotification
  :: M.TNotificationMessage (m :: M.Method M.ClientToServer M.Notification)
  -> (M.MessageParams m -> LspM ServerConfig ())
  -> LspM ServerConfig ()
withNotification (M.TNotificationMessage _ _ params) action = action params

-- ---------------------------------------------------------------------------
-- Scheduling

scheduleUri :: L.Uri -> LspM ServerConfig ()
scheduleUri uri = case L.uriToFilePath uri of
  Nothing -> pure ()
  Just path -> scheduleDocument (L.toNormalizedUri uri) (normalise path)

scheduleDocument :: L.NormalizedUri -> FilePath -> LspM ServerConfig ()
scheduleDocument uri path = do
  config <- getConfig
  env <- getLspEnv
  liftIO $ do
    (old, generation) <- atomically $ do
      jobs <- readTVar (serverJobs config)
      gens <- readTVar (serverGenerations config)
      let generation' = Map.findWithDefault 0 path gens + 1
      writeTVar (serverJobs config) (Map.delete path jobs)
      writeTVar (serverGenerations config) (Map.insert path generation' gens)
      pure (Map.lookup path jobs, generation')
    forM_ old killThread
    thread <- forkIO $ do
      threadDelay 250000
      runLspT env (checkDocument config uri path generation)
    atomically $ modifyTVar' (serverJobs config) (Map.insert path thread)

cancelPending :: LspM ServerConfig ()
cancelPending = do
  config <- getConfig
  liftIO $ do
    jobs <- atomically $ do
      jobs <- readTVar (serverJobs config)
      writeTVar (serverJobs config) Map.empty
      -- A check that is already past the delay must not publish either.
      modifyTVar' (serverGenerations config) (Map.map (+ 1))
      pure jobs
    mapM_ killThread (Map.elems jobs)

closeUri :: L.Uri -> LspM ServerConfig ()
closeUri uri = case L.uriToFilePath uri of
  Nothing -> pure ()
  Just raw -> do
    config <- getConfig
    let path = normalise raw
    (old, published) <- liftIO . atomically $ do
      jobs <- readTVar (serverJobs config)
      docs <- readTVar (serverDocs config)
      writeTVar (serverJobs config) (Map.delete path jobs)
      writeTVar (serverDocs config) (Map.delete path docs)
      modifyTVar' (serverGenerations config) (Map.insert path 0)
      pure (Map.lookup path jobs, maybe [] docPublished (Map.lookup path docs))
    liftIO $ forM_ old killThread
    forM_ published $ \publishedUri ->
      publishDiagnostics 100 publishedUri Nothing noDiagnostics

checkDocument :: ServerConfig -> L.NormalizedUri -> FilePath -> Int -> LspM ServerConfig ()
checkDocument config uri path generation = do
  virtual <- getVirtualFile uri
  case virtual of
    Nothing -> pure ()
    Just file -> do
      let source = virtualFileText file
      cached <- liftIO (lookupCachedAnalysis config path source)
      case cached of
        Just entry -> do
          current <- liftIO $ Map.findWithDefault 0 path <$> readTVarIO (serverGenerations config)
          when (current == generation) $ do
            previous <- previousDiagnostics config path
            publishClean config uri path (cachedAnalysis entry)
              (cachedWarningDiagnostics entry) (cachedWarningSources entry) previous
        Nothing -> do
          dirs <- liftIO (readTVarIO (serverModules config))
          settings <- liftIO (readTVarIO (serverWarnings config))
          foreignPolicy <- liftIO (readTVarIO (serverForeign config))
          result <- liftIO $ frontendSourceInPolicy foreignPolicy dirs path source
          current <- liftIO $ Map.findWithDefault 0 path <$> readTVarIO (serverGenerations config)
          when (current == generation) $ do
            previous <- previousDiagnostics config path
            case result of
              Right front -> do
                let analysis = A.analysisOf (frontElaborated front) (frontTyped front)
                    warnings = Warnings.warningDiagnostics settings (frontProgram front)
                    sources = frontSources front
                liftIO (rememberAnalysis config path source settings warnings sources analysis)
                publishClean config uri path analysis warnings sources previous
                refreshSemanticTokens
              Left failure -> do
                -- The checker rejected the program, but its declarations still
                -- exist.  Keep them so references, rename and code actions work
                -- on a file that does not type-check yet.
                partial <- liftIO (partialAnalysis dirs path source)
                published <- publishFailure config previous path (frontFailureSources failure)
                  (frontFailureDiagnostics failure)
                storeDocument config path partial published
                refreshSemanticTokens

previousDiagnostics :: ServerConfig -> FilePath -> LspM ServerConfig [L.NormalizedUri]
previousDiagnostics config path =
  liftIO $ maybe [] docPublished . Map.lookup path <$> readTVarIO (serverDocs config)

-- | Tell an editor that its colours are stale.  Clients that did not offer
--   support get nothing: the refresh is a request, not a notification, and a
--   client that cannot answer it would leave a pending request behind.
refreshSemanticTokens :: LspM ServerConfig ()
refreshSemanticTokens = do
  capabilities <- getClientCapabilities
  when (refreshSupported capabilities) $
    void $ sendRequest M.SMethod_WorkspaceSemanticTokensRefresh Nothing
      (\_ -> pure ())

refreshSupported :: L.ClientCapabilities -> Bool
refreshSupported L.ClientCapabilities { L._workspace = workspace } =
  case workspace of
    Just L.WorkspaceClientCapabilities { L._semanticTokens = semantic } ->
      case semantic of
        Just L.SemanticTokensWorkspaceClientCapabilities { L._refreshSupport = support } ->
          support == Just True
        Nothing -> False
    Nothing -> False

-- | A clean check still tells the editor about the file, so a diagnostic from
--   the previous version disappears at once.
publishClean
  :: ServerConfig -> L.NormalizedUri -> FilePath -> A.Analysis -> [Diagnostic]
  -> [(FilePath, Text)] -> [L.NormalizedUri]
  -> LspM ServerConfig ()
publishClean config uri path analysis warnings sources previous = do
  groups <- liftIO (diagnosticGroups L.DiagnosticSeverity_Warning
    (Just [L.DiagnosticTag_Unnecessary]) path sources warnings)
  published <- publishDocuments (uri : filter (/= uri) previous) groups
  storeDocument config path (Just analysis) published

-- | The cached whole-program result for this document, if its text, every
--   imported file and the warning settings are unchanged.  Reading the
--   imports again is cheaper than checking the program, and it makes a stale
--   entry impossible to serve.
lookupCachedAnalysis :: ServerConfig -> FilePath -> Text -> IO (Maybe CachedAnalysis)
lookupCachedAnalysis config path source = do
  settings <- readTVarIO (serverWarnings config)
  cache <- readTVarIO (serverCache config)
  case Map.lookup path cache of
    Just entry
      | cachedSource entry == source
      , cachedWarnings entry == settings -> do
          valid <- and <$> mapM importsMatch (cachedImports entry)
          pure (if valid then Just entry else Nothing)
    _ -> pure Nothing
  where
    importsMatch (file, text) = do
      exists <- doesFileExist file
      if not exists then pure False else (== text) <$> TIO.readFile file

rememberAnalysis
  :: ServerConfig -> FilePath -> Text -> WarningSettings -> [Diagnostic]
  -> [(FilePath, Text)] -> A.Analysis -> IO ()
rememberAnalysis config path source settings warnings sources analysis = atomically $
  modifyTVar' (serverCache config) $ \cache ->
    let imports =
          [ (file, text)
          | (file, text) <- Map.toList (A.analysisSources analysis)
          , normalise file /= normalise path
          ]
        entry = CachedAnalysis source imports analysis settings warnings sources
        cache' = Map.insert path entry cache
    in if Map.size cache' > cacheSize then Map.deleteMin cache' else cache'

-- | The elaborated program, even when type checking failed.  A loader or
--   elaboration failure has no program to keep.
partialAnalysis :: [FilePath] -> FilePath -> Text -> IO (Maybe A.Analysis)
partialAnalysis dirs path source = loadModuleTextIn dirs path source >>= \case
  Left _ -> pure Nothing
  Right program -> case elaborateProgramDiagnostics program of
    Left _ -> pure Nothing
    Right elaborated -> pure (Just (A.analysisOfElaborated elaborated Nothing))

storeDocument :: ServerConfig -> FilePath -> Maybe A.Analysis -> [L.NormalizedUri] -> LspM ServerConfig ()
storeDocument config path analysis published =
  liftIO . atomically $ modifyTVar' (serverDocs config) $ Map.insert path DocState
    { docPath = path
    , docAnalysis = analysis
    , docPublished = published
    }

-- ---------------------------------------------------------------------------
-- Publishing

publishFailure
  :: ServerConfig -> [L.NormalizedUri] -> FilePath -> [(FilePath, Text)] -> [Diagnostic]
  -> LspM ServerConfig [L.NormalizedUri]
publishFailure _config previous fallback sources diagnostics = do
  groups <- liftIO $ diagnosticGroups L.DiagnosticSeverity_Error Nothing fallback sources diagnostics
  publishDocuments previous groups

-- | Group diagnostics by the file their labels point at, opening standard
--   library files the same way errors do.
diagnosticGroups
  :: L.DiagnosticSeverity -> Maybe [L.DiagnosticTag] -> FilePath
  -> [(FilePath, Text)] -> [Diagnostic]
  -> IO (Map.Map FilePath [L.Diagnostic])
diagnosticGroups severity tags fallback sources diagnostics = do
  pairs <- forM (Map.toList groupsFor) $ \(file, values) -> do
    absolute <- StdlibCache.openable sourceOf file
    pure (absolute, values)
  pure (Map.fromListWith (<>) pairs)
  where
    sourceOf path = lookup (normalise path)
      [ (normalise name, text) | (name, text) <- sources ]
    groupsFor = Map.fromListWith (<>)
      [ (file, [toDiagnostic diagnostic range])
      | diagnostic <- diagnostics
      , (file, range) <- A.diagnosticRanges fallback sources diagnostic
      ]
    toDiagnostic diagnostic range = L.Diagnostic
      { L._range = toLspRange range
      , L._severity = Just severity
      , L._code = fmap L.InR (diagCode diagnostic)
      , L._codeDescription = Nothing
      , L._source = Just "marran"
      , L._message = messageOf diagnostic
      , L._tags = tags
      , L._relatedInformation = Nothing
      , L._data_ = Nothing
      }
    messageOf diagnostic =
      T.intercalate "\n" (diagMessage diagnostic : map ("note: " <>) (diagNotes diagnostic))

-- | Publish a group of diagnostics per file and clear anything published for
--   the document before that is no longer there.
publishDocuments
  :: [L.NormalizedUri] -> Map.Map FilePath [L.Diagnostic]
  -> LspM ServerConfig [L.NormalizedUri]
publishDocuments previous groups = do
  let current =
        [ (L.toNormalizedUri (L.filePathToUri file), diagnostics)
        | (file, diagnostics) <- Map.toList groups
        , not (null diagnostics)
        ]
      nowPublished = map fst current
      stale = filter (`notElem` nowPublished) previous
  forM_ current $ \(uri, diagnostics) ->
    publishDiagnostics 100 uri Nothing (Diagnostics.partitionBySource diagnostics)
  forM_ stale $ \uri ->
    publishDiagnostics 100 uri Nothing noDiagnostics
  pure nowPublished

-- | The diagnostics of the server's only source, cleared.  'partitionBySource'
--   of an empty list is an empty map, and the client-side store unions maps by
--   source, so an empty map would leave the old diagnostics in place; an
--   explicit empty entry for @marran@ really removes them.
noDiagnostics :: Diagnostics.DiagnosticsBySource
noDiagnostics = Map.singleton (Just "marran") mempty

-- ---------------------------------------------------------------------------
-- Requests

hoverHandler
  :: M.TRequestMessage M.Method_TextDocumentHover
  -> (Either (M.TResponseError M.Method_TextDocumentHover) (M.MessageResult M.Method_TextDocumentHover) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
hoverHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (hoverResult params)
  config <- getConfig
  interactive <- liftIO $ readTVarIO (serverInteractive config)
  case outcome of
    Right (Just (path, analysis, hover)) -> do
      opened <- liftIO (StdlibCache.openableHover (A.sourceFor analysis) hover)
      let markdown = fromMaybe (A.hoverMarkdown opened) $
            if interactive
              then HoverInteractive.renderInteractiveHover analysis
                (documentUri params) (positionLine (positionOf params))
                (positionCharacter (positionOf params))
                (hoverAliasModule path hover) opened []
              else Nothing
      respond . Right . L.InL $ L.Hover
        { L._contents = L.InL (L.MarkupContent L.MarkupKind_Markdown markdown)
        , L._range = fmap toLspRange (A.hoverRange hover)
        }
    _ -> respond . Right $ L.InR L.Null
  where
    positionOf L.HoverParams { L._position = position } = position
    documentUri L.HoverParams { L._textDocument = document } =
      L.getUri (identifierUri document)

hoverResult :: L.HoverParams -> LspM ServerConfig (Maybe (FilePath, A.Analysis, A.Hover))
hoverResult params = case params of
  L.HoverParams { L._textDocument = document, L._position = position } ->
    join <$> withAnalysis document (\path analysis ->
      pure $ fmap (\hover -> (path, analysis, hover))
        (A.hoverAt analysis path (toAnalysisPosition position)))

hoverAliasModule :: FilePath -> A.Hover -> FilePath
hoverAliasModule documentPath hover =
  case A.hoverSource hover of
    Just source -> normalise (A.hoverSourceFile source)
    Nothing -> normalise documentPath

type InteractiveHoverMethod =
  M.Method_CustomMethod "marr/interactiveHover" :: M.Method M.ClientToServer M.Request

-- | Re-render an interactive hover with a set of expanded alias occurrences.
interactiveHoverHandler
  :: M.TRequestMessage InteractiveHoverMethod
  -> (Either (M.TResponseError InteractiveHoverMethod)
        (M.MessageResult InteractiveHoverMethod)
      -> LspM ServerConfig ())
  -> LspM ServerConfig ()
interactiveHoverHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (interactiveHoverResult params)
  respond . Right $ case outcome of
    Right (Just markdown) -> J.String markdown
    _ -> J.Null

data InteractiveHoverParams = InteractiveHoverParams
  { ihpUri       :: Text
  , ihpLine      :: Int
  , ihpCharacter :: Int
  , ihpExpanded  :: [Text]
  }

instance J.FromJSON InteractiveHoverParams where
  parseJSON = J.withObject "marr/interactiveHover" $ \o ->
    InteractiveHoverParams
      <$> o J..: "uri"
      <*> o J..: "line"
      <*> o J..: "character"
      <*> o J..:? "expanded" J..!= []

interactiveHoverResult :: J.Value -> LspM ServerConfig (Maybe Text)
interactiveHoverResult value = case J.fromJSON value of
  JT.Error _ -> pure Nothing
  JT.Success params -> do
    config <- getConfig
    interactive <- liftIO $ readTVarIO (serverInteractive config)
    if not interactive
      then pure Nothing
      else do
        let document = L.TextDocumentIdentifier (L.Uri (ihpUri params))
            position = P.Position (ihpLine params) (ihpCharacter params)
        result <- withAnalysis document $ \path analysis ->
          case A.hoverAt analysis path position of
            Nothing -> pure Nothing
            Just hover -> do
              opened <- liftIO (StdlibCache.openableHover (A.sourceFor analysis) hover)
              let aliasModule = hoverAliasModule path hover
                  markdown = fromMaybe (A.hoverMarkdown opened) $
                    HoverInteractive.renderInteractiveHover analysis
                      (ihpUri params) (ihpLine params) (ihpCharacter params)
                      aliasModule opened (ihpExpanded params)
              pure (Just markdown)
        pure (join result)

definitionHandler
  :: M.TRequestMessage M.Method_TextDocumentDefinition
  -> (Either (M.TResponseError M.Method_TextDocumentDefinition) (M.MessageResult M.Method_TextDocumentDefinition) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
definitionHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (definitionResult params)
  respond (Right (either (const (L.InR (L.InR L.Null))) id outcome))

definitionResult
  :: L.DefinitionParams
  -> LspM ServerConfig (M.MessageResult M.Method_TextDocumentDefinition)
definitionResult params = case params of
  L.DefinitionParams { L._textDocument = document, L._position = position } -> do
    result <- withAnalysis document $ \path analysis ->
      case A.definitionAt analysis path (toAnalysisPosition position) of
        Nothing -> pure (L.InR (L.InR L.Null))
        Just location -> do
          file <- liftIO (StdlibCache.openable (A.sourceFor analysis) (A.locationFile location))
          pure . L.InL . L.Definition . L.InL $ L.Location
            { L._uri = L.filePathToUri file
            , L._range = toLspRange (A.locationRange location)
            }
    pure (fromMaybe (L.InR (L.InR L.Null)) result)

completionHandler
  :: M.TRequestMessage M.Method_TextDocumentCompletion
  -> (Either (M.TResponseError M.Method_TextDocumentCompletion) (M.MessageResult M.Method_TextDocumentCompletion) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
completionHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (completionResult params)
  respond (Right (either (const (L.InL [])) id outcome))

completionResult
  :: L.CompletionParams
  -> LspM ServerConfig (M.MessageResult M.Method_TextDocumentCompletion)
completionResult params = case params of
  L.CompletionParams { L._textDocument = document } -> do
    result <- withAnalysis document $ \path analysis ->
      pure (maybe [] (map toCompletionItem) (A.completionsAt analysis path))
    pure (L.InL (fromMaybe [] result))

symbolsHandler
  :: M.TRequestMessage M.Method_TextDocumentDocumentSymbol
  -> (Either (M.TResponseError M.Method_TextDocumentDocumentSymbol) (M.MessageResult M.Method_TextDocumentDocumentSymbol) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
symbolsHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (symbolsResult params)
  respond (Right (either (const emptySymbols) id outcome))
  where
    emptySymbols = L.InR (L.InL [])

symbolsResult
  :: L.DocumentSymbolParams
  -> LspM ServerConfig (M.MessageResult M.Method_TextDocumentDocumentSymbol)
symbolsResult params = case params of
  L.DocumentSymbolParams { L._textDocument = document } -> do
    result <- withAnalysis document $ \path analysis ->
      pure (map toDocumentSymbol (A.documentSymbols analysis path))
    pure (L.InR (L.InL (fromMaybe [] result)))

referencesHandler
  :: M.TRequestMessage M.Method_TextDocumentReferences
  -> (Either (M.TResponseError M.Method_TextDocumentReferences) (M.MessageResult M.Method_TextDocumentReferences) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
referencesHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (referencesResult params)
  respond $ Right $ either (const (L.InR L.Null)) id outcome

referencesResult
  :: L.ReferenceParams
  -> LspM ServerConfig (M.MessageResult M.Method_TextDocumentReferences)
referencesResult params = case params of
  L.ReferenceParams
    { L._textDocument = document
    , L._position = position
    , L._context = context
    } -> do
      let includeDeclaration = referenceIncludeDeclaration context
      result <- withAnalysis document $ \path analysis ->
        case A.referencesAt analysis path (toAnalysisPosition position) includeDeclaration of
          Nothing -> pure (L.InR L.Null)
          Just references -> do
            locations <- liftIO . forM references $ \reference -> do
              file <- StdlibCache.openable (A.sourceFor analysis) (A.referenceFile reference)
              pure L.Location
                { L._uri = L.filePathToUri file
                , L._range = toLspRange (A.referenceRange reference)
                }
            pure (L.InL locations)
      pure (fromMaybe (L.InR L.Null) result)

referenceIncludeDeclaration :: L.ReferenceContext -> Bool
referenceIncludeDeclaration L.ReferenceContext {L._includeDeclaration = include} = include

prepareRenameHandler
  :: M.TRequestMessage M.Method_TextDocumentPrepareRename
  -> (Either (M.TResponseError M.Method_TextDocumentPrepareRename) (M.MessageResult M.Method_TextDocumentPrepareRename) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
prepareRenameHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (prepareRenameResult params)
  respond $ Right $ either (const (L.InR L.Null)) id outcome

prepareRenameResult
  :: L.PrepareRenameParams
  -> LspM ServerConfig (M.MessageResult M.Method_TextDocumentPrepareRename)
prepareRenameResult params = case params of
  L.PrepareRenameParams {L._textDocument = document, L._position = position} -> do
    result <- withAnalysis document $ \path analysis ->
      case A.prepareRenameAt analysis path (toAnalysisPosition position) of
        Nothing -> pure (L.InR L.Null)
        Just (range, _) -> pure . L.InL . L.PrepareRenameResult . L.InL $
          toLspRange range
    pure (fromMaybe (L.InR L.Null) result)

renameHandler
  :: M.TRequestMessage M.Method_TextDocumentRename
  -> (Either (M.TResponseError M.Method_TextDocumentRename) (M.MessageResult M.Method_TextDocumentRename) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
renameHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (renameResult params)
  respond $ case outcome of
    Left _ -> Left (responseError "rename failed")
    Right (Left message) -> Left (responseError message)
    Right (Right edit) -> Right (L.InL edit)
  where
    responseError :: Text -> M.TResponseError M.Method_TextDocumentRename
    responseError detail = M.TResponseError
      (L.InR L.ErrorCodes_InvalidParams)
      detail
      Nothing

renameResult
  :: L.RenameParams
  -> LspM ServerConfig (Either Text L.WorkspaceEdit)
renameResult params = case params of
  L.RenameParams
    { L._textDocument = document
    , L._position = position
    , L._newName = newName
    } -> do
      result <- withAnalysis document $ \path analysis ->
        case A.renameAt analysis path (toAnalysisPosition position) newName of
          Left message -> pure (Left message)
          Right edits -> do
            changes <- liftIO . forM edits $ \edit -> do
              file <- absolutePath (A.renameFile edit)
              pure
                ( L.filePathToUri file
                , [ L.TextEdit
                      { L._range = toLspRange (A.renameRange edit)
                      , L._newText = A.renameNewText edit
                      }
                  ]
                )
            pure . Right $ L.WorkspaceEdit
              { L._changes = Just (Map.fromListWith (<>) changes)
              , L._documentChanges = Nothing
              , L._changeAnnotations = Nothing
              }
      pure (fromMaybe (Left "the document has not been checked yet") result)

-- | The checked analysis for a document, or an empty answer when the document
--   has not been checked yet.
withAnalysis
  :: L.TextDocumentIdentifier
  -> (FilePath -> A.Analysis -> LspM ServerConfig a)
  -> LspM ServerConfig (Maybe a)
withAnalysis document action = case L.uriToFilePath (identifierUri document) of
  Nothing -> pure Nothing
  Just raw -> do
    path <- liftIO (absolutePath raw)
    config <- getConfig
    docs <- liftIO $ readTVarIO (serverDocs config)
    case Map.lookup (normalise path) docs >>= docAnalysis of
      Nothing -> pure Nothing
      Just analysis -> Just <$> action (normalise path) analysis

-- ---------------------------------------------------------------------------
-- Conversions

toAnalysisPosition :: L.Position -> P.Position
toAnalysisPosition position = P.Position
  { P.posLine = positionLine position
  , P.posCharacter = positionCharacter position
  }

positionLine :: L.Position -> Int
positionLine L.Position { L._line = line } = fromIntegral line

positionCharacter :: L.Position -> Int
positionCharacter L.Position { L._character = character } = fromIntegral character

toLspRange :: P.Range -> L.Range
toLspRange (P.Range start end) = L.Range (toLspPosition start) (toLspPosition end)

toLspPosition :: P.Position -> L.Position
toLspPosition position = L.Position
  { L._line = fromIntegral (P.posLine position)
  , L._character = fromIntegral (P.posCharacter position)
  }

toCompletionItem :: A.Completion -> L.CompletionItem
toCompletionItem completion = L.CompletionItem
  { L._label = A.completionLabel completion
  , L._labelDetails = Nothing
  , L._kind = Just (completionKind (A.completionKind completion))
  , L._tags = Nothing
  , L._detail = A.completionDetail completion
  , L._documentation = Nothing
  , L._deprecated = Nothing
  , L._preselect = Nothing
  , L._sortText = Nothing
  , L._filterText = Nothing
  , L._insertText = Nothing
  , L._insertTextFormat = Nothing
  , L._insertTextMode = Nothing
  , L._textEdit = Nothing
  , L._textEditText = Nothing
  , L._additionalTextEdits = Nothing
  , L._commitCharacters = Nothing
  , L._command = Nothing
  , L._data_ = Nothing
  }

completionKind :: A.CompletionKind -> L.CompletionItemKind
completionKind = \case
  A.CompletionFunction -> L.CompletionItemKind_Function
  A.CompletionVariable -> L.CompletionItemKind_Variable
  A.CompletionConstructor -> L.CompletionItemKind_Constructor
  A.CompletionType -> L.CompletionItemKind_Struct
  A.CompletionEffect -> L.CompletionItemKind_Interface
  A.CompletionRow -> L.CompletionItemKind_Struct
  A.CompletionEnum -> L.CompletionItemKind_Enum
  A.CompletionBuiltin -> L.CompletionItemKind_Function

toDocumentSymbol :: A.DocumentSymbol -> L.DocumentSymbol
toDocumentSymbol symbol = L.DocumentSymbol
  { L._name = A.symbolName symbol
  , L._detail = A.symbolDetail symbol
  , L._kind = symbolKind (A.symbolKind symbol)
  , L._tags = Nothing
  , L._deprecated = Nothing
  , L._range = toLspRange (A.symbolRange symbol)
  , L._selectionRange = toLspRange (A.symbolSelection symbol)
  , L._children = case A.symbolChildren symbol of
      [] -> Nothing
      children -> Just (map toDocumentSymbol children)
  }

symbolKind :: A.SymbolKind -> L.SymbolKind
symbolKind = \case
  A.SymbolFunction -> L.SymbolKind_Function
  A.SymbolConstant -> L.SymbolKind_Constant
  A.SymbolType -> L.SymbolKind_Struct
  A.SymbolEnum -> L.SymbolKind_Enum
  A.SymbolEffect -> L.SymbolKind_Interface
  A.SymbolRow -> L.SymbolKind_Object
  A.SymbolConstructor -> L.SymbolKind_Constructor

-- ---------------------------------------------------------------------------
-- Document fields

itemUri :: L.TextDocumentItem -> L.Uri
itemUri L.TextDocumentItem { L._uri = uri } = uri

identifierUri :: L.TextDocumentIdentifier -> L.Uri
identifierUri L.TextDocumentIdentifier { L._uri = uri } = uri

versionedUri :: L.VersionedTextDocumentIdentifier -> L.Uri
versionedUri L.VersionedTextDocumentIdentifier { L._uri = uri } = uri

absolutePath :: FilePath -> IO FilePath
absolutePath file
  | isAbsolute file = pure (normalise file)
  | otherwise = makeAbsolute file

-- ---------------------------------------------------------------------------
-- Failure isolation

-- | Run an action, turning a synchronous exception into 'Left'.  An
--   asynchronous exception (shutdown, cancellation) is rethrown: swallowing it
--   would break the runtime's own control flow.
trySync :: LspM ServerConfig a -> LspM ServerConfig (Either SomeException a)
trySync action = do
  env <- getLspEnv
  liftIO $ try (runLspT env action) >>= \case
    Right value -> pure (Right value)
    Left exception -> case fromException exception :: Maybe AsyncException of
      Just _ -> throwIO exception
      Nothing -> pure (Left exception)

-- ---------------------------------------------------------------------------
-- Code actions

-- | @textDocument/formatting@: the whole document in the canonical layout of
--   @marran fmt@.  Whether a save formats is the editor's setting; the server
--   only answers the request.  A document that does not parse has no safe
--   rewrite, so the answer is null and the editor leaves the text alone.
formattingHandler
  :: M.TRequestMessage M.Method_TextDocumentFormatting
  -> (Either (M.TResponseError M.Method_TextDocumentFormatting) (M.MessageResult M.Method_TextDocumentFormatting) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
formattingHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (formattingResult params)
  respond . Right $ case outcome of
    Right (Just edits) -> L.InL edits
    _ -> L.InR L.Null

formattingResult :: L.DocumentFormattingParams -> LspM ServerConfig (Maybe [L.TextEdit])
formattingResult L.DocumentFormattingParams { L._textDocument = document } = do
  virtual <- getVirtualFile (L.toNormalizedUri (identifierUri document))
  pure $ case virtual of
    Nothing -> Nothing
    Just file -> do
      let source = virtualFileText file
      out <- either (const Nothing) Just (Format.formatSource source)
      pure
        [ L.TextEdit
            { L._range = L.Range (L.Position 0 0) (documentEnd source)
            , L._newText = out
            }
        ]

-- | @textDocument/semanticTokens/full@: the names of the checked file.  Only
--   the full form is advertised; the analysis has no cheaper range answer and
--   delta edits would cost another whole-program walk to compute.
semanticTokensHandler
  :: M.TRequestMessage M.Method_TextDocumentSemanticTokensFull
  -> (Either (M.TResponseError M.Method_TextDocumentSemanticTokensFull) (M.MessageResult M.Method_TextDocumentSemanticTokensFull) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
semanticTokensHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (semanticTokensResult params)
  respond . Right $ case outcome of
    Right (Just tokens) -> L.InL tokens
    _ -> L.InR L.Null

semanticTokensResult
  :: L.SemanticTokensParams
  -> LspM ServerConfig (Maybe L.SemanticTokens)
semanticTokensResult params = case params of
  L.SemanticTokensParams { L._textDocument = document } -> do
    result <- withAnalysis document $ \path analysis ->
      pure (A.sourceFor analysis path, ST.tokensFor analysis path)
    pure $ case result of
      Just (Just source, tokens) -> encodeSemanticTokens source tokens
      _ -> Nothing

encodeSemanticTokens :: Text -> [ST.SemanticToken] -> Maybe L.SemanticTokens
encodeSemanticTokens source tokens =
  case L.makeSemanticTokens L.defaultSemanticTokensLegend (map toAbsoluteToken tokens) of
    Left _ -> Nothing
    Right (L.SemanticTokens _ encoded) ->
      Just (L.SemanticTokens (Just (ST.sourceHash source)) encoded)

toAbsoluteToken :: ST.SemanticToken -> L.SemanticTokenAbsolute
toAbsoluteToken token = L.SemanticTokenAbsolute
  { L._line = fromIntegral (ST.semanticTokenLine token)
  , L._startChar = fromIntegral (ST.semanticTokenStart token)
  , L._length = fromIntegral (ST.semanticTokenLength token)
  , L._tokenType = tokenType (ST.semanticTokenKind token)
  , L._tokenModifiers = map tokenModifier (ST.semanticTokenModifiers token)
  }

tokenType :: ST.TokenKind -> L.SemanticTokenTypes
tokenType = \case
  ST.TokenNamespace -> L.SemanticTokenTypes_Namespace
  ST.TokenType -> L.SemanticTokenTypes_Type
  ST.TokenEnum -> L.SemanticTokenTypes_Enum
  ST.TokenTypeParameter -> L.SemanticTokenTypes_TypeParameter
  ST.TokenParameter -> L.SemanticTokenTypes_Parameter
  ST.TokenVariable -> L.SemanticTokenTypes_Variable
  ST.TokenProperty -> L.SemanticTokenTypes_Property
  ST.TokenEnumMember -> L.SemanticTokenTypes_EnumMember
  ST.TokenFunction -> L.SemanticTokenTypes_Function

tokenModifier :: ST.TokenModifier -> L.SemanticTokenModifiers
tokenModifier = \case
  ST.ModifierDeclaration -> L.SemanticTokenModifiers_Declaration
  ST.ModifierReadonly -> L.SemanticTokenModifiers_Readonly
  ST.ModifierDefaultLibrary -> L.SemanticTokenModifiers_DefaultLibrary

-- | The position just past the last character, in the UTF-16 code units LSP
--   counts.
documentEnd :: Text -> L.Position
documentEnd text = L.Position
  { L._line = fromIntegral (T.count "\n" text)
  , L._character = fromIntegral (P.utf16Length (last (T.splitOn "\n" text)))
  }

codeActionHandler
  :: M.TRequestMessage M.Method_TextDocumentCodeAction
  -> (Either (M.TResponseError M.Method_TextDocumentCodeAction) (M.MessageResult M.Method_TextDocumentCodeAction) -> LspM ServerConfig ())
  -> LspM ServerConfig ()
codeActionHandler (M.TRequestMessage _ _ _ params) respond = do
  outcome <- trySync (codeActionResult params)
  respond (Right (either (const (L.InL [])) id outcome))

codeActionResult
  :: L.CodeActionParams
  -> LspM ServerConfig (M.MessageResult M.Method_TextDocumentCodeAction)
codeActionResult params = case params of
  L.CodeActionParams
    { L._textDocument = document
    , L._context = context
    } -> do
      config <- getConfig
      result <- withAnalysis document $ \path analysis ->
        case L.uriToFilePath (identifierUri document) of
          Nothing -> pure (L.InL [])
          Just raw -> do
            uri <- liftIO (L.filePathToUri <$> absolutePath raw)
            let missing =
                  [ (diagnostic, fromLspRange (diagnosticRange diagnostic))
                  | diagnostic <- codeActionDiagnostics context
                  , isUndefinedVariable diagnostic
                  ]
            -- Only a missing name needs the modules on disk, and reading them
            -- is what makes a module nothing imports yet offerable.  The check
            -- itself still loads nothing extra.
            dirs <- liftIO (readTVarIO (serverModules config))
            disks <- if null missing
              then pure []
              else liftIO (diskModulesIn dirs path)
            let analysis' = A.withDiskModules disks analysis
            pure . L.InL $
              [ toCodeAction uri diagnostic idea
              | (diagnostic, range) <- missing
              , idea <- A.codeActionsFor
                  analysis' path
                  (diagnosticMessage diagnostic)
                  range
              ]
      pure (fromMaybe (L.InL []) result)

codeActionDiagnostics :: L.CodeActionContext -> [L.Diagnostic]
codeActionDiagnostics L.CodeActionContext {L._diagnostics = diagnostics} = diagnostics

isUndefinedVariable :: L.Diagnostic -> Bool
isUndefinedVariable diagnostic = case L._code diagnostic of
  Just (L.InR code) -> code == "E0007"
  _ -> False

diagnosticMessage :: L.Diagnostic -> Text
diagnosticMessage L.Diagnostic {L._message = message} = message

diagnosticRange :: L.Diagnostic -> L.Range
diagnosticRange L.Diagnostic {L._range = range} = range

toCodeAction :: L.Uri -> L.Diagnostic -> A.CodeActionIdea -> L.Command L.|? L.CodeAction
toCodeAction uri diagnostic idea = L.InR $ L.CodeAction
  { L._title = title
  , L._kind = Just L.CodeActionKind_QuickFix
  , L._diagnostics = Just [diagnostic]
  , L._isPreferred = Just preferred
  , L._disabled = Nothing
  , L._edit = Just (workspaceEdit uri range newText)
  , L._command = Nothing
  , L._data_ = Nothing
  }
  where
    (title, preferred, range, newText) = case idea of
      A.RenameQuickFix t r x -> (t, True, r, x)
      A.ImportQuickFix t suggestion ->
        let position = A.importPosition suggestion
        in (t, False, P.Range position position, A.importText suggestion)

workspaceEdit :: L.Uri -> P.Range -> Text -> L.WorkspaceEdit
workspaceEdit uri range newText = L.WorkspaceEdit
  { L._changes = Just (Map.singleton uri
      [ L.TextEdit
          { L._range = toLspRange range
          , L._newText = newText
          }
      ])
  , L._documentChanges = Nothing
  , L._changeAnnotations = Nothing
  }

fromLspRange :: L.Range -> P.Range
fromLspRange (L.Range start end) =
  P.Range (fromLspPosition start) (fromLspPosition end)

fromLspPosition :: L.Position -> P.Position
fromLspPosition position = P.Position
  { P.posLine = positionLine position
  , P.posCharacter = positionCharacter position
  }
