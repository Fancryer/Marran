{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The configuration loader: @marr.av@, the layers, the search order and the
--   @E0022@ diagnostics.  The Av lexer and parser live in "Av"; this module
--   turns their values into a 'ConfigPatch' and merges the layers.
module Config
  ( Config(..)
  , ConfigPatch(..)
  , ConfigError(..)
  , defaultConfig
  , emptyPatch
  , mergePatch
  , applyPatch
  , resolveConfig
  , parseConfigLayer
  , parseUserConfigLayer
  , renderConfigError
  , renderConfigErrorWith
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (nub)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory)
import System.Info (os)

import Av
import Cli (CliOptions(..))
import Morko.Registry (registryProblem)
import ErrorContext
  ( Severity(SevError)
  , Diagnostic(..)
  , Style(..)
  , diagnostic
  , emptySourceMap
  , insertSource
  , primaryLabel
  , renderDiagnosticWith
  )
import Span (Span(..))

data Config = Config
  { cfgInputFile :: FilePath
  , cfgModules   :: FilePath
  , cfgArgs      :: [Text]
  , cfgLogLevel  :: Maybe Text
  , cfgRegistry  :: Maybe Text
  } deriving (Eq, Show)

-- | One layer.  Every field is optional, so a layer only says what it changes.
data ConfigPatch = ConfigPatch
  { cpInputFile :: Maybe FilePath
  , cpModules   :: Maybe FilePath
  , cpArgs      :: Maybe [Text]
  , cpLogLevel  :: Maybe Text
  , cpRegistry  :: Maybe Text
  } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config
  { cfgInputFile = "main.marr"
  , cfgModules = "."
  , cfgArgs = []
  , cfgLogLevel = Nothing
  , cfgRegistry = Nothing
  }

emptyPatch :: ConfigPatch
emptyPatch = ConfigPatch
  { cpInputFile = Nothing
  , cpModules = Nothing
  , cpArgs = Nothing
  , cpLogLevel = Nothing
  , cpRegistry = Nothing
  }

-- | The first patch wins; the second is the weaker layer.
mergePatch :: ConfigPatch -> ConfigPatch -> ConfigPatch
mergePatch high low = ConfigPatch
  { cpInputFile = cpInputFile high <|> cpInputFile low
  , cpModules = cpModules high <|> cpModules low
  , cpArgs = cpArgs high <|> cpArgs low
  , cpLogLevel = cpLogLevel high <|> cpLogLevel low
  , cpRegistry = cpRegistry high <|> cpRegistry low
  }

applyPatch :: Config -> ConfigPatch -> Config
applyPatch c p = Config
  { cfgInputFile = fromMaybe (cfgInputFile c) (cpInputFile p)
  , cfgModules = fromMaybe (cfgModules c) (cpModules p)
  , cfgArgs = fromMaybe (cfgArgs c) (cpArgs p)
  , cfgLogLevel = cpLogLevel p <|> cfgLogLevel c
  , cfgRegistry = cpRegistry p <|> cfgRegistry c
  }

data ConfigError = ConfigError
  { ceFile    :: Maybe FilePath
  , ceSource  :: Text
  , ceSpan    :: Maybe Span
  , ceMessage :: Text
  , ceNotes   :: [Text]
  } deriving (Eq, Show)

-- | Render a configuration error with the ordinary diagnostic renderer.
renderConfigError :: ConfigError -> Text
renderConfigError = renderConfigErrorWith Plain

-- | The same in a style, for a command line that paints its diagnostics.
renderConfigErrorWith :: Style -> ConfigError -> Text
renderConfigErrorWith style ce =
  let base = (diagnostic SevError (Just "E0022") (ceMessage ce))
               { diagNotes = ceNotes ce }
      d = case ceSpan ce of
            Just sp -> base { diagLabels = [primaryLabel sp ""] }
            Nothing -> base
      sm = case ceFile ce of
        Just f -> insertSource (T.pack f) (ceSource ce) emptySourceMap
        Nothing -> emptySourceMap
  in renderDiagnosticWith style sm d

-- | Read one configuration file.  A missing file is an error here; the
--   optional layers check existence before calling this.
parseConfigLayer :: FilePath -> IO (Either ConfigError ConfigPatch)
parseConfigLayer = parseConfigLayerAt False

-- | The user configuration, which is the one layer allowed to name a
--   registry (D17).  A project file that tries is an error.
parseUserConfigLayer :: FilePath -> IO (Either ConfigError ConfigPatch)
parseUserConfigLayer = parseConfigLayerAt True

parseConfigLayerAt :: Bool -> FilePath -> IO (Either ConfigError ConfigPatch)
parseConfigLayerAt userLayer path = do
  exists <- doesFileExist path
  if not exists
    then pure . Left $ ConfigError
      { ceFile = Just path
      , ceSource = ""
      , ceSpan = Nothing
      , ceMessage = "configuration file not found: " <> T.pack path
      , ceNotes = []
      }
    else do
      raw <- try (BS.readFile path) :: IO (Either IOException ByteString)
      pure $ case raw of
        Left e -> Left ConfigError
          { ceFile = Just path
          , ceSource = ""
          , ceSpan = Nothing
          , ceMessage = "cannot read the configuration file: " <> T.pack (show e)
          , ceNotes = []
          }
        Right bytes -> case TE.decodeUtf8' bytes of
          Left e -> Left ConfigError
            { ceFile = Just path
            , ceSource = ""
            , ceSpan = Nothing
            , ceMessage = "the configuration file is not UTF-8: " <> T.pack (show e)
            , ceNotes = []
            }
          Right src -> case Av.parseDocument Av.ConfigProfile path src of
            Left ae -> Left ConfigError
              { ceFile = Just path
              , ceSource = src
              , ceSpan = Just (aeSpan ae)
              , ceMessage = aeMessage ae
              , ceNotes = []
              }
            Right value -> fmap (projectRootDefault userLayer path) (configPatch userLayer path src value)

-- | A project that says nothing about its modules keeps them at its root,
--   which is where every package written before `modules` existed keeps them.
--   The directory is resolved against the declaring file, like `inputFile`, so
--   a project found above the working directory still means its own root.  The
--   user layer has no root of its own, so it does not set this.
projectRootDefault :: Bool -> FilePath -> ConfigPatch -> ConfigPatch
projectRootDefault userLayer path patch
  | userLayer = patch
  | Just _ <- cpModules patch = patch
  | otherwise = patch { cpModules = Just (resolveRelative path ".") }

configPatch :: Bool -> FilePath -> Text -> Value -> Either ConfigError ConfigPatch
configPatch userLayer path src (Value _ (VMap entries)) = go Map.empty emptyPatch entries
  where
    go _ patch [] = Right patch
    go seen patch (Entry key keySp value : rest) =
      case Map.lookup key seen of
        Just firstSp -> Left ConfigError
          { ceFile = Just path
          , ceSource = src
          , ceSpan = Just keySp
          , ceMessage = "duplicate configuration key `" <> key <> "`"
          , ceNotes =
              [ "first defined at line " <> tshow (spanStartLine firstSp)
                  <> ", column " <> tshow (spanStartColumn firstSp)
              ]
          }
        Nothing ->
          let seen' = Map.insert key keySp seen
          in case key of
               "inputFile" -> do
                 file <- stringValue "inputFile" value
                 let resolved = resolveRelative path file
                 go seen' patch { cpInputFile = Just resolved } rest
               "modules" -> do
                 dir <- stringValue "modules" value
                 if userLayer
                   then Left ConfigError
                     { ceFile = Just path
                     , ceSource = src
                     , ceSpan = Just keySp
                     , ceMessage = "`modules` belongs in the project configuration"
                     , ceNotes =
                         [ "the directory a project keeps its modules in is a property "
                             <> "of that project, not of the user"
                         ]
                     }
                   else go seen' patch { cpModules = Just (resolveRelative path dir) } rest
               "args" -> do
                 args <- stringList "args" value
                 go seen' patch { cpArgs = Just args } rest
               "log" -> do
                 level <- logLevel value
                 go seen' patch { cpLogLevel = level } rest
               "registry" -> do
                 address <- stringValue "registry" value
                 if userLayer
                   then case registryProblem address of
                     Just problem -> Left ConfigError
                       { ceFile = Just path
                       , ceSource = src
                       , ceSpan = Just (valueSpan value)
                       , ceMessage = problem
                       , ceNotes = []
                       }
                     Nothing -> go seen' patch { cpRegistry = Just address } rest
                   else Left ConfigError
                     { ceFile = Just path
                     , ceSource = src
                     , ceSpan = Just keySp
                     , ceMessage = "`registry` belongs in the user configuration"
                     , ceNotes =
                         [ "a project cannot redirect the registry; set `registry` in the "
                             <> "user configuration or in `MORKO_REGISTRY`"
                         ]
                     }
               _ -> Left ConfigError
                 { ceFile = Just path
                 , ceSource = src
                 , ceSpan = Just keySp
                 , ceMessage = "unknown configuration key `" <> key <> "`"
                 , ceNotes = ["expected `inputFile`, `modules`, `args`, `log` or `registry`"]
                 }

    logLevel value = case valueNode value of
      VMap entries -> goLog Map.empty Nothing entries
      _ -> Left (badType "log" "a map" value)

    goLog _ level [] = Right level
    goLog seen level (Entry key keySp value : rest) =
      case Map.lookup key seen of
        Just firstSp -> Left ConfigError
          { ceFile = Just path
          , ceSource = src
          , ceSpan = Just keySp
          , ceMessage = "duplicate key `" <> key <> "` in `log`"
          , ceNotes =
              [ "first defined at line " <> tshow (spanStartLine firstSp)
                  <> ", column " <> tshow (spanStartColumn firstSp)
              ]
          }
        Nothing -> case key of
          "level" -> do
            raw <- stringValue "log.level" value
            let normalized = T.toLower (T.strip raw)
            if normalized `elem` ["debug", "info", "warn", "error"]
              then goLog (Map.insert key keySp seen) (Just normalized) rest
              else Left ConfigError
                { ceFile = Just path
                , ceSource = src
                , ceSpan = Just (valueSpan value)
                , ceMessage =
                    "`log.level` must be `debug`, `info`, `warn` or `error`"
                , ceNotes = []
                }
          _ -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just keySp
            , ceMessage = "unknown configuration key `" <> key <> "` in `log`"
            , ceNotes = ["expected `level`"]
            }

    stringValue name value = case valueNode value of
      VString s
        | T.null s -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just (valueSpan value)
            , ceMessage = "`" <> name <> "` must not be empty"
            , ceNotes = []
            }
        | otherwise -> Right s
      _ -> Left (badType name "a string" value)

    stringList name value = case valueNode value of
      VList xs -> traverse (item name) xs
      _ -> Left (badType name "a list of strings" value)

    item name value = case valueNode value of
      VString s -> Right s
      _ -> Left (badType name "a list of strings" value)

    badType name expected value = ConfigError
      { ceFile = Just path
      , ceSource = src
      , ceSpan = Just (valueSpan value)
      , ceMessage = "`" <> name <> "` must be " <> expected
      , ceNotes = ["found " <> valueKind value]
      }
configPatch _ path src value = Left ConfigError
  { ceFile = Just path
  , ceSource = src
  , ceSpan = Just (valueSpan value)
  , ceMessage = "the configuration must be a map or a list of entries"
  , ceNotes = ["found " <> valueKind value]
  }

resolveRelative :: FilePath -> Text -> FilePath
resolveRelative configPath file =
  let raw = T.unpack file
  in normalise $ if isAbsolute raw then raw else takeDirectory configPath </> raw

tshow :: Show a => a -> Text
tshow = T.pack . show

-- Layers ------------------------------------------------------------------

resolveConfig :: CliOptions -> IO (Either ConfigError Config)
resolveConfig cli = do
  userPath <- userConfigPath
  user <- loadOptionalWith parseUserConfigLayer userPath
  projectPath <- findProjectConfig cli
  project <- case projectPath of
    Nothing -> pure (Right Nothing)
    Just path -> fmap (fmap Just) (parseConfigLayer path)
  envPath <- lookupEnv "MARR_CONFIG"
  env <- case envPath of
    Just p | not (null p) -> fmap (fmap Just) (parseConfigLayer p)
    _ -> pure (Right Nothing)
  pure $ do
    u <- user
    p <- project
    e <- env
    let patch =
          mergePatch (cliPatch cli)
            (mergePatch (fromMaybe emptyPatch e)
              (mergePatch (fromMaybe emptyPatch p)
                (fromMaybe emptyPatch u)))
    pure (applyPatch defaultConfig patch)

cliPatch :: CliOptions -> ConfigPatch
cliPatch cli = emptyPatch { cpInputFile = cliInputFile cli }

loadOptionalWith ::
  (FilePath -> IO (Either ConfigError ConfigPatch)) ->
  FilePath ->
  IO (Either ConfigError (Maybe ConfigPatch))
loadOptionalWith parse path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right Nothing)
    else fmap (fmap Just) (parse path)

findProjectConfig :: CliOptions -> IO (Maybe FilePath)
findProjectConfig cli = case cliConfig cli of
  Just path -> pure (Just path)
  Nothing -> do
    local <- doesFileExist "marr.av"
    if local
      then pure (Just "marr.av")
      else firstExisting candidates
  where
    input = fromMaybe "main.marr" (cliInputFile cli)
    dirs = nub (take 64 (iterate takeDirectory (takeDirectory input)))
    candidates = [ d </> "marr.av" | d <- dirs, d /= "" ]

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (path : rest) = do
  exists <- doesFileExist path
  if exists then pure (Just path) else firstExisting rest

userConfigPath :: IO FilePath
userConfigPath = do
  xdg <- lookupEnv "XDG_CONFIG_HOME"
  appdata <- lookupEnv "APPDATA"
  home <- getHomeDirectory
  pure $ case () of
    _ | Just x <- xdg, not (null x) ->
          x </> "marr" </> "marr.av"
      | os == "mingw32", Just a <- appdata, not (null a) ->
          a </> "marr" </> "marr.av"
      | otherwise ->
          home </> ".config" </> "marr" </> "marr.av"
