{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The configuration loader: @marr.av@, the layers, the search order and the
--   @E0022@ diagnostics.  The Av lexer and parser live in "Av"; this module
--   turns their values into a 'ConfigPatch' and merges the layers.
module Config
  ( Config(..)
  , ConfigPatch(..)
  , WarningSettings(..)
  , WarningPatch(..)
  , ConfigError(..)
  , defaultConfig
  , emptyPatch
  , allWarningsOff
  , emptyWarningPatch
  , warningGroupNames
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
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>), isAbsolute, normalise, takeDirectory)
import System.Info (os)

import Av
import Cli (CliOptions(..), WarningToggle(..))
import ForeignPolicy
  ( ForeignLibrary(..)
  , ForeignPolicy(..)
  , emptyForeignPolicy
  )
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

data WarningSettings = WarningSettings
  { warnBindings         :: Bool
  , warnParameters       :: Bool
  , warnPatterns         :: Bool
  , warnDeclarations     :: Bool
  , warnEffectOperations :: Bool
  , warnEffects          :: Bool
  , warnImports          :: Bool
  , warnTypeVariables    :: Bool
  , warnConstructors     :: Bool
  , warnFields           :: Bool
  } deriving (Eq, Show)

data WarningPatch = WarningPatch
  { wpBindings         :: Maybe Bool
  , wpParameters       :: Maybe Bool
  , wpPatterns         :: Maybe Bool
  , wpDeclarations     :: Maybe Bool
  , wpEffectOperations :: Maybe Bool
  , wpEffects          :: Maybe Bool
  , wpImports          :: Maybe Bool
  , wpTypeVariables    :: Maybe Bool
  , wpConstructors     :: Maybe Bool
  , wpFields           :: Maybe Bool
  } deriving (Eq, Show)

allWarningsOff :: WarningSettings
allWarningsOff = WarningSettings
  { warnBindings = False
  , warnParameters = False
  , warnPatterns = False
  , warnDeclarations = False
  , warnEffectOperations = False
  , warnEffects = False
  , warnImports = False
  , warnTypeVariables = False
  , warnConstructors = False
  , warnFields = False
  }

emptyWarningPatch :: WarningPatch
emptyWarningPatch = WarningPatch
  { wpBindings = Nothing
  , wpParameters = Nothing
  , wpPatterns = Nothing
  , wpDeclarations = Nothing
  , wpEffectOperations = Nothing
  , wpEffects = Nothing
  , wpImports = Nothing
  , wpTypeVariables = Nothing
  , wpConstructors = Nothing
  , wpFields = Nothing
  }

warningGroupNames :: [Text]
warningGroupNames =
  [ "bindings", "parameters", "patterns", "declarations"
  , "effectOperations", "effects", "imports", "typeVariables"
  , "constructors", "fields"
  ]

data Config = Config
  { cfgInputFile :: FilePath
  , cfgModules   :: FilePath
  , cfgArgs      :: [Text]
  , cfgLogLevel  :: Maybe Text
  , cfgRegistry  :: Maybe Text
  , cfgWarnings  :: WarningSettings
  , cfgForeign   :: ForeignPolicy
  } deriving (Eq, Show)

-- | One layer.  Every field is optional, so a layer only says what it changes.
data ConfigPatch = ConfigPatch
  { cpInputFile :: Maybe FilePath
  , cpModules   :: Maybe FilePath
  , cpArgs      :: Maybe [Text]
  , cpLogLevel  :: Maybe Text
  , cpRegistry  :: Maybe Text
  , cpWarnings  :: WarningPatch
  , cpForeign   :: Maybe ForeignPolicy
  } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config
  { cfgInputFile = "main.marr"
  , cfgModules = "."
  , cfgArgs = []
  , cfgLogLevel = Nothing
  , cfgRegistry = Nothing
  , cfgWarnings = allWarningsOff
  , cfgForeign = emptyForeignPolicy
  }

emptyPatch :: ConfigPatch
emptyPatch = ConfigPatch
  { cpInputFile = Nothing
  , cpModules = Nothing
  , cpArgs = Nothing
  , cpLogLevel = Nothing
  , cpRegistry = Nothing
  , cpWarnings = emptyWarningPatch
  , cpForeign = Nothing
  }

mergeWarningPatch :: WarningPatch -> WarningPatch -> WarningPatch
mergeWarningPatch high low = WarningPatch
  { wpBindings = wpBindings high <|> wpBindings low
  , wpParameters = wpParameters high <|> wpParameters low
  , wpPatterns = wpPatterns high <|> wpPatterns low
  , wpDeclarations = wpDeclarations high <|> wpDeclarations low
  , wpEffectOperations = wpEffectOperations high <|> wpEffectOperations low
  , wpEffects = wpEffects high <|> wpEffects low
  , wpImports = wpImports high <|> wpImports low
  , wpTypeVariables = wpTypeVariables high <|> wpTypeVariables low
  , wpConstructors = wpConstructors high <|> wpConstructors low
  , wpFields = wpFields high <|> wpFields low
  }

applyWarningPatch :: WarningSettings -> WarningPatch -> WarningSettings
applyWarningPatch w p = WarningSettings
  { warnBindings = fromMaybe (warnBindings w) (wpBindings p)
  , warnParameters = fromMaybe (warnParameters w) (wpParameters p)
  , warnPatterns = fromMaybe (warnPatterns w) (wpPatterns p)
  , warnDeclarations = fromMaybe (warnDeclarations w) (wpDeclarations p)
  , warnEffectOperations = fromMaybe (warnEffectOperations w) (wpEffectOperations p)
  , warnEffects = fromMaybe (warnEffects w) (wpEffects p)
  , warnImports = fromMaybe (warnImports w) (wpImports p)
  , warnTypeVariables = fromMaybe (warnTypeVariables w) (wpTypeVariables p)
  , warnConstructors = fromMaybe (warnConstructors w) (wpConstructors p)
  , warnFields = fromMaybe (warnFields w) (wpFields p)
  }

-- | The first patch wins; the second is the weaker layer.
mergePatch :: ConfigPatch -> ConfigPatch -> ConfigPatch
mergePatch high low = ConfigPatch
  { cpInputFile = cpInputFile high <|> cpInputFile low
  , cpModules = cpModules high <|> cpModules low
  , cpArgs = cpArgs high <|> cpArgs low
  , cpLogLevel = cpLogLevel high <|> cpLogLevel low
  , cpRegistry = cpRegistry high <|> cpRegistry low
  , cpWarnings = mergeWarningPatch (cpWarnings high) (cpWarnings low)
  , cpForeign = cpForeign high <|> cpForeign low
  }

applyPatch :: Config -> ConfigPatch -> Config
applyPatch c p = Config
  { cfgInputFile = fromMaybe (cfgInputFile c) (cpInputFile p)
  , cfgModules = fromMaybe (cfgModules c) (cpModules p)
  , cfgArgs = fromMaybe (cfgArgs c) (cpArgs p)
  , cfgLogLevel = cpLogLevel p <|> cfgLogLevel c
  , cfgRegistry = cpRegistry p <|> cfgRegistry c
  , cfgWarnings = applyWarningPatch (cfgWarnings c) (cpWarnings p)
  , cfgForeign = fromMaybe (cfgForeign c) (cpForeign p)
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
               "warnings" -> do
                 wp <- warningsValue value
                 go seen' patch { cpWarnings = wp } rest
               "foreign" ->
                 if userLayer
                   then Left ConfigError
                     { ceFile = Just path
                     , ceSource = src
                     , ceSpan = Just keySp
                     , ceMessage = "`foreign` belongs in the project configuration"
                     , ceNotes =
                         [ "the allowlist and manifest are project-level; the command "
                             <> "line adds names with `--allow-foreign`"
                         ]
                     }
                   else do
                     policy <- parseForeignSection path src value
                     go seen' patch { cpForeign = Just policy } rest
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
                 , ceNotes =
                     ["expected `inputFile`, `modules`, `args`, `log`, `warnings`, `foreign` or `registry`"]
                 }

    warningsValue value = case valueNode value of
      VMap keyEntries -> goWarnings Map.empty emptyWarningPatch keyEntries
      _ -> Left (badType "warnings" "a map" value)

    goWarnings _ wp [] = Right wp
    goWarnings seen wp (Entry key keySp value : rest) =
      case Map.lookup key seen of
        Just firstSp -> Left ConfigError
          { ceFile = Just path
          , ceSource = src
          , ceSpan = Just keySp
          , ceMessage = "duplicate key `" <> key <> "` in `warnings`"
          , ceNotes =
              [ "first defined at line " <> tshow (spanStartLine firstSp)
                  <> ", column " <> tshow (spanStartColumn firstSp)
              ]
          }
        Nothing -> case key of
          "unused" -> do
            wp' <- unusedValue value
            goWarnings (Map.insert key keySp seen) (mergeWarningPatch wp' wp) rest
          _ -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just keySp
            , ceMessage = "unknown configuration key `" <> key <> "` in `warnings`"
            , ceNotes = ["expected `unused`"]
            }

    unusedValue value = case valueNode value of
      VMap keyEntries -> goUnused Map.empty emptyWarningPatch keyEntries
      _ -> Left (badType "warnings.unused" "a map" value)

    goUnused _ wp [] = Right wp
    goUnused seen wp (Entry key keySp value : rest) =
      case Map.lookup key seen of
        Just firstSp -> Left ConfigError
          { ceFile = Just path
          , ceSource = src
          , ceSpan = Just keySp
          , ceMessage = "duplicate key `" <> key <> "` in `warnings.unused`"
          , ceNotes =
              [ "first defined at line " <> tshow (spanStartLine firstSp)
                  <> ", column " <> tshow (spanStartColumn firstSp)
              ]
          }
        Nothing ->
          let seen' = Map.insert key keySp seen
          in case key of
               "bindings" -> boolValue "warnings.unused.bindings" value >>= \b ->
                 goUnused seen' wp { wpBindings = Just b } rest
               "parameters" -> boolValue "warnings.unused.parameters" value >>= \b ->
                 goUnused seen' wp { wpParameters = Just b } rest
               "patterns" -> boolValue "warnings.unused.patterns" value >>= \b ->
                 goUnused seen' wp { wpPatterns = Just b } rest
               "declarations" -> boolValue "warnings.unused.declarations" value >>= \b ->
                 goUnused seen' wp { wpDeclarations = Just b } rest
               "effectOperations" -> boolValue "warnings.unused.effectOperations" value >>= \b ->
                 goUnused seen' wp { wpEffectOperations = Just b } rest
               "effects" -> boolValue "warnings.unused.effects" value >>= \b ->
                 goUnused seen' wp { wpEffects = Just b } rest
               "imports" -> boolValue "warnings.unused.imports" value >>= \b ->
                 goUnused seen' wp { wpImports = Just b } rest
               "typeVariables" -> boolValue "warnings.unused.typeVariables" value >>= \b ->
                 goUnused seen' wp { wpTypeVariables = Just b } rest
               "constructors" -> boolValue "warnings.unused.constructors" value >>= \b ->
                 goUnused seen' wp { wpConstructors = Just b } rest
               "fields" -> boolValue "warnings.unused.fields" value >>= \b ->
                 goUnused seen' wp { wpFields = Just b } rest
               _ -> Left ConfigError
                 { ceFile = Just path
                 , ceSource = src
                 , ceSpan = Just keySp
                 , ceMessage = "unknown configuration key `" <> key <> "` in `warnings.unused`"
                 , ceNotes =
                     ["expected " <> T.intercalate ", " (map (\n -> "`" <> n <> "`") warningGroupNames)]
                 }

    boolValue name value = case valueNode value of
      VAtom "true" -> Right True
      VAtom "false" -> Right False
      _ -> Left ConfigError
        { ceFile = Just path
        , ceSource = src
        , ceSpan = Just (valueSpan value)
        , ceMessage = "`" <> name <> "` must be `true` or `false`"
        , ceNotes = ["found " <> valueKind value]
        }

    logLevel value = case valueNode value of
      VMap keyEntries -> goLog Map.empty Nothing keyEntries
      _ -> Left (badType "log" "a map" value)

    goLog _ level [] = Right level
    goLog seen _ (Entry key keySp value : rest) =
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

-- | Parse the @foreign@ configuration section.  The @file@ of every manifest
--   entry is resolved against the configuration file that wrote it.
parseForeignSection :: FilePath -> Text -> Value -> Either ConfigError ForeignPolicy
parseForeignSection path src value = case valueNode value of
  VMap entries -> go Map.empty Set.empty Map.empty entries
  _ -> Left (badType "foreign" "a map" value)
  where
    go _ allowed libs [] = Right ForeignPolicy
      { fpAllowed = allowed
      , fpLibraries = libs
      }
    go seen allowed libs (Entry key keySp entryValue : rest) =
      case Map.lookup key seen of
        Just firstSp -> Left ConfigError
          { ceFile = Just path
          , ceSource = src
          , ceSpan = Just keySp
          , ceMessage = "duplicate key `" <> key <> "` in `foreign`"
          , ceNotes =
              [ "first defined at line " <> tshow (spanStartLine firstSp)
                  <> ", column " <> tshow (spanStartColumn firstSp)
              ]
          }
        Nothing -> case key of
          "allow" -> do
            names <- parseAllow entryValue
            go (Map.insert key keySp seen) names libs rest
          "libs" -> do
            entries <- parseLibs entryValue
            go (Map.insert key keySp seen) allowed entries rest
          _ -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just keySp
            , ceMessage = "unknown configuration key `" <> key <> "` in `foreign`"
            , ceNotes = ["expected `allow` or `libs`"]
            }

    parseAllow entryValue = case valueNode entryValue of
      VList xs -> goAllow Map.empty Set.empty xs
      _ -> Left (badType "foreign.allow" "a list of strings" entryValue)
      where
        goAllow _ names [] = Right names
        goAllow seen names (item : rest) = case valueNode item of
          VString name
            | T.null name -> Left ConfigError
                { ceFile = Just path
                , ceSource = src
                , ceSpan = Just (valueSpan item)
                , ceMessage = "`foreign.allow` must not contain an empty library name"
                , ceNotes = []
                }
            | Just firstSp <- Map.lookup name seen -> Left ConfigError
                { ceFile = Just path
                , ceSource = src
                , ceSpan = Just (valueSpan item)
                , ceMessage = "duplicate library `" <> name <> "` in `foreign.allow`"
                , ceNotes =
                    [ "first listed at line " <> tshow (spanStartLine firstSp)
                        <> ", column " <> tshow (spanStartColumn firstSp)
                    ]
                }
            | otherwise -> goAllow (Map.insert name (valueSpan item) seen)
                (Set.insert name names) rest
          _ -> Left (badType "foreign.allow" "a list of strings" item)

    parseLibs entryValue = case valueNode entryValue of
      VMap entries -> goLibs Map.empty entries
      _ -> Left (badType "foreign.libs" "a map" entryValue)
      where
        goLibs _ [] = Right Map.empty
        goLibs seen (Entry libName libSp libValue : rest)
          | T.null libName = Left ConfigError
              { ceFile = Just path
              , ceSource = src
              , ceSpan = Just libSp
              , ceMessage = "`foreign.libs` must not contain an empty library name"
              , ceNotes = []
              }
          | Just firstSp <- Map.lookup libName seen = Left ConfigError
              { ceFile = Just path
              , ceSource = src
              , ceSpan = Just libSp
              , ceMessage = "duplicate library `" <> libName <> "` in `foreign.libs`"
              , ceNotes =
                  [ "first defined at line " <> tshow (spanStartLine firstSp)
                      <> ", column " <> tshow (spanStartColumn firstSp)
                  ]
              }
          | otherwise = do
              library <- parseLibrary libName libValue
              entries <- goLibs (Map.insert libName libSp seen) rest
              Right (Map.insert libName library entries)

    parseLibrary libName libValue = case valueNode libValue of
      VMap entries -> goLibrary Map.empty Nothing Nothing entries
      _ -> Left (badType ("foreign.libs." <> libName) "a map" libValue)
      where
        goLibrary _ file abi [] = case (file, abi) of
          (Nothing, _) -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just (valueSpan libValue)
            , ceMessage = "`foreign.libs." <> libName <> "` must name a `file`"
            , ceNotes = ["expected `file` and `abi`"]
            }
          (_, Nothing) -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just (valueSpan libValue)
            , ceMessage = "`foreign.libs." <> libName <> "` must give an `abi`"
            , ceNotes = ["expected `file` and `abi`"]
            }
          (Just f, Just a) -> Right ForeignLibrary
            { flFile = resolveRelative path f
            , flAbi = a
            }
        goLibrary seen file abi (Entry key keySp entryValue : rest) =
          case Map.lookup key seen of
            Just firstSp -> Left ConfigError
              { ceFile = Just path
              , ceSource = src
              , ceSpan = Just keySp
              , ceMessage = "duplicate key `" <> key <> "` in `foreign.libs."
                  <> libName <> "`"
              , ceNotes =
                  [ "first defined at line " <> tshow (spanStartLine firstSp)
                      <> ", column " <> tshow (spanStartColumn firstSp)
                  ]
              }
            Nothing -> case key of
              "file" -> do
                f <- parseFile entryValue
                goLibrary (Map.insert key keySp seen) (Just f) abi rest
              "abi" -> do
                a <- parseInt entryValue
                goLibrary (Map.insert key keySp seen) file (Just a) rest
              _ -> Left ConfigError
                { ceFile = Just path
                , ceSource = src
                , ceSpan = Just keySp
                , ceMessage = "unknown configuration key `" <> key
                    <> "` in `foreign.libs." <> libName <> "`"
                , ceNotes = ["expected `file` or `abi`"]
                }

    parseFile entryValue = case valueNode entryValue of
      VString f
        | T.null f -> Left ConfigError
            { ceFile = Just path
            , ceSource = src
            , ceSpan = Just (valueSpan entryValue)
            , ceMessage = "`file` must not be empty"
            , ceNotes = []
            }
        | otherwise -> Right f
      _ -> Left (badType "file" "a string" entryValue)

    parseInt entryValue = case valueNode entryValue of
      VInt n -> Right (fromInteger n)
      _ -> Left (badType "abi" "an integer" entryValue)

    badType name expected entryValue = ConfigError
      { ceFile = Just path
      , ceSource = src
      , ceSpan = Just (valueSpan entryValue)
      , ceMessage = "`" <> name <> "` must be " <> expected
      , ceNotes = ["found " <> valueKind entryValue]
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
    cli' <- cliPatch cli
    let patch =
          mergePatch cli'
            (mergePatch (fromMaybe emptyPatch e)
              (mergePatch (fromMaybe emptyPatch p)
                (fromMaybe emptyPatch u)))
    let resolved = applyPatch defaultConfig patch
        allow = Set.fromList (cliAllowForeign cli)
        foreign' = (cfgForeign resolved)
          { fpAllowed = Set.union (fpAllowed (cfgForeign resolved)) allow }
    pure resolved { cfgForeign = foreign' }

cliPatch :: CliOptions -> Either ConfigError ConfigPatch
cliPatch cli = do
  warnings <- applyCliWarnings (cliWarnings cli)
  pure emptyPatch
    { cpInputFile = cliInputFile cli
    , cpWarnings = warnings
    }

applyCliWarnings :: [WarningToggle] -> Either ConfigError WarningPatch
applyCliWarnings = go emptyWarningPatch
  where
    go wp [] = Right wp
    go wp (toggle : rest) = do
      wp' <- one wp toggle
      go wp' rest

    one wp (WarnEnable raw) = setGroup raw True wp
    one wp (WarnDisable raw) = setGroup raw False wp

    setGroup raw enabled wp =
      case T.stripPrefix "unused." raw of
        Nothing -> Left (unknown raw)
        Just key
          | key == "bindings" -> Right wp { wpBindings = Just enabled }
          | key == "parameters" -> Right wp { wpParameters = Just enabled }
          | key == "patterns" -> Right wp { wpPatterns = Just enabled }
          | key == "declarations" -> Right wp { wpDeclarations = Just enabled }
          | key == "effectOperations" -> Right wp { wpEffectOperations = Just enabled }
          | key == "effects" -> Right wp { wpEffects = Just enabled }
          | key == "imports" -> Right wp { wpImports = Just enabled }
          | key == "typeVariables" -> Right wp { wpTypeVariables = Just enabled }
          | key == "constructors" -> Right wp { wpConstructors = Just enabled }
          | key == "fields" -> Right wp { wpFields = Just enabled }
          | otherwise -> Left (unknown raw)

    unknown raw = ConfigError
      { ceFile = Nothing
      , ceSource = ""
      , ceSpan = Nothing
      , ceMessage = "unknown warning group `" <> raw <> "`"
      , ceNotes =
          [ "expected " <> T.intercalate ", " (map ("unused." <>) warningGroupNames) ]
      }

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
