{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @morko@: the package manager (design §8.3, D10).
--
--   It reads @morko.av@, @morko.lock@ and the registry, and it never compiles
--   Mårran.  A command that needs the compiler runs it as a child process, so
--   the two binaries stay independent and a package problem is never reported
--   as a type error.
module Main (main) where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode(ExitFailure), exitWith)
import System.Directory (withCurrentDirectory)
import System.FilePath (takeDirectory)
import System.IO (stderr)

import Cli (CliOptions(..), Command(CommandCheck), Engine(..))
import Config (Config(..), ConfigError, renderConfigError, resolveConfig)
import Morko.Cache (cacheRoot)
import Morko.Fetch (Fetcher(..))
import Morko.Project
  ( Project(..)
  , ProjectError(..)
  , fetchProject
  , loadProject
  , materialise
  , renderProjectError
  , resolveProject
  )
import Morko.Registry (registryFrom)
import qualified Morko.Tool as Tool

-- | What @morko@ was asked to do.
data MorkoCommand
  = MorkoCheck
  | MorkoFetch
  | MorkoBuild
  | MorkoUpdate (Maybe Text)
  deriving (Eq, Show)

data Options = Options
  { optionCommand :: MorkoCommand
  , optionManifest :: FilePath
  , optionLocked :: Bool
  , optionOffline :: Bool
  } deriving (Eq, Show)

data Flags = Flags
  { flagManifest :: FilePath
  , flagLocked :: Bool
  , flagOffline :: Bool
  } deriving (Eq, Show)

main :: IO ()
main = do
  args <- getArgs
  case parseOptions args of
    Left problem -> usage problem
    Right options -> run options

run :: Options -> IO ()
run options = do
  let projectDir = takeDirectory (optionManifest options)
  configResult <- resolveConfig (CliOptions Nothing Nothing EngineTroll False (CommandCheck Nothing))
  case configResult of
    Left configError -> failConfig configError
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
      loaded <- loadProject projectDir
      case loaded of
        Left err -> failWith err
        Right project -> dispatch fetcher options project

dispatch :: Fetcher -> Options -> Project -> IO ()
dispatch fetcher options project = case optionCommand options of
  MorkoCheck -> check
  MorkoFetch -> fetch
  MorkoBuild -> build
  MorkoUpdate name -> update name
  where
    root = projectRoot project

    check = case projectLock project of
      Nothing -> failWith (ProjectNoLock root)
      Just lock -> do
        report <- resolveProject fetcher True Set.empty project
        case report of
          Left err -> failWith err
          Right _ -> do
            fetched <- materialise fetcher root lock
            case fetched of
              Left err -> failWith err
              Right () -> runCompiler root ["check"]

    fetch = do
      outcome <- fetchProject fetcher project
      case outcome of
        Left err -> failWith err
        Right () -> pure ()

    build = do
      resolved <- resolveProject fetcher (optionLocked options) Set.empty project
      case resolved of
        Left err -> failWith err
        Right (lock, warnings) -> do
          mapM_ (TIO.putStrLn . ("warning: " <>)) warnings
          fetched <- materialise fetcher root lock
          case fetched of
            Left err -> failWith err
            Right () -> runCompiler root ["build"]

    update name = do
      let names = maybe Set.empty Set.singleton name
      resolved <- resolveProject fetcher (optionLocked options) names project
      case resolved of
        Left err -> failWith err
        Right (lock, warnings) -> do
          mapM_ (TIO.putStrLn . ("warning: " <>)) warnings
          fetched <- materialise fetcher root lock
          case fetched of
            Left err -> failWith err
            Right () -> pure ()

-- | Run the compiler in the project directory.
--
--   The entry file is the compiler's own business (@inputFile@ in its
--   configuration, @main.marr@ by default), so @morko@ passes no target and
--   does not re-implement the rule.  The child's exit code becomes ours: a
--   failed build must fail the package manager with the same status, after the
--   diagnostics the compiler already printed.
runCompiler :: FilePath -> [String] -> IO ()
runCompiler root arguments = do
  result <-
    withCurrentDirectory root $
      Tool.runCommand
        Tool.Command
          { Tool.commandName = "marran " <> T.pack (unwords arguments)
          , Tool.commandExecutable = "marran"
          , Tool.commandArguments = arguments
          }
  case result of
    Right _ -> pure ()
    Left (Tool.ToolFailed _ code _) -> exitWith (ExitFailure code)
    Left toolError -> do
      TIO.hPutStrLn stderr (Tool.renderToolError toolError)
      exitWith (ExitFailure 2)

failConfig :: ConfigError -> IO a
failConfig configError = do
  TIO.hPutStrLn stderr (renderConfigError configError)
  exitWith (ExitFailure 2)

failWith :: ProjectError -> IO a
failWith err = do
  TIO.hPutStrLn stderr (renderProjectError err)
  exitWith (ExitFailure 1)

-- ---------------------------------------------------------------------------
-- The command line
-- ---------------------------------------------------------------------------

-- | Flags may appear before or after the command; the command is one word
--   plus, for @update@, an optional package name.
parseOptions :: [String] -> Either Text Options
parseOptions args = do
  (flags, words') <- collect (Flags "morko.av" False False) args
  command <- case words' of
    [] -> Left "no command"
    ["check"] -> Right MorkoCheck
    ["fetch"] -> Right MorkoFetch
    ["build"] -> Right MorkoBuild
    ["update"] -> Right (MorkoUpdate Nothing)
    ["update", name] -> Right (MorkoUpdate (Just (T.pack name)))
    (word : _) -> Left ("unknown command `" <> T.pack word <> "`")
  pure
    Options
      { optionCommand = command
      , optionManifest = flagManifest flags
      , optionLocked = flagLocked flags
      , optionOffline = flagOffline flags
      }
  where
    collect flags [] = Right (flags, [])
    collect flags ("--locked" : rest) = collect flags {flagLocked = True} rest
    collect flags ("--offline" : rest) = collect flags {flagOffline = True} rest
    collect flags ("--manifest" : path : rest) =
      collect flags {flagManifest = path} rest
    collect _ ("--manifest" : []) = Left "`--manifest` needs a file"
    collect _ (flag : _)
      | T.isPrefixOf "--" (T.pack flag) = Left ("unknown flag `" <> T.pack flag <> "`")
    collect flags (word : rest) = do
      (final, words') <- collect flags rest
      pure (final, word : words')

usage :: Text -> IO a
usage problem = do
  TIO.hPutStrLn stderr ("morko: " <> problem)
  TIO.hPutStrLn stderr
    "usage: morko check|fetch|build|update [name] [--locked] [--offline] [--manifest FILE]"
  exitWith (ExitFailure 2)
