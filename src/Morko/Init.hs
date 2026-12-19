{-# LANGUAGE OverloadedStrings #-}

-- | @morko init [NAME]@: a package project (design §7).
--
--   The template is what @morko publish@ expects and what @morko add@ extends:
--   a manifest, the configuration, one module under @src/@, a test file that
--   runs itself, and an ignore rule for the generated directory.  Resolution
--   then writes the lock offline: both seeded packages are the ones this
--   compiler carries, so the project is complete before it touches a network.
module Morko.Init (
  InitError(..),
  renderInitError,
  initProject
) where

import Control.Exception (IOException, try)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , getCurrentDirectory
  , listDirectory
  )
import System.FilePath (normalise, takeFileName, (</>))

import qualified StdlibSources
import Morko.Fetch (Fetcher(..))
import Morko.Name (packageNameProblem)
import Morko.Project
  ( ProjectError
  , loadProject
  , renderProjectError
  , resolveProject
  )

-- | Why @morko init@ could not write a project.
data InitError
  = -- | The directory name is not a package name.
    InitName Text Text
  | -- | The target exists and is not empty.
    InitNotEmpty FilePath
  | -- | The target could not be created or written.
    InitIo FilePath Text
  | -- | The template was written, but its lock could not be resolved.
    InitResolve ProjectError
  deriving (Eq, Show)

renderInitError :: InitError -> Text
renderInitError err = case err of
  InitName name problem -> "`" <> name <> "` is not a package name: " <> problem
  InitNotEmpty path ->
    "`" <> T.pack path <> "` already exists and is not empty"
  InitIo path problem ->
    "cannot write `" <> T.pack path <> "`: " <> problem
  InitResolve problem -> renderProjectError problem

-- | Write the template into @target@ and resolve its lock once.  Without a
--   name the current directory is used, and it has to be empty; a name creates
--   the directory, and an existing one has to be empty too.
initProject :: Fetcher -> Maybe Text -> IO (Either InitError ())
initProject fetcher named = do
  target <- case named of
    Just name -> pure (T.unpack name)
    Nothing -> getCurrentDirectory
  let name = T.pack (takeFileName (normalise target))
  case nameProblem name of
    Just problem -> pure (Left (InitName name problem))
    Nothing -> do
      ready <- prepare target
      case ready of
        Left err -> pure (Left err)
        Right () -> do
          written <- writeTemplate target name
          case written of
            Left err -> pure (Left err)
            Right () -> resolve target
  where
    nameProblem name
      | T.isPrefixOf "std." name =
          Just "only the compiler's repository publishes `std.*`"
      | otherwise = packageNameProblem name

    resolve target = do
      loaded <- loadProject target
      case loaded of
        Left problem -> pure (Left (InitResolve problem))
        Right project -> do
          resolved <-
            resolveProject
              fetcher {fetcherOffline = True}
              False
              (Set.empty :: Set Text)
              project
          pure $ case resolved of
            Left problem -> Left (InitResolve problem)
            Right _ -> Right ()

prepare :: FilePath -> IO (Either InitError ())
prepare target = do
  exists <- doesDirectoryExist target
  if exists
    then do
      entries <- try (listDirectory target) :: IO (Either IOException [FilePath])
      pure $ case entries of
        Left ioErr -> Left (InitIo target (T.pack (show ioErr)))
        Right [] -> Right ()
        Right _ -> Left (InitNotEmpty target)
    else do
      created <- try (createDirectory target) :: IO (Either IOException ())
      pure $ case created of
        Left ioErr -> Left (InitIo target (T.pack (show ioErr)))
        Right () -> Right ()

writeTemplate :: FilePath -> Text -> IO (Either InitError ())
writeTemplate target name = do
  made <- try (createDirectoryIfMissing True (target </> "src")) :: IO (Either IOException ())
  case made of
    Left ioErr -> pure (Left (InitIo (target </> "src") (T.pack (show ioErr))))
    Right () -> do
      let files =
            [ (target </> "morko.av", manifestText name)
            , (target </> "marr.av", configText)
            , (target </> "src" </> "main.marr", programText)
            , (target </> "tests.marr", testsText)
            , (target </> ".gitignore", ".marran/\n")
            ]
      writeAll files
  where
    writeAll [] = pure (Right ())
    writeAll ((path, text) : rest) = do
      step <- writeText path text
      case step of
        Left err -> pure (Left err)
        Right () -> writeAll rest

writeText :: FilePath -> Text -> IO (Either InitError ())
writeText path text = do
  written <- try (TIO.writeFile path text) :: IO (Either IOException ())
  pure $ case written of
    Left ioErr -> Left (InitIo path (T.pack (show ioErr)))
    Right () -> Right ()

-- | The range names the compiler that wrote the template, not a fixed release:
--   a project created by a newer compiler starts on that compiler's library.
manifestText :: Text -> Text
manifestText name =
  T.unlines
    [ "name \"" <> name <> "\""
    , "version \"0.1.0\""
    , "description \"" <> name <> "\""
    , "license \"BSD-3-Clause\""
    , "marr \">=" <> StdlibSources.version <> " <0.3\""
    , ""
    , "deps {"
    , "  registry {"
    , "    \"std.core\" \"^" <> StdlibSources.version <> "\""
    , "    \"std.test\" \"^" <> StdlibSources.version <> "\""
    , "  }"
    , "}"
    ]

configText :: Text
configText =
  T.unlines
    [ "inputFile \"src/main.marr\""
    , "modules \"src\""
    , ""
    , "warnings {"
    , "  unused {"
    , "    bindings false"
    , "    parameters false"
    , "    patterns false"
    , "    declarations false"
    , "    effectOperations false"
    , "    effects false"
    , "    imports false"
    , "    typeVariables false"
    , "    constructors false"
    , "    fields false"
    , "  }"
    , "}"
    ]

programText :: Text
programText =
  T.unlines
    [ "module Main ["
    , "  greeting"
    , "]"
    , ""
    , "import @native Output [sayn]"
    , ""
    , "funct greeting () : String ="
    , "  'Hello, world!'"
    , ""
    , "funct main () : {Output} () ="
    , "  sayn (greeting ())"
    ]

-- | The test file is a program whose @main@ calls @run_main@, and it imports
--   the package's own module with a flat name: @modules "src"@ is what lets it.
testsText :: Text
testsText =
  T.unlines
    [ "module Main"
    , ""
    , "import @native Output [sayn]"
    , "import main [greeting]"
    , "import test [test assert_eq run_main]"
    , ""
    , "funct main () : {Output; System} () ="
    , "  run_main ["
    , "    test 'greeting' {assert_eq 'Hello, world!' (greeting ())}"
    , "  ]"
    ]
