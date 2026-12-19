{-# LANGUAGE OverloadedStrings #-}

-- | @marran new NAME@: a bare project (design §6).
--
--   The project is a program and the configuration that points at it.  It has
--   no manifest and no lock, so it builds before anything is fetched: the
--   program uses a native operation and the standard library stays out of it.
module New (
  NewError(..),
  renderNewError,
  newProject
) where

import Control.Exception (IOException, try)
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectory
  , doesDirectoryExist
  , listDirectory
  )
import System.FilePath (normalise, takeFileName, (</>))

-- | Why a project could not be written.
data NewError
  = -- | The current directory was named, and it is not a project name.
    NewCurrentDirectory
  | -- | The target exists and is not empty.
    NewNotEmpty FilePath
  | -- | The target could not be created or written.
    NewIo FilePath Text
  deriving (Eq, Show)

renderNewError :: NewError -> Text
renderNewError err = case err of
  NewCurrentDirectory ->
    "`new` needs a directory name; name the project instead of `.`"
  NewNotEmpty path ->
    "`" <> T.pack path <> "` already exists and is not empty"
  NewIo path problem ->
    "cannot write `" <> T.pack path <> "`: " <> problem

-- | Write the project into @target@.  The directory is created when it does
--   not exist; an existing one has to be empty, so a typo never writes over a
--   tree that is already there.
newProject :: FilePath -> IO (Either NewError ())
newProject target
  | normalise target == "." = pure (Left NewCurrentDirectory)
  | T.null (T.pack (takeFileName (normalise target))) = pure (Left NewCurrentDirectory)
  | otherwise = do
      ready <- prepare target
      case ready of
        Left err -> pure (Left err)
        Right () -> writeFiles target

prepare :: FilePath -> IO (Either NewError ())
prepare target = do
  exists <- doesDirectoryExist target
  if exists
    then do
      entries <- try (listDirectory target) :: IO (Either IOException [FilePath])
      pure $ case entries of
        Left err -> Left (NewIo target (T.pack (show err)))
        Right [] -> Right ()
        Right _ -> Left (NewNotEmpty target)
    else do
      created <- try (createDirectory target) :: IO (Either IOException ())
      pure $ case created of
        Left err -> Left (NewIo target (T.pack (show err)))
        Right () -> Right ()

writeFiles :: FilePath -> IO (Either NewError ())
writeFiles target = do
  config <- writeText (target </> "marr.av") configText
  program <- case config of
    Left err -> pure (Left err)
    Right () -> writeText (target </> "main.marr") programText
  ignored <- case program of
    Left err -> pure (Left err)
    Right () -> writeText (target </> ".gitignore") ".marran/\n"
  pure (() <$ ignored)

writeText :: FilePath -> Text -> IO (Either NewError ())
writeText path text = do
  written <- try (TIO.writeFile path text) :: IO (Either IOException ())
  pure $ case written of
    Left err -> Left (NewIo path (T.pack (show err)))
    Right () -> Right ()

configText :: Text
configText =
  T.unlines
    [ "inputFile \"main.marr\""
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

-- | The quickstart's program: one native import, one function and @main@.
programText :: Text
programText =
  T.unlines
    [ "module Main"
    , ""
    , "import @native Output [sayn]"
    , ""
    , "funct main () : {Output} () ="
    , "  sayn 'Hello, world!'"
    ]
