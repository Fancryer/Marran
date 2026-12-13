{-# LANGUAGE OverloadedStrings #-}

-- | The @morko@ command line (design §8.3).
--
--   Parsing is its own module so that it can be tested without running a
--   process: which word is a command, which is an argument and which is a
--   flag is exactly the kind of detail a typo breaks silently.  A flag may
--   appear anywhere, before or after the command, because the user has no
--   reason to remember an order.
module Morko.Cli (
  MorkoCommand(..),
  Add(..),
  Options(..),
  parseMorkoOptions,
  splitSpec,
  usageLines
) where

import Data.Text (Text)
import qualified Data.Text as T

-- | What @morko@ was asked to do.
data MorkoCommand
  = MorkoVersion
  | MorkoCheck
  | MorkoFetch
  | MorkoBuild
  | MorkoUpdate (Maybe Text)
  | MorkoAdd Add
  | MorkoRemove Text
  deriving (Eq, Show)

-- | The ways @morko add@ names a dependency.
data Add
  = -- | A registry name and, when the user wrote one, a requirement.
    AddRegistry Text (Maybe Text)
  | -- | A directory and, when the user wrote one, the name of the package in
    --   it.  Without a name it is read from that directory's manifest.
    AddPath FilePath (Maybe Text)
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
  , flagPath :: Maybe FilePath
  , flagVersion :: Bool
  } deriving (Eq, Show)

-- | The whole command line: flags anywhere, then one command word and its
--   arguments.
parseMorkoOptions :: [String] -> Either Text Options
parseMorkoOptions args = do
  (flags, words') <- collect (Flags "morko.av" False False Nothing False) args
  command <- commandOf flags words'
  pure
    Options
      { optionCommand = command
      , optionManifest = flagManifest flags
      , optionLocked = flagLocked flags
      , optionOffline = flagOffline flags
      }

commandOf :: Flags -> [String] -> Either Text MorkoCommand
commandOf flags words'
  | flagVersion flags, null words' = Right MorkoVersion
  | flagVersion flags = Left "`--version` takes no command"
  | otherwise = case words' of
      [] -> Left "no command"
      ["check"] -> Right MorkoCheck
      ["fetch"] -> Right MorkoFetch
      ["build"] -> Right MorkoBuild
      ["update"] -> Right (MorkoUpdate Nothing)
      ["update", name] -> Right (MorkoUpdate (Just (T.pack name)))
      "add" : rest -> addCommand flags rest
      ["remove", name] -> Right (MorkoRemove (T.pack name))
      ["remove"] -> Left "`remove` needs a package name"
      (word : _) -> Left ("unknown command `" <> T.pack word <> "`")

-- | @add \<name\>[@\<range\>]@ or @add --path \<dir\> [\<name\>]@.
addCommand :: Flags -> [String] -> Either Text MorkoCommand
addCommand flags rest = case flagPath flags of
  Just directory -> case rest of
    [] -> Right (MorkoAdd (AddPath directory Nothing))
    [name] -> Right (MorkoAdd (AddPath directory (Just (T.pack name))))
    _ -> Left "`add --path` takes at most one name"
  Nothing -> case rest of
    [] -> Left "`add` needs a package name"
    [spec] -> let (name, range) = splitSpec (T.pack spec)
              in Right (MorkoAdd (AddRegistry name range))
    _ -> Left "`add` takes one package name"

-- | @tui@ is a name, @tui@^0.3@ is a name and a requirement.
splitSpec :: Text -> (Text, Maybe Text)
splitSpec spec = case T.breakOn "@" spec of
  (name, rest)
    | T.null rest -> (name, Nothing)
    | otherwise -> (name, Just (T.drop 1 rest))

collect :: Flags -> [String] -> Either Text (Flags, [String])
collect flags [] = Right (flags, [])
collect flags ("--locked" : rest) = collect flags {flagLocked = True} rest
collect flags ("--offline" : rest) = collect flags {flagOffline = True} rest
collect flags ("--version" : rest) = collect flags {flagVersion = True} rest
collect flags ("-V" : rest) = collect flags {flagVersion = True} rest
collect flags ("--manifest" : path : rest) =
  collect flags {flagManifest = path} rest
collect _ ("--manifest" : []) = Left "`--manifest` needs a file"
collect flags ("--path" : path : rest) =
  collect flags {flagPath = Just path} rest
collect _ ("--path" : []) = Left "`--path` needs a directory"
collect _ (flag : _)
  | T.isPrefixOf "--" (T.pack flag) = Left ("unknown flag `" <> T.pack flag <> "`")
collect flags (word : rest) = do
  (final, words') <- collect flags rest
  pure (final, word : words')

-- | Printed after the problem, one line per form.
usageLines :: [Text]
usageLines =
  [ "usage: morko check|fetch|build|add|remove|update [name] [--locked] [--offline] [--manifest FILE]"
  , "       morko --version | -V"
  , "       morko add <name>[@<range>] [--locked] [--offline]"
  , "       morko add --path <dir> [<name>]"
  ]
