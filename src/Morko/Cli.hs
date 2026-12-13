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
  Index(..),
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
  | MorkoIndex Index
  deriving (Eq, Show)

-- | The two halves of maintaining a registry repository: render it, or prove
--   that a pull request is what the renderer would have written.
data Index
  = IndexBuild
  | -- | Also compile each package; @build@ is off for a quick local run.
    IndexCheck Bool
  deriving (Eq, Show)

-- | The ways @morko add@ names a dependency.
data Add
  = -- | A registry name and, when the user wrote one, a requirement.
    AddRegistry Text (Maybe Text)
  | -- | A directory and, when the user wrote one, the name of the package in
    --   it.  Without a name it is read from that directory's manifest.
    AddPath FilePath (Maybe Text)
  | -- | A repository, the revision to pin and the name to give it.
    AddGit Text Text Text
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
  , flagGit :: Maybe Text
  , flagRev :: Maybe Text
  , flagVersion :: Bool
  , flagBuild :: Bool
  } deriving (Eq, Show)

-- | The whole command line: flags anywhere, then one command word and its
--   arguments.
parseMorkoOptions :: [String] -> Either Text Options
parseMorkoOptions args = do
  (flags, words') <- collect (Flags "morko.av" False False Nothing Nothing Nothing False False) args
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
  | flagBuild flags, words' /= ["index", "check"] = Left "`--build` is only for `index check`"
  | otherwise = case words' of
      [] -> Left "no command"
      ["check"] -> Right MorkoCheck
      ["fetch"] -> Right MorkoFetch
      ["build"] -> Right MorkoBuild
      ["update"] -> Right (MorkoUpdate Nothing)
      ["update", name] -> Right (MorkoUpdate (Just (T.pack name)))
      ["index", "build"] -> Right (MorkoIndex IndexBuild)
      ["index", "check"] -> Right (MorkoIndex (IndexCheck (flagBuild flags)))
      ["index"] -> Left "`index` needs `build` or `check`"
      ["index", word] -> Left ("unknown `index` command `" <> T.pack word <> "`")
      "add" : rest -> addCommand flags rest
      ["remove", name] -> Right (MorkoRemove (T.pack name))
      ["remove"] -> Left "`remove` needs a package name"
      (word : _) -> Left ("unknown command `" <> T.pack word <> "`")

-- | @add \<name\>[@\<range\>]@, @add --path \<dir\> [\<name\>]@ or
--   @add --git \<url\> --rev \<rev\> \<name\>@.
addCommand :: Flags -> [String] -> Either Text MorkoCommand
addCommand flags rest = case (flagPath flags, flagGit flags) of
  (Just _, Just _) -> Left "`add` takes either `--path` or `--git`, not both"
  (Just directory, Nothing) -> case rest of
    [] -> Right (MorkoAdd (AddPath directory Nothing))
    [name] -> Right (MorkoAdd (AddPath directory (Just (T.pack name))))
    _ -> Left "`add --path` takes at most one name"
  (Nothing, Just url) -> case flagRev flags of
    Nothing -> Left "`add --git` needs `--rev <rev>`"
    Just rev -> case rest of
      [name] -> Right (MorkoAdd (AddGit url rev (T.pack name)))
      [] -> Left "`add --git` needs a package name"
      _ -> Left "`add --git` takes one package name"
  (Nothing, Nothing)
    | Just _ <- flagRev flags -> Left "`--rev` is only for `add --git`"
    | otherwise -> case rest of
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
collect flags ("--build" : rest) = collect flags {flagBuild = True} rest
collect flags ("-V" : rest) = collect flags {flagVersion = True} rest
collect flags ("--manifest" : path : rest) =
  collect flags {flagManifest = path} rest
collect _ ("--manifest" : []) = Left "`--manifest` needs a file"
collect flags ("--path" : path : rest) =
  collect flags {flagPath = Just path} rest
collect _ ("--path" : []) = Left "`--path` needs a directory"
collect flags ("--git" : url : rest) =
  collect flags {flagGit = Just (T.pack url)} rest
collect _ ("--git" : []) = Left "`--git` needs a url"
collect flags ("--rev" : rev : rest) =
  collect flags {flagRev = Just (T.pack rev)} rest
collect _ ("--rev" : []) = Left "`--rev` needs a revision"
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
  , "       morko add --git <url> --rev <rev> <name>"
  , "       morko index build|check [--build] [--offline]"
  ]
