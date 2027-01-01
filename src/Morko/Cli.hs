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
  List(..),
  Index(..),
  Options(..),
  parseMorkoOptions,
  splitSpec,
  usageLines,
  morkoCompletion
) where

import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

import Color (ColorChoice(..), parseColorChoice)
import Completions (CompletionSpec(..), OptionValue(..), Shell, helpSections, parseShell)
import Morko.Registry (defaultIndexRepository)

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
  | MorkoPublish
  | -- | @list@: the project's packages, the registry catalog or one
    --   package's versions.  It never resolves, fetches or writes.
    MorkoList List
  | MorkoInit (Maybe Text)
  | MorkoDoc Text
  | MorkoDocs FilePath
  | MorkoYank Text Text
  | MorkoCompletions Shell
  deriving (Eq, Show)

-- | Maintaining a registry repository: render it, prove that a pull request is
--   what the renderer would have written, or render the site a person reads.
data Index
  = IndexBuild
  | -- | Also compile each package; @build@ is off for a quick local run.
    IndexCheck Bool
  | -- | The directory the HTML site is written into.
    IndexSite FilePath
  deriving (Eq, Show)

-- | What @morko list@ prints.
--
--   The project is the default, because "what do I depend on" is the question
--   asked at a prompt; @--registry@ says that the command will read the
--   network.  A bare name means the versions of one package, so it reads the
--   registry too.
data List = List
  { listRegistry :: Bool
  , listLocal    :: Bool
  , listName     :: Maybe Text
  , listAv       :: Bool
  } deriving (Eq, Show)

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
  , optionToken :: Maybe Text
  , optionIndex :: Text
  , optionDryRun :: Bool
  , optionColor :: ColorChoice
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
  , flagToken :: Maybe Text
  , flagIndex :: Maybe Text
  , flagDryRun :: Bool
  , flagOut :: Maybe FilePath
  , flagRegistry :: Bool
  , flagLocal :: Bool
  , flagFormat :: Maybe String
  , flagColor :: ColorChoice
  } deriving (Eq, Show)

-- | Every flag unset: a command that needs one says so, and one that ignores
--   it rejects it.
defaultFlags :: Flags
defaultFlags = Flags
  { flagManifest = "morko.av"
  , flagLocked = False
  , flagOffline = False
  , flagPath = Nothing
  , flagGit = Nothing
  , flagRev = Nothing
  , flagVersion = False
  , flagBuild = False
  , flagToken = Nothing
  , flagIndex = Nothing
  , flagDryRun = False
  , flagOut = Nothing
  , flagRegistry = False
  , flagLocal = False
  , flagFormat = Nothing
  , flagColor = ColorAuto
  }

-- | The whole command line: flags anywhere, then one command word and its
--   arguments.
parseMorkoOptions :: [String] -> Either Text Options
parseMorkoOptions args = do
  (flags, words') <- collect defaultFlags args
  command <- commandOf flags words'
  pure
    Options
      { optionCommand = command
      , optionManifest = flagManifest flags
      , optionLocked = flagLocked flags
      , optionOffline = flagOffline flags
      , optionToken = flagToken flags
      , optionIndex = fromMaybe defaultIndexRepository (flagIndex flags)
      , optionDryRun = flagDryRun flags
      , optionColor = flagColor flags
      }

commandOf :: Flags -> [String] -> Either Text MorkoCommand
commandOf flags words'
  | flagVersion flags, null words' = Right MorkoVersion
  | flagVersion flags = Left "`--version` takes no command"
  | flagBuild flags, words' /= ["index", "check"] = Left "`--build` is only for `index check`"
  | isJust (flagOut flags), words' /= ["index", "site"] && words' /= ["docs"] = Left "`--out` is only for `index site` and `docs`"
  | flagDryRun flags, not remote = Left "`--dry-run` is only for `publish` and `yank`"
  | isJust (flagToken flags), not remote = Left "`--token` is only for `publish` and `yank`"
  | isJust (flagIndex flags), not remote = Left "`--index` is only for `publish` and `yank`"
  | flagRegistry flags, not isList = Left "`--registry` is only for `list`"
  | flagLocal flags, not isList = Left "`--local` is only for `list`"
  | isJust (flagFormat flags), not isList = Left "`--format` is only for `list`"
  | otherwise = case words' of
      [] -> Left "no command"
      ["check"] -> Right MorkoCheck
      ["fetch"] -> Right MorkoFetch
      ["build"] -> Right MorkoBuild
      ["update"] -> Right (MorkoUpdate Nothing)
      ["update", name] -> Right (MorkoUpdate (Just (T.pack name)))
      ["index", "build"] -> Right (MorkoIndex IndexBuild)
      ["index", "check"] -> Right (MorkoIndex (IndexCheck (flagBuild flags)))
      ["index", "site"] -> case flagOut flags of
        Just directory -> Right (MorkoIndex (IndexSite directory))
        Nothing -> Left "`index site` needs `--out DIR`"
      ["index"] -> Left "`index` needs `build`, `check` or `site`"
      ["index", word] -> Left ("unknown `index` command `" <> T.pack word <> "`")
      ["publish"] -> Right MorkoPublish
      "list" : rest -> listCommand flags rest
      ["init"] -> Right (MorkoInit Nothing)
      ["init", name] -> Right (MorkoInit (Just (T.pack name)))
      ("init" : _) -> Left "`init` takes at most one directory name"
      ["doc", name] -> Right (MorkoDoc (T.pack name))
      ["doc"] -> Left "`doc` needs a declaration name"
      ("doc" : _) -> Left "`doc` takes one declaration name"
      ["docs"] -> case flagOut flags of
        Just directory -> Right (MorkoDocs directory)
        Nothing -> Left "`docs` needs `--out DIR`"
      ("docs" : _) -> Left "`docs` takes only `--out DIR`"
      "yank" : rest -> yankCommand rest
      "add" : rest -> addCommand flags rest
      ["remove", name] -> Right (MorkoRemove (T.pack name))
      ["remove"] -> Left "`remove` needs a package name"
      ["completions", name] -> case parseShell name of
        Just shell -> Right (MorkoCompletions shell)
        Nothing -> Left ("unknown shell `" <> T.pack name
          <> "`: expected bash, zsh, fish or pwsh")
      ["completions"] -> Left "`completions` needs a shell: bash, zsh, fish or pwsh"
      ("completions" : _) -> Left "`completions` takes one shell"
      (word : _) -> Left ("unknown command `" <> T.pack word <> "`")
  where
    remote = case words' of
      ("publish" : _) -> True
      ("yank" : _) -> True
      _ -> False
    isList = case words' of
      ("list" : _) -> True
      _ -> False

-- | @list [\<name\>] [--registry|--local] [--format av]@.
listCommand :: Flags -> [String] -> Either Text MorkoCommand
listCommand flags rest = do
  name <- case rest of
    [] -> Right Nothing
    [word] -> Right (Just (T.pack word))
    _ -> Left "`list` takes at most one package name"
  format <- case flagFormat flags of
    Nothing -> Right False
    Just "av" -> Right True
    Just other -> Left ("unknown `list` format `" <> T.pack other <> "`: expected av")
  if flagRegistry flags && flagLocal flags
    then Left "`list` takes either `--registry` or `--local`, not both"
    else if flagLocal flags && name == Nothing
      then Left "`--local` filters one package: `morko list --local <name>`"
      else Right (MorkoList (List
        { listRegistry = flagRegistry flags || (name /= Nothing && not (flagLocal flags))
        , listLocal = flagLocal flags
        , listName = name
        , listAv = format
        }))

-- | @yank <name>@<version>@: the version is required, because a yank that
--   forgot it would have to guess which version to break.
yankCommand :: [String] -> Either Text MorkoCommand
yankCommand rest = case rest of
  [] -> Left "`yank` needs `<name>@<version>`"
  [spec] -> case T.breakOn "@" (T.pack spec) of
    (name, version)
      | T.null version -> Left "`yank` needs `<name>@<version>`"
      | T.null name -> Left "`yank` needs a package name before `@`"
      | otherwise -> Right (MorkoYank name (T.drop 1 version))
  _ -> Left "`yank` takes one `<name>@<version>`"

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
collect flags ("--dry-run" : rest) = collect flags {flagDryRun = True} rest
collect flags ("--registry" : rest) = collect flags {flagRegistry = True} rest
collect flags ("--local" : rest) = collect flags {flagLocal = True} rest
collect flags ("--format" : value : rest) = collect flags {flagFormat = Just value} rest
collect _ ("--format" : []) = Left "`--format` needs a value: av"
collect flags ("--color" : value : rest) = do
  choice <- colorOf value
  collect flags {flagColor = choice} rest
collect _ ("--color" : []) = Left "`--color` needs a value: auto, always or never"
collect flags ("--out" : directory : rest) = collect flags {flagOut = Just directory} rest
collect _ ("--out" : []) = Left "`--out` needs a directory"
collect flags ("--token" : token : rest) = collect flags {flagToken = Just (T.pack token)} rest
collect _ ("--token" : []) = Left "`--token` needs a value"
collect flags ("--index" : url : rest) = collect flags {flagIndex = Just (T.pack url)} rest
collect _ ("--index" : []) = Left "`--index` needs a url"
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
collect flags (flag : rest)
  | Just value <- stripFormatEq flag = do
      collect flags {flagFormat = Just value} rest
collect flags (flag : rest)
  | Just value <- stripColorEq flag = do
      choice <- colorOf value
      collect flags {flagColor = choice} rest
collect _ (flag : _)
  | T.isPrefixOf "--" (T.pack flag) = Left ("unknown flag `" <> T.pack flag <> "`")
collect flags (word : rest) = do
  (final, words') <- collect flags rest
  pure (final, word : words')

-- | @--format=av@ is the same flag as @--format av@.
stripFormatEq :: String -> Maybe String
stripFormatEq flag = case splitAt 9 flag of
  (prefix, value)
    | prefix == "--format=" -> Just value
  _ -> Nothing

-- | @--color=always@ is the same flag as @--color always@.
stripColorEq :: String -> Maybe String
stripColorEq flag = case splitAt 8 flag of
  (prefix, value)
    | prefix == "--color=" -> Just value
  _ -> Nothing

-- | Read the value of @--color@.
colorOf :: String -> Either Text ColorChoice
colorOf value = case parseColorChoice value of
  Just choice -> Right choice
  Nothing -> Left ("unknown colour mode `" <> T.pack value <> "`: expected auto, always or never")

-- | Printed after the problem, one line per form.
usageLines :: [Text]
usageLines =
  [ "usage: morko check|fetch|build|add|remove|update [name] [--locked] [--offline] [--manifest FILE]"
  , "              [--color auto|always|never]"
  , "       morko --version | -V"
  , "       morko add <name>[@<range>] [--locked] [--offline]"
  , "       morko add --path <dir> [<name>]"
  , "       morko add --git <url> --rev <rev> <name>"
  , "       morko index build|check [--build] [--offline]"
  , "       morko index site --out DIR"
  , "       morko docs --out DIR"
  , "       morko publish [--dry-run] [--token TOKEN] [--index GIT-URL]"
  , "       morko list [<name>] [--registry|--local] [--format av]"
  , "       morko init [NAME]"
  , "       morko yank <name>@<version> [--dry-run] [--token TOKEN] [--index GIT-URL]"
  , "       morko completions bash|zsh|fish|pwsh"
  ]
  ++ helpSections morkoCompletion

-- | The words the @morko@ completion scripts offer.  It is the counterpart of
--   'Cli.marranCompletion': the parser, the help and the scripts read one
--   table, so a command that is added to the parser and forgotten here is
--   caught by the test that every entry reaches every shell.
morkoCompletion :: CompletionSpec
morkoCompletion = CompletionSpec {
    specPrograms = ["morko"]
  , specCommands =
      [ ("check", "verify the lock and run the compiler")
      , ("fetch", "download the locked trees")
      , ("build", "resolve, lock, fetch and run the compiler's build")
      , ("add", "add a dependency")
      , ("remove", "remove a dependency")
      , ("update", "update dependencies within their ranges")
      , ("index", "maintain a registry repository")
      , ("publish", "publish this package to the registry")
      , ("list", "print the project's packages or the registry")
      , ("init", "write a package project")
      , ("yank", "withdraw a version from the registry")
      , ("completions", "write a completion script")
      ]
  , specOptions =
      [ ("--locked", "refuse to resolve; fail if the lock is stale", NoValue)
      , ("--offline", "use only what is on disk", NoValue)
      , ("--manifest", "use FILE as the manifest", PathValue "FILE")
      , ("--color", "when to paint diagnostics", FixedValues ["auto", "always", "never"])
      , ("--token", "the registry token", WordValue "TOKEN")
      , ("--index", "the registry repository", WordValue "GIT-URL")
      , ("--dry-run", "print what would be written", NoValue)
      , ("--build", "also compile each package for `index check`", NoValue)
      , ("--out", "the directory for `index site`", PathValue "DIR")
      , ("--path", "the directory of a local package", PathValue "DIR")
      , ("--git", "the repository of a git dependency", WordValue "URL")
      , ("--rev", "the revision of a git dependency", WordValue "REV")
      , ("--registry", "read the registry catalog for `list`", NoValue)
      , ("--local", "filter one of the project's packages for `list`", NoValue)
      , ("--format", "print `list` as another format", FixedValues ["av"])
      , ("--version", "print the version", NoValue)
      , ("-V", "print the version", NoValue)
      ]
  , specContexts =
      [ ("index", ["build", "check", "site"])
      , ("completions", ["bash", "zsh", "fish", "pwsh"])
      , ("--format", ["av"])
      ]
  }
