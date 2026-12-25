{-# LANGUAGE OverloadedStrings #-}

-- | Running the tools @morko@ borrows from the machine (D19).
--
--   A page is a @curl@ request, a tarball is a @curl@ download and a @tar@
--   extraction, a git dependency is a clone, a resolution and a checkout, and
--   @publish@ is @curl@ plus @git@.  Each command is a vector
--   of arguments, never a shell line, so a package name or a URL cannot become
--   a command.  A tool that cannot be started is reported by name, and a tool
--   that fails is reported with its exit code and whatever it said on stderr.
--   'runCommand' captures that output because a page or an exit code is data;
--   'runProgram' hands the terminal over, because a compiler diagnostic is not
--   data the package manager should collect and reprint later.
--
--   This module is deliberately small: it knows how to spell the commands the
--   rest of @morko@ needs, and how to run one.  It does not know what a package
--   is.
module Morko.Tool (
  Command(..),
  ToolError(..),
  renderToolError,
  runCommand,
  runProgram,
  curlPage,
  curlDownload,
  tarExtract,
  tarList,
  tarListVerbose,
  gitClone,
  gitRevParse,
  gitCheckout,
  gitCheckoutAt,
  gitCreateBranch,
  gitAddAll,
  gitCommit,
  gitStatus,
  gitFetch,
  gitShowFile,
  gitPush
) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode(..))
import System.IO (Handle)
import System.Process
  ( CreateProcess(..)
  , ProcessHandle
  , StdStream(Inherit)
  , createProcess
  , proc
  , readProcessWithExitCode
  , waitForProcess
  )

-- | One invocation.  'commandName' is what a message calls it, because "curl"
--   alone does not say which request failed.
data Command = Command
  { commandName :: Text
  , commandExecutable :: FilePath
  , commandArguments :: [String]
  } deriving (Eq, Show)

data ToolError
  = -- | The tool could not be started at all; the text says why.
    ToolUnavailable Command Text
  | -- | The tool ran and failed; the text is its trimmed stderr.
    ToolFailed Command Int Text
  deriving (Eq, Show)

renderToolError :: ToolError -> Text
renderToolError err = case err of
  ToolUnavailable command reason ->
    "cannot run " <> commandName command <> ": " <> T.strip reason
  ToolFailed command code stderr ->
    commandName command <> " failed with exit code " <> T.pack (show code) <> details
    where
      details
        | T.null (T.strip stderr) = ""
        | otherwise = ": " <> T.strip stderr

-- | Run one command and keep its standard output.  A non-zero exit is a
--   'ToolFailed'; the caller decides whether that is fatal.
runCommand :: Command -> IO (Either ToolError Text)
runCommand command = do
  outcome <-
    try
      ( readProcessWithExitCode
          (commandExecutable command)
          (commandArguments command)
          ""
      ) :: IO (Either IOException (ExitCode, String, String))
  pure $ case outcome of
    Left ioe -> Left (ToolUnavailable command (T.pack (show ioe)))
    Right (ExitSuccess, out, _) -> Right (T.pack out)
    Right (ExitFailure code, _, err) -> Left (ToolFailed command code (T.pack err))

-- | Run one command with the caller's own standard streams and wait for it.
--   This is for programs the user is meant to read: the compiler prints a
--   diagnostic where the source is, and a program it runs prints to the same
--   terminal.  Nothing is captured, so a failure carries only the exit code.
runProgram :: Command -> IO (Either ToolError ())
runProgram command = do
  started <-
    try
      ( createProcess
          (proc (commandExecutable command) (commandArguments command))
            { std_in = Inherit
            , std_out = Inherit
            , std_err = Inherit
            }
      ) :: IO (Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle))
  case started of
    Left ioe -> pure (Left (ToolUnavailable command (T.pack (show ioe))))
    Right (_, _, _, handle) -> waitForProcess handle >>= pure . exit
  where
    exit ExitSuccess = Right ()
    exit (ExitFailure code) = Left (ToolFailed command code "")

-- ---------------------------------------------------------------------------
-- The commands
-- ---------------------------------------------------------------------------

-- | Fetch one package page into its cache file.
--
--   The saved validator goes in as @If-None-Match@: a host that still has the
--   same page answers @304@ and leaves the file alone, which is why a cached
--   page survives a resolution.  The HTTP status is on stdout so the caller can
--   tell 200 from 304 from "the host ignores validators and sent it again".
--   A missing validator file is not an error; it just makes the request
--   unconditional.
curlPage :: Text -> FilePath -> FilePath -> Command
curlPage url etagFile target =
  Command
    { commandName = "curl"
    , commandExecutable = "curl"
    , commandArguments =
        [ "--fail"
        , "--location"
        , "--silent"
        , "--show-error"
        , "--output"
        , target
        , "--etag-compare"
        , etagFile
        , "--etag-save"
        , etagFile
        , "--write-out"
        , "%{http_code}"
        , T.unpack url
        ]
    }

-- | Download a tarball.  @--fail@ turns an HTTP error into a non-zero exit,
--   which is the difference between "the file is a tarball" and "the file is a
--   page that says 404".
curlDownload :: Text -> FilePath -> Command
curlDownload url target =
  Command
    { commandName = "curl"
    , commandExecutable = "curl"
    , commandArguments =
        ["--fail", "--location", "--silent", "--show-error", "--output", target, T.unpack url]
    }

-- | Clone a repository into a directory that is either absent or empty.
--   @--quiet@ keeps progress off the terminal: the package manager prints one
--   line of its own when the clone is the reason a command is slow.
gitClone :: Text -> FilePath -> Command
gitClone url directory =
  Command
    { commandName = "git clone"
    , commandExecutable = "git"
    , commandArguments = ["clone", "--quiet", T.unpack url, directory]
    }

-- | What commit a revision names: a tag, a branch or an id, always resolved to
--   the 40 hex digits the lock pins.  @^{commit}@ asks for the commit an
--   annotated tag points at, so a tag and its commit do not disagree.
gitRevParse :: FilePath -> Text -> Command
gitRevParse directory rev =
  Command
    { commandName = "git rev-parse " <> rev
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "rev-parse", "--verify", T.unpack rev <> "^{commit}"]
    }

-- | Check a commit out, detached, in a fresh clone.  Detached because the
--   checkout is a cache entry and not a branch: nothing here is pushed.
gitCheckout :: FilePath -> Text -> Command
gitCheckout directory commit =
  Command
    { commandName = "git checkout " <> commit
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "checkout", "--quiet", "--detach", T.unpack commit]
    }

-- | Start (or reset) the branch a pull request comes from.  The clone is
--   fresh, so @-B@ only makes a retry after a failed run reproducible.
gitCreateBranch :: FilePath -> Text -> Command
gitCreateBranch directory branch =
  Command
    { commandName = "git checkout -b " <> branch
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "checkout", "--quiet", "-B", T.unpack branch]
    }

-- | Start (or reset) a branch at a commit already in the clone, which is how a
--   repeated publish continues from a branch an earlier run pushed.
gitCheckoutAt :: FilePath -> Text -> Text -> Command
gitCheckoutAt directory branch revision =
  Command
    { commandName = "git checkout -B " <> branch <> " " <> revision
    , commandExecutable = "git"
    , commandArguments =
        ["-C", directory, "checkout", "--quiet", "-B", T.unpack branch, T.unpack revision]
    }

-- | Fetch one branch into @FETCH_HEAD@ without touching the working tree.  A
--   repeated publish asks what the branch an earlier run pushed carries.
gitFetch :: FilePath -> Text -> Text -> Maybe Text -> Command
gitFetch directory target branch authorization =
  Command
    { commandName = "git fetch " <> target <> " " <> branch
    , commandExecutable = "git"
    , commandArguments =
        ["-C", directory]
          <> maybe
            []
            (\header -> ["-c", "http.extraHeader=" <> T.unpack header])
            authorization
          <> ["fetch", "--quiet", "--no-tags", T.unpack target, T.unpack branch]
    }

-- | One file of a revision on standard output: @git show rev:path@.
gitShowFile :: FilePath -> Text -> Command
gitShowFile directory revision =
  Command
    { commandName = "git show " <> revision
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "show", T.unpack revision]
    }

-- | The working tree's changes, one path per line; empty output means clean.
gitStatus :: FilePath -> Command
gitStatus directory =
  Command
    { commandName = "git status"
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "status", "--porcelain"]
    }

-- | Stage everything, including a generated page the entry changed.
gitAddAll :: FilePath -> Command
gitAddAll directory =
  Command
    { commandName = "git add"
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "add", "--all"]
    }

-- | Commit with an identity of the tool's own: a build server has no
--   @user.email@, and the commit should name what made it.  The address is
--   deliberately not a @users.noreply.github.com@ login: GitHub maps that form
--   to an account with the same name, and a tool must not attribute its
--   commits to an unrelated person.  Signing is off so a global
--   @commit.gpgsign@ cannot make a package release depend on a key.
gitCommit :: FilePath -> Text -> Command
gitCommit directory message =
  Command
    { commandName = "git commit"
    , commandExecutable = "git"
    , commandArguments =
        [ "-C"
        , directory
        , "-c"
        , "user.name=morko"
        , "-c"
        , "user.email=morko@example.invalid"
        , "-c"
        , "commit.gpgsign=false"
        , "commit"
        , "--quiet"
        , "-m"
        , T.unpack message
        ]
    }

-- | Push one branch.  The authorization header is passed with @-c@ rather
--   than put in the URL, so a failed push cannot print the token as part of
--   the address.
gitPush :: FilePath -> Text -> Text -> Maybe Text -> Command
gitPush directory target branch authorization =
  Command
    { commandName = "git push " <> target <> " " <> branch
    , commandExecutable = "git"
    , commandArguments =
        ["-C", directory]
          <> maybe
            []
            (\header -> ["-c", "http.extraHeader=" <> T.unpack header])
            authorization
          <> ["push", "--quiet", T.unpack target, T.unpack branch]
    }

-- | Extract a tarball into a directory that must already exist.
tarExtract :: FilePath -> FilePath -> Command
tarExtract archive directory =
  Command
    { commandName = "tar"
    , commandExecutable = "tar"
    , commandArguments = ["-xzf", archive, "-C", directory]
    }

-- | What an archive contains, one member per line.  @fetch@ reads this before
--   it extracts anything: a tarball is author-supplied bytes, and the paths it
--   claims are checked while nothing has been written yet.
tarList :: FilePath -> Command
tarList archive =
  Command
    { commandName = "tar -tzf"
    , commandExecutable = "tar"
    , commandArguments = ["-tzf", archive]
    }

-- | The same listing in the verbose form, whose first character is the member
--   type.  Only that character is read.
tarListVerbose :: FilePath -> Command
tarListVerbose archive =
  Command
    { commandName = "tar -tvzf"
    , commandExecutable = "tar"
    , commandArguments = ["-tvzf", archive]
    }
