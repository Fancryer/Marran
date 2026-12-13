{-# LANGUAGE OverloadedStrings #-}

-- | Running the three tools @morko@ borrows from the machine (D19).
--
--   The index is a git clone, a tarball is a @curl@ download and a @tar@
--   extraction.  Each command is a vector of arguments, never a shell line, so
--   a package name or a URL cannot become a command.  A tool that cannot be
--   started is reported by name, and a tool that fails is reported with its
--   exit code and whatever it said on stderr.
--
--   This module is deliberately small: it knows how to spell the commands the
--   rest of @morko@ needs, and how to run one.  It does not know what a package
--   is.
module Morko.Tool (
  Command(..),
  ToolError(..),
  renderToolError,
  runCommand,
  gitClone,
  gitFetch,
  gitShow,
  curlDownload,
  tarExtract
) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)

-- | One invocation.  'commandName' is what a message calls it, because "git"
--   alone does not say which operation failed.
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

-- ---------------------------------------------------------------------------
-- The commands
-- ---------------------------------------------------------------------------

-- | Clone the index repository into its cache directory.  The clone is shallow:
--   the registry is read, not developed in, and history would be dead weight.
gitClone :: Text -> FilePath -> Command
gitClone url directory =
  Command
    { commandName = "git clone"
    , commandExecutable = "git"
    , commandArguments = ["clone", "--quiet", "--depth", "1", T.unpack url, directory]
    }

-- | Refresh the clone.  Nothing is checked out: the pages are read with
--   'gitShow', so a failed fetch leaves the old tree usable.
gitFetch :: FilePath -> Command
gitFetch directory =
  Command
    { commandName = "git fetch"
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "fetch", "--quiet", "--depth", "1", "origin"]
    }

-- | Read one file out of the fetched index.  The path is relative to the
--   repository root and is never allowed to start with @/@ or contain @..@.
gitShow :: FilePath -> FilePath -> Command
gitShow directory path =
  Command
    { commandName = "git show"
    , commandExecutable = "git"
    , commandArguments = ["-C", directory, "show", "FETCH_HEAD:" <> path]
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

-- | Extract a tarball into a directory that must already exist.
tarExtract :: FilePath -> FilePath -> Command
tarExtract archive directory =
  Command
    { commandName = "tar"
    , commandExecutable = "tar"
    , commandArguments = ["-xzf", archive, "-C", directory]
    }
