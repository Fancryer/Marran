{-# LANGUAGE OverloadedStrings #-}

-- | Running the three tools @morko@ borrows from the machine (D19).
--
--   A page is a @curl@ request, a tarball is a @curl@ download and a @tar@
--   extraction, and @publish@ is @curl@ plus @git@.  Each command is a vector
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
  tarExtract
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

-- | Extract a tarball into a directory that must already exist.
tarExtract :: FilePath -> FilePath -> Command
tarExtract archive directory =
  Command
    { commandName = "tar"
    , commandExecutable = "tar"
    , commandArguments = ["-xzf", archive, "-C", directory]
    }
