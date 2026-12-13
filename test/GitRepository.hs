{-# LANGUAGE OverloadedStrings #-}

-- | A repository built by the test, for the git half of the package manager.
--
--   The fetching layer takes a URL as it is, so a test needs no server: what a
--   real manifest must carry (@https://@) is the manifest reader's business
--   and is checked where it is read.  A host without @git@ marks the subject
--   pending instead of failing the suite.
module GitRepository (
  withRepository,
  withTemporary,
  gitIn,
  skipWithoutGit
) where

import Control.Exception (finally)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , findExecutable
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcessWithExitCode)
import Test.Hspec (expectationFailure, pendingWith)

-- | A repository with one commit, tagged @v1@, whose manifest calls it
--   @shared@ 0.4.0.  The action sees the temporary directory and the
--   repository inside it.
withRepository :: (FilePath -> FilePath -> IO a) -> IO a
withRepository action = withTemporary $ \dir -> skipWithoutGit $ do
  let repo = dir </> "shared"
  createDirectoryIfMissing True (repo </> "src")
  writeFile (repo </> "morko.av") "name \"shared\"\nversion \"0.4.0\"\nmarr \"^0.2.9\"\n"
  writeFile (repo </> "src" </> "Shared.marr") "module Shared where\n"
  _ <- gitIn "init --quiet" repo
  _ <- gitIn "add ." repo
  _ <- gitIn "commit --quiet -m initial" repo
  _ <- gitIn "tag v1" repo
  action dir repo

-- | A directory that is removed when the action ends.
withTemporary :: (FilePath -> IO a) -> IO a
withTemporary action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "morko-git-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removePathForcibly path

-- | Run git in a repository and keep its output.  An identity is passed on
--   every call, because a build server has no @user.email@ and a commit would
--   otherwise fail for a reason that is not the code.
gitIn :: String -> FilePath -> IO String
gitIn arguments repo = do
  (code, output, err) <-
    readProcessWithExitCode
      "git"
      (["-C", repo, "-c", "user.name=Morko", "-c", "user.email=morko@example.test"] <> words arguments)
      ""
  case code of
    ExitSuccess -> pure output
    ExitFailure status -> do
      expectationFailure
        ("git " <> arguments <> " failed with " <> show status <> ": " <> err)
      pure ""

-- | Nothing happens without @git@; the examples that need it are pending.
skipWithoutGit :: IO a -> IO a
skipWithoutGit action = do
  found <- findExecutable "git"
  case found of
    Just _ -> action
    Nothing -> do
      pendingWith "git is not on PATH"
      action
