{-# LANGUAGE OverloadedStrings #-}

-- | The deterministic source tarball: the same tree must give the same bytes,
--   and the bytes must be a tarball the @tar@ on @PATH@ can extract.
module MorkoTarSpec (morkoTarSpec) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, sort)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , doesFileExist
  , findExecutable
  , setModificationTime
  )
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Hspec

import GitRepository (withTemporary)
import Morko.Tar

morkoTarSpec :: Spec
morkoTarSpec = describe "tarball" $ do
  it "is deterministic" $ withTemporary $ \directory -> do
    writeFixture directory
    first <- archiveBytes <$> expectArchive directory
    second <- archiveBytes <$> expectArchive directory
    first `shouldBe` second

  it "ignores a file's timestamp" $ withTemporary $ \directory -> do
    writeFixture directory
    first <- archiveBytes <$> expectArchive directory
    setModificationTime (directory </> "morko.av") (posixSecondsToUTCTime 1000000)
    second <- archiveBytes <$> expectArchive directory
    second `shouldBe` first

  it "sorts the entries by their archive path" $ withTemporary $ \directory -> do
    writeFixture directory
    archive <- expectArchive directory
    archiveEntries archive `shouldBe` sort (archiveEntries archive)

  it "keeps `morko.av` at the root and includes a directory entry" $ withTemporary $ \directory -> do
    writeFixture directory
    archive <- expectArchive directory
    archiveEntries archive `shouldSatisfy` elem "morko.av"
    archiveEntries archive `shouldSatisfy` elem "src/"
    archiveEntries archive `shouldSatisfy` elem "src/Widgets.marr"

  it "leaves `.git`, `.marran` and `morko.lock` out" $ withTemporary $ \directory -> do
    writeFixture directory
    createDirectory (directory </> ".git")
    writeFile (directory </> ".git" </> "config") "[core]\n"
    createDirectory (directory </> ".marran")
    writeFile (directory </> ".marran" </> "packages") "not part of a package\n"
    writeFile (directory </> "morko.lock") "{ packages: [] }\n"
    archive <- expectArchive directory
    let names = map T.unpack (archiveEntries archive)
    names `shouldSatisfy` (not . any (".git" `isInfixOf`))
    names `shouldSatisfy` (not . any (".marran" `isInfixOf`))
    names `shouldSatisfy` (not . elem "morko.lock")

  it "refuses a symlink instead of following or storing it" $ withTemporary $ \directory -> do
    writeFixture directory
    created <-
      try (createFileLink (directory </> "morko.av") (directory </> "link")) ::
        IO (Either IOException ())
    case created of
      Left _ -> pendingWith "this machine does not let the test make a symlink"
      Right () -> do
        result <- buildArchive directory
        result `shouldSatisfy` isSymlinkError

  it "extracts with the tar on PATH" $ withTemporary $ \directory -> do
    writeFixture directory
    archive <- expectArchive directory
    tar <- findExecutable "tar"
    case tar of
      Nothing -> pendingWith "tar is not on PATH"
      Just program -> do
        let path = directory </> "package.tar.gz"
            out = directory </> "out"
        BS.writeFile path (archiveBytes archive)
        createDirectory out
        (code, _, err) <-
          readProcessWithExitCode program ["-xzf", path, "-C", out] ""
        when (code /= ExitSuccess) (expectationFailure err)
        doesFileExist (out </> "morko.av") `shouldReturn` True
        doesFileExist (out </> "src" </> "Widgets.marr") `shouldReturn` True

  it "carries a path longer than ustar's name field" $ withTemporary $ \directory -> do
    let deep = T.intercalate "/" (replicate 6 (T.replicate 20 "a"))
        relative = T.unpack deep </> "Long.marr"
    createDirectoryIfMissing True (directory </> T.unpack deep)
    writeFile (directory </> "morko.av") "name: \"deep\"\n"
    writeFile (directory </> relative) "module Long where\n"
    archive <- expectArchive directory
    archiveEntries archive `shouldSatisfy` elem (deep <> "/Long.marr")
    tar <- findExecutable "tar"
    case tar of
      Nothing -> pendingWith "tar is not on PATH"
      Just program -> do
        let path = directory </> "deep.tar.gz"
            out = directory </> "out"
        BS.writeFile path (archiveBytes archive)
        createDirectory out
        (code, _, err) <-
          readProcessWithExitCode program ["-xzf", path, "-C", out] ""
        when (code /= ExitSuccess) (expectationFailure err)
        doesFileExist (out </> relative) `shouldReturn` True

writeFixture :: FilePath -> IO ()
writeFixture directory = do
  createDirectoryIfMissing True (directory </> "src")
  writeFile (directory </> "morko.av") "name: \"tui\"\nversion: \"0.1.0\"\n"
  writeFile (directory </> "src" </> "Widgets.marr") "module Widgets where\n"

expectArchive :: FilePath -> IO Archive
expectArchive directory = do
  result <- buildArchive directory
  case result of
    Left err -> do
      expectationFailure (T.unpack (renderTarError err))
      fail "no archive"
    Right archive -> pure archive

isSymlinkError :: Either TarError Archive -> Bool
isSymlinkError (Left (TarSymlink _)) = True
isSymlinkError _ = False
