{-# LANGUAGE OverloadedStrings #-}

module LspStdlibCacheSpec (lspStdlibCacheSpec) where

import qualified Data.Text.IO as TIO
import System.Directory (
    createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory,
    removePathForcibly, withCurrentDirectory
  )
import System.FilePath ((</>))
import Test.Hspec

import Lsp.StdlibCache (materializeAt, openableAt)

lspStdlibCacheSpec :: Spec
lspStdlibCacheSpec = describe "lsp stdlib cache" $ do
  it "writes an embedded source where the editor can open it" $ do
    root <- freshDirectory
    let file = embeddedBytes
        source = "module Bytes\n"
    written <- materializeAt root file source
    written `shouldBe` root </> file
    doesFileExist written `shouldReturn` True
    TIO.readFile written `shouldReturn` source
    removePathForcibly root

  it "keeps the source current when the compiler changes" $ do
    root <- freshDirectory
    let file = embeddedBytes
    _ <- materializeAt root file "old\n"
    written <- materializeAt root file "new\n"
    TIO.readFile written `shouldReturn` "new\n"
    removePathForcibly root

  it "leaves a file that exists in the project alone" $ do
    root <- freshDirectory
    let project = root </> "project"
        file = project </> embeddedBytes
    createDirectoryIfMissing True (project </> "packages" </> "std.text" </> "src")
    TIO.writeFile file "module Bytes\n"
    opened <- openableAt (root </> "cache") (\_ -> Just "cache copy\n") file
    opened `shouldBe` file
    TIO.readFile opened `shouldReturn` "module Bytes\n"
    removePathForcibly root

  it "does not cache a path that is not part of the embedded library" $ do
    root <- freshDirectory
    let file = root </> "main.marr"
    opened <- openableAt (root </> "cache") (\_ -> Just "not embedded\n") file
    opened `shouldBe` file
    doesFileExist opened `shouldReturn` False
    doesDirectoryExist (root </> "cache") `shouldReturn` False
    removePathForcibly root

  it "opens the cached copy of an embedded path" $ do
    root <- freshDirectory
    let file = embeddedBytes
        source = "module Bytes\n"
    -- Run from an empty directory: inside the compiler checkout the real
    -- source exists at this path, and opening it there is the right answer.
    opened <- withCurrentDirectory root $
      openableAt (root </> "cache") (\path -> if path == file then Just source else Nothing) file
    opened `shouldBe` root </> "cache" </> file
    TIO.readFile opened `shouldReturn` source
    removePathForcibly root

-- | The embedded source path in the platform spelling.
embeddedBytes :: FilePath
embeddedBytes = "packages" </> "std.text" </> "src" </> "bytes.marr"

-- | A directory of its own, removed by the caller.
freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      let dir = tmp </> ("marran-lsp-cache-" <> show n)
      exists <- doesDirectoryExist dir
      if exists then go tmp (n + 1) else do
        createDirectoryIfMissing True dir
        pure dir
