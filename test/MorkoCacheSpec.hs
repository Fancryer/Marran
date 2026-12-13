{-# LANGUAGE OverloadedStrings #-}

-- | The cache layout: where a tarball tree and an index clone live, and that
--   two different URLs never share one place.
module MorkoCacheSpec (morkoCacheSpec) where

import Control.Exception (finally)
import Data.Text (Text)
import qualified Data.Text as T
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import Test.Hspec

import Morko.Cache

morkoCacheSpec :: Spec
morkoCacheSpec = describe "cache" $ do
  it "keys a tarball tree by the hex of its digest" $
    tarballCacheDir "/cache" ("sha256:" <> T.replicate 64 "a")
      `shouldBe` "/cache" </> "packages" </> T.unpack (T.replicate 64 "a")

  it "gives two URLs two clones" $ do
    let one = indexCloneDir "/cache" "https://example.test/index"
        two = indexCloneDir "/cache" "https://mirror.test/index"
    one `shouldNotBe` two
    one `shouldBe` indexCloneDir "/cache" "https://example.test/index"

  it "puts a page under the clone's index directory" $
    indexPagePath "/cache/clone" "tui" `shouldBe` "/cache/clone" </> "index" </> "tui.av"

  it "keeps materialised packages inside the project" $
    projectPackagesDir "/work/app" `shouldBe` "/work/app" </> ".marran" </> "packages"

  it "honours XDG_CACHE_HOME" $
    withEnv "XDG_CACHE_HOME" (Just "/tmp/opencode/xdg-cache") $ do
      root <- cacheRoot
      root `shouldBe` "/tmp/opencode/xdg-cache" </> "marr"

  it "ends in `marr` when XDG_CACHE_HOME is unset" $
    withEnv "XDG_CACHE_HOME" Nothing $ do
      root <- cacheRoot
      T.isSuffixOf "marr" (T.pack root) `shouldBe` True
      T.null (T.pack root) `shouldBe` False

withEnv :: String -> Maybe FilePath -> IO a -> IO a
withEnv name value action = do
  previous <- lookupEnv name
  case value of
    Just path -> setEnv name path
    Nothing -> unsetEnv name
  action `finally` restore previous
  where
    restore previous = case previous of
      Just path -> setEnv name path
      Nothing -> unsetEnv name
