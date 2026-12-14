{-# LANGUAGE OverloadedStrings #-}

-- | The cache layout: where a tarball tree and a package page live, and that
--   two different registries never share one place.
module MorkoCacheSpec (morkoCacheSpec) where

import Control.Exception (finally)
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

  it "gives two registries two directories" $ do
    let one = indexCacheDir "/cache" "https://example.test/index"
        two = indexCacheDir "/cache" "https://mirror.test/index"
    one `shouldNotBe` two
    one `shouldBe` indexCacheDir "/cache" "https://example.test/index"

  it "puts a page and its validator in the registry's directory" $ do
    let registry = "https://example.test/index"
        directory = indexCacheDir "/cache" registry
    indexPagePath "/cache" registry "tui" `shouldBe` directory </> "tui.av"
    indexEtagPath "/cache" registry "tui" `shouldBe` directory </> "tui.etag"

  it "keeps materialised packages inside the project" $
    projectPackagesDir "/work/app" `shouldBe` "/work/app" </> ".marran" </> "packages"

  -- A digest is spelled `sha256:<hex>`, and a colon is not a character a
  -- directory name may contain on Windows: a cache key is the hex alone, so
  -- the tree of a tarball, of a git URL and of a registry URL can all be
  -- created wherever `morko` runs.
  it "names every cache directory without a colon" $ do
    let digest = "sha256:" <> T.replicate 64 "a"
        paths =
          [ tarballCacheDir "/cache" digest
          , gitCacheBase "/cache" "https://example.test/repo"
          , gitCacheDir "/cache" "https://example.test/repo" (T.replicate 40 "b")
          , indexCacheDir "/cache" "https://example.test/index"
          ]
    map (filter (== ':')) paths `shouldBe` replicate (length paths) ""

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
