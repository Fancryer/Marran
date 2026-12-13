{-# LANGUAGE OverloadedStrings #-}

-- | The registry address: the built-in one, the override order and what it
--   refuses.
module MorkoRegistrySpec (morkoRegistrySpec) where

import qualified Data.Text as T
import Test.Hspec

import Morko.Registry

morkoRegistrySpec :: Spec
morkoRegistrySpec = describe "registry" $ do
  it "has one built-in address" $
    defaultRegistry `shouldBe` "https://fancryer.github.io/marran-index/"

  it "prefers the environment over the configuration" $
    registryFrom (Just "https://env.test/index") (Just "https://config.test/index")
      `shouldBe` "https://env.test/index/"

  it "takes the configuration when the environment is unset" $
    registryFrom Nothing (Just "https://config.test/index") `shouldBe` "https://config.test/index/"

  it "takes the configuration when the environment is empty" $
    registryFrom (Just "   ") (Just "https://config.test/index") `shouldBe` "https://config.test/index/"

  it "falls back to the built-in address" $
    registryFrom Nothing Nothing `shouldBe` defaultRegistry

  it "adds one trailing slash and no more" $ do
    normaliseBase "https://example.test/index" `shouldBe` "https://example.test/index/"
    normaliseBase "https://example.test/index/" `shouldBe` "https://example.test/index/"

  it "puts a page under the base" $
    pageUrl "https://example.test/index" "tui" `shouldBe` "https://example.test/index/tui.av"

  it "accepts https and a local file index" $ do
    registryProblem "https://example.test/index" `shouldBe` Nothing
    registryProblem "file:///srv/index" `shouldBe` Nothing

  it "rejects an address without a supported scheme" $
    registryProblem "example.test/index" `shouldSatisfy` maybe False (T.isInfixOf "`https://`")

  it "rejects an empty address" $
    registryProblem "  " `shouldSatisfy` maybe False (T.isInfixOf "empty")

  it "rejects whitespace inside the address" $
    registryProblem "https://example.test/my index" `shouldSatisfy` maybe False (T.isInfixOf "whitespace")
