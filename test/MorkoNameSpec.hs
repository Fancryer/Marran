{-# LANGUAGE OverloadedStrings #-}

-- | The package-name rules of D11, checked against the keyword table rather
--   than against a second copy of it.
module MorkoNameSpec (morkoNameSpec) where

import Control.Monad (forM_)
import qualified Data.Text as T
import Test.Hspec

import Morko.Name (isPackageName, packageNameProblem)

morkoNameSpec :: Spec
morkoNameSpec = describe "package names" $ do
  it "accepts a lowercase name with separators" $
    forM_ ["tui", "my-pkg", "my_pkg", "a1", "x", T.replicate 64 "a"] $
      \name -> isPackageName name `shouldBe` True

  it "accepts the standard library's dotted names" $
    forM_ ["std.core", "std.tui"] $ \name -> isPackageName name `shouldBe` True

  it "rejects a name that does not start with a lowercase letter" $
    forM_ ["", "Tui", "1tui", "-tui", "_tui", "tui.x"] $
      \name -> isPackageName name `shouldBe` False

  it "rejects a separator in the wrong place" $
    forM_ ["tui-", "tui_", "tui--x", "tui__x", "tui-_x", "tui_-x"] $
      \name -> isPackageName name `shouldBe` False

  it "rejects a character outside the alphabet" $
    forM_ ["tu i", "tui!", "tu\233", "tui/", "tui:x"] $
      \name -> isPackageName name `shouldBe` False

  it "rejects a name longer than 64 characters" $
    isPackageName (T.replicate 65 "a") `shouldBe` False

  it "keeps `std.` to the standard library" $
    forM_ ["std.", "std.core.tui", "stdx.core"] $
      \name -> isPackageName name `shouldBe` False

  it "reserves every keyword" $
    forM_ ["type", "match", "module", "import", "effect", "pattern"] $
      \name -> isPackageName name `shouldBe` False

  it "reserves the native scope and the tools" $
    forM_ ["native", "std", "marran", "morko", "marr"] $
      \name -> isPackageName name `shouldBe` False

  it "says why a name is rejected" $
    packageNameProblem "Tui" `shouldSatisfy` (/= Nothing)
