{-# LANGUAGE OverloadedStrings #-}

-- | The @morko@ command line: which word is a command, which is an argument
--   and which is a flag.
module MorkoCliSpec (morkoCliSpec) where

import qualified Data.Text as T
import Test.Hspec

import Morko.Cli

morkoCliSpec :: Spec
morkoCliSpec = describe "the morko command line" $ do
  describe "commands" $ do
    it "reads --version and -V" $ do
      fmap optionCommand (parseMorkoOptions ["--version"]) `shouldBe` Right MorkoVersion
      fmap optionCommand (parseMorkoOptions ["-V"]) `shouldBe` Right MorkoVersion

    it "refuses --version with a command" $
      problemOf ["build", "--version"] `shouldBe` "`--version` takes no command"

    it "reads the four commands that take no argument" $
      map (fmap optionCommand . parseMorkoOptions)
        [["check"], ["fetch"], ["build"], ["update"]]
        `shouldBe` [ Right MorkoCheck
                   , Right MorkoFetch
                   , Right MorkoBuild
                   , Right (MorkoUpdate Nothing)
                   ]

    it "reads the package name of update" $
      fmap optionCommand (parseMorkoOptions ["update", "tui"])
        `shouldBe` Right (MorkoUpdate (Just "tui"))

    it "reads remove" $
      fmap optionCommand (parseMorkoOptions ["remove", "tui"])
        `shouldBe` Right (MorkoRemove "tui")

    it "refuses remove without a name" $
      problemOf ["remove"] `shouldBe` "`remove` needs a package name"

    it "refuses an unknown command" $
      problemOf ["publish"] `shouldBe` "unknown command `publish`"

    it "refuses an empty command line" $
      problemOf [] `shouldBe` "no command"

  describe "add" $ do
    it "reads a name without a range" $
      fmap optionCommand (parseMorkoOptions ["add", "tui"])
        `shouldBe` Right (MorkoAdd (AddRegistry "tui" Nothing))

    it "reads a name and a range" $
      fmap optionCommand (parseMorkoOptions ["add", "tui@^0.1"])
        `shouldBe` Right (MorkoAdd (AddRegistry "tui" (Just "^0.1")))

    it "leaves an empty range to the command" $
      fmap optionCommand (parseMorkoOptions ["add", "tui@"])
        `shouldBe` Right (MorkoAdd (AddRegistry "tui" (Just "")))

    it "reads a path without a name" $
      fmap optionCommand (parseMorkoOptions ["add", "--path", "../local"])
        `shouldBe` Right (MorkoAdd (AddPath "../local" Nothing))

    it "reads a path with a name" $
      fmap optionCommand (parseMorkoOptions ["add", "--path", "../local", "local"])
        `shouldBe` Right (MorkoAdd (AddPath "../local" (Just "local")))

    it "refuses a path without a directory" $
      problemOf ["add", "--path"] `shouldBe` "`--path` needs a directory"

    it "refuses two names for one path" $
      problemOf ["add", "--path", "../a", "x", "y"]
        `shouldBe` "`add --path` takes at most one name"

    it "reads a git dependency" $
      fmap optionCommand
        (parseMorkoOptions
          ["add", "--git", "https://example.test/shared", "--rev", "v1.2", "shared"])
        `shouldBe` Right (MorkoAdd (AddGit "https://example.test/shared" "v1.2" "shared"))

    it "refuses add --git without a revision" $
      problemOf ["add", "--git", "https://example.test/shared", "shared"]
        `shouldBe` "`add --git` needs `--rev <rev>`"

    it "refuses add --git without a name" $
      problemOf ["add", "--git", "https://example.test/shared", "--rev", "v1.2"]
        `shouldBe` "`add --git` needs a package name"

    it "refuses a revision without a repository" $
      problemOf ["add", "--rev", "v1.2", "shared"]
        `shouldBe` "`--rev` is only for `add --git`"

    it "refuses a path and a repository at once" $
      problemOf
        ["add", "--path", "../local", "--git", "https://example.test/shared", "--rev", "v1.2", "shared"]
        `shouldBe` "`add` takes either `--path` or `--git`, not both"

    it "refuses a git url without an argument" $
      problemOf ["add", "--git"] `shouldBe` "`--git` needs a url"

    it "refuses add without a package name" $
      problemOf ["add"] `shouldBe` "`add` needs a package name"

    it "refuses two package names" $
      problemOf ["add", "tui", "core"] `shouldBe` "`add` takes one package name"

  describe "index" $ do
    it "reads index build" $
      fmap optionCommand (parseMorkoOptions ["index", "build"])
        `shouldBe` Right (MorkoIndex IndexBuild)

    it "reads index check" $
      fmap optionCommand (parseMorkoOptions ["index", "check"])
        `shouldBe` Right (MorkoIndex (IndexCheck False))

    it "reads --build for index check" $
      fmap optionCommand (parseMorkoOptions ["index", "check", "--build"])
        `shouldBe` Right (MorkoIndex (IndexCheck True))

    it "refuses a bare index" $
      problemOf ["index"] `shouldBe` "`index` needs `build` or `check`"

    it "refuses an unknown index command" $
      problemOf ["index", "publish"] `shouldBe` "unknown `index` command `publish`"

    it "refuses --build elsewhere" $
      problemOf ["check", "--build"] `shouldBe` "`--build` is only for `index check`"

  describe "flags" $ do
    it "accepts a flag before the command" $ do
      let options = parseMorkoOptions ["--locked", "build"]
      fmap optionLocked options `shouldBe` Right True
      fmap optionCommand options `shouldBe` Right MorkoBuild

    it "accepts a flag after the argument" $ do
      let options = parseMorkoOptions ["add", "tui", "--offline"]
      fmap optionOffline options `shouldBe` Right True
      fmap optionCommand options `shouldBe` Right (MorkoAdd (AddRegistry "tui" Nothing))

    it "takes the manifest from --manifest" $
      fmap optionManifest (parseMorkoOptions ["--manifest", "sub/morko.av", "build"])
        `shouldBe` Right "sub/morko.av"

    it "defaults the manifest to the working directory" $
      fmap optionManifest (parseMorkoOptions ["build"]) `shouldBe` Right "morko.av"

    it "refuses a manifest flag without a file" $
      problemOf ["build", "--manifest"] `shouldBe` "`--manifest` needs a file"

    it "refuses an unknown flag" $
      problemOf ["build", "--frozen"] `shouldBe` "unknown flag `--frozen`"

-- ---------------------------------------------------------------------------

problemOf :: [String] -> T.Text
problemOf args = case parseMorkoOptions args of
  Left problem -> problem
  Right options -> "the line was accepted as " <> T.pack (show (optionCommand options))
