{-# LANGUAGE OverloadedStrings #-}

-- | The @morko@ command line: which word is a command, which is an argument
--   and which is a flag.
module MorkoCliSpec (morkoCliSpec) where

import Data.Either (isLeft)
import qualified Data.Text as T
import Test.Hspec

import Color (ColorChoice(..))
import Completions (Shell(..))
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

    it "reads doc with one name" $ do
      fmap optionCommand (parseMorkoOptions ["doc", "greeting"])
        `shouldBe` Right (MorkoDoc "greeting")
      problemOf ["doc"] `shouldBe` "`doc` needs a declaration name"
      problemOf ["doc", "a", "b"] `shouldBe` "`doc` takes one declaration name"

    it "reads docs with an output directory" $ do
      fmap optionCommand (parseMorkoOptions ["docs", "--out", "docs"])
        `shouldBe` Right (MorkoDocs "docs")
      problemOf ["docs"] `shouldBe` "`docs` needs `--out DIR`"

    it "reads publish" $
      fmap optionCommand (parseMorkoOptions ["publish"])
        `shouldBe` Right MorkoPublish

    it "reads init with and without a name" $ do
      fmap optionCommand (parseMorkoOptions ["init"]) `shouldBe` Right (MorkoInit Nothing)
      fmap optionCommand (parseMorkoOptions ["init", "widgets"])
        `shouldBe` Right (MorkoInit (Just "widgets"))

    it "refuses two names for init" $
      problemOf ["init", "a", "b"] `shouldBe` "`init` takes at most one directory name"

    it "reads yank with a version" $
      fmap optionCommand (parseMorkoOptions ["yank", "tui@0.1.0"])
        `shouldBe` Right (MorkoYank "tui" "0.1.0")

    it "refuses yank without a version" $
      problemOf ["yank", "tui"] `shouldBe` "`yank` needs `<name>@<version>`"

    it "refuses yank without a name" $
      problemOf ["yank", "@0.1.0"] `shouldBe` "`yank` needs a package name before `@`"

    it "refuses yank with two specifications" $
      problemOf ["yank", "tui@0.1.0", "map@1.0.0"] `shouldBe` "`yank` takes one `<name>@<version>`"

    it "refuses an unknown command" $
      problemOf ["frobnicate"] `shouldBe` "unknown command `frobnicate`"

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

    it "reads index site with the directory it writes" $
      fmap optionCommand (parseMorkoOptions ["index", "site", "--out", "_site"])
        `shouldBe` Right (MorkoIndex (IndexSite "_site"))

    it "refuses index site without --out" $
      problemOf ["index", "site"] `shouldBe` "`index site` needs `--out DIR`"

    it "refuses --out elsewhere" $
      problemOf ["index", "build", "--out", "_site"]
        `shouldBe` "`--out` is only for `index site` and `docs`"

    it "refuses --out without a directory" $
      problemOf ["index", "site", "--out"] `shouldBe` "`--out` needs a directory"

    it "refuses a bare index" $
      problemOf ["index"] `shouldBe` "`index` needs `build`, `check` or `site`"

    it "refuses an unknown index command" $
      problemOf ["index", "publish"] `shouldBe` "unknown `index` command `publish`"

    it "refuses --build elsewhere" $
      problemOf ["check", "--build"] `shouldBe` "`--build` is only for `index check`"

  describe "list" $ do
    it "prints the project's packages by default" $
      fmap optionCommand (parseMorkoOptions ["list"])
        `shouldBe` Right (MorkoList (List False False Nothing False))

    it "reads --registry for the catalog" $
      fmap optionCommand (parseMorkoOptions ["list", "--registry"])
        `shouldBe` Right (MorkoList (List True False Nothing False))

    it "reads a bare name as one package's versions" $
      fmap optionCommand (parseMorkoOptions ["list", "tui"])
        `shouldBe` Right (MorkoList (List True False (Just "tui") False))

    it "reads --local as one row of the project" $
      fmap optionCommand (parseMorkoOptions ["list", "--local", "range"])
        `shouldBe` Right (MorkoList (List False True (Just "range") False))

    it "keeps the name with --registry" $
      fmap optionCommand (parseMorkoOptions ["list", "range", "--registry"])
        `shouldBe` Right (MorkoList (List True False (Just "range") False))

    it "reads --format av in both spellings" $ do
      fmap optionCommand (parseMorkoOptions ["list", "--format", "av"])
        `shouldBe` Right (MorkoList (List False False Nothing True))
      fmap optionCommand (parseMorkoOptions ["list", "--format=av"])
        `shouldBe` Right (MorkoList (List False False Nothing True))

    it "refuses two names" $
      problemOf ["list", "tui", "core"] `shouldBe` "`list` takes at most one package name"

    it "refuses the registry and the project at once" $
      problemOf ["list", "--registry", "--local", "range"]
        `shouldBe` "`list` takes either `--registry` or `--local`, not both"

    it "refuses --local without a name" $
      problemOf ["list", "--local"]
        `shouldBe` "`--local` filters one package: `morko list --local <name>`"

    it "refuses an unknown format" $
      problemOf ["list", "--format", "json"]
        `shouldBe` "unknown `list` format `json`: expected av"

    it "refuses --format without a value" $
      problemOf ["list", "--format"] `shouldBe` "`--format` needs a value: av"

    it "refuses list flags elsewhere" $ do
      problemOf ["build", "--registry"] `shouldBe` "`--registry` is only for `list`"
      problemOf ["check", "--local", "tui"] `shouldBe` "`--local` is only for `list`"
      problemOf ["fetch", "--format", "av"] `shouldBe` "`--format` is only for `list`"

  describe "publish and yank flags" $ do
    it "defaults the index to the built-in repository" $
      fmap optionIndex (parseMorkoOptions ["publish"])
        `shouldBe` Right "https://github.com/Fancryer/marran-index"

    it "takes the index from --index" $
      fmap optionIndex (parseMorkoOptions ["publish", "--index", "https://github.com/me/index"])
        `shouldBe` Right "https://github.com/me/index"

    it "takes the token from --token" $
      fmap optionToken (parseMorkoOptions ["publish", "--token", "secret"])
        `shouldBe` Right (Just "secret")

    it "reads --dry-run" $ do
      let options = parseMorkoOptions ["yank", "tui@0.1.0", "--dry-run"]
      fmap optionDryRun options `shouldBe` Right True
      fmap optionCommand options `shouldBe` Right (MorkoYank "tui" "0.1.0")

    it "refuses --index without a url" $
      problemOf ["publish", "--index"] `shouldBe` "`--index` needs a url"

    it "refuses --token without a value" $
      problemOf ["publish", "--token"] `shouldBe` "`--token` needs a value"

    it "refuses --dry-run for a command that does not publish" $
      problemOf ["build", "--dry-run"] `shouldBe` "`--dry-run` is only for `publish` and `yank`"

    it "refuses --token for a command that does not publish" $
      problemOf ["build", "--token", "secret"] `shouldBe` "`--token` is only for `publish` and `yank`"

    it "refuses --index for a command that does not publish" $
      problemOf ["build", "--index", "https://github.com/me/index"]
        `shouldBe` "`--index` is only for `publish` and `yank`"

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

    it "reads --color in both spellings" $ do
      fmap optionColor (parseMorkoOptions ["--color=always", "check"])
        `shouldBe` Right ColorAlways
      fmap optionColor (parseMorkoOptions ["--color", "never", "build"])
        `shouldBe` Right ColorNever

    it "defaults to automatic colour" $
      fmap optionColor (parseMorkoOptions ["check"]) `shouldBe` Right ColorAuto

    it "refuses an unknown colour mode" $
      problemOf ["--color", "sometimes"] `shouldBe`
        "unknown colour mode `sometimes`: expected auto, always or never"

    it "refuses a colour flag without a value" $
      problemOf ["check", "--color"] `shouldBe`
        "`--color` needs a value: auto, always or never"

    it "reads completions with a shell" $ do
      fmap optionCommand (parseMorkoOptions ["completions", "bash"])
        `shouldBe` Right (MorkoCompletions Bash)
      fmap optionCommand (parseMorkoOptions ["completions", "pwsh"])
        `shouldBe` Right (MorkoCompletions Pwsh)

    it "refuses an unknown or missing shell" $ do
      parseMorkoOptions ["completions", "tcsh"] `shouldSatisfy` isLeft
      parseMorkoOptions ["completions"] `shouldSatisfy` isLeft

    it "refuses an unknown flag" $
      problemOf ["build", "--frozen"] `shouldBe` "unknown flag `--frozen`"

-- ---------------------------------------------------------------------------

problemOf :: [String] -> T.Text
problemOf args = case parseMorkoOptions args of
  Left problem -> problem
  Right options -> "the line was accepted as " <> T.pack (show (optionCommand options))
