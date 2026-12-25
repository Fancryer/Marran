{-# LANGUAGE OverloadedStrings #-}

-- | The tool layer: the argument vectors, and what a failure looks like.
--
--   The commands are checked as text so a change to an invocation is visible
--   here rather than only in a network run.  The runner is checked with
--   commands that need no network: a true, a false and a name that is not a
--   program.  The capturing runner and the inheriting one are checked apart,
--   because they answer differently on purpose.
module MorkoToolSpec (morkoToolSpec) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Morko.Tool

morkoToolSpec :: Spec
morkoToolSpec = describe "tools" $ do
  describe "commands" $ do
    it "fetches a page with its saved validator" $
      facts (curlPage "https://example.test/index/tui.av" "/cache/tui.etag" "/cache/tui.av")
        `shouldBe` ( "curl"
                   , [ "--fail"
                     , "--location"
                     , "--silent"
                     , "--show-error"
                     , "--output"
                     , "/cache/tui.av"
                     , "--etag-compare"
                     , "/cache/tui.etag"
                     , "--etag-save"
                     , "/cache/tui.etag"
                     , "--write-out"
                     , "%{http_code}"
                     , "https://example.test/index/tui.av"
                     ]
                   )

    it "downloads a tarball with failures as exit codes" $
      facts (curlDownload "https://example.test/a.tar.gz" "/cache/a.tar.gz")
        `shouldBe` ( "curl"
                   , [ "--fail"
                     , "--location"
                     , "--silent"
                     , "--show-error"
                     , "--output"
                     , "/cache/a.tar.gz"
                     , "https://example.test/a.tar.gz"
                     ]
                   )

    it "extracts into a directory" $
      facts (tarExtract "/cache/a.tar.gz" "/cache/a")
        `shouldBe` ("tar", ["-xzf", "/cache/a.tar.gz", "-C", "/cache/a"])

    it "clones a repository quietly" $
      facts (gitClone "https://example.test/shared" "/cache/one")
        `shouldBe` ("git clone", ["clone", "--quiet", "https://example.test/shared", "/cache/one"])

    it "asks for the commit behind a revision" $
      facts (gitRevParse "/cache/one" "v1.2")
        `shouldBe` ("git rev-parse v1.2", ["-C", "/cache/one", "rev-parse", "--verify", "v1.2^{commit}"])

    it "checks a commit out detached" $
      facts (gitCheckout "/cache/one" "abc123")
        `shouldBe` ("git checkout abc123", ["-C", "/cache/one", "checkout", "--quiet", "--detach", "abc123"])

    it "commits with a tool identity that is not a GitHub account" $
      facts (gitCommit "/cache/one" "Publish range 0.1.0")
        `shouldBe` ( "git commit"
                   , [ "-C", "/cache/one"
                     , "-c", "user.name=morko"
                     , "-c", "user.email=morko@example.invalid"
                     , "-c", "commit.gpgsign=false"
                     , "commit", "--quiet", "-m", "Publish range 0.1.0"
                     ]
                   )

  describe "runCommand" $ do
    it "returns the output of a command that succeeds" $ do
      result <- runCommand (Command "true" "true" [])
      result `shouldBe` Right ""

    it "reports a non-zero exit with the code" $ do
      result <- runCommand (Command "false" "false" [])
      result `shouldBe` Left (ToolFailed (Command "false" "false" []) 1 "")

    it "reports a command that is not a program" $ do
      result <- runCommand (Command "missing" "morko-no-such-program" [])
      case result of
        Left (ToolUnavailable _ reason) -> T.null reason `shouldBe` False
        other -> expectationFailure ("unexpected result: " <> show other)

  describe "runProgram" $ do
    it "succeeds without a word of its own" $ do
      result <- runProgram (Command "true" "true" [])
      result `shouldBe` Right ()

    it "reports a non-zero exit with the code, and nothing else" $ do
      result <- runProgram (Command "false" "false" [])
      result `shouldBe` Left (ToolFailed (Command "false" "false" []) 1 "")

    it "names a command that is not a program" $ do
      result <- runProgram (Command "missing" "morko-no-such-program" [])
      case result of
        Left (ToolUnavailable command _) -> commandName command `shouldBe` "missing"
        other -> expectationFailure ("unexpected result: " <> show other)

    it "names the command in an error" $
      renderToolError (ToolFailed (Command "curl" "curl" []) 22 "HTTP error")
        `shouldBe` "curl failed with exit code 22: HTTP error"

    it "says which tool could not be started" $
      renderToolError (ToolUnavailable (Command "curl" "curl" []) "not found")
        `shouldBe` "cannot run curl: not found"

facts :: Command -> (Text, [String])
facts command = (commandName command, commandArguments command)
