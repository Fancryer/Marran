{-# LANGUAGE OverloadedStrings #-}

-- | The completion tables and the scripts they generate.  Both binaries read
--   one table per program, the help text reads the same table, and every word
--   in it has to reach every shell.
module CompletionsSpec (completionsSpec) where

import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Cli (marranCompletion, usage)
import Completions
import Morko.Cli (morkoCompletion, usageLines)

firstOf :: [a] -> a
firstOf (x : _) = x
firstOf [] = error "CompletionsSpec: expected a non-empty list"

completionsSpec :: Spec
completionsSpec = describe "completions" $ do

  describe "shells" $ do
    it "reads the four names, in any case" $
      map parseShell ["bash", "zsh", "fish", "pwsh", "Bash", "PWSH"]
        `shouldBe` [Just Bash, Just Zsh, Just Fish, Just Pwsh, Just Bash, Just Pwsh]

    it "rejects anything else" $
      parseShell "tcsh" `shouldBe` Nothing

    it "renders the name it reads" $
      map renderShell [minBound .. maxBound]
        `shouldBe` ["bash", "zsh", "fish", "pwsh"]

  describe "generated scripts" $
    forM_ tables $ \(program, spec) ->
      forM_ [minBound .. maxBound] $ \shell ->
        it (T.unpack program <> " " <> renderShell shell <> " names every command and flag") $ do
          let script = completionScript spec shell
          script `shouldSatisfy` T.isSuffixOf "\n"
          script `shouldSatisfy` T.isInfixOf (firstOf (specPrograms spec))
          forM_ (map fst (specCommands spec)) $ \command ->
            script `shouldSatisfy` T.isInfixOf command
          forM_ [name | (name, _, _) <- specOptions spec] $ \option ->
            mentionsOption shell script option `shouldBe` True

  describe "fixed values" $
    forM_ tables $ \(program, spec) ->
      forM_ [minBound .. maxBound] $ \shell ->
        it (T.unpack program <> " " <> renderShell shell <> " offers the values of a fixed option") $
          forM_ [values | (_, _, FixedValues values) <- specOptions spec] $ \values ->
            forM_ values $ \value ->
              completionScript spec shell `shouldSatisfy` T.isInfixOf value

  describe "help" $ do
    it "lists every command and flag of the marran table" $
      helpCovers marranCompletion (T.pack usage)

    it "lists every command and flag of the morko table" $
      helpCovers morkoCompletion (T.unlines usageLines)

    it "shows the value of an option that takes one" $ do
      let help = T.unlines (helpSections marranCompletion)
      help `shouldSatisfy` T.isInfixOf "--color auto|always|never"
      help `shouldSatisfy` T.isInfixOf "--config FILE"

-- | The two tables, with the word the failure message names.
tables :: [(Text, CompletionSpec)]
tables = [("marran", marranCompletion), ("morko", morkoCompletion)]

-- | Every command and flag of the table appears in the help text.
helpCovers :: CompletionSpec -> Text -> Expectation
helpCovers spec help = do
  forM_ (map fst (specCommands spec)) $ \command ->
    help `shouldSatisfy` T.isInfixOf command
  forM_ [name | (name, _, _) <- specOptions spec] $ \option ->
    help `shouldSatisfy` T.isInfixOf option

-- | Fish writes a long flag as @-l config@ and a short one as @-s i@; the
--   other three shells keep the spelling of the command line.
mentionsOption :: Shell -> Text -> Text -> Bool
mentionsOption Fish script option
  | Just long <- T.stripPrefix "--" option = ("-l " <> long) `T.isInfixOf` script
  | Just short <- T.stripPrefix "-" option = ("-s " <> short) `T.isInfixOf` script
  | otherwise = option `T.isInfixOf` script
mentionsOption _ script option = option `T.isInfixOf` script
