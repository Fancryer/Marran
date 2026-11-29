module CliSpec (cliSpec) where

import Data.Either (isLeft)
import Test.Hspec

import Cli

cliSpec :: Spec
cliSpec = describe "CLI options" $ do

  it "defaults to the example suite" $
    parseCliOptions [] `shouldBe` Right (CliOptions Nothing Nothing CommandSuite)

  it "reads --config and --input-file" $
    parseCliOptions ["--config", "marr.av", "--input-file", "src/Main.marr"]
      `shouldBe` Right (CliOptions (Just "marr.av") (Just "src/Main.marr") CommandSuite)

  it "reads the short input-file form" $
    parseCliOptions ["-i", "src/Main.marr", "--run"]
      `shouldBe` Right (CliOptions Nothing (Just "src/Main.marr") (CommandRun Nothing))

  it "reads --run with an explicit target" $
    parseCliOptions ["--run", "app/marr/scoping.marr"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandRun (Just "app/marr/scoping.marr")))

  it "leaves the benchmark arguments for criterion" $
    parseCliOptions ["--bench", "--csv", "out.csv"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBench ["--csv", "out.csv"]))

  it "rejects a missing --config argument" $
    parseCliOptions ["--config"] `shouldSatisfy` isLeft

  it "rejects a missing --input-file argument" $
    parseCliOptions ["-i"] `shouldSatisfy` isLeft

  it "rejects two commands" $
    parseCliOptions ["--run", "--bench"] `shouldSatisfy` isLeft

  it "rejects unknown options" $
    parseCliOptions ["--nope"] `shouldSatisfy` isLeft

  it "rejects extra arguments after --run" $
    parseCliOptions ["--run", "a", "b"] `shouldSatisfy` isLeft
