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
      `shouldBe` Right (CliOptions Nothing (Just "src/Main.marr") (CommandRun Nothing []))

  it "reads --run with an explicit target" $
    parseCliOptions ["--run", "app/marr/scoping.marr"]
      `shouldBe`
        Right (CliOptions Nothing Nothing (CommandRun (Just "app/marr/scoping.marr") []))

  it "reads run with program arguments" $
    parseCliOptions ["run", "file.marr", "--", "--verbose", "input.dat"]
      `shouldBe`
        Right (CliOptions Nothing Nothing
          (CommandRun (Just "file.marr") ["--verbose", "input.dat"]))

  it "reads run with only program arguments" $
    parseCliOptions ["--run", "--", "x"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandRun Nothing ["x"]))

  it "reads test with its default target" $
    parseCliOptions ["test"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandTest Nothing []))

  it "reads test with a target and program arguments" $
    parseCliOptions ["test", "spec.marr", "--", "-q"]
      `shouldBe`
        Right (CliOptions Nothing Nothing
          (CommandTest (Just "spec.marr") ["-q"]))

  it "reads test with only program arguments" $
    parseCliOptions ["test", "--", "x"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandTest Nothing ["x"]))

  it "resolves the test target from the command line" $ do
    testTarget (CliOptions Nothing Nothing CommandSuite) Nothing
      `shouldBe` "tests.marr"
    testTarget (CliOptions Nothing (Just "explicit.marr") CommandSuite) Nothing
      `shouldBe` "explicit.marr"
    testTarget (CliOptions Nothing (Just "explicit.marr") CommandSuite)
      (Just "positional.marr")
      `shouldBe` "positional.marr"

  it "rejects extra arguments after test" $
    parseCliOptions ["test", "a", "b"] `shouldSatisfy` isLeft

  it "reads check" $
    parseCliOptions ["check", "file.marr"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandCheck (Just "file.marr")))

  it "reads build" $
    parseCliOptions ["build", "file.marr"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBuild (Just "file.marr")))

  it "reads build without a target" $
    parseCliOptions ["build"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBuild Nothing))

  it "reads --version" $
    parseCliOptions ["--version"]
      `shouldBe` Right (CliOptions Nothing Nothing CommandVersion)

  it "reads -V" $
    parseCliOptions ["-V"]
      `shouldBe` Right (CliOptions Nothing Nothing CommandVersion)

  it "rejects arguments after --version" $
    parseCliOptions ["--version", "extra"] `shouldSatisfy` isLeft

  it "reads dump with a phase and a target" $
    parseCliOptions ["dump", "infer", "file.marr"]
      `shouldBe`
        Right (CliOptions Nothing Nothing
          (CommandDump PhaseInfer FormatPretty (Just "file.marr")))

  it "reads dump with a format" $
    parseCliOptions ["dump", "parse", "--format", "sexp"]
      `shouldBe`
        Right (CliOptions Nothing Nothing
          (CommandDump PhaseParse FormatSexp Nothing))

  it "reads dump bamse with a target" $
    parseCliOptions ["dump", "bamse", "file.bamse"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBamse (Just "file.bamse") False))

  it "reads dump bamse --check" $
    parseCliOptions ["dump", "bamse", "--check", "file.bamse"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBamse (Just "file.bamse") True))

  it "reads dump with a format and a target" $
    parseCliOptions ["dump", "infer", "--format", "sexp", "file.marr"]
      `shouldBe`
        Right (CliOptions Nothing Nothing
          (CommandDump PhaseInfer FormatSexp (Just "file.marr")))

  it "reads bench" $
    parseCliOptions ["bench", "--csv", "out.csv"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBench ["--csv", "out.csv"]))

  it "leaves the benchmark arguments for criterion" $
    parseCliOptions ["--bench", "--csv", "out.csv"]
      `shouldBe` Right (CliOptions Nothing Nothing (CommandBench ["--csv", "out.csv"]))

  it "rejects a missing --config argument" $
    parseCliOptions ["--config"] `shouldSatisfy` isLeft

  it "rejects a missing --input-file argument" $
    parseCliOptions ["-i"] `shouldSatisfy` isLeft

  it "rejects a missing dump phase" $
    parseCliOptions ["dump"] `shouldSatisfy` isLeft

  it "rejects an unknown dump phase" $
    parseCliOptions ["dump", "bogus"] `shouldSatisfy` isLeft

  it "rejects a missing format name" $
    parseCliOptions ["dump", "infer", "--format"] `shouldSatisfy` isLeft

  it "rejects two commands" $
    parseCliOptions ["--run", "--bench"] `shouldSatisfy` isLeft

  it "rejects unknown options" $
    parseCliOptions ["--nope"] `shouldSatisfy` isLeft

  it "rejects extra arguments after --run" $
    parseCliOptions ["--run", "a", "b"] `shouldSatisfy` isLeft
