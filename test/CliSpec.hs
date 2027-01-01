{-# LANGUAGE OverloadedStrings #-}

module CliSpec (cliSpec) where

import Data.Either (isLeft)
import Data.List (isInfixOf)
import Test.Hspec

import Cli
import Color (ColorChoice(..))
import Completions (Shell(..))

plain :: Command -> CliOptions
plain = \c -> CliOptions Nothing Nothing EngineTroll False ColorAuto c [] []

withInput :: Maybe FilePath -> Maybe FilePath -> Command -> CliOptions
withInput config input = \c -> CliOptions config input EngineTroll False ColorAuto c [] []

cliSpec :: Spec
cliSpec = describe "CLI options" $ do

  it "defaults to running the configured program" $
    parseCliOptions [] `shouldBe` Right (plain (CommandRun Nothing []))

  it "reads --config and --input-file" $
    parseCliOptions ["--config", "marr.av", "--input-file", "src/Main.marr"]
      `shouldBe` Right (withInput (Just "marr.av") (Just "src/Main.marr") (CommandRun Nothing []))

  it "reads the short input-file form" $
    parseCliOptions ["-i", "src/Main.marr", "--run"]
      `shouldBe` Right (withInput Nothing (Just "src/Main.marr") (CommandRun Nothing []))

  it "reads --run with an explicit target" $
    parseCliOptions ["--run", "app/marr/scoping.marr"]
      `shouldBe`
        Right (plain (CommandRun (Just "app/marr/scoping.marr") []))

  it "reads run with program arguments" $
    parseCliOptions ["run", "file.marr", "--", "--verbose", "input.dat"]
      `shouldBe`
        Right (plain
          (CommandRun (Just "file.marr") ["--verbose", "input.dat"]))

  it "reads run with only program arguments" $
    parseCliOptions ["--run", "--", "x"]
      `shouldBe` Right (plain (CommandRun Nothing ["x"]))

  it "reads test with its default target" $
    parseCliOptions ["test"]
      `shouldBe` Right (plain (CommandTest Nothing []))

  it "reads test with a target and program arguments" $
    parseCliOptions ["test", "spec.marr", "--", "-q"]
      `shouldBe`
        Right (plain
          (CommandTest (Just "spec.marr") ["-q"]))

  it "reads test with only program arguments" $
    parseCliOptions ["test", "--", "x"]
      `shouldBe` Right (plain (CommandTest Nothing ["x"]))

  it "resolves the test target from the command line" $ do
    testTarget (plain (CommandRun Nothing [])) Nothing
      `shouldBe` "tests.marr"
    testTarget (withInput Nothing (Just "explicit.marr") (CommandRun Nothing [])) Nothing
      `shouldBe` "explicit.marr"
    testTarget (withInput Nothing (Just "explicit.marr") (CommandRun Nothing []))
      (Just "positional.marr")
      `shouldBe` "positional.marr"

  it "rejects extra arguments after test" $
    parseCliOptions ["test", "a", "b"] `shouldSatisfy` isLeft

  it "reads check" $
    parseCliOptions ["check", "file.marr"]
      `shouldBe` Right (plain (CommandCheck (Just "file.marr")))

  it "reads build" $
    parseCliOptions ["build", "file.marr"]
      `shouldBe` Right (plain (CommandBuild (Just "file.marr")))

  it "reads build without a target" $
    parseCliOptions ["build"]
      `shouldBe` Right (plain (CommandBuild Nothing))

  it "reads doc with a declaration name" $ do
    parseCliOptions ["doc", "greeting"]
      `shouldBe` Right (plain (CommandDoc "greeting"))
    parseCliOptions ["doc", "pkg::Main::greeting"]
      `shouldBe` Right (plain (CommandDoc "pkg::Main::greeting"))
    parseCliOptions ["doc"] `shouldSatisfy` isLeft
    parseCliOptions ["doc", "a", "b"] `shouldSatisfy` isLeft

  it "reads docs" $ do
    parseCliOptions ["docs"] `shouldBe` Right (plain CommandDocs)
    parseCliOptions ["docs", "x"] `shouldSatisfy` isLeft

  it "reads --version" $
    parseCliOptions ["--version"]
      `shouldBe` Right (plain CommandVersion)

  it "reads -V" $
    parseCliOptions ["-V"]
      `shouldBe` Right (plain CommandVersion)

  it "rejects arguments after --version" $
    parseCliOptions ["--version", "extra"] `shouldSatisfy` isLeft

  it "prints the usage for --help" $
    parseCliOptions ["--help"] `shouldBe` Right (plain CommandHelp)

  it "prints the usage for -h" $
    parseCliOptions ["-h"] `shouldBe` Right (plain CommandHelp)

  it "prints the usage for run --help" $
    parseCliOptions ["run", "--help"] `shouldBe` Right (plain CommandHelp)

  it "prints the usage for any command with --help" $
    parseCliOptions ["build", "--help"] `shouldBe` Right (plain CommandHelp)

  it "leaves --help after -- to the program" $
    parseCliOptions ["run", "file.marr", "--", "--help"]
      `shouldBe` Right (plain (CommandRun (Just "file.marr") ["--help"]))

  it "selects the interpreter with --interpreter" $
    parseCliOptions ["--interpreter", "run", "file.marr"]
      `shouldBe`
        Right (CliOptions Nothing Nothing EngineInterpreter False ColorAuto
          (CommandRun (Just "file.marr") []) [] [])

  it "traces a TROLL run with --vm-trace" $
    parseCliOptions ["run", "--vm-trace", "file.marr"]
      `shouldBe`
        Right (CliOptions Nothing Nothing EngineTroll True ColorAuto
          (CommandRun (Just "file.marr") []) [] [])

  it "reads repeatable --allow-foreign names" $ do
    parseCliOptions ["--allow-foreign=sqlite", "--allow-foreign", "db", "check", "file.marr"]
      `shouldBe` Right
        ((plain (CommandCheck (Just "file.marr")))
          { cliAllowForeign = ["sqlite", "db"] })
    parseCliOptions ["--allow-foreign"] `shouldSatisfy` isLeft
    parseCliOptions ["--allow-foreign="] `shouldSatisfy` isLeft

  it "reads --color in both spellings" $ do
    parseCliOptions ["--color=always", "check", "file.marr"] `shouldBe`
      Right ((plain (CommandCheck (Just "file.marr"))) { cliColor = ColorAlways })
    parseCliOptions ["--color", "never", "check"] `shouldBe`
      Right ((plain (CommandCheck Nothing)) { cliColor = ColorNever })

  it "reads warning toggles in different spellings" $
    parseCliOptions
      [ "--warn", "unused.bindings"
      , "--no-warn=unused.fields"
      , "--warn=unused.imports"
      ]
      `shouldBe`
        Right (plain (CommandRun Nothing []))
          { cliWarnings =
              [ WarnEnable "unused.bindings"
              , WarnDisable "unused.fields"
              , WarnEnable "unused.imports"
              ]
          }

  it "keeps warning toggles in command line order" $
    parseCliOptions ["--warn", "unused.fields", "--no-warn", "unused.fields"]
      `shouldBe`
        Right (plain (CommandRun Nothing []))
          { cliWarnings =
              [ WarnEnable "unused.fields"
              , WarnDisable "unused.fields"
              ]
          }

  it "rejects a missing warning group" $ do
    parseCliOptions ["--warn"] `shouldSatisfy` isLeft
    parseCliOptions ["--no-warn"] `shouldSatisfy` isLeft

  it "rejects an unknown colour mode" $ do
    parseCliOptions ["--color", "sometimes"] `shouldSatisfy` isLeft
    parseCliOptions ["--color"] `shouldSatisfy` isLeft

  it "reads dump with a phase and a target" $
    parseCliOptions ["dump", "infer", "file.marr"]
      `shouldBe`
        Right (plain
          (CommandDump PhaseInfer FormatPretty (Just "file.marr")))

  it "reads dump with a format" $
    parseCliOptions ["dump", "parse", "--format", "sexp"]
      `shouldBe`
        Right (plain
          (CommandDump PhaseParse FormatSexp Nothing))

  it "reads dump bamse with a target" $
    parseCliOptions ["dump", "bamse", "file.bamse"]
      `shouldBe` Right (plain (CommandBamse (Just "file.bamse") False))

  it "reads dump bamse --check" $
    parseCliOptions ["dump", "bamse", "--check", "file.bamse"]
      `shouldBe` Right (plain (CommandBamse (Just "file.bamse") True))

  it "reads dump with a format and a target" $
    parseCliOptions ["dump", "infer", "--format", "sexp", "file.marr"]
      `shouldBe`
        Right (plain
          (CommandDump PhaseInfer FormatSexp (Just "file.marr")))

  it "reads bench" $
    parseCliOptions ["bench", "--csv", "out.csv"]
      `shouldBe` Right (plain (CommandBench ["--csv", "out.csv"]))

  it "leaves the benchmark arguments for criterion" $
    parseCliOptions ["--bench", "--csv", "out.csv"]
      `shouldBe` Right (plain (CommandBench ["--csv", "out.csv"]))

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

  it "reads new with its project name" $
    parseCliOptions ["new", "hello"]
      `shouldBe` Right (plain (CommandNew "hello"))

  it "refuses new without a name" $
    parseCliOptions ["new"] `shouldSatisfy` isLeft

  it "refuses new with a flag in place of a name" $
    parseCliOptions ["new", "--x"] `shouldSatisfy` isLeft

  it "reads fmt with its paths" $
    parseCliOptions ["fmt", "a.marr", "lib"]
      `shouldBe` Right (plain (CommandFmt False ["a.marr", "lib"]))

  it "takes --check out of the paths wherever it stands" $
    parseCliOptions ["fmt", "a.marr", "--check", "b.marr"]
      `shouldBe` Right (plain (CommandFmt True ["a.marr", "b.marr"]))

  it "reads standard input as the only path of fmt" $
    parseCliOptions ["fmt", "-"]
      `shouldBe` Right (plain (CommandFmt False ["-"]))

  it "reads completions with a shell, in any case" $ do
    parseCliOptions ["completions", "bash"]
      `shouldBe` Right (plain (CommandCompletions Bash))
    parseCliOptions ["completions", "ZSH"]
      `shouldBe` Right (plain (CommandCompletions Zsh))

  it "refuses an unknown or missing shell" $ do
    parseCliOptions ["completions", "tcsh"] `shouldSatisfy` isLeft
    parseCliOptions ["completions"] `shouldSatisfy` isLeft

  it "rejects two commands" $
    parseCliOptions ["--run", "--bench"] `shouldSatisfy` isLeft

  it "rejects unknown options" $
    parseCliOptions ["--nope"] `shouldSatisfy` isLeft

  it "names warning flags in the usage text" $
    usage `shouldSatisfy` ("--warn unused.<group>" `isInfixOf`)

  it "rejects extra arguments after --run" $
    parseCliOptions ["--run", "a", "b"] `shouldSatisfy` isLeft
