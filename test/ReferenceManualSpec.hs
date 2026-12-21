{-# LANGUAGE OverloadedStrings #-}

-- | The reference manual as a checked document.
--
--   Every chapter must carry the release status line, and every complete
--   example under @app/marr/reference/@ must appear verbatim as a @marr@
--   fence in the chapter named by its @NN-@ prefix.  The examples run through
--   the same differential harness as the guide:
--
--   * @NAME.out@ -- the lines the program must print, one per line;
--   * @NAME.err@ -- the diagnostic the program must be rejected with.  The
--     first line is the error code (@E0003@), the remaining non-empty lines
--     must appear in the rendered diagnostic.
module ReferenceManualSpec (referenceManualSpec) where

import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeFileName, takeExtension, (</>))
import Test.Hspec

import Strict (runSourceWithArgs)

referenceRoot :: FilePath
referenceRoot = "app/marr/reference"

manualRoot :: FilePath
manualRoot = "docs/reference-manual"

statusLine :: T.Text
statusLine = "Status: normative for release `0.2.9.9`."

chapters :: [FilePath]
chapters =
  [ "01-scope.md"
  , "02-lexical.md"
  , "03-grammar.md"
  , "04-names.md"
  , "05-types.md"
  , "06-expressions.md"
  , "07-declarations.md"
  , "08-effects.md"
  , "09-evaluation.md"
  , "10-standard-library.md"
  , "11-diagnostics.md"
  , "12-cli.md"
  , "13-artifacts.md"
  , "14-compatibility.md"
  , "15-index.md"
  ]

referenceManualSpec :: Spec
referenceManualSpec = describe "reference manual" $ do
  describe "chapters" $
    forM_ chapters $ \chapter -> do
      it (chapter ++ " has the release status line") $ do
        source <- TIO.readFile (manualRoot </> chapter)
        filter (T.isPrefixOf "Status:") (T.lines source) `shouldBe` [statusLine]

  allExamples <- runIO (discover referenceRoot)
  forM_ allExamples $ \sample -> do
    let base = dropExtension sample
        chapterPrefix = take 2 (takeFileName sample)
        chapter = [name | name <- chapters, chapterPrefix `isPrefixOf` name]
    exampleText <- runIO (TIO.readFile sample)
    chapterText <- runIO $
      case chapter of
        [name] -> Just <$> TIO.readFile (manualRoot </> name)
        _ -> pure Nothing
    expectedOutput <- runIO (readOptional (base ++ ".out"))
    expectedError <- runIO (readOptional (base ++ ".err"))
    case chapterText of
      Nothing ->
        it (takeFileName sample ++ " names its chapter") $
          expectationFailure $
            "no chapter matches the prefix " ++ chapterPrefix ++ " of " ++ sample
      Just source -> do
        it (takeFileName sample ++ " appears verbatim in its chapter") $
          fences source `shouldSatisfy` elem (normalise exampleText)
        case (expectedOutput, expectedError) of
          (Just output, Nothing) ->
            it (takeFileName sample ++ " prints its published output") $ do
              result <- runSourceWithArgs sample "" [] exampleText
              case cleanOutput result of
                Left err -> expectationFailure $ "the example failed: " ++ err
                Right printed ->
                  printed `shouldBe` lines (T.unpack output)
          (Nothing, Just diagnostic) ->
            it (takeFileName sample ++ " is rejected as documented") $ do
              result <- runSourceWithArgs sample "" [] exampleText
              case result of
                Right output -> expectationFailure $
                  "the example was expected to fail, but it printed:\n" ++ output
                Left err -> do
                  let expectedLines = filter (not . null) (lines (T.unpack diagnostic))
                  case expectedLines of
                    [] -> expectationFailure $
                      "empty error expectation: " ++ base ++ ".err"
                    code : notes -> do
                      err `shouldSatisfy` (code `isInfixOf`)
                      mapM_ (\note -> err `shouldSatisfy` (note `isInfixOf`)) notes
          (Just _, Just _) ->
            it (takeFileName sample ++ " has one expectation") $
              expectationFailure $ "both .out and .err exist for " ++ sample
          (Nothing, Nothing) ->
            it (takeFileName sample ++ " has an expectation") $
              expectationFailure $ "write " ++ base ++ ".out or .err"

discover :: FilePath -> IO [FilePath]
discover directory = do
  entries <- listDirectory directory
  pure
    [ directory </> entry
    | entry <- sort entries
    , takeExtension entry == ".marr"
    ]

-- | The bodies of every @```marr@ fence in a chapter, without the fences.
fences :: T.Text -> [T.Text]
fences = go . T.lines . normalise
  where
    go [] = []
    go (line : rest)
      | T.strip line == "```marr" =
          let (body, remaining) = break ((== "```") . T.strip) rest
          in normalise (T.unlines body) : go (drop 1 remaining)
      | otherwise = go rest

normalise :: T.Text -> T.Text
normalise = T.dropWhileEnd (== '\n') . T.replace "\r\n" "\n"

cleanOutput :: Either String String -> Either String [String]
cleanOutput (Left err) = Left err
cleanOutput (Right output) =
  let ls = lines output
      violations = filter ("EVENT-VIOLATION" `isInfixOf`) ls
      printed = filter (not . isReport) ls
  in if null violations then Right printed else Left (unlines violations)
  where
    isReport line = "EVENTS:" `isInfixOf` line || "EVENT-VIOLATION" `isInfixOf` line

readOptional :: FilePath -> IO (Maybe T.Text)
readOptional path = do
  exists <- doesFileExist path
  if exists then Just <$> TIO.readFile path else pure Nothing
