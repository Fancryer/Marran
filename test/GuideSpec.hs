{-# LANGUAGE OverloadedStrings #-}

-- | The examples of the user guide, run exactly as they are published.
--
--   An example is a complete @.marr@ file whose header is @module Main@; a
--   helper module next to it is not an example and is skipped.  The expected
--   output lives in a sidecar file with the same name:
--
--   * @NAME.out@ -- the lines the program must print, one per line;
--   * @NAME.err@ -- the diagnostic the program must be rejected with.  The
--     first line is the error code (@E0007@), the remaining non-empty lines
--     must appear in the rendered diagnostic;
--   * @NAME.in@  -- standard input, if the program reads it;
--   * @NAME.args@ -- one argument per line, passed after @--@.
--
--   A missing sidecar is a pending example, not a failure: the guide is being
--   written chapter by chapter, and an example without an expectation is not
--   a test yet.  A sidecar that disagrees with the program is a failure.
module GuideSpec (guideSpec) where

import Control.Monad (forM, forM_)
import Data.List (isInfixOf, sort)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (makeRelative, replaceExtension, takeExtension, (</>))
import Test.Hspec

import Platform (skipOnWindows)
import Strict (runSourceWithArgs)

-- | The directory that holds the guide examples.
guideRoot :: FilePath
guideRoot = "app/marr/guide"

guideSpec :: Spec
guideSpec = describe "guide examples" $ do
  samples <- runIO (discover guideRoot)
  forM_ samples $ \sample -> do
    expectedOutput <- runIO (readOptional (replaceExtension sample "out"))
    expectedError <- runIO (readOptional (replaceExtension sample "err"))
    case (expectedOutput, expectedError) of
      (Just output, Nothing) -> do
        stdinText <- runIO (readIfPresent (replaceExtension sample "in"))
        args <- runIO (readArguments (replaceExtension sample "args"))
        it (relative sample ++ " prints its published output") $
          exampleGuard sample $ do
            result <- runExample sample stdinText args
            case cleanOutput result of
              Left err -> expectationFailure $ "the example failed: " ++ err
              Right printed ->
                printed `shouldBe` lines (T.unpack output)
      (Nothing, Just diagnostic) -> do
        stdinText <- runIO (readIfPresent (replaceExtension sample "in"))
        args <- runIO (readArguments (replaceExtension sample "args"))
        it (relative sample ++ " is rejected as documented") $ do
          result <- runExample sample stdinText args
          case result of
            Right output -> expectationFailure $
              "the example was expected to fail, but it printed:\n" ++ output
            Left err -> do
              let expectedLines = filter (not . null) (lines (T.unpack diagnostic))
              case expectedLines of
                [] -> expectationFailure $ "empty error expectation: " ++ replaceExtension sample "err"
                code : notes -> do
                  err `shouldSatisfy` (code `isInfixOf`)
                  mapM_ (\note -> err `shouldSatisfy` (note `isInfixOf`)) notes
      (Just _, Just _) ->
        it (relative sample ++ " has one expectation") $
          expectationFailure $ "both .out and .err exist for " ++ sample
      (Nothing, Nothing) ->
        it (relative sample ++ " has an expectation") $
          pendingWith $ "write " ++ replaceExtension sample "out"
                        ++ " or " ++ replaceExtension sample "err"

-- | Examples whose subject is the host, not the language: they write to
--   @\/tmp@ or start a process, and Windows has neither.  The guard keeps the
--   failure honest: on a Unix host the list costs nothing.
exampleGuard :: FilePath -> IO () -> IO ()
exampleGuard sample
  | slashed `elem` hostOnly = skipOnWindows "this example needs a Unix host"
  | otherwise = id
  where
    slashed = map (\c -> if c == '\\' then '/' else c) sample
    hostOnly = ["app/marr/guide/16-stdlib/system.marr"]

-- | Every @.marr@ file under the guide directory whose header declares
--   @Main@.  Files are visited in a stable order so the report does not move
--   between runs.
discover :: FilePath -> IO [FilePath]
discover root = do
  exists <- doesDirectoryExist root
  if not exists then pure [] else sort <$> walk root
  where
    walk directory = do
      entries <- listDirectory directory
      paths <- forM entries $ \entry -> do
        let path = directory </> entry
        if hidden entry
          then pure []
          else do
            isDir <- doesDirectoryExist path
            if isDir
              then walk path
              else if takeExtension path == ".marr"
                then do
                  header <- T.stripStart . T.takeWhile (/= '\n') <$> TIO.readFile path
                  pure [path | "module Main" `T.isPrefixOf` header]
                else pure []
      pure (concat paths)

hidden :: FilePath -> Bool
hidden name = case name of
  '.' : _ -> True
  _       -> False

-- | Run one example through the same front end and interpreter as @run@.
runExample :: FilePath -> T.Text -> [String] -> IO (Either String String)
runExample path stdinText args = do
  source <- TIO.readFile path
  runSourceWithArgs path (T.unpack stdinText) args source

-- | Drop the interpreter's event reports and turn a violation into a failure.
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

readIfPresent :: FilePath -> IO T.Text
readIfPresent path = maybe "" id <$> readOptional path

readArguments :: FilePath -> IO [String]
readArguments path = maybe [] (lines . T.unpack) <$> readOptional path

relative :: FilePath -> FilePath
relative = makeRelative guideRoot
