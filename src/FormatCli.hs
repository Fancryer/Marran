{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The @marran fmt@ command: which files it rewrites, what @--check@ reports,
--   and how a parse failure leaves the tree alone (D20–D22).
--
--   The command lives in the library, next to 'Format', so the test suite can
--   call it: the layout rules are tested on every example, and the command's
--   exit codes are tested without a built executable.
module FormatCli (
    runFmt
  , fmtFiles
  , duplicates
  ) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.List (nub, sort)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.FilePath ((</>), takeExtension)
import System.IO (hPutStrLn, stderr)

import Format (formatText)
import Parser (renderParseErrorIn, sourceMapFor)

-- | @fmt@: rewrite source files in place, or report the ones that are not
--   canonical.  Every file is formatted before the first one is written, so a
--   parse failure leaves the tree alone (D22).
runFmt :: Bool -> [FilePath] -> IO ()
runFmt check paths
  | paths == ["-"] = fmtStdin check
  | "-" `elem` paths =
      badInput "`-` cannot be combined with other paths"
  | null paths =
      badInput "fmt needs a file, a directory or `-`"
  | otherwise = do
      files <- concat <$> mapM fmtFiles paths
      case duplicates files of
        (dup : _) -> badInput ("the same file is named twice: " ++ dup)
        [] -> do
          pairs <- mapM (\file -> (,) file <$> readFmtSource file) files
          case [ (file, problem) | (file, Left problem) <- pairs ] of
            ((_, problem) : _) -> do
              hPutStrLn stderr problem
              exitWith (ExitFailure 3)
            [] -> do
              let sources = [ (file, src) | (file, Right src) <- pairs ]
                  results = [ (file, src, formatText file src) | (file, src) <- sources ]
              case [ (file, src, err) | (file, src, Left err) <- results ] of
                ((file, src, err) : _) -> do
                  hPutStrLn stderr
                    (T.unpack (renderParseErrorIn (sourceMapFor file src) err))
                  exitWith (ExitFailure 3)
                [] -> do
                  let changed = [ (file, out)
                                | (file, src, Right out) <- results, out /= src ]
                  if check
                    then do
                      mapM_ (putStrLn . fst) changed
                      unless (null changed) (exitWith (ExitFailure 1))
                    else mapM_ (\(file, out) -> BS.writeFile file (TE.encodeUtf8 out)) changed

-- | @fmt -@: standard input in, standard output out.
fmtStdin :: Bool -> IO ()
fmtStdin check = do
  bytes <- BS.getContents
  case decodeSource "<stdin>" bytes of
    Left problem -> badSource problem
    Right src -> case formatText "<stdin>" src of
      Left err -> do
        hPutStrLn stderr
          (T.unpack (renderParseErrorIn (sourceMapFor "<stdin>" src) err))
        exitWith (ExitFailure 3)
      Right out
        | check -> unless (out == src) (putStrLn "-" >> exitWith (ExitFailure 1))
        | otherwise -> BS.putStr (TE.encodeUtf8 out)

-- | The text of a source, or why the formatter cannot read it.  A formatter
--   works on text, so a file that is not UTF-8 is refused rather than guessed
--   at, and an unreadable file is named with the operating system's reason.
--   Both are source errors: nothing has been written when either is reported.
readFmtSource :: FilePath -> IO (Either String T.Text)
readFmtSource path = do
  outcome <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure $ case outcome of
    Left problem -> Left (show problem)
    Right bytes -> decodeSource path bytes

decodeSource :: FilePath -> BS.ByteString -> Either String T.Text
decodeSource name bytes = case TE.decodeUtf8' bytes of
  Left _ -> Left (name ++ ": the file is not valid UTF-8")
  Right src -> Right src

-- | A source the formatter cannot decode is a source error, like a lexer
--   failure: nothing is written, and the exit code says so.
badSource :: String -> IO a
badSource problem = do
  hPutStrLn stderr problem
  exitWith (ExitFailure 3)

-- | The files a path names: itself, or the @*.marr@ files below a directory in
--   sorted order.  Dot-directories are skipped, and @.marran/@ among them.
fmtFiles :: FilePath -> IO [FilePath]
fmtFiles path = do
  isDir <- doesDirectoryExist path
  if isDir then walk path else pure [path]
  where
    walk dir = do
      entries <- sort <$> listDirectory dir
      found <- mapM visit [ e | e <- entries, visible e ]
      pure (concat found)
      where
        visit e = do
          let full = dir </> e
          isDir <- doesDirectoryExist full
          if isDir
            then walk full
            else pure [ full | takeExtension full == ".marr" ]
    visible ('.' : _) = False
    visible _ = True

-- | The paths named more than once, in the order of their first naming.
duplicates :: [String] -> [String]
duplicates xs = [ x | x <- nub xs, length (filter (== x) xs) > 1 ]

badInput :: String -> IO a
badInput message = do
  hPutStrLn stderr message
  exitWith (ExitFailure 2)
