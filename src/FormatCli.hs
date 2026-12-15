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
          let results = [ (file, src, formatText file src) | (file, src) <- pairs ]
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
  src <- TE.decodeUtf8 <$> BS.getContents
  case formatText "<stdin>" src of
    Left err -> do
      hPutStrLn stderr
        (T.unpack (renderParseErrorIn (sourceMapFor "<stdin>" src) err))
      exitWith (ExitFailure 3)
    Right out
      | check -> unless (out == src) (putStrLn "-" >> exitWith (ExitFailure 1))
      | otherwise -> BS.putStr (TE.encodeUtf8 out)

readFmtSource :: FilePath -> IO T.Text
readFmtSource path = TE.decodeUtf8 <$> BS.readFile path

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
