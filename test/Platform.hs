-- | Tests whose subject is a Unix host rather than the language.
--
--   A few examples ask the operating system for something Windows does not
--   have: a shell named @sh@, or the @/tmp@ directory.  They are marked
--   pending instead of failed there, so the Windows gate stays about the code
--   and the pending list is the record of what the platform cannot run.
module Platform (skipOnWindows) where

import System.Info (os)
import Test.Hspec (pendingWith)

-- | Nothing happens on Windows; on every other host the test runs.
skipOnWindows :: String -> IO () -> IO ()
skipOnWindows reason action
  | os == "mingw32" = pendingWith reason
  | otherwise = action
