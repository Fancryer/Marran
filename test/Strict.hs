{-# LANGUAGE OverloadedStrings #-}

-- | The suite's programs run on the machine, not the interpreter.
--
--   Every helper here is the one a spec used to call, but it asks for
--   'ViaTrollRequired': a program whose entry unit has no compiled @main@ is a
--   failure rather than a silent interpreted run.  'uncompiled' is the
--   explicit list of programs the machine cannot compile yet; such a program is
--   run by the interpreter so its assertion still holds, and the list is where
--   the remaining work is recorded.
--
--   The list only shrinks.  A program whose key is on it but which now compiles
--   fails its test, so an entry cannot stay behind after the compiler learns
--   the construct.
module Strict
  ( uncompiled
  , runProgram
  , runProgramWithInput
  , runSource
  , runSourceWithInput
  , runSourceWithArgs
  , runSourceOnce
  ) where

import Control.Monad (when)
import Data.Bits (xor)
import Data.Char (isDigit, ord)
import Data.List (isPrefixOf)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Numeric (showHex)
import System.FilePath (isAbsolute, takeDirectory, takeFileName)
import Test.Hspec (expectationFailure)

import Suite
  ( Backend(..)
  , Failure(..)
  , noCompiledMainMessage
  , runProgramWithInputAndArgsOn
  , runSourceDetailedOn
  , withModuleHeader
  )

-- | The programs the machine leaves to the interpreter, by the key the test
--   uses: @program <name>@ for a bundled example, @source <path>@ for a source
--   a test keeps beside its assertion, and @fixture <family>/<file>#<digits>@
--   for a program a helper writes into a fresh temporary directory.
--
--   An entry belongs here when the entry unit's @main@ is outside the compiled
--   subset: a @resume@ captured by a snapshot is the one construct left, and
--   the compiler's per-declaration fallback already covers a call to such a
--   declaration from compiled code, so the entry only needs this list when
--   @main@ itself is what it cannot compile.  The list is empty now: every
--   program run of the suite enters a compiled @main@.
uncompiled :: Set Text
uncompiled = Set.empty

-- | The key a source is listed under.  A fixture helper writes its program
--   into a fresh temporary directory, so the directory's counter is dropped
--   and the family name stays; the text is what tells one program of the
--   family from another.
sourceKey :: FilePath -> Text -> Text
sourceKey path src
  | isAbsolute path
  , "marran-" `isPrefixOf` T.unpack dir
  = T.concat [ "fixture ", stripCounter dir, "/", T.pack (takeFileName path)
             , "#", digest src ]
  | otherwise = "source " <> T.pack path
  where
    dir = T.pack (takeFileName (takeDirectory path))
    -- @marran-qualified-3@ is the third fixture of the same helper, so the
    -- counter is what has to go; the family name is stable.
    stripCounter = T.dropWhileEnd (== '-')
      . T.dropWhileEnd isDigit

-- | A short fingerprint of a program, so a fixture key stays readable and
--   fits on one line of a failure message.  FNV-1a over the text's code
--   points: the same source gives the same digits on every run and platform,
--   and two programs of the suite do not collide.
digest :: Text -> Text
digest = T.justifyRight 8 '0' . T.pack . flip showHex ""
  . T.foldl' step (2166136261 :: Word32)
  where
    step h c = (h `xor` fromIntegral (ord c)) * 16777619

-- | Ask the machine first and compare its answer with the interpreter's.
--
--   A test that runs a program is a differential test as well: the same source,
--   input and arguments go through both engines, and stdout, the failure text
--   and the event report have to agree byte for byte.  When the entry unit has
--   no compiled @main@, the key has to be on 'uncompiled' and the interpreter's
--   answer is the one the assertion sees.
strictRun ::
     Text
  -> IO (Either Failure String)
  -> IO (Either Failure String)
  -> IO (Either String String)
strictRun key required interpreted = do
  r <- required
  i <- interpreted
  let machine = either (Left . failureText) Right r
      reference = either (Left . failureText) Right i
      describe result = case result of
        Left err -> "error:\n" ++ err
        Right out -> "output:\n" ++ out
  case r of
    Left f | failureText f == noCompiledMainMessage -> do
      when (not (Set.member key uncompiled)) $
        expectationFailure $ T.unpack $ T.concat
          [ key, " has no compiled main.  Compile the construct, or add the "
          , "key to Strict.uncompiled." ]
      pure reference
    _ -> do
      when (Set.member key uncompiled) $
        expectationFailure $ T.unpack $ T.concat
          [ key, " is on Strict.uncompiled but the machine compiled it.  "
          , "Remove the entry." ]
      when (machine /= reference) $
        expectationFailure $ T.unpack $ T.concat
          [ key, " differs between TROLL and the interpreter.\n"
          , "TROLL:\n", T.pack (describe machine), "\n"
          , "interpreter:\n", T.pack (describe reference)
          ]
      pure machine

runProgram :: FilePath -> IO (Either String String)
runProgram name = strictRun ("program " <> T.pack name)
  (runProgramWithInputAndArgsOn ViaTrollRequired name "" [])
  (runProgramWithInputAndArgsOn ViaInterpreter name "" [])

runProgramWithInput :: FilePath -> String -> IO (Either String String)
runProgramWithInput name input = strictRun ("program " <> T.pack name)
  (runProgramWithInputAndArgsOn ViaTrollRequired name input [])
  (runProgramWithInputAndArgsOn ViaInterpreter name input [])

runSource :: FilePath -> String -> T.Text -> IO (Either String String)
runSource path input src = runSourceWithArgs path input [] src

runSourceWithInput :: FilePath -> String -> T.Text -> IO (Either String String)
runSourceWithInput path input src = runSource path input (withModuleHeader src)

runSourceWithArgs ::
     FilePath -> String -> [String] -> T.Text -> IO (Either String String)
runSourceWithArgs path input args src = strictRun (sourceKey path src)
  (runSourceDetailedOn ViaTrollRequired path input args src)
  (runSourceDetailedOn ViaInterpreter path input args src)

-- | Run a program only on the machine.
--
--   A test that observes a one-shot host resource -- a loopback server that
--   accepts a single connection, standard error redirected to a file -- cannot
--   run the program a second time on the interpreter: the second run would
--   consume the resource again or write a second copy of its observation.
--   Such a test still asks for a compiled @main@; it only skips the differential
--   comparison, which the dedicated differential runners do for the same
--   language constructs.
runSourceOnce :: FilePath -> String -> T.Text -> IO (Either String String)
runSourceOnce path input src = do
  r <- runSourceDetailedOn ViaTrollRequired path input [] src
  case r of
    Left f | failureText f == noCompiledMainMessage -> do
      when (not (Set.member (sourceKey path src) uncompiled)) $
        expectationFailure $ T.unpack $ T.concat
          [ sourceKey path src, " has no compiled main.  Compile the construct, or "
          , "add the key to Strict.uncompiled." ]
      pure (Left (failureText f))
    _ -> do
      when (Set.member (sourceKey path src) uncompiled) $
        expectationFailure $ T.unpack $ T.concat
          [ sourceKey path src, " is on Strict.uncompiled but the machine compiled it.  "
          , "Remove the entry." ]
      pure (either (Left . failureText) Right r)
