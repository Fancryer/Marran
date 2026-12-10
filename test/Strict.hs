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
--   subset.  The reasons are a few: a @var@ or @imm@ binding, an assignment to
--   a path or a snapshot of one; an operation, handler or continuation in a
--   position the machine does not compile; a record pattern in @let@; a
--   type-directed lambda; and a recursive @val@ whose right-hand side is not a
--   lambda.  The compiler's per-declaration fallback already covers a call to
--   such a declaration from compiled code, so the entry only needs this list
--   when @main@ itself is what it cannot compile.
uncompiled :: Set Text
uncompiled = Set.fromList
  [ -- A test that writes its files into a fresh temporary directory cannot
    -- name the directory in a list, because the helper's counter changes.  The
    -- key names the helper's family and adds a fingerprint of the program, so
    -- it still names that one program.  Here it is @qualified names, keeps a
    -- local let from shadowing a qualified value@: its @let@ binds the effect
    -- operation @sayn@, and an operation used as a value is outside the
    -- compiled subset.
    "fixture marran-qualified/main.marr#c745965d"

  , "program handle_while"
  , "program imm_make"
  , "program imm_recursion"
  , "program imm_snapshot"
  , "program path_assign"
  , "program quote"
  , "program rebind_shared"

  , "source alias_closure.marr"
  , "source ambiguous_op.marr"
  , "source app/marr/guide/09-blocks/freeze.marr"
  , "source app/marr/guide/09-blocks/mutation.marr"
  , "source app/marr/guide/10-records/records.marr"
  , "source ctor_partial_snapshot.marr"
  , "source enum_frozen_write.marr"
  , "source enum_isolation.marr"
  , "source imm_enum_value.marr"
  , "source imm_enum_via_val.marr"
  , "source let_alias_imm.marr"
  , "source let_pair_row.marr"
  , "source let_record_nested.marr"
  , "source let_record_thunk.marr"
  , "source let_row_scope.marr"
  , "source native_partial_snapshot.marr"
  , "source param_row_poly.marr"
  , "source param_var_arg.marr"
  , "source path_assign_closure.marr"
  , "source path_assign_nested.marr"
  , "source path_assign_old.marr"
  , "source path_assign_val_record.marr"
  , "source record_row_prop.marr"
  , "source resume_gone.marr"
  , "source self_recursive_val.marr"
  , "source snapshot_resume.marr"
  , "source then_licensed.marr"
  , "source trace_value.marr"
  , "source typed_lambda.marr"
  ]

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

-- | Ask the machine first.  When the entry unit has no compiled @main@, the
--   key has to be on 'uncompiled' and the interpreter runs the program so the
--   assertion still means something.  Any other answer is the machine's and is
--   returned as it is.
strictRun ::
     Text
  -> IO (Either Failure String)
  -> IO (Either Failure String)
  -> IO (Either String String)
strictRun key required interpreted = do
  r <- required
  case r of
    Left f | failureText f == noCompiledMainMessage -> do
      when (not (Set.member key uncompiled)) $
        expectationFailure $ T.unpack $ T.concat
          [ key, " has no compiled main.  Compile the construct, or add the "
          , "key to Strict.uncompiled." ]
      either (Left . failureText) Right <$> interpreted
    _ -> do
      when (Set.member key uncompiled) $
        expectationFailure $ T.unpack $ T.concat
          [ key, " is on Strict.uncompiled but the machine compiled it.  "
          , "Remove the entry." ]
      pure (either (Left . failureText) Right r)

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
