{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module PhaseSpec (phaseSpec) where

import Control.Exception (finally)
import Data.List (isInfixOf)
import qualified Data.Text as T
import System.Directory (getTemporaryDirectory, removeFile, renameFile)
import System.IO (hClose, openTempFile)
import Test.Hspec

import Cli (Phase(..), OutputFormat(..))
import Suite (Failure(..), checkProgram, dumpProgram, runProgram)

phaseSpec :: Spec
phaseSpec = describe "phase runner" $ do

  it "checks a well-typed program" $
    withSource "module Main\nfunct main () : () = ()\n" $ \path -> do
      checkProgram path >>= \case
        Right () -> pure ()
        Left failure -> expectationFailure ("unexpected failure: " ++ show failure)

  it "reports a type error with exit code 3" $
    withSource "module Main\nfunct main () : Int = true\n" $ \path -> do
      checkProgram path >>= \case
        Left failure -> failureCode failure `shouldBe` 3
        Right () -> expectationFailure "expected a type error"

  it "renders a syntax error once" $
    withSource "module Main\nfunct main (\n" $ \path -> do
      checkProgram path >>= \case
        Left failure ->
          failureText failure `shouldSatisfy` (not . ("error: error" `isInfixOf`))
        Right () -> expectationFailure "expected a syntax error"

  it "checks a library module" $
    withSource "module Lib\nfunct identity (x Int) : Int = x\n" $ \path -> do
      checkProgram path >>= \case
        Right () -> pure ()
        Left failure -> expectationFailure ("unexpected failure: " ++ show failure)

  it "infers a library module" $
    withSource "module Lib\nfunct identity (x Int) : Int = x\n" $ \path -> do
      out <- dumpProgram PhaseInfer FormatPretty path
      out `shouldSatisfy` rightContains "funct identity"

  it "refuses to interpret a library module" $
    withSource "module Lib\nfunct identity (x Int) : Int = x\n" $ \path -> do
      out <- dumpProgram PhaseInterpret FormatPretty path
      out `shouldSatisfy` leftContains "is a library"

  it "requires module Main to run a file" $
    withSource "module Lib\nfunct identity (x Int) : Int = x\n" $ \path -> do
      out <- runProgram path
      case out of
        Left message -> message `shouldSatisfy` ("is a library" `isInfixOf`)
        Right _ -> expectationFailure "expected the library rule"

  it "lexes a program" $
    withSource "module Main\nfunct main () : () = ()\n" $ \path -> do
      out <- dumpProgram PhaseLex FormatPretty path
      out `shouldSatisfy` rightContains "module"

  it "parses a program" $
    withSource "module Main\nfunct main () : () = ()\n" $ \path -> do
      out <- dumpProgram PhaseParse FormatPretty path
      out `shouldSatisfy` rightContains "module Main"

  it "infers a program" $
    withSource "module Main\nfunct main () : () = ()\n" $ \path -> do
      out <- dumpProgram PhaseInfer FormatPretty path
      out `shouldSatisfy` rightContains "funct main"

  it "dumps the parsed form as an s-expression" $
    withSource "module Main\nfunct main () : () = ()\n" $ \path -> do
      out <- dumpProgram PhaseParse FormatSexp path
      out `shouldSatisfy` rightContains "Module"

-- | A temporary file whose name ends in @.marr@: 'programPath' treats
--   anything else as a short example name and appends the extension.
withSource :: T.Text -> (FilePath -> IO a) -> IO a
withSource src action = do
  tmp <- getTemporaryDirectory
  (tmpPath, handle) <- openTempFile tmp "marran-phase-"
  hClose handle
  let path = tmpPath <> ".marr"
  renameFile tmpPath path
  writeFile path (T.unpack src)
  action path `finally` removeFile path

rightContains :: String -> Either Failure String -> Bool
rightContains needle = \case
  Right out -> needle `isInfixOf` out
  Left _ -> False

leftContains :: String -> Either Failure String -> Bool
leftContains needle = \case
  Left failure -> needle `isInfixOf` failureText failure
  Right _ -> False
