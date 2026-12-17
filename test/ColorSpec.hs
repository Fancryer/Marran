{-# LANGUAGE OverloadedStrings #-}

-- | The colour policy: the flag, the environment and the terminal, in the
--   order they decide.  The renderer is not exercised here; "DiagnosticSpec"
--   checks the bytes it paints.
module ColorSpec (colorSpec) where

import Control.Exception (finally)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec

import Color
import ErrorContext (Style(..), ansiStyle)

-- | Every variable the policy reads.
colorVars :: [String]
colorVars = ["NO_COLOR", "CLICOLOR", "CLICOLOR_FORCE", "TERM", "WT_SESSION"]

-- | Run an action with every colour variable absent except the given ones.
--   The previous environment is restored afterwards, so a failure cannot leak
--   into the next test.
withColorEnv :: [(String, String)] -> IO a -> IO a
withColorEnv settings action = do
  saved <- mapM (\name -> (,) name <$> lookupEnv name) colorVars
  let restore = mapM_ (\(name, value) -> maybe (unsetEnv name) (setEnv name) value) saved
      apply = do
        mapM_ unsetEnv colorVars
        mapM_ (uncurry setEnv) settings
  (apply >> action) `finally` restore

colorSpec :: Spec
colorSpec = describe "colour policy" $ do

  it "reads the three modes, in any case" $ do
    map parseColorChoice ["auto", "always", "never", "Always", "NEVER"]
      `shouldBe` [Just ColorAuto, Just ColorAlways, Just ColorNever,
                  Just ColorAlways, Just ColorNever]

  it "rejects anything else" $
    parseColorChoice "sometimes" `shouldBe` Nothing

  it "always paints when asked to, whatever the environment says" $
    withColorEnv [("NO_COLOR", "1")] $ do
      styleOf False ColorAlways `shouldReturn` ansiStyle
      styleOf True ColorAlways `shouldReturn` ansiStyle

  it "never paints when told not to, whatever the environment says" $
    withColorEnv [("CLICOLOR_FORCE", "1")] $ do
      styleOf True ColorNever `shouldReturn` Plain
      styleOf False ColorNever `shouldReturn` Plain

  it "leaves a pipe plain by default" $
    withColorEnv [] $
      styleOf False ColorAuto `shouldReturn` Plain

  it "paints a terminal by default" $
    withColorEnv [("TERM", "xterm-256color")] $
      styleOf True ColorAuto `shouldReturn` ansiStyle

  it "turns off for NO_COLOR" $
    withColorEnv [("TERM", "xterm"), ("NO_COLOR", "1")] $
      styleOf True ColorAuto `shouldReturn` Plain

  it "turns off for CLICOLOR=0" $
    withColorEnv [("TERM", "xterm"), ("CLICOLOR", "0")] $
      styleOf True ColorAuto `shouldReturn` Plain

  it "turns off for a dumb terminal" $
    withColorEnv [("TERM", "dumb")] $
      styleOf True ColorAuto `shouldReturn` Plain

  it "turns on for CLICOLOR_FORCE, even through a pipe" $
    withColorEnv [("CLICOLOR_FORCE", "1")] $
      styleOf False ColorAuto `shouldReturn` ansiStyle

  it "does not take CLICOLOR_FORCE=0 as a request" $
    withColorEnv [("CLICOLOR_FORCE", "0"), ("TERM", "xterm")] $
      styleOf True ColorAuto `shouldReturn` ansiStyle

  it "lets CLICOLOR_FORCE win over NO_COLOR" $
    withColorEnv [("CLICOLOR_FORCE", "1"), ("NO_COLOR", "1")] $
      styleOf False ColorAuto `shouldReturn` ansiStyle

  it "lets CLICOLOR_FORCE win over CLICOLOR=0" $
    withColorEnv [("CLICOLOR_FORCE", "1"), ("CLICOLOR", "0")] $
      styleOf False ColorAuto `shouldReturn` ansiStyle
