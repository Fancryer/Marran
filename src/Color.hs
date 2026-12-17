{-# LANGUAGE LambdaCase #-}

-- | Whether the command line paints its diagnostics.
--
--   The policy is one decision for both binaries: the flag wins, then the
--   environment, then the terminal.  Nothing here renders a diagnostic; this
--   module only answers which 'Style' the renderer is handed, so the same
--   rules cover @marran@ and @morko@.
module Color (
    ColorChoice(..),
    parseColorChoice,
    renderColorChoice,
    styleOf
) where

import Data.Char (toLower)
import System.Environment (lookupEnv)
import System.Info (os)

import ErrorContext (Style(..), ansiStyle)

-- | The @--color@ value.
data ColorChoice
  = ColorAuto
  | ColorAlways
  | ColorNever
  deriving (Eq, Show)

-- | Read a @--color@ value, accepting the spelling in any case.
parseColorChoice :: String -> Maybe ColorChoice
parseColorChoice name = case map toLower name of
  "auto"   -> Just ColorAuto
  "always" -> Just ColorAlways
  "never"  -> Just ColorNever
  _        -> Nothing

renderColorChoice :: ColorChoice -> String
renderColorChoice = \case
  ColorAuto   -> "auto"
  ColorAlways -> "always"
  ColorNever  -> "never"

-- | The style a command paints with.
--
--   @isTerminal@ is whether the handle a diagnostic goes to is a terminal; the
--   caller reads it, because only it knows the handle.  @auto@ colours a
--   terminal unless the environment says otherwise: @NO_COLOR@ and
--   @CLICOLOR=0@ turn colour off, @CLICOLOR_FORCE@ (set to anything but @0@)
--   turns it on.  An explicit @--color@ never consults any of them.
--
--   A Windows console needs @ENABLE_VIRTUAL_TERMINAL_PROCESSING@ before it
--   reads an escape as a colour, and this program does not set it, so @auto@
--   colours on Windows only where something else did: a Windows Terminal
--   session (@WT_SESSION@) or a @TERM@ inherited from a POSIX layer.
styleOf :: Bool -> ColorChoice -> IO Style
styleOf _ ColorAlways = pure ansiStyle
styleOf _ ColorNever = pure Plain
styleOf isTerminal ColorAuto = do
  noColor <- lookupEnv "NO_COLOR"
  cliColor <- lookupEnv "CLICOLOR"
  forced <- lookupEnv "CLICOLOR_FORCE"
  term <- lookupEnv "TERM"
  windowsTerminal <- lookupEnv "WT_SESSION"
  pure $
    if forcedOn forced then ansiStyle
    else if isJust' noColor || cliColor == Just "0" then Plain
    else if not isTerminal then Plain
    else if term == Just "dumb" then Plain
    else if oldWindows term windowsTerminal then Plain
    else ansiStyle
  where
    forcedOn (Just value) = value /= "0"
    forcedOn Nothing = False

    isJust' (Just _) = True
    isJust' Nothing = False

    oldWindows term windowsTerminal = os == "mingw32" && term == Nothing && windowsTerminal == Nothing
