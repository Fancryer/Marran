{-# LANGUAGE OverloadedStrings #-}

-- | The name this build reports.
--
--   The package version is numeric, so the pre-release letter lives here,
--   next to it: the series runs through the Greek letters
--   (@0.2.9.0-alpha@, @0.2.9.0-beta@, …) and the final release drops the
--   suffix.  The same string is the banner of @--version@, the LSP server
--   name and the @compilerVersion@ stamped into @ilyn@ sidecars and BAMSE
--   archives.
module Release
  ( releaseBanner
  , releaseVersion
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import Paths_Marran (version)

-- | The current stage of the @0.2.9.0@ series.  Change the letter when the
--   next stage starts; the final release sets it to the empty string.
releaseSuffix :: String
releaseSuffix = "-epsilon"

-- | @0.2.9.0-epsilon@, as printed by @marran-exe --version@.
releaseBanner :: String
releaseBanner = showVersion version <> releaseSuffix

-- | 'releaseBanner' as the text the artifacts store.
releaseVersion :: Text
releaseVersion = T.pack releaseBanner
