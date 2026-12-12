{-# LANGUAGE OverloadedStrings #-}

-- | The name this build reports.
--
--   The package version is numeric, so a pre-release letter lives here, next
--   to it: a series runs through the Greek letters (@0.2.9.0-alpha@,
--   @0.2.9.0-beta@, …) and every released version drops the suffix.  The same
--   string is the banner of @--version@, the LSP server name and the
--   @compilerVersion@ stamped into @ilyn@ sidecars and BAMSE archives.
module Release
  ( releaseBanner
  , releaseVersion
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import Paths_Marran (version)

-- | The stage of the current series, empty for a release.  Set it when a
--   series opens a lettered stage; clear it when that stage is released.
releaseSuffix :: String
releaseSuffix = ""

-- | @0.2.9.0@, as printed by @marran-exe --version@.
releaseBanner :: String
releaseBanner = showVersion version <> releaseSuffix

-- | 'releaseBanner' as the text the artifacts store.
releaseVersion :: Text
releaseVersion = T.pack releaseBanner
