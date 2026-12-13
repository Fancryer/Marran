{-# LANGUAGE TemplateHaskell #-}

-- | The standard-library sources that travel inside the executable.
--
--   A downloaded @marran-exe@ has no @app\/stdlib@ next to it, so the loader
--   falls back to this map when the search on disk finds nothing (D11 of
--   @design\/stdlib-0.2.6.md@).  The files are read at compile time and each
--   one is registered as a build dependency: editing a @.marr@ file rebuilds
--   the library instead of leaving a stale copy inside the binary.
module StdlibSources (sources) where

import qualified Data.ByteString as BS
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH (Exp, Q, listE, runIO)
import Language.Haskell.TH.Syntax (addDependentFile, lift)
import System.Directory (listDirectory)
import System.FilePath (takeExtension)

-- | The path the loader uses for a stdlib module, mapped to its source.
sources :: Map FilePath Text
sources = $(do
    let dir = "app/stdlib"
        -- Decoding is explicit and strict: a stdlib file that is not UTF-8 is
        -- a build error rather than text that decodes differently elsewhere.
        -- The key is spelled with a forward slash on every platform: it is
        -- the loader's own spelling for the module (see 'Loader.embeddedModule'),
        -- so an executable built on Windows finds its stdlib exactly as one
        -- built on Linux does, and a diagnostic quotes the same path.
        readOne :: FilePath -> Q Exp
        readOne name = do
          let path = dir <> "/" <> name
          raw <- runIO (BS.readFile path)
          addDependentFile path
          case TE.decodeUtf8' raw of
            Left err -> fail $ "StdlibSources: " <> path <> " is not UTF-8: " <> show err
            Right src -> [| ($(lift path), $(lift src)) |]
    names <- runIO (filter ((== ".marr") . takeExtension) <$> listDirectory dir)
    entries <- mapM readOne names
    [| Map.fromList $(listE (map pure entries)) |])
