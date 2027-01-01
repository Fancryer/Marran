{-# LANGUAGE OverloadedStrings #-}

-- | A registry repository: what the generator writes, what the checker
--   refuses, and that a checked pull request is the one the resolver reads.
module MorkoIndexRepoSpec (morkoIndexRepoSpec) where

import Control.Exception (bracket)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( Permissions(..)
  , createDirectoryIfMissing
  , doesFileExist
  , getPermissions
  , removeFile
  , setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.FilePath ((</>))
import System.Info (os)
import Test.Hspec

import GitRepository (withTemporary)
import Morko.Docs (DocDecl(..), renderDocsFile)
import Morko.Fetch (Fetcher(..))
import Morko.Index (IndexEntry(..), renderEntry)
import Morko.IndexRepo (buildIndex, buildSite, checkIndex)
import Documentation (Hover(..), HoverBlock(..), HoverSource(..))
import Version (Range, mkVersion, mkVersion4, parseRange, renderVersion)

morkoIndexRepoSpec :: Spec
morkoIndexRepoSpec = describe "index repository" $ do
  it "renders a page per package and a catalog at the root" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      page <- TIO.readFile (root </> "index" </> "tui.av")
      page `shouldSatisfy` T.isInfixOf "name: \"tui\""
      page `shouldSatisfy` T.isInfixOf "version: \"0.1.0\""
      page `shouldSatisfy` T.isInfixOf "version: \"0.2.0\""
      catalog <- TIO.readFile (root </> "index.av")
      catalog `shouldSatisfy` T.isInfixOf "packages: ["
      catalog `shouldSatisfy` T.isInfixOf "name: \"tui\""
      catalog `shouldSatisfy` T.isInfixOf "version: \"0.2.0\""
      catalog `shouldSatisfy` T.isInfixOf "marr: \">=0.3.0 <0.4.0\""

  it "drops a page whose entries are gone" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      createDirectoryIfMissing True (root </> "index")
      writeFile (root </> "index" </> "gone.av") "{}"
      buildIndex root `shouldReturn` Right ()
      doesFileExist (root </> "index" </> "gone.av") `shouldReturn` False

  it "renders the site into the directory it is given, and nowhere else" $
    withRepositoryFixture $ \root -> do
      let out = root </> "_site"
      buildSite root out `shouldReturn` Right ()
      catalog <- TIO.readFile (out </> "index.html")
      catalog `shouldSatisfy` T.isInfixOf "tui.html"
      page <- TIO.readFile (out </> "tui.html")
      page `shouldSatisfy` T.isInfixOf "0.2.0"
      doesFileExist (root </> "index.html") `shouldReturn` False

  it "renders declaration documentation from docs/<name>/<version>.av" $
    withRepositoryFixture $ \root -> do
      let docs = [DocDecl
            { docName = "greeting"
            , docHover = Hover
                { hoverSignature = "() -> String"
                , hoverDefinedIn = Just "Widgets (tui 0.1.0)"
                , hoverDoc = Just "Says <hello>."
                , hoverExamples = [HoverCode "greeting ()", HoverText "hello"]
                , hoverSource = Just (HoverSource "src/widgets.marr" 4 1)
                , hoverRange = Nothing
                }
            }]
      createDirectoryIfMissing True (root </> "docs" </> "tui")
      writeFile (root </> "docs" </> "tui" </> "0.1.0.av")
        (T.unpack (renderDocsFile docs))
      let out = root </> "_site"
      buildSite root out `shouldReturn` Right ()
      page <- TIO.readFile (out </> "tui.html")
      page `shouldSatisfy` T.isInfixOf "<pre><code>() -&gt; String</code></pre>"
      page `shouldSatisfy` T.isInfixOf "Defined in Widgets (tui 0.1.0)"
      page `shouldSatisfy` T.isInfixOf "Says &lt;hello&gt;."
      page `shouldSatisfy` T.isInfixOf "<h4>Examples</h4>"
      page `shouldSatisfy` T.isInfixOf "<pre><code>greeting ()</code></pre>"
      page `shouldSatisfy` T.isInfixOf "<p>hello</p>"
      page `shouldSatisfy` T.isInfixOf
        "href=\"https://example.test/tui/blob/HEAD/src/widgets.marr#L4\""
      page `shouldSatisfy` (not . T.isInfixOf "<hello>")
      page `shouldSatisfy` T.isInfixOf ">Source</a>"

  it "removes a site page the registry no longer has" $
    withRepositoryFixture $ \root -> do
      let out = root </> "_site"
      createDirectoryIfMissing True out
      writeFile (out </> "gone.html") ""
      writeFile (out </> "tui.av") "{}"
      buildSite root out `shouldReturn` Right ()
      doesFileExist (out </> "gone.html") `shouldReturn` False
      doesFileExist (out </> "tui.av") `shouldReturn` True

  it "ignores the placeholder files git keeps" $
    withRoot $ \root -> do
      writeFile (root </> "entries" </> ".gitkeep") ""
      writeEntry root sample
      buildIndex root `shouldReturn` Right ()
      writeFile (root </> "index" </> ".gitkeep") ""
      buildIndex root `shouldReturn` Right ()
      doesFileExist (root </> "index" </> ".gitkeep") `shouldReturn` True

  it "refuses an entry whose name is not its directory" $
    withRoot $ \root -> do
      writeEntryAt root "tui" "0.1.0" (sample {entryName = "core"})
      buildIndex root `shouldMention` "names `core`, not `tui`"

  it "refuses a file that is not a version" $
    withRoot $ \root -> do
      createDirectoryIfMissing True (root </> "entries" </> "tui")
      writeFile (root </> "entries" </> "tui" </> "notes.txt") "hello"
      buildIndex root `shouldMention` "only `<version>.av` files"

  it "refuses a version the file name does not match" $
    withRoot $ \root -> do
      writeEntryAt root "tui" "0.1.0" (sample {entryVersion = mkVersion 0 2 0 []})
      buildIndex root `shouldMention` "is version 0.2.0, not the file name 0.1.0"

  it "refuses a name that is reserved" $
    withRoot $ \root -> do
      createDirectoryIfMissing True (root </> "entries" </> "morko")
      writeFile
        (root </> "entries" </> "morko" </> "0.1.0.av")
        (T.unpack (renderEntry (sample {entryName = "morko"})))
      buildIndex root `shouldMention` "is reserved"

  it "refuses a standard-library entry from another repository" $
    withRoot $ \root -> do
      writeEntryAt root "std.core" "0.2.9.5"
        (sample
          { entryName = "std.core"
          , entryVersion = mkVersion4 0 2 9 5 []
          , entryRepository = "https://example.test/marran"
          })
      buildIndex root `shouldReturn` Right ()
      cache <- cacheFor root
      checkIndex (fetcher cache) root False
        `shouldMention` "only `https://github.com/Fancryer/Marran` may publish it"

  it "accepts a standard-library entry from the compiler's repository" $
    withRoot $ \root -> do
      writeEntryAt root "std.core" "0.2.9.5"
        (sample
          { entryName = "std.core"
          , entryVersion = mkVersion4 0 2 9 5 []
          , entryRepository = "https://github.com/Fancryer/Marran"
          })
      buildIndex root `shouldReturn` Right ()
      cache <- cacheFor root
      outcome <- checkIndex (fetcher cache) root False
      let problems = case outcome of
            Left found -> T.intercalate "\n" found
            Right () -> ""
      problems `shouldNotSatisfy` T.isInfixOf "may publish it"

  it "accepts the tree it has just rendered" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      cache <- cacheFor root
      checkIndex (fetcher cache) root False `shouldReturn` Right ()

  it "reports a page that is out of date" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      let page = root </> "index" </> "tui.av"
      old <- TIO.readFile page
      TIO.writeFile page (T.replace "Widgets" "Changed" old)
      cache <- cacheFor root
      checkIndex (fetcher cache) root False `shouldMention` "is out of date"

  it "reports a page that is missing" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      removeFile (root </> "index" </> "tui.av")
      cache <- cacheFor root
      checkIndex (fetcher cache) root False `shouldMention` "is missing"

  it "reports a file the generator would not write" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      writeFile (root </> "index" </> "stray.av") "{}"
      cache <- cacheFor root
      checkIndex (fetcher cache) root False `shouldMention` "does not come from `entries/`"

  it "checks the tarball's manifest against the entry" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      cache <- cacheFor root
      TIO.writeFile
        (cachedTree cache sample </> "morko.av")
        "name \"tui\"\nversion \"9.9.9\"\nmarr \"^0.3.0\"\n"
      checkIndex (fetcher cache) root False `shouldMention` "is version 9.9.9"

  it "refuses a path dependency inside a published tarball" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      cache <- cacheFor root
      TIO.writeFile
        (cachedTree cache sample </> "morko.av")
        "name \"tui\"\nversion \"0.1.0\"\nmarr \"^0.3.0\"\ndeps { path [ { name: \"shared\", path: \"../shared\" } ] }\n"
      checkIndex (fetcher cache) root False `shouldMention` "may only use the registry"

  it "refuses dependencies the entry does not declare" $
    withRepositoryFixture $ \root -> do
      buildIndex root `shouldReturn` Right ()
      cache <- cacheFor root
      TIO.writeFile
        (cachedTree cache sample </> "morko.av")
        "name \"tui\"\nversion \"0.1.0\"\nmarr \"^0.3.0\"\ndeps { registry { map \"^1.0\" } }\n"
      checkIndex (fetcher cache) root False `shouldMention` "different registry dependencies"

  describe "--build" $ do
    it "compiles every module with the compiler on PATH" $
      withBuild 0 $ withRepositoryFixture $ \root -> do
        buildIndex root `shouldReturn` Right ()
        cache <- cacheFor root
        checkIndex (fetcher cache) root True `shouldReturn` Right ()

    it "builds rather than checks, because a package is a library" $
      withRecordedBuild $ \record -> withRepositoryFixture $ \root -> do
        buildIndex root `shouldReturn` Right ()
        cache <- cacheFor root
        checkIndex (fetcher cache) root True `shouldReturn` Right ()
        arguments <- T.lines <$> TIO.readFile record
        arguments `shouldSatisfy` elem "build"
        arguments `shouldSatisfy` notElem "check"

    it "reports the compiler's diagnostic" $
      withBuild 1 $ withRepositoryFixture $ \root -> do
        buildIndex root `shouldReturn` Right ()
        cache <- cacheFor root
        checkIndex (fetcher cache) root True `shouldMention` "boom"

    it "reports the build's exit code" $
      withBuild 3 $ withRepositoryFixture $ \root -> do
        buildIndex root `shouldReturn` Right ()
        cache <- cacheFor root
        checkIndex (fetcher cache) root True `shouldMention` "failed with exit code 3"

    it "skips an entry whose compiler range excludes the checker" $
      withRecordedBuild $ \record -> withRoot $ \root -> do
        let legacy = sample {entryMarr = range ">=0.2.9 <0.3.0"}
        writeEntry root legacy
        buildIndex root `shouldReturn` Right ()
        cache <- cacheFor root
        TIO.writeFile
          (cachedTree cache legacy </> "morko.av")
          "name \"tui\"\nversion \"0.1.0\"\nmarr \">=0.2.9 <0.3.0\"\n"
        checkIndex (fetcher cache) root True `shouldReturn` Right ()
        doesFileExist record `shouldReturn` False

  it "needs a compiler for --build" $ withRepositoryFixture $ \root -> do
    buildIndex root `shouldReturn` Right ()
    cache <- cacheFor root
    withoutCompiler $ do
      checkIndex (fetcher cache) root True `shouldMention` "needs the compiler"

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

sample :: IndexEntry
sample =
  IndexEntry
    { entryName = "tui"
    , entryVersion = mkVersion 0 1 0 []
    , entryMarr = range "^0.3.0"
    , entryUrl = "https://example.test/tui-0.1.0.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "a"
    , entryDescription = "Widgets"
    , entryLicense = "MIT"
    , entryRepository = "https://example.test/tui"
    , entryModules = "."
    , entryDeps = []
    , entryYanked = False
    }

newer :: IndexEntry
newer =
  sample
    { entryVersion = mkVersion 0 2 0 []
    , entryUrl = "https://example.test/tui-0.2.0.tar.gz"
    , entrySha256 = "sha256:" <> T.replicate 64 "b"
    }

-- | Two versions of one package, written where the generator expects them.
withRepositoryFixture :: (FilePath -> IO a) -> IO a
withRepositoryFixture action = withRoot $ \root -> do
  writeEntry root sample
  writeEntry root newer
  action root

withRoot :: (FilePath -> IO a) -> IO a
withRoot action = withTemporary $ \root -> do
  createDirectoryIfMissing True (root </> "entries")
  action root

writeEntry :: FilePath -> IndexEntry -> IO ()
writeEntry root entry =
  writeEntryAt root (T.unpack (entryName entry)) (T.unpack (renderVersion (entryVersion entry))) entry

-- | Write an entry where the file name disagrees with its contents, which is
--   what the generator must refuse.
writeEntryAt :: FilePath -> FilePath -> FilePath -> IndexEntry -> IO ()
writeEntryAt root name version entry = do
  let directory = root </> "entries" </> name
  createDirectoryIfMissing True directory
  writeFile (directory </> version <> ".av") (T.unpack (renderEntry entry))

-- | A cache whose tarball for 'sample' is already extracted, so no test needs
--   a network.
cacheFor :: FilePath -> IO FilePath
cacheFor root = do
  let cache = root </> "cache"
  warm cache sample
  warm cache newer
  pure cache
  where
    warm cache entry = do
      let tree = cachedTree cache entry
      createDirectoryIfMissing True tree
      TIO.writeFile (tree </> "widgets.marr") "module Widgets where\n"
      TIO.writeFile
        (tree </> "morko.av")
        ( T.concat
            [ "name \"tui\"\nversion \""
            , renderVersion (entryVersion entry)
            , "\"\nmarr \"^0.3.0\"\n"
            ]
        )

cachedTree :: FilePath -> IndexEntry -> FilePath
cachedTree cache entry =
  cache </> "packages" </> T.unpack (T.drop 7 (entrySha256 entry))

fetcher :: FilePath -> Fetcher
fetcher cache =
  Fetcher
    { fetcherCacheRoot = cache
    , fetcherRegistry = ""
    , fetcherOffline = False
    }

shouldMention :: IO (Either [Text] ()) -> Text -> Expectation
shouldMention action needle = do
  outcome <- action
  let problems = case outcome of
        Left found -> T.intercalate "\n" found
        Right () -> "no problems"
  problems `shouldSatisfy` T.isInfixOf needle

-- | A @marran@ on PATH that says @boom@ and exits with the given status.  Only
--   a POSIX shell can stand in for the compiler, so Windows marks the example
--   pending.
withBuild :: Int -> IO a -> IO a
withBuild status action =
  if os == "mingw32"
    then do
      pendingWith "a stand-in compiler needs a POSIX shell"
      action
    else withTemporary $ \bin -> do
      let compilerPath = bin </> "marran"
      writeFile compilerPath ("#!/bin/sh\necho boom >&2\nexit " <> show status <> "\n")
      permissions <- getPermissions compilerPath
      setPermissions compilerPath permissions {executable = True}
      bracket (getEnv "PATH") (\old -> setEnv "PATH" old) $ \old -> do
        setEnv "PATH" (bin <> ":" <> old)
        action

-- | A @marran@ on PATH that records its arguments and succeeds, so a test can
--   see which command the index gate asks for.
withRecordedBuild :: (FilePath -> IO a) -> IO a
withRecordedBuild action =
  if os == "mingw32"
    then do
      pendingWith "a stand-in compiler needs a POSIX shell"
      action ""
    else withTemporary $ \bin -> do
      let record = bin </> "arguments"
          binary = bin </> "marran"
      writeFile
        binary
        ( "#!/bin/sh\n"
            <> "printf '%s\\n' \"$@\" > " <> record <> "\n"
            <> "exit 0\n"
        )
      permissions <- getPermissions binary
      setPermissions binary permissions {executable = True}
      bracket (getEnv "PATH") (\old -> setEnv "PATH" old) $ \old -> do
        setEnv "PATH" (bin <> ":" <> old)
        action record

-- | A PATH that holds neither name the compiler answers to.
withoutCompiler :: IO a -> IO a
withoutCompiler action =
  bracket (getEnv "PATH") (\old -> setEnv "PATH" old) $ \_ -> do
    setEnv "PATH" "/nonexistent"
    action

range :: Text -> Range
range = either (error . T.unpack) id . parseRange
