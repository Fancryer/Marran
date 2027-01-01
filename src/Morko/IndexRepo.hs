{-# LANGUAGE OverloadedStrings #-}

-- | A registry repository: @entries/@ in, @index/@ and @index.av@ out
--   (design §6.2, §8.3).
--
--   The source of truth is one file per published version,
--   @entries/@<name>@/@<version>@.av@.  'buildIndex' renders the pages the
--   registry serves and the catalog at the root; 'checkIndex' proves that a
--   pull request is what the generator would have written and that every
--   tarball is the one its entry pins.  Both read the same closed readers the
--   resolver uses, so a page that @morko@ cannot read is a failed check, not a
--   surprise in a consumer's build.
--
--   The check is deliberately broader than the renderer: it downloads each
--   tarball, compares its @morko.av@ with the entry, and, with @--build@,
--   resolves the package on its own and compiles every module.  A registry is
--   only trusted if its CI has looked at the bytes, not just at the metadata.
module Morko.IndexRepo (
  buildIndex,
  buildSite,
  checkIndex
) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  , withCurrentDirectory
  )
import System.FilePath ((</>), dropExtension, takeExtension)
import System.IO (hClose, openTempFile)

import Morko.Docs (DocDecl(..), parseDocsFile)
import Morko.Error (renderMorkoError)
import Morko.Fetch (Fetcher, fetchTarball, renderFetchError)
import Morko.Index (IndexEntry(..), parseEntry)
import Morko.Name (isStdPackageName, publishesStd, stdRepository)
import Morko.Manifest
  ( DepSource(..)
  , Dependency(..)
  , Manifest(..)
  , parseManifest
  , renderManifestError
  )
import Morko.Name (packageNameProblem)
import Morko.Page
  ( CatalogEntry(..)
  , PackagePage(..)
  , renderCatalog
  , renderPage
  )
import Morko.Project (Project(..), materialise, renderProjectError, resolveProject)
import Morko.Site (renderSiteWithDocs)
import Morko.Tool (Command(..), renderToolError, runCommand)
import Release (releaseVersion)
import Version (Range, Version, parseVersion, renderRange, renderVersion, satisfiesAny)

-- | One source file and what it says.
newtype Sourced = Sourced
  { sourcedEntry :: IndexEntry
  }

-- | Render every page and the catalog.  Nothing is written when any entry is
--   unreadable: a half-rendered index is worse than no index.
buildIndex :: FilePath -> IO (Either [Text] ())
buildIndex root = do
  loaded <- loadEntries root
  case loaded of
    Left problems -> pure (Left problems)
    Right entries -> do
      let pages = pagesOf entries
      written <-
        try
          ( do
              createDirectoryIfMissing True (indexDirectory root)
              forM_ pages $ \(name, page) ->
                writeText (pagePath root name) (renderPage page)
              writeText (catalogPath root) (renderCatalog (catalogOf entries))
              pruneIndex root (map (pageName . snd) pages)
          ) :: IO (Either IOException ())
      pure $ case written of
        Left problem -> Left ["cannot write the index: " <> T.pack (show problem)]
        Right () -> Right ()

-- | Render the site a person reads into a directory: the catalog as
--   @index.html@ and one page per package as @<name>.html@.  The machine
--   files stay where they are; this is the deploy step's own output, which is
--   why it writes nowhere unless it is told where.
--
--   The directory is the site, not a cache: a page the registry no longer has
--   is removed, so an interrupted run cannot leave a package that was deleted
--   visible to a reader.  Nothing else in the directory is touched, which is
--   what lets a deploy step put the @.av@ files next to these.
buildSite :: FilePath -> FilePath -> IO (Either [Text] ())
buildSite root out = do
  loaded <- loadEntries root
  case loaded of
    Left problems -> pure (Left problems)
    Right entries -> do
      docsLoaded <- loadDocs root entries
      case docsLoaded of
        Left problems -> pure (Left problems)
        Right docs -> do
          let files = renderSiteWithDocs docs (map snd (pagesOf entries))
          written <-
            try
              ( do
                  createDirectoryIfMissing True out
                  forM_ files $ \(name, body) -> writeText (out </> name) body
                  pruneSite out (map fst files)
              ) :: IO (Either IOException ())
          pure $ case written of
            Left problem -> Left ["cannot write the site: " <> T.pack (show problem)]
            Right () -> Right ()

-- | Read the optional @docs/<name>/<version>.av@ files beside the entries.
--   A missing file means that version has no recorded documentation; a
--   present but unreadable file is a site problem like an unreadable entry.
loadDocs :: FilePath -> [Sourced] -> IO (Either [Text] (Map (Text, Version) [DocDecl]))
loadDocs root entries = do
  loaded <- forM entries $ \(Sourced entry) -> do
    let path = root </> "docs" </> T.unpack (entryName entry)
          </> T.unpack (renderVersion (entryVersion entry)) <> ".av"
    present <- doesFileExist path
    if not present
      then pure (Right Nothing)
      else do
        source <- readText path
        pure $ case parseDocsFile path source of
          Left err -> Left [renderMorkoError err]
          Right decls -> Right (Just ((entryName entry, entryVersion entry), decls))
  pure $ case [problems | Left problems <- loaded] of
    [] -> Right (Map.fromList [pair | Right (Just pair) <- loaded])
    problems -> Left (concat problems)

pruneSite :: FilePath -> [FilePath] -> IO ()
pruneSite out kept = do
  present <- listDirectory out
  forM_ present $ \name ->
    when (takeExtension name == ".html" && name `notElem` kept) $
      removeFile (out </> name)

-- | Prove that a pull request is the index the generator would write and that
--   every tarball is the one its entry pins.  With @--build@, each package is
--   also resolved on its own and compiled.
checkIndex :: Fetcher -> FilePath -> Bool -> IO (Either [Text] ())
checkIndex fetcher root withBuild = do
  loaded <- loadEntries root
  case loaded of
    Left problems -> pure (Left problems)
    Right entries -> do
      pageProblems <- checkPages root entries
      tarballProblems <- fmap concat (mapM (checkTarball fetcher) entries)
      buildProblems <-
        if withBuild
          then checkBuilds fetcher entries
          else pure []
      let problems = ownershipProblems entries <> pageProblems <> tarballProblems <> buildProblems
      pure $ if null problems then Right () else Left problems

-- | P14: a @std.*@ name means the library this compiler carries, so only the
--   compiler's repository may publish it.  The check lives here rather than in
--   the entry reader, so a local registry in the suite can still serve
--   standard-library fixtures; a mirror is not validated on the client.
ownershipProblems :: [Sourced] -> [Text]
ownershipProblems entries =
  [ "`" <> entryName entry
      <> "` is a standard-library package; only `" <> stdRepository
      <> "` may publish it, and this entry names `" <> entryRepository entry <> "`"
  | item <- entries
  , let entry = sourcedEntry item
  , isStdPackageName (entryName entry)
  , not (publishesStd (entryRepository entry))
  ]

-- ---------------------------------------------------------------------------
-- Reading the sources
-- ---------------------------------------------------------------------------

loadEntries :: FilePath -> IO (Either [Text] [Sourced])
loadEntries root = do
  let directory = entriesDirectory root
  there <- doesDirectoryExist directory
  if not there
    then pure (Left [T.pack directory <> " is not a directory"])
    else do
      names <- sort . filter (not . isPrefixOf ".") <$> listDirectory directory
      results <- forM names $ \name -> do
        let path = directory </> name
        isDirectory <- doesDirectoryExist path
        if isDirectory
          then loadPackage path (T.pack name)
          else pure (Left [T.pack path <> " is not a package directory"])
      pure (collect results)

loadPackage :: FilePath -> Text -> IO (Either [Text] [Sourced])
loadPackage directory name = do
  files <- sort . filter (not . isPrefixOf ".") <$> listDirectory directory
  loaded <- forM files (loadVersion directory name)
  let named = case packageNameProblem name of
        Nothing -> []
        Just problem -> [T.pack directory <> ": " <> problem]
      problems = named <> concat [problem | Left problem <- loaded]
      found = concat [entries | Right entries <- loaded]
      empty
        | null files = [T.pack directory <> " has no versions"]
        | otherwise = []
      allProblems = problems <> empty
  pure $ if null allProblems then Right found else Left allProblems

loadVersion :: FilePath -> Text -> FilePath -> IO (Either [Text] [Sourced])
loadVersion directory name file
  | takeExtension file /= ".av" =
      pure
        ( Left
            [ T.pack path <> ": only `<version>.av` files belong in a package directory"
            ]
        )
  | otherwise = case parseVersion (T.pack (dropExtension file)) of
      Left problem ->
        pure
          ( Left
              [T.pack path <> ": `" <> T.pack file <> "` is not a version: " <> problem]
          )
      Right version -> do
        source <- readText path
        pure $ case parseEntry path source of
          Left err -> Left [renderMorkoError err]
          Right entry ->
            let problems =
                  [ T.pack path <> ": the entry names `" <> entryName entry <> "`, not `" <> name <> "`"
                  | entryName entry /= name
                  ]
                    <> [ T.pack path <> ": the entry is version "
                          <> renderVersion (entryVersion entry)
                          <> ", not the file name "
                          <> renderVersion version
                       | entryVersion entry /= version
                       ]
             in if null problems then Right [Sourced entry] else Left problems
  where
    path = directory </> file

collect :: [Either [e] [a]] -> Either [e] [a]
collect results = case [problems | Left problems <- results] of
  [] -> Right (concat [values | Right values <- results])
  problems -> Left (concat problems)

-- ---------------------------------------------------------------------------
-- The generated files
-- ---------------------------------------------------------------------------

pagesOf :: [Sourced] -> [(Text, PackagePage)]
pagesOf entries = [(name, PackagePage name (sortOn entryVersion versions)) | (name, versions) <- Map.toAscList byName]
  where
    byName = Map.fromListWith (<>) [(entryName (sourcedEntry item), [sourcedEntry item]) | item <- entries]

catalogOf :: [Sourced] -> [CatalogEntry]
catalogOf entries =
  [ CatalogEntry name (entryVersion newest) (entryMarr newest) (entryDescription newest)
  | (name, versions) <- Map.toAscList byName
  , let newest = last (sortOn entryVersion versions)
  ]
  where
    byName = Map.fromListWith (<>) [(entryName (sourcedEntry item), [sourcedEntry item]) | item <- entries]

checkPages :: FilePath -> [Sourced] -> IO [Text]
checkPages root entries = do
  let pages = pagesOf entries
      wanted =
        [(pagePath root name, renderPage page) | (name, page) <- pages]
          <> [(catalogPath root, renderCatalog (catalogOf entries))]
  content <- fmap concat (mapM checkFile wanted)
  present <- listDirectory (indexDirectory root)
  let generated = [(T.unpack (pageName page) <> ".av") | (_, page) <- pages]
      extras =
        [ T.pack (indexDirectory root </> name) <> " does not come from `entries/`; run `morko index build`"
        | name <- sort present
        , name `notElem` generated
        , not ("." `isPrefixOf` name)
        ]
  pure (content <> extras)
  where
    checkFile (path, wantedText) = do
      there <- doesFileExist path
      if not there
        then pure [T.pack path <> " is missing; run `morko index build`"]
        else do
          actual <- readText path
          pure
            [ T.pack path <> " is out of date; run `morko index build`"
            | actual /= wantedText
            ]

pruneIndex :: FilePath -> [Text] -> IO ()
pruneIndex root names = do
  present <- listDirectory (indexDirectory root)
  let generated = [(T.unpack name <> ".av") | name <- names]
  forM_ present $ \file ->
    when (file `notElem` generated && not ("." `isPrefixOf` file)) $
      removeFile (indexDirectory root </> file)

-- ---------------------------------------------------------------------------
-- The tarballs
-- ---------------------------------------------------------------------------

checkTarball :: Fetcher -> Sourced -> IO [Text]
checkTarball fetcher item = do
  let entry = sourcedEntry item
      label = "the tarball of `" <> entryName entry <> "` " <> renderVersion (entryVersion entry)
  fetched <- fetchTarball fetcher (entryUrl entry) (entrySha256 entry)
  case fetched of
    Left err -> pure [renderFetchError err]
    Right tree -> do
      let manifestPath = tree </> "morko.av"
      there <- doesFileExist manifestPath
      if not there
        then pure [label <> " has no `morko.av` at its root"]
        else do
          source <- readText manifestPath
          pure $ case parseManifest (T.unpack label) source of
            Left err -> [renderManifestError err]
            Right manifest -> manifestProblems entry label manifest

-- | What the tarball's own manifest must agree with.  The entry is what the
--   resolver reads, so a tarball that says something else would make the index
--   lie about a package nobody downloads until the build.
manifestProblems :: IndexEntry -> Text -> Manifest -> [Text]
manifestProblems entry label manifest =
  [ label <> " names `" <> manifestName manifest <> "`"
  | manifestName manifest /= entryName entry
  ]
    <> [ label
          <> " is version "
          <> renderVersion (manifestVersion manifest)
          <> ", not "
          <> renderVersion (entryVersion entry)
       | manifestVersion manifest /= entryVersion entry
       ]
    <> [ label
          <> " declares the compiler range "
          <> renderRange (manifestMarr manifest)
          <> ", not "
          <> renderRange (entryMarr entry)
       | manifestMarr manifest /= entryMarr entry
       ]
    <> [ label
          <> " depends on `"
          <> dependencyName dependency
          <> "` by "
          <> sourceName (dependencySource dependency)
          <> "; a published package may only use the registry"
       | dependency <- manifestDependencies manifest
       , not (isRegistry (dependencySource dependency))
       ]
    <> [ label <> " declares different registry dependencies than its index entry"
       | registryDeps manifest /= sortOn fst (entryDeps entry)
       ]
  where
    sourceName (RegistrySource _) = "registry"
    sourceName (GitSource _ _) = "git"
    sourceName (PathSource _) = "path"
    isRegistry (RegistrySource _) = True
    isRegistry _ = False

registryDeps :: Manifest -> [(Text, Range)]
registryDeps manifest =
  sortOn fst
    [ (dependencyName dependency, range)
    | dependency <- manifestDependencies manifest
    , RegistrySource range <- [dependencySource dependency]
    ]

-- ---------------------------------------------------------------------------
-- Building the package
-- ---------------------------------------------------------------------------

checkBuilds :: Fetcher -> [Sourced] -> IO [Text]
checkBuilds fetcher entries = do
  compiler <- findCompiler
  case compiler of
    Nothing ->
      pure
        [ "`morko index check --build` needs the compiler: put `marran` on PATH"
        ]
    Just path -> fmap concat (mapM (buildOne fetcher path) entries)

buildOne :: Fetcher -> FilePath -> Sourced -> IO [Text]
buildOne fetcher compiler item = do
  let entry = sourcedEntry item
      label = "`" <> entryName entry <> "` " <> renderVersion (entryVersion entry)
  case compilerVersion of
    -- The index carries packages for several compiler lines.  A historical
    -- entry whose range excludes the compiler running this check is still
    -- checked for its pages, tarball and manifest, but it is not compiled by
    -- a compiler it does not support.
    Just version
      | not (satisfiesAny (entryMarr entry) version) -> pure []
    _ -> do
      fetched <- fetchTarball fetcher (entryUrl entry) (entrySha256 entry)
      case fetched of
        Left err -> pure [renderFetchError err]
        Right tree -> withScratch tree (compileIn fetcher compiler label)

compileIn :: Fetcher -> FilePath -> Text -> FilePath -> IO [Text]
compileIn fetcher compiler label scratch = do
  let manifestPath = scratch </> "morko.av"
  source <- readText manifestPath
  case parseManifest manifestPath source of
    Left err -> pure [renderManifestError err]
    Right manifest -> do
      resolved <- resolveProject fetcher False mempty (Project scratch manifest Nothing)
      case resolved of
        Left err -> pure [label <> ": " <> renderProjectError err]
        Right (lock, _) -> do
          installed <- materialise fetcher scratch lock
          case installed of
            Left err -> pure [label <> ": " <> renderProjectError err]
            Right () -> buildModules compiler label scratch

buildModules :: FilePath -> Text -> FilePath -> IO [Text]
buildModules compiler label scratch = do
  files <- marrFiles scratch
  if null files
    then pure [label <> " has no `.marr` files"]
    else withCurrentDirectory scratch $ fmap concat $ forM files $ \file -> do
      -- `build`, not `check`: a package is a library, and `check` used to
      -- require `module Main` because it was the command for a program.  A
      -- build is also the honest gate — it is what a consumer runs — and it
      -- type-checks the file's whole import graph either way.
      outcome <-
        runCommand
          Command
            { commandName = "marran build " <> T.pack file
            , commandExecutable = compiler
            , commandArguments = ["build", file]
            }
      pure $ case outcome of
        Right _ -> []
        Left err -> [label <> ": " <> renderToolError err]

marrFiles :: FilePath -> IO [FilePath]
marrFiles root = go ""
  where
    go relative = do
      let directory = if null relative then root else root </> relative
      names <- sort <$> listDirectory directory
      fmap concat $ forM names $ \name -> do
        let path = if null relative then name else relative </> name
        isDirectory <- doesDirectoryExist (root </> path)
        if isDirectory
          then if "." `isPrefixOf` name then pure [] else go path
          else pure [path | takeExtension name == ".marr"]

findCompiler :: IO (Maybe FilePath)
findCompiler = findExecutable "marran"

compilerVersion :: Maybe Version
compilerVersion = either (const Nothing) Just (parseVersion releaseVersion)

-- ---------------------------------------------------------------------------
-- Temporary trees
-- ---------------------------------------------------------------------------

withScratch :: FilePath -> (FilePath -> IO a) -> IO a
withScratch source action = do
  temporary <- getTemporaryDirectory
  bracket (makeScratch temporary) removePathForcibly action
  where
    makeScratch temporary = do
      (path, handle) <- openTempFile temporary "morko-index"
      hClose handle
      let directory = path <> ".d"
      createDirectoryIfMissing True directory
      copyTree source directory
      pure directory

copyTree :: FilePath -> FilePath -> IO ()
copyTree source target = do
  names <- listDirectory source
  forM_ names $ \name -> do
    let from = source </> name
        to = target </> name
    isDirectory <- doesDirectoryExist from
    if isDirectory
      then createDirectoryIfMissing True to >> copyTree from to
      else BS.readFile from >>= BS.writeFile to

-- ---------------------------------------------------------------------------
-- Paths and bytes
-- ---------------------------------------------------------------------------

entriesDirectory :: FilePath -> FilePath
entriesDirectory root = root </> "entries"

indexDirectory :: FilePath -> FilePath
indexDirectory root = root </> "index"

pagePath :: FilePath -> Text -> FilePath
pagePath root name = indexDirectory root </> (T.unpack name <> ".av")

catalogPath :: FilePath -> FilePath
catalogPath root = root </> "index.av"

readText :: FilePath -> IO Text
readText path = TE.decodeUtf8 <$> BS.readFile path

writeText :: FilePath -> Text -> IO ()
writeText path = BS.writeFile path . TE.encodeUtf8
