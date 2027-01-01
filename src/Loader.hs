{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

-- | Reading a program that is more than one file.
--
--   A module is one file, and @import@ names another.  The loader reads the
--   files, works out which module each import means, and gives every module two
--   tables: the names it sees and the names it offers.  After that the front end
--   works on resolved modules and never touches the file system.
--
--   Four decisions shape the code:
--
--   * A module's name is not its file name.  @import a@ looks for @a.marr@, and
--     the @module@ header of that file may say anything.  The path identifies a
--     module; the header's name is what a diagnostic quotes.
--
--   * Modules that import each other form one unit.  A cycle cannot be read in
--     dependency order, so the whole cycle is resolved at once, as a fixed
--     point: a module offers its own declarations immediately and everything its
--     imports offer as they settle.
--
--   * A name is resolved to the module that declares it, through any number of
--     re-exports.  In a chain @C -> B -> A@, @C@ gets the name as @A@ offers it,
--     so a name @B@ did not export can never leak through @B@.
--
--   * A module sees its own declarations and its imports, and nothing else.
--     Two modules may each have a private @helper@; they are different names,
--     because each has a table of its own.
module Loader (
    LoadError(..)
  , loadProgram
  , loadProgramIn
  , loadText
  , loadTextIn
  , loadModuleText
  , loadModuleTextIn
  , searchCandidates
  , searchCandidatesWith
  , readSourceFile
  , DiskModule(..)
  , diskModulesIn
  , moduleNamesIn
  ) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import Data.Map (Map)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text (Text)
import Data.List (find, nub, nubBy)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Graph as Graph
import Data.Graph (SCC(..))
import System.Directory (canonicalizePath, doesFileExist, doesDirectoryExist, listDirectory)
import System.FilePath
  ( dropExtension
  , isAbsolute
  , makeRelative
  , normalise
  , pathSeparator
  , takeDirectory
  , takeExtension
  , takeFileName
  , (</>)
  )
import System.FilePath (splitDirectories)

import qualified Ast
import Ast (Chunk)
import Builtins (Builtin(..), BuiltinKind(..), builtins, moduleNames)
import Module
import Parser (chunk, parseChunkFromTextInfo, parseFromTextInfo, ParseErrorInfo(..), renderParseErrorIn, sourceMapFor)
import Qualified (UseKind(..), QualUse(..), qualUses, mapQualified)
import Span (Span, noSpan)
import Utils (splitQualifiedParts, qualifyName, simpleModuleName)
import qualified Morko.Lock as Lock
import qualified StdlibSources
import qualified Suggest
import Version (Version, parseVersion, renderVersion)

-- | A failure of the loader.  The message is the text a reader sees and the
--   span says where in which file, so the renderer can quote the line.
data LoadError = LoadError {
    leSpan    :: Span
  , leMessage :: Text
  , leNotes   :: [Text]
  } deriving (Show)

-- | Where an import takes its names from.
data Source =
    -- | A file, by the path the loader gave it.
    SrcModule FilePath
    -- | A native module.  The empty name is @import @native@ with no module:
    --   the whole native scope.
  | SrcNative Text
  deriving (Eq, Show)

-- | One import after the file it names was found.
data Import = Import {
    iSpan        :: Span
  , iSource      :: Source
    -- | The unqualified selection: 'Nothing' is qualified-only, 'Just' is the
    --   additive list or wildcard.
  , iNames       :: Maybe ImportNames
    -- | An alias that replaces the module qualifier.
  , iModuleAlias :: Maybe Text
    -- | For a package import: the package name and the qualifier in use
    --   (the package alias, or the package name itself).
  , iPackage     :: Maybe (Text, Text)
    -- | Whether the bare module qualifier is available.  A package scope
    --   loaded on demand provides only the package-qualified spelling.
  , iBareModule  :: Bool
  } deriving (Show)

-- | A package scope import: @import @p@ or @import @p as T@.
data PackageScope = PackageScope {
    psPackage   :: Text
  , psQualifier :: Text
  , psSpan      :: Span
  } deriving (Eq, Show)

-- | One module of the graph while the loader works on it.
data Node = Node {
    nPath         :: FilePath
  , nSource       :: Text
  , nChunk        :: Chunk
  , nImports      :: [Import]
  , nPackageScopes :: [PackageScope]
    -- | The names this module offers to an importer.
  , nPublished    :: Table
    -- | The names this module sees.
  , nVisible      :: Table
  } deriving (Show)

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | Read a program from a file.
loadProgram :: FilePath -> IO (Either LoadError (Program Ast.TopLevelStat))
loadProgram = loadProgramIn []

-- | 'loadProgram' with the project's module directories.
--
--   A package may keep its modules outside its root, which the project says
--   with @modules@ in @marr.av@.  Those directories are searched after the
--   importer's own directory, so a module next to its importer still wins.
loadProgramIn :: [FilePath] -> FilePath -> IO (Either LoadError (Program Ast.TopLevelStat))
loadProgramIn dirs path = do
  exists <- doesFileExist path
  if not exists
    then pure $ Left $ LoadError noSpan (T.concat ["cannot read `", T.pack path, "`"]) []
    else readSourceFile path >>= \case
      Left err -> pure $ Left $ LoadError noSpan err []
      Right src -> loadTextIn dirs path src

-- | A module a project has on disk but the checked program has not loaded.
--
--   'dmValues' is what the module's export list offers as values, computed
--   from the file alone: its imports are not read, so a name it merely
--   re-exports is not offered here.  That is enough for the editor's
--   add-import fix, which only needs to know whether the module declares the
--   name it is about to import.
data DiskModule = DiskModule {
    dmPath   :: FilePath
  , dmName   :: Text
    -- | The import target that names this module: a local module is its
    --   plain name; a package module is `@pkg Module` or
    --   `@pkg 'dir/' [Module]`.
  , dmImportTarget :: Text
  , dmValues :: [(Text, DeclKind)]
} deriving (Eq, Show)

-- | The modules a project has on disk, without loading any of them.
--
--   The directories are the project's module directories, the directory of
--   the entry file, and -- only when the lock turns the built-in set off --
--   the standard library's.  A file is skipped when its base name is not a
--   module name a plain import can write, or when it does not parse; a file
--   that only exists to be edited still appears, because nothing here resolves
--   its imports.
diskModulesIn :: [FilePath] -> FilePath -> IO [DiskModule]
diskModulesIn dirs entry = do
  layout <- packageLayout entry
  let stdDirs
        | layoutBuiltin layout = []
        | otherwise = map snd (layoutStdDirs layout)
      roots = nub (dirs <> [takeDirectory entry] <> stdDirs)
  paths <- marrFilesIn roots
  local <- concat <$> mapM (readDiskModule (\_ -> Nothing)) paths
  packaged <- concat <$> mapM scanPackage (layoutPackages layout)
  pure (dedupeOn (normalise . dmPath) (local <> packaged))
  where
    readDiskModule targetOf path = readSourceFile path >>= \case
      Left _ -> pure []
      Right src -> pure $ case parseFromTextInfo path chunk src of
        Left _ -> []
        Right c -> diskModule targetOf path src c

    diskModule targetOf path src c
      | not (simpleModuleName moduleName) = []
      | otherwise =
          [ DiskModule path moduleName target
              [ (name, imKind imp) | (name, imp) <- tableEntries published ]
          ]
      where
        moduleName = T.pack (dropExtension (takeFileName path))
        target = fromMaybe moduleName (targetOf path)
        node = Node path src c [] [] Map.empty Map.empty
        published = publishOf (Map.singleton path node) Map.empty path

    scanPackage (pkg, root) = do
      paths <- marrFilesBelow root
      concat <$> mapM (packageModule pkg root) paths

    packageModule pkg root path
      | not (insideRoot root path) = pure []
      | otherwise = do
          let rel = makeRelative root path
              dirsInPackage = init (splitDirectories rel)
              target
                | null dirsInPackage = "@" <> pkg <> " " <> moduleName
                | otherwise = T.concat [
                    "@", pkg, " '",
                    T.intercalate "/" (map T.pack dirsInPackage), "/' [",
                    moduleName, "]"
                  ]
              moduleName = T.pack (dropExtension (takeFileName path))
          if not (simpleModuleName moduleName)
            then pure []
            else readDiskModule (const (Just target)) path

-- | Every @*.marr@ file below a directory, skipping dot-directories.
marrFilesBelow :: FilePath -> IO [FilePath]
marrFilesBelow root = do
  exists <- doesDirectoryExist root
  if not exists then pure [] else go root
  where
    go dir = do
      names <- listDirectory dir
      concat <$> mapM (visit dir) names

    visit dir name = do
      let path = dir </> name
      isDir <- doesDirectoryExist path
      if isDir
        then if take 1 name == "." then pure [] else go path
        else if takeExtension name == ".marr" then pure [path] else pure []

-- | Every @*.marr@ file directly inside one of these directories.  A
--   directory that does not exist contributes nothing.
marrFilesIn :: [FilePath] -> IO [FilePath]
marrFilesIn roots = concat <$> mapM one (nub roots)
  where
    one dir = do
      exists <- doesDirectoryExist dir
      if not exists
        then pure []
        else do
          names <- listDirectory dir
          pure [ dir </> name | name <- names, takeExtension name == ".marr" ]

-- | The module names these directories hold, one per @*.marr@ file a plain
--   import can write.  This is what a misspelled import is compared against.
moduleNamesIn :: [FilePath] -> IO [Text]
moduleNamesIn roots = do
  paths <- marrFilesIn roots
  pure $ nub
    [ name
    | path <- paths
    , let name = T.pack (dropExtension (takeFileName path))
    , simpleModuleName name
    ]

-- | Read a source file as UTF-8, whatever the process locale says.
--
--   Mårran source is UTF-8 by definition, but 'Data.Text.IO.readFile' decodes
--   with the locale encoding, which makes a non-ASCII source file fail under a
--   non-UTF-8 locale.  Reading the bytes and decoding them here keeps the
--   loader independent of the environment.
readSourceFile :: FilePath -> IO (Either Text Text)
readSourceFile path = do
  raw <- BS.readFile path
  pure $ case TE.decodeUtf8' raw of
    Left e -> Left $ T.concat [
        "cannot decode `", T.pack path, "` as UTF-8: ", T.pack (show e) ]
    Right src -> Right src

-- | Read a program whose first module is already in memory.
--
--   Tests write their program in a string; the imports it names are still read
--   from disk, because a program that imports a module must see the same file a
--   reader would.
loadText :: FilePath -> Text -> IO (Either LoadError (Program Ast.TopLevelStat))
loadText = loadTextIn []

-- | 'loadText' with the project's module directories.
loadTextIn :: [FilePath] -> FilePath -> Text -> IO (Either LoadError (Program Ast.TopLevelStat))
loadTextIn = loadTextWith True

-- | Read one module of a project as the root of the graph.
--
--   An editor opens whichever file the reader is looking at, and that file is
--   usually a library: `module List`, `module Maybe`.  Checking it is the same
--   work as checking a program, but the `module Main` rule belongs to running a
--   file, not to reading it.  The reader that does not run the file therefore
--   turns the rule off: that is the language server, `check`, and the dump
--   phases up to `infer`.  `run`, `test` and `dump interpret` execute the file
--   and still require the header.
loadModuleText :: FilePath -> Text -> IO (Either LoadError (Program Ast.TopLevelStat))
loadModuleText = loadModuleTextIn []

-- | 'loadModuleText' with the project's module directories.
loadModuleTextIn :: [FilePath] -> FilePath -> Text -> IO (Either LoadError (Program Ast.TopLevelStat))
loadModuleTextIn = loadTextWith False

loadTextWith :: Bool -> [FilePath] -> FilePath -> Text -> IO (Either LoadError (Program Ast.TopLevelStat))
loadTextWith requireMain dirs path src =
  case parseSource entry src of
    Left e -> pure $ Left e
    Right c -> do
      layout <- packageLayout entry
      graph <- readGraph dirs layout entry src c
      pure $ graph >>= resolveGraph requireMain entry
  where
    -- One spelling for the entry everywhere.  A graph key, a unit path and a
    -- span's file all have to be the same string, because the compiler looks
    -- a span's file up in the unit's own path list: `./a.marr` and `a.marr`
    -- name one file, and on Windows `a/b.marr` and `a\b.marr` do too.  A
    -- mismatch does not fail loudly, it just drops the position from every
    -- diagnostic inside the entry unit.
    entry = normalise path

-- | Parse one file, keeping the location of a syntax error.
--
--   The message is still the rendered diagnostic: the command line prints it
--   as it always did.  The span is now carried alongside so a caller that
--   publishes diagnostics can attach the error to the token that caused it
--   rather than to the first character of the file.
parseSource :: FilePath -> Text -> Either LoadError Chunk
parseSource path src =
  case parseChunkFromTextInfo path src of
    Left info -> Left $ LoadError (peSpan info)
      (renderParseErrorIn (sourceMapFor path src) info) (peNotes info)
    Right c -> Right c

-- | The files an import may mean, in the order they are tried.
--
--   A module next to its importer wins, so a program can carry its own library;
--   the project's own module directories come next (@modules@ in @marr.av@),
--   then the bundled directories, which keep @--run@ working from a build
--   directory as well as from the repository root.  A name with a separator is
--   a path the writer chose, so it is looked up next to the importer and as
--   written only: adding @app/marr@ to a deliberate path would be guessing.  A
--   prefixed name whose first segment is a package is also looked up inside
--   that package's tree (D5).
searchCandidates :: FilePath -> Text -> [FilePath]
searchCandidates = searchCandidatesWith [] []

-- | 'searchCandidates' with the project's module directories and the module
--   directories of the standard-library packages the lock names.  The latter
--   are searched only when the lock turns the built-in set off, and they come
--   after the bundled directories, which is the order §3.1 fixes.  A package
--   path is not searched here: a prefixed import is resolved against the
--   package's own root, so it cannot be shadowed by a directory of the same
--   name next to the program (D5).
searchCandidatesWith :: [FilePath] -> [FilePath] -> FilePath -> Text -> [FilePath]
searchCandidatesWith extra stdDirs importer name =
  nub [ dir </> file | dir <- dirs, dir /= "" ]
  where
    file = T.unpack name <> ".marr"
    named = T.unpack name
    deliberate = isAbsolute named || any (`elem` ("/\\" :: String)) named
    here = takeDirectory importer
    dirs
      | deliberate = [here, "."]
      | otherwise = here : extra <> ("." : bundled <> stdDirs)
    bundled = ["app/marr", "app", "../app/marr", "../app", "../../app/marr", "../../app"]

-- | The file a prefixed name means inside a package: @tui/widgets@ is
--   @<root>/widgets.marr@ under the root of @tui@.  A bare name is never a
--   package path, because a package's own imports are relative to it.
packagePath :: [(Text, FilePath)] -> Text -> Maybe (Text, FilePath)
packagePath packages name = case T.splitOn "/" name of
  first : rest
    | not (null rest)
    , Just root <- lookup first packages ->
        Just (first, normalise (root </> T.unpack (T.intercalate "/" rest) <> ".marr"))
  _ -> Nothing

-- | Whether a file is inside a root (D18).
--
--   @System.FilePath.normalise@ keeps @..@ on purpose, because a component
--   might be a symlink, so containment needs its own lexical collapse: a
--   @..@ drops the component before it, and a @..@ that would leave the root
--   cannot drop one.
insideRoot :: FilePath -> FilePath -> Bool
insideRoot root candidate =
  case canonical root of
    [] -> False
    parts -> take (length parts) (canonical candidate) == parts

-- | 'insideRoot' after resolving symlinks for a path that exists.  A lexical
--   check alone lets a symlink inside a package point at a file outside it;
--   canonicalising both paths catches that.  A path that does not exist yet
--   falls back to the lexical answer.
insideRootResolved :: FilePath -> FilePath -> IO Bool
insideRootResolved root candidate
  | not (insideRoot root candidate) = pure False
  | otherwise = do
      rootReal <- try (canonicalizePath root) :: IO (Either IOException FilePath)
      candidateReal <- try (canonicalizePath candidate) :: IO (Either IOException FilePath)
      pure $ case (rootReal, candidateReal) of
        (Right r, Right c) -> insideRoot r c
        _ -> True

canonical :: FilePath -> [FilePath]
canonical = go [] . splitDirectories . normalise
  where
    go acc [] = reverse acc
    go acc (".." : rest) = case acc of
      parent : more
        | parent /= ".." && parent /= "/" -> go more rest
      _ -> go (".." : acc) rest
    go acc (part : rest) = go (part : acc) rest

-- | A stdlib module that is compiled into the executable, if no file has it.
--
--   The embedded map is keyed by module name and points at the package path
--   the sources were read from, so a node path and a diagnostic read as
--   @packages\/std.containers\/src\/map.marr@.  Disk wins: the map is only
--   consulted after 'firstExisting' found nothing.
embeddedModule :: Text -> Maybe FilePath
embeddedModule name = Map.lookup name StdlibSources.modulePaths

-- | The embedded copy of a module at one graph path.
--
--   The map's keys are the repository's spelling with @/@, while a graph path
--   is the platform's spelling; on Windows the two differ, and asking the map
--   with the normalized path alone would miss every module in a downloaded
--   compiler.  The second lookup restores the map's own spelling.
embeddedSource :: FilePath -> Maybe Text
embeddedSource p = case Map.lookup p StdlibSources.sources of
  Just src -> Just src
  Nothing -> Map.lookup (slash p) StdlibSources.sources

slash :: FilePath -> FilePath
slash = map (\c -> if c == pathSeparator then '/' else c)

-- | One module an import line names, after the directory nesting was
--   flattened into its path.
data ImportSpec = ImportSpec {
    isName    :: Text
  , isAlias   :: Maybe Text
  , isNames   :: Maybe ImportNames
  , isNative  :: Bool
    -- | For a package import: the package name and the effective qualifier.
  , isPackage :: Maybe (Text, Text)
  } deriving (Show)

-- | The written imports of one module header, as flattened module specs plus
--   package scopes that name no module.
importSpecs :: ImportDecl -> (Maybe PackageScope, [ImportSpec])
importSpecs decl = case idScope decl of
  Nothing ->
    (Nothing, flattenUnit "" False Nothing (idUnit decl))
  Just ImportNative -> case idUnit decl of
    Nothing -> (Nothing, [ImportSpec "" Nothing Nothing True Nothing])
    Just u -> (Nothing, flattenUnit "" True Nothing (Just u))
  Just (ImportPackage pkg) ->
    let qualifier = fromMaybe pkg (idScopeAlias decl)
    in case idUnit decl of
         Nothing -> (Just (PackageScope pkg qualifier (idSpan decl)), [])
         Just u ->
           (Nothing, flattenUnit "" False (Just (pkg, qualifier)) (Just u))
  where
    flattenUnit prefix native pkg = \case
      Nothing -> []
      Just u -> go prefix u
      where
        go pre = \case
          ImportModule n alias names ->
            [ ImportSpec (joinImportPath pre n) alias names native pkg ]
          ImportDir d us ->
            concatMap (go (joinImportPath pre d)) us

joinImportPath :: Text -> Text -> Text
joinImportPath prefix d
  | T.null prefix = d
  | T.null d = prefix
  | T.last prefix == '/' || T.last prefix == '\\' = T.concat [prefix, d]
  | otherwise = T.concat [prefix, "/", d]

readGraph :: [FilePath] -> PackageLayout -> FilePath -> Text -> Chunk -> IO (Either LoadError (Map FilePath Node))
readGraph dirs layout mainPath mainSource mainChunk =
  go (Map.singleton mainPath (Node mainPath mainSource mainChunk [] [] Map.empty Map.empty)) [mainPath]
  where
    packages = layoutPackages layout
    -- A package scope accepts both third-party packages and the standard
    -- library: a built-in standard package resolves inside the snapshot the
    -- compiler carries, while a lock that turns the snapshot off resolves it
    -- inside the locked tree.
    scoped = scopedPackages layout

    -- The lock's standard-library trees answer a bare import only when the
    -- built-in set is off (P9), and then after the bundled directories.
    stdDirs
      | layoutBuiltin layout = []
      | otherwise = map snd (layoutStdDirs layout)

    go nodes [] = pure $ Right nodes
    go nodes (p : rest) = case Map.lookup p nodes of
      Nothing -> go nodes rest
      Just n -> do
        step <- readNodeImports nodes (nPath n) (nChunk n)
        case step of
          Left e -> pure $ Left e
          Right (nodes', planned, scopes, added) ->
            go (Map.insert p (n {nImports = planned, nPackageScopes = scopes}) nodes')
               (rest <> added)

    readNodeImports nodes importer modChunk = do
      step <- readWritten nodes importer (mhImports (Ast.modHeader modChunk))
      case step of
        Left e -> pure $ Left e
        Right (nodes', planned, scopes, added) ->
          case scopeConflict scopes of
            Just sc -> pure $ Left $ LoadError (psSpan sc) (T.concat [
                "the package qualifier `", psQualifier sc,
                "` is used by more than one package import"
              ]) ["alias one of the imports with `as`"]
            Nothing -> do
              onDemand <- readOnDemand nodes' modChunk scopes
              case onDemand of
                Left e -> pure $ Left e
                Right (nodes'', synthetic, added') ->
                  pure $ Right
                    ( nodes'', planned <> synthetic, scopes
                    , nub (added <> added') )

    readWritten nodes _ [] = pure $ Right (nodes, [], [], [])
    readWritten nodes importer (decl : rest) = do
      let (mScope, specs) = importSpecs decl
      scopeOk <- case mScope of
        Nothing -> pure $ Right ()
        Just sc -> packageScopeExists (psSpan sc) (psPackage sc)
      case scopeOk of
        Left e -> pure $ Left e
        Right () -> do
          resolved <- traverse (resolveSpec importer (idSpan decl)) specs
          case sequence resolved of
            Left e -> pure $ Left e
            Right pairs -> do
              let paths = [ p | (_, SrcModule p) <- pairs ]
              loaded <- loadAll nodes paths
              case loaded of
                Left e -> pure $ Left e
                Right (nodes', addedHere) -> do
                  more <- readWritten nodes' importer rest
                  case more of
                    Left e -> pure $ Left e
                    Right (nodes'', plannedRest, scopesRest, addedRest) -> do
                      let plannedHere =
                            [ Import sp src names alias pkg True
                            | (spec, src) <- pairs
                            , let sp = idSpan decl
                                  names = isNames spec
                                  alias = isAlias spec
                                  pkg = isPackage spec
                            ]
                      pure $ Right
                        ( nodes''
                        , plannedHere <> plannedRest
                        , maybe [] (: []) mScope <> scopesRest
                        , nub (addedHere <> addedRest)
                        )

    packageScopeExists sp pkg = case lookup pkg scoped of
      Just _ -> pure $ Right ()
      Nothing -> pure $ Left $ LoadError sp (T.concat [
          "the project has no package `", pkg, "`"
        ]) [ case scoped of
               [] -> "`morko.lock` pins no packages"
               _ -> "`morko.lock` pins: " <> T.intercalate ", " (map fst scoped) ]

    scopeConflict scopes =
      find isConflict (nubBy sameScope scopes)
      where
        sameScope a b = psPackage a == psPackage b && psQualifier a == psQualifier b
        isConflict sc =
          any (\other -> psQualifier other == psQualifier sc
                           && psPackage other /= psPackage sc)
              scopes

    -- Modules of a package scope are selected on demand: only the module
    -- segment of a three-part qualified name the file actually writes is
    -- loaded.  No use means no package module is read at all.
    readOnDemand nodes modChunk scopes
      | null scopes = pure $ Right (nodes, [], [])
      | otherwise = do
          let needed = dedupeOn (\(sc, m) -> (psQualifier sc, m))
                ( [ (sc, moduleSeg)
                  | QualUse name _ _ <- qualUses modChunk
                  , Just (segs, _) <- [splitQualifiedParts name]
                  , [pkgSeg, moduleSeg] <- [segs]
                  , Just sc <- [find ((== pkgSeg) . psQualifier) scopes]
                  ]
                  <> [ (sc, m)
                     | ExportModuleItem _ (Just pkgSeg) m _ _ <-
                         maybe [] id (mhExports (Ast.modHeader modChunk))
                     , Just sc <- [find ((== pkgSeg) . psQualifier) scopes]
                     ]
                )
          resolved <- traverse one needed
          case sequence resolved of
            Left e -> pure $ Left e
            Right entries -> do
              let paths = [ p | (_, _, p) <- entries ]
              loaded <- loadAll nodes paths
              case loaded of
                Left e -> pure $ Left e
                Right (nodes', added) ->
                  let synthetic =
                        [ Import (psSpan sc) (SrcModule path) Nothing Nothing
                            (Just (psPackage sc, psQualifier sc)) False
                        | (sc, _, path) <- entries
                        ]
                  in pure $ Right (nodes', synthetic, added)
      where
        one (sc, moduleSeg) = do
          res <- resolvePackageModule (psSpan sc) (psPackage sc) moduleSeg
          pure $ fmap (\src -> case src of
              SrcModule path -> (sc, moduleSeg, path)
              SrcNative _ -> (sc, moduleSeg, "")) res

    resolveSpec importer sp spec
      | isNative spec = pure $ Right (spec, SrcNative (isName spec))
      | Just (pkg, _) <- isPackage spec =
          fmap (\src -> (spec, src)) <$> resolvePackageModule sp pkg (isName spec)
      | otherwise = do
          src <- resolveLocalModule importer sp (isName spec)
          pure $ fmap (\s -> (spec, s)) src

    resolvePackageModule sp pkg name = case lookup pkg scoped of
      Nothing -> pure $ Left $ LoadError sp (T.concat [
          "the project has no package `", pkg, "`"
        ]) [ case scoped of
               [] -> "`morko.lock` pins no packages"
               _ -> "`morko.lock` pins: " <> T.intercalate ", " (map fst scoped) ]
      Just root -> do
        let rel = T.unpack name
            candidate = normalise (root </> (rel <> ".marr"))
        contained <- insideRootResolved root candidate
        let embedded = layoutBuiltin layout && StdlibSources.isEmbeddedPath candidate
        if isAbsolute rel || not (insideRoot root candidate) || not contained
          then pure $ Left $ LoadError sp (T.concat [
              "`", name, "` leaves package `", pkg, "`"
            ]) [ "a package path stays inside " <> T.pack root ]
          else do
            exists <- doesFileExist candidate
            if exists || embedded
              then pure $ Right $ SrcModule candidate
              else pure $ Left $ LoadError sp (T.concat [
                  "cannot find the module `", name, "` in package `", pkg, "`"
                ]) ["looked for: " <> T.pack candidate]

    resolveLocalModule importer sp name = do
      let candidates = searchCandidatesWith dirs stdDirs importer name
          named = T.unpack name
          deliberate = isAbsolute named || any (`elem` ("/\\" :: String)) named
          importerRoot = listToMaybe
            [ (pkg, root)
            | (pkg, root) <- packages
            , insideRoot root (normalise importer)
            ]
          hereCandidate = normalise (takeDirectory importer </> (named <> ".marr"))
      case importerRoot of
        -- D18: an import from inside a package stays inside that package.
        -- A written path that leaves the root is refused even when the file
        -- does not exist; a bare name is searched only inside the root (with
        -- the embedded standard library as the last resort).
        Just (pkg, root)
          | isAbsolute named
              || (deliberate && not (insideRoot root hereCandidate)) ->
              pure $ Left $ LoadError sp (T.concat [
                  "`", name, "` leaves package `", pkg, "`"
                ]) [ "a package path stays inside " <> T.pack root ]
          | otherwise -> do
              let inside = filter (insideRoot root . normalise) candidates
              local <- firstExisting inside
              case local of
                Just localPath -> do
                  contained <- insideRootResolved root localPath
                  if contained
                    then pure $ Right $ SrcModule (normalise localPath)
                    else pure $ Left $ LoadError sp (T.concat [
                        "`", name, "` leaves package `", pkg, "`"
                      ]) [ "a package path stays inside " <> T.pack root ]
                Nothing -> case (layoutBuiltin layout, embeddedModule name) of
                  (True, Just path) -> pure $ Right $ SrcModule (normalise path)
                  _ -> missingModule sp name inside Nothing
        Nothing -> do
          local <- firstExisting candidates
          case local of
            Just localPath -> pure $ Right $ SrcModule (normalise localPath)
            Nothing -> case packagePath packages name of
              Just (packageName, packageFile) ->
                case lookup packageName packages of
                  Just root -> do
                    -- D18: an import that leaves its package is refused even
                    -- when the file it names does not exist, so a `..` cannot
                    -- probe the project; an existing symlink is resolved too.
                    contained <- insideRootResolved root packageFile
                    if not (insideRoot root packageFile) || not contained
                      then pure $ Left $ LoadError sp (T.concat [
                          "`", name, "` leaves package `", packageName, "`"
                        ]) [ "a package path stays inside " <> T.pack root ]
                      else pure $ Left $ LoadError sp (T.concat [
                          "`", name, "` is not a local module; package modules use `@package`"
                        ]) [ "write `" <> packageImportSuggestion packageName name <> "`" ]
                  Nothing -> missingModule sp name candidates Nothing
              Nothing -> missingModule sp name candidates Nothing

    packageImportSuggestion pkg name =
      let rest = T.drop (T.length pkg + 1) name
          parts = filter (not . T.null) (T.splitOn "/" rest)
      in case reverse parts of
           [] -> "import @" <> pkg
           [moduleName] -> T.concat ["import @", pkg, " ", moduleName]
           (moduleName : revDirs) ->
             let dir = T.intercalate "/" (reverse revDirs)
             in T.concat ["import @", pkg, " '", dir, "/' [", moduleName, "]"]

    -- The embedded map is the last answer, and only while it is the whole
    -- standard library: a lock that turns the built-in set off means the
    -- module is simply not in the project (P9).
    missingModule sp name candidates packageFile =
      case (layoutBuiltin layout, embeddedModule name) of
        (True, Just path) -> pure $ Right $ SrcModule (normalise path)
        _ -> do
          -- The names actually on disk, not the paths that were tried: a
          -- typo is a misspelling of a module that exists beside it.
          known <- moduleNamesIn (map takeDirectory candidates)
          pure $ Left $ LoadError sp (T.concat [
              "cannot find the module `", name, "`"
            ]) ( [ "looked for: " <> T.intercalate ", " (map T.pack (candidates <> maybe [] pure packageFile))
                 , standardNote
                 ]
                 <> maybe [] (\s -> ["did you mean `" <> s <> "`?"])
                      (Suggest.best known name)
               )

    standardNote
      | layoutBuiltin layout =
          "also checked the standard library compiled into this executable"
      | null (layoutStdVersions layout) =
          "the project's `morko.lock` pins no standard-library package"
      | otherwise =
          "`morko.lock` pins the standard library at " <> T.intercalate ", "
            [ package <> " " <> renderVersion version
            | (package, version) <- layoutStdVersions layout
            ]

    loadAll nodes [] = pure $ Right (nodes, [])
    loadAll nodes (p : ps)
      | Map.member p nodes = loadAll nodes ps
      | otherwise = do
          -- A file on disk wins over the copy compiled into the executable:
          -- `firstExisting` only reaches the embedded map when the search
          -- found nothing, and the path here is that search's own spelling,
          -- so an existing file is the one the writer asked for.
          onDisk <- doesFileExist p
          decoded <-
            if onDisk
              then readSourceFile p
              else case embeddedSource p of
                Just src -> pure $ Right src
                Nothing -> readSourceFile p
          case decoded of
            Left err -> pure $ Left $ LoadError noSpan err []
            Right src ->
              case parseSource p src of
                Left e -> pure $ Left e
                Right c -> do
                  let chunkSource = src
                  step <- loadAll (Map.insert p (Node p chunkSource c [] [] Map.empty Map.empty) nodes) ps
                  pure $ fmap (\(ns, added) -> (ns, p : added)) step

dedupeOn :: Eq b => (a -> b) -> [a] -> [a]
dedupeOn key = go []
  where
    go _ [] = []
    go seen (x : xs)
      | key x `elem` seen = go seen xs
      | otherwise = x : go (key x : seen) xs

-- | What the lock beside an entry says about the packages next to the program
--   (D5, P9, P11).
--
--   A registry package lives under @.marran/packages/<name>/@; a path package
--   is read where it is; a git package is materialised there too.  The module
--   directory is the package's own @modules@, copied into the lock by @morko@,
--   so the loader reads no package configuration.  A lock that cannot be read
--   leaves the layout empty, and the compiler then reports the missing module
--   instead of a package problem, which is the division D10 keeps.
data PackageLayout = PackageLayout
  { -- | Third-party packages, by module directory, in lock order.
    layoutPackages :: [(Text, FilePath)]
  , -- | Standard-library packages the lock names, by module directory.
    layoutStdDirs :: [(Text, FilePath)]
  , -- | Whether this compiler's built-in set answers the lock (P9).
    layoutBuiltin :: Bool
  , -- | The standard-library versions the lock pins, for the note a missing
    --   module carries when the built-in set is off.
    layoutStdVersions :: [(Text, Version)]
  }

-- | The layout an entry file sees, walking up for @morko.lock@.
packageLayout :: FilePath -> IO PackageLayout
packageLayout source = do
  found <- findLockFile (takeDirectory (normalise source))
  case found of
    Nothing -> pure withoutLock
    Just lockPath -> do
      raw <- readSourceFile lockPath
      pure $ case raw of
        Left _ -> withoutLock
        Right text -> case Lock.parseLock lockPath text of
          Left _ -> withoutLock
          Right lock -> fromLock (takeDirectory lockPath) lock
  where
    withoutLock = PackageLayout [] [] True []

-- | Nothing pinned: a lone program keeps the whole built-in set, which is the
--   property a downloaded compiler had before packages existed (§3.3).
fromLock :: FilePath -> Lock.Lock -> PackageLayout
fromLock directory lock =
  PackageLayout
    { layoutPackages =
        [ (Lock.lockName package, dir)
        | package <- packages
        , not (isStd (Lock.lockName package))
        , Just dir <- [moduleDir package]
        ]
    , layoutStdDirs =
        [ (Lock.lockName package, dir)
        | package <- packages
        , isStd (Lock.lockName package)
        , Just dir <- [moduleDir package]
        ]
    , layoutBuiltin = case compilerVersion of
        Just version -> Lock.builtinSatisfied isStd version lock
        Nothing -> False
    , layoutStdVersions =
        [ (Lock.lockName package, Lock.lockVersion package)
        | package <- packages
        , isStd (Lock.lockName package)
        ]
    }
  where
    packages = Lock.lockPackages lock

    compilerVersion = either (const Nothing) Just (parseVersion StdlibSources.version)

    moduleDir package = case Lock.lockSource package of
      Lock.PathLock relative ->
        inside (normalise (directory </> relative)) package
      Lock.RegistryLock _ _ -> inside (treeOf package) package
      Lock.GitLock _ _ _ -> inside (treeOf package) package
      Lock.BuiltinLock -> inside (treeOf package) package

    treeOf package =
      directory </> ".marran" </> "packages" </> T.unpack (Lock.lockName package)

    -- A module directory that points outside its package is ignored: the
    -- search must not leave the tree the lock names.
    inside root package
      | insideRoot root (root </> Lock.lockModules package) =
          Just (normalise (root </> Lock.lockModules package))
      | otherwise = Nothing

isStd :: Text -> Bool
isStd name = name `elem` [package | (package, _, _) <- StdlibSources.builtin]

-- | The package roots a package scope can address.
--
--   Third-party packages come from the lock.  Standard packages come from the
--   snapshot compiled into this compiler when the lock does not turn it off,
--   and from the lock's own trees when it does.
scopedPackages :: PackageLayout -> [(Text, FilePath)]
scopedPackages layout = layoutPackages layout <> stdPackages
  where
    stdPackages
      | layoutBuiltin layout =
          [ (name, normalise (root </> directory))
          | (name, root) <- StdlibSources.packages
          , Just directory <- [Map.lookup name StdlibSources.packageModules]
          ]
      | otherwise = layoutStdDirs layout

-- | The nearest @morko.lock@ at or above a directory.
findLockFile :: FilePath -> IO (Maybe FilePath)
findLockFile directory = do
  let here = normalise directory
      candidate = here </> "morko.lock"
      parent = takeDirectory here
  exists <- doesFileExist candidate
  if exists
    then pure (Just candidate)
    else if parent == here then pure Nothing else findLockFile parent

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (p : ps) = do
  ok <- doesFileExist p
  if ok then pure (Just p) else firstExisting ps

-- ---------------------------------------------------------------------------
-- Resolving
-- ---------------------------------------------------------------------------

-- | The strong components of the import graph, dependencies first.
--
--   `stronglyConnComp` answers in dependency order, so a component comes after
--   everything it imports; that is the order the tables are settled in and the
--   order the front end checks them in.
resolveGraph :: Bool -> FilePath -> Map FilePath Node -> Either LoadError (Program Ast.TopLevelStat)
resolveGraph requireMain entry nodes = do
  -- Only `module Main` is a program.  A file that names itself otherwise is a
  -- library, and running it would mean running something the writer wrote to be
  -- imported; saying so is better than finding no `main` and starting anyway.
  -- Reading a file is not running it: 'loadModuleText' turns this check off, so
  -- an editor, `check` and the dump phases up to `infer` can read any module
  -- where it is written, and a package that is a library is checkable at all.
  when requireMain $
    case Map.lookup entry nodes of
      Just n | Ast.mhName (Ast.modHeader (nChunk n)) /= "Main" ->
        Left $ LoadError (Ast.mhSpan (Ast.modHeader (nChunk n))) (T.concat [
            "`", Ast.mhName (Ast.modHeader (nChunk n)),
            "` is a library, not a program: a file that is run must say `module Main`"
          ]) []
      _ -> pure ()
  settled <- foldlM settleComponent nodes comps
  pure $ Program
    (map (unitOf settled) comps)
    (Map.toList (Map.map nSource settled))
    entry
  where
    comps = Graph.stronglyConnComp
      [ (p, p, deps n) | (p, n) <- Map.toList nodes ]
    deps n = [ p | Import _ (SrcModule p) _ _ _ _ <- nImports n ]

members :: SCC a -> [a]
members = \case
  AcyclicSCC p -> [p]
  CyclicSCC ps -> ps

-- | One unit of checking.
--
--   A module alone is a unit of its own.  The modules of a cycle share a unit,
--   because their type-level declarations have to be read together, but each
--   keeps its own tables and its own declarations.
unitOf :: Map FilePath Node -> SCC FilePath -> Unit Ast.TopLevelStat
unitOf nodes comp = Unit paths [ (p, settledModule (nodes Map.! p)) | p <- paths ]
  where
    paths = members comp

settledModule :: Node -> Module Ast.TopLevelStat
settledModule n = (nChunk n) {
    modHeader = (Ast.modHeader (nChunk n)) {
        mhResolved = nVisible n
      , mhPublished = nPublished n
      }
  }

-- | Settle the tables of one component.  A single module reads its imports from
--   the tables earlier components already settled; a cycle grows its own tables
--   until they stop changing, then the strict pass reports what never appeared.
settleComponent ::
     Map FilePath Node
  -> SCC FilePath
  -> Either LoadError (Map FilePath Node)
settleComponent nodes comp = do
  let paths = members comp
      -- Tables of the modules settled so far.  `Map.union` below is left-biased,
      -- so a member's own grown table wins over the stale one in `nodes`.
      known = Map.map nPublished nodes
      start = Map.fromList [ (p, declaredTable nodes p) | p <- paths ]
      grown = grow nodes paths (Map.union start known)
      tables = Map.union grown known
  published <- foldlM (\t p -> do
                  pub <- strictPublish nodes tables p
                  pure $ Map.insert p pub t) Map.empty paths
  let allTables = Map.union published tables
  visible <- foldlM (\t p -> do
                vis <- strictVisible nodes allTables p
                pure $ Map.insert p vis t) Map.empty paths
  -- Qualification is the last step of settling: it reads the published table
  -- of every imported module, which is only now final, and the visible table of
  -- the module itself, which says what an import actually reached.
  let info = ModuleInfo nodes allTables (enumsOf nodes) (effectsOf nodes)
  qualified <- foldlM (\t p -> do
                  chunk' <- qualifyNode info (visible Map.! p) (nodes Map.! p)
                  pure $ Map.insert p chunk' t) Map.empty paths
  pure $ foldl' (\ns p -> case (Map.lookup p published, Map.lookup p visible, Map.lookup p qualified) of
      (Just pub, Just vis, Just chunk') ->
        Map.adjust (\n -> n {nPublished = pub, nVisible = vis, nChunk = chunk'}) p ns
      _ -> ns) nodes paths

-- ---------------------------------------------------------------------------
-- Qualified names
-- ---------------------------------------------------------------------------

-- | Everything a qualified name may need to see.
data ModuleInfo = ModuleInfo {
    miNodes   :: Map FilePath Node
  , miTables  :: Map FilePath Table
  , miEnums   :: Enums
    -- | The operations each effect declares, per module.  An operation is not
    --   a top-level name: it travels with its effect, so the published table
    --   cannot answer `M::op` on its own.
  , miEffects :: Map FilePath (Map Text [Text])
  }

-- | The effects each module declares, and the operations of each.
effectsOf :: Map FilePath Node -> Map FilePath (Map Text [Text])
effectsOf nodes = Map.map ofNode nodes
  where
    ofNode n = Map.fromList
      [ (name, [ op | Ast.EffectOp _ op _ _ <- ops ])
      | Ast.EffectDef _ name _ ops _ <- Ast.modDecls (nChunk n)
      ]

-- | What a resolved qualified name asks the file to do with the spelling.
--
--   A value keeps its spelling and becomes a binding of its own; every other
--   namespace is resolved here and the syntax tree carries the local name.
data Decision = Decision {
    dRewrite :: Maybe Text
  , dAlias   :: Maybe QualifiedAlias
  }

-- | A declaration a qualified name can name.
data Target =
    TableTarget Imported
    -- | An operation, and the effect that declares it as the source offers it.
    --   The operation's own name is the one the use writes.
  | OpTarget Text Imported

-- | One spelling a file may use for an imported module, and where it leads.
data QualifiedSpelling = QualifiedSpelling {
    qsSegments :: [Text]
  , qsSource   :: Source
  , qsPackage  :: Maybe Text
  } deriving (Eq, Show)

-- | The spellings a file may use for the modules it imports.
--
--   A module answers to its header's name and to the name of its file: the
--   header is what it calls itself, the file name is what `import` writes, and
--   a reader may have either in mind.  A module alias replaces those spellings;
--   a package import adds the package-qualified spelling beside the module one
--   (or alone, when the module was loaded on demand by a package scope).
importedSpellings :: Map FilePath Node -> Node -> [QualifiedSpelling]
importedSpellings nodes n = nub
  [ QualifiedSpelling segs src pkgName
  | i <- nImports n
  , let src = iSource i
        names = moduleSpellings i src
        pkgName = fst <$> iPackage i
  , segs <- bareSegs i names <> packageSegs i names
  ]
  where
    bareSegs i names = [ [m] | iBareModule i, m <- names ]
    packageSegs i names = case iPackage i of
      Just (_, q) -> [ [q, m] | m <- names ]
      Nothing -> []

    moduleSpellings i src = case iModuleAlias i of
      Just a -> [a]
      Nothing -> case src of
        -- `import @native` is the whole native scope, so every native module
        -- is a name it can be asked about.  The source of a spelling is still
        -- the one module that actually offers the name: `@native` brings
        -- `sayn`, but `Numbers::sayn` must be told that `Numbers` does not
        -- offer it.
        SrcNative m | T.null m -> moduleNames
        SrcNative m -> [m]
        SrcModule p -> case Map.lookup p nodes of
          Nothing -> []
          Just srcNode -> nub
            [ Ast.mhName (Ast.modHeader (nChunk srcNode))
            , T.pack (dropExtension (baseName p))
            ]

-- | Resolve every qualified name in one module and record what it found.
qualifyNode :: ModuleInfo -> Table -> Node -> Either LoadError Chunk
qualifyNode info visible n = do
  let header = Ast.modHeader thisChunk
  decisions <- foldlM decide Map.empty (qualUses thisChunk)
  let (chunk', _) = mapQualified
        (\_ kind name -> Map.lookup (kind, name) decisions >>= dRewrite)
        thisChunk
      -- One spelling can be used in more than one namespace: `M::Some` is a
      -- value in an expression and a constructor in a pattern, and the two
      -- decisions describe the same binding.  Keeping one alias per qualified
      -- spelling and local name is what lets the checker add it once.
      aliases = Map.map nondescript $ Map.fromListWith (<>)
        [ (name, [alias])
        | ((_, name), d) <- Map.toList decisions
        , Just alias <- [dAlias d]
        ]
  let exports' = fmap (map (resolveItemOrigin info n)) (Ast.mhExports header)
  pure chunk' { Ast.modHeader = header {mhQualified = aliases, mhExports = exports'} }
  where
    nondescript = foldr keep []
    keep a acc
      | any (same a) acc = acc
      | otherwise = a : acc
    same a b = qaLocal a == qaLocal b
            && qaKind a == qaKind b
            && qaOrigin a == qaOrigin b
            && qaName a == qaName b
            && qaOp a == qaOp b
    resolveItemOrigin info' n' item@(ExportModuleItem sp mpkg m _ _) =
      case exportModuleSource (miNodes info') n' sp mpkg m of
        Right src -> item { emOrigin = Just $ case src of
            SrcModule path -> FromModule path
            SrcNative m' -> FromNative m'
          }
        Left _ -> item
    resolveItemOrigin _ _ item = item

    thisChunk = nChunk n
    sources = importedSpellings (miNodes info) n

    decide acc (QualUse name sp kind)
      | Map.member (kind, name) acc = pure acc
      | otherwise = do
          d <- resolveUse info visible (nImports n) sources sp kind name
          pure $ Map.insert (kind, name) d acc

-- | Resolve one qualified spelling in the namespace its position implies.
resolveUse ::
     ModuleInfo
  -> Table
  -> [Import]
  -> [QualifiedSpelling]
  -> Span
  -> UseKind
  -> Text
  -> Either LoadError Decision
resolveUse info visible imports sources sp kind q = do
  (segs, x) <- case splitQualifiedParts q of
    Just pair -> pure pair
    Nothing -> qualError sp (T.concat ["`", q, "` is not a qualified name"]) []
  when (length segs > 2) $
    qualError sp (T.concat [
        "`", q, "` has more than three segments; a qualified name is `m::d` or `p::m::d`"
      ]) []
  let m = T.intercalate "::" segs
  src <- findSource segs x
  offer <- offeredTable src
  target <- findTarget m x src offer
  case target of
    TableTarget imp
      | kind == UseValue -> do
          local <- localSpelling visible sp m x imp
          pure $ Decision Nothing (Just $ alias local Nothing imp Nothing)
      | kind == UseCtor -> do
          local <- localSpelling visible sp m x imp
          en <- constructorEnum info visible sp m x imp
          -- A pattern is matched against the constructor's declared name, so
          -- the spelling is rewritten rather than aliased: the tag a value
          -- carries is the declared one, not the one this file imported it
          -- under.
          pure $ Decision (Just (imName imp)) (Just $ alias local en imp Nothing)
      | otherwise -> do
          local <- localSpelling visible sp m x imp
          pure $ Decision (Just local) (Just $ alias local Nothing imp Nothing)
    OpTarget offered imp -> do
      -- An operation keeps its name; the effect is what an import brings and
      -- what makes the operation reachable.
      local <- localSpelling visible sp m offered imp
      pure $ Decision (Just x) (Just $ alias local Nothing imp (Just x))
  where
    findSource segs x =
      case nubBy sameSource [s | s <- sources, qsSegments s == segs] of
        [] -> missingSource segs x
        [s] -> pure (qsSource s)
        matches@(_ : _ : _) -> ambiguous segs x matches
      where
        sameSource a b = qsSource a == qsSource b

    missingSource segs x = case segs of
      [pkgSeg, moduleSeg]
        | pkgSeg == "native" ->
            Left $ LoadError sp "`native` is not a package; `@native` is a scope marker"
              [ T.concat [
                  "write `", moduleSeg, "::", x,
                  "` for the native module; `@native` is a scope marker, not a package qualifier"
                ] ]
        | packageQualifierImported pkgSeg ->
            Left $ notImportedModule sp (T.intercalate "::" segs) writtenNames
        | otherwise -> Left $ LoadError sp (T.concat [
            "the package `", pkgSeg, "` is not imported"
          ]) [ T.concat [
                "write `import @", pkgSeg, "` or `import @", pkgSeg, " ", moduleSeg, "`"
              ] ]
      ["native"] ->
        Left $ LoadError sp "`native` is not a module; `@native` is a scope marker"
          ["write the native module's name, such as `Output::sayn`"]
      _ -> Left $ notImportedModule sp (T.intercalate "::" segs) writtenNames

    packageQualifierImported pkgSeg =
      any ((== Just pkgSeg) . fmap snd . iPackage) imports

    ambiguous segs x matches =
      let moduleSeg = last segs
          pkgNames = nub [ p | s <- matches, Just p <- [qsPackage s] ]
          alternatives =
            [ T.concat [
                "`", T.intercalate "::" [p, moduleSeg, x],
                "` names the module of package `", p, "`"
              ]
            | p <- pkgNames
            ]
      in qualError sp
           (T.concat [
               "`", T.intercalate "::" segs,
               "` names more than one imported module"
             ])
           ( if null alternatives
               then ["import the two modules by different paths, or name one with `as`"]
               else alternatives <> ["or name one with `as`"] )

    -- What the file itself wrote after `import`, for a reader who is told a
    -- module is missing.  The expanded spellings of `@native` would name every
    -- native module; the import is one line, and the note should quote it.
    writtenNames = nub $ concatMap written imports
    written i = case iSource i of
      SrcNative m | T.null m -> ["@native"]
      SrcNative m -> [m]
      SrcModule p -> case Map.lookup p (miNodes info) of
        Nothing -> [T.pack (dropExtension (baseName p))]
        Just src -> nub
          [ Ast.mhName (Ast.modHeader (nChunk src))
          , T.pack (dropExtension (baseName p))
          ]

    offeredTable = \case
      SrcNative m' -> nativeTable m'
      SrcModule p -> Right $ Map.findWithDefault Map.empty p (miTables info)

    alias local en imp op = QualifiedAlias
      { qaLocal = local
      , qaKind = imKind imp
      , qaOrigin = imOrigin imp
      , qaName = imName imp
      , qaEnum = en
      , qaOp = op
      }

    -- The entries of the source's published table, and the operations its
    -- effects declare.
    findTarget m x src offer = case kind of
      UseValue -> case values of
        (imp : _) -> pure (TableTarget imp)
        [] -> operations
      UseCtor -> case [imp | imp <- entries, imKind imp == KindFunct] of
        (imp : _) -> pure (TableTarget imp)
        [] -> missing
      UseType -> tableTarget [imp | imp <- entries, imKind imp `elem` [KindType, KindEnum]]
      UseEffect -> case effectsOfSource of
        (imp : _) -> pure (TableTarget imp)
        [] -> missing
      UseRow -> tableTarget [imp | imp <- entries, imKind imp == KindRow]
      UseOp -> case nativeOps of
        (imp : _) -> pure (TableTarget imp)
        [] -> operations
      where
        entries = Map.findWithDefault [] x offer
        values = [ imp | imp <- entries, imKind imp == KindFunct || imKind imp == KindVal ]
              <> nativeOps
        nativeOps =
          [ imp | imp <- entries
                , imKind imp == KindEffect
                , nativeOrigin (imOrigin imp) ]
        effectsOfSource =
          [ imp | imp <- entries
                , imKind imp == KindEffect
                , not (nativeOrigin (imOrigin imp)) ]

        tableTarget imps = case imps of
          (imp : _) -> pure (TableTarget imp)
          [] -> missing

        missing
          | null entries = Left $ notOffered info src sp m x offer
          | otherwise = Left $ kindMismatch sp m x entries kind

        -- A use of an operation is the one case where the name is not in the
        -- table: an operation belongs to its effect, and only the effect is
        -- exported.  The effect must still be one this file imported, which
        -- `localSpelling` checks.
        operations = case src of
          SrcNative _ -> missing
          SrcModule _ -> case
            [ (offered, imp)
            | (offered, imps) <- Map.toList offer
            , imp <- imps
            , imKind imp == KindEffect
            , FromModule p <- [imOrigin imp]
            , x `elem` Map.findWithDefault [] (imName imp)
                          (Map.findWithDefault Map.empty p (miEffects info))
            ] of
              [] -> missing
              [(offered, imp)] -> pure (OpTarget offered imp)
              _ -> qualError sp (T.concat [
                  "`", x, "` is an operation of more than one effect of `", m, "`"
                ]) ["name the effect in a row, or handle it"]

-- | The spelling under which an import is reachable in this file, or why it is
--   not.  A shadowed import is reachable under the internal spelling
--   'hiddenImportName' chose for it.
localSpelling ::
     Table
  -> Span
  -> Text
  -> Text
  -> Imported
  -> Either LoadError Text
localSpelling visible sp m written imp =
  case nub present of
    [] -> qualError sp (T.concat [
        "`", written, "` is offered by `", m, "` but not imported here"
      ]) [T.concat ["name it in the import list of `", m, "`"]]
    [local] -> pure local
    (local : rest) ->
      -- The same declaration may be imported under several spellings, and one
      -- of them may be the hidden spelling of a shadowed import.  Every entry
      -- names the same declaration, so any visible spelling will do.
      pure $ fromMaybe local (find (not . hiddenLocal) rest)
  where
    present = [local | (local, i) <- tableEntries visible, i == imp]
    hiddenLocal local = "$" `T.isPrefixOf` local

-- | The enumeration a constructor belongs to, as this file spells it.
--
--   A pattern needs the declaration to know the fields and the cases, so a
--   constructor whose enumeration was not imported cannot be matched -- even
--   when the constructor itself was imported by name.
constructorEnum ::
     ModuleInfo -> Table -> Span -> Text -> Text -> Imported
  -> Either LoadError (Maybe Text)
constructorEnum info visible sp m x imp = case imOrigin imp of
  FromNative _ -> qualError sp
    (T.concat ["`", x, "` is a native value, not a constructor"]) []
  FromModule p ->
    case [ e
         | (e, cs) <- Map.toList (Map.findWithDefault Map.empty p (miEnums info))
         , imName imp `elem` cs ] of
      [] -> qualError sp (T.concat [
          "`", x, "` is not a constructor of `", m, "`"
        ]) ["a `#` pattern names a constructor"]
      (e : _) -> case
        nub [ local
            | (local, i) <- tableEntries visible
            , i == Imported (FromModule p) e KindEnum
            ] of
          [] -> qualError sp (T.concat [
              "the constructor `", x, "` belongs to the enumeration `", e,
              "`, which is not imported here"
            ]) [T.concat ["a constructor pattern needs its enumeration: import `", e, "`"]]
          (local : _) -> pure (Just local)

-- | The diagnostic for a module spelling that names nothing imported.
notImportedModule :: Span -> Text -> [Text] -> LoadError
notImportedModule sp m known = LoadError sp
  (T.concat ["the module `", m, "` is not imported"]) notes
  where
    names = nub known
    notes = case names of
      [] -> ["this file imports no module by a qualified name"]
      _ -> ["the modules this file imports are: " <> T.intercalate ", " names]
        <> maybe [] (\s -> ["did you mean `" <> s <> "`?"])
             (Suggest.best names m)

-- | The diagnostic for a name the source does not offer at all.
notOffered :: ModuleInfo -> Source -> Span -> Text -> Text -> Table -> LoadError
notOffered info src sp m x offer = case src of
  SrcModule p
    | Map.member x (declaredTable (miNodes info) p) ->
        LoadError sp (T.concat [
            "`", x, "` is declared in `", m, "` but not exported"
          ]) ["a module offers the names its export list names"]
  _ -> LoadError sp (T.concat [where_, " does not offer `", x, "`"]) (notes)
  where
    where_ = case src of
      SrcModule _ -> T.concat ["the module `", m, "`"]
      SrcNative nm -> T.concat ["`@native ", nm, "`"]
    names = nub (Map.keys offer)
    notes =
      [case names of
         [] -> "it offers nothing"
         _ -> "it offers: " <> T.intercalate ", " names]
      <> maybe [] (\s -> ["did you mean `" <> qualifyName m s <> "`?"])
           (Suggest.best names x)

-- | The diagnostic for a name that is there, but in another namespace.
kindMismatch :: Span -> Text -> Text -> [Imported] -> UseKind -> LoadError
kindMismatch sp m x entries kind = LoadError sp (T.concat [
    "`", x, "` in `", m, "` is ", kinds, ", not ", wanted
  ]) notes
  where
    kinds = T.intercalate " and " (map kindName (mapKindNub (map imKind entries)))
    wanted = describeUse kind
    notes = case kind of
      UseType | any ((== KindEffect) . imKind) entries ->
        [T.concat ["an effect goes in a row: write `{", x, "}`"]]
      UseEffect ->
        ["an operation is not an effect: use it as a value or in a handler clause"]
      UseCtor -> ["a `#` pattern names a constructor"]
      _ -> []

describeUse :: UseKind -> Text
describeUse = \case
  UseValue -> "a value"
  UseCtor -> "a constructor"
  UseType -> "a type"
  UseEffect -> "an effect"
  UseRow -> "a row"
  UseOp -> "an operation"

nativeOrigin :: ImportOrigin -> Bool
nativeOrigin = \case
  FromNative _ -> True
  FromModule _ -> False

qualError :: Span -> Text -> [Text] -> Either LoadError a
qualError sp msg notes = Left $ LoadError sp msg notes

-- | The names a module declares: every top-level name and its kind.  The
--   constructors of an enum are values of the module's scope, so they travel
--   with it.
--
--   A file may declare two things under one name -- `funct f` and `type f` are
--   told apart by the position a use puts them in -- so the table keeps both
--   rather than the last one read.
declaredTable :: Map FilePath Node -> FilePath -> Table
declaredTable nodes p = tableFromList
  [ (name, Imported (FromModule p) name k)
  | (name, k) <- declared (nChunk (nodes Map.! p)) ]

declared :: Chunk -> [(Text, DeclKind)]
declared c = concatMap one (Ast.modDecls c)
  where
    one stat = (Ast.topLevelName stat, Ast.declKindOf stat)
             : case stat of
                 Ast.EnumDef _ _ _ cases _ -> [ (caseName ec, KindFunct) | ec <- cases ]
                 _ -> []
    caseName (Ast.EnumCase _ n _ _) = n

-- | The constructors of each enumeration a file declares.
--
--   A table keyed by name cannot answer \"which values belong to this enum\":
--   the constructors are ordinary entries of it, and nothing in an entry says
--   which declaration it came from.  This map is that relation, and it is what
--   lets a list naming `enum Colour` bring `Red` and `Green` along with the
--   type -- a type whose values cannot be written is not much of an export.
type Enums = Map FilePath (Map Text [Text])

enumsOf :: Map FilePath Node -> Enums
enumsOf nodes = Map.map enumsOfChunk nodes

enumsOfChunk :: Node -> Map Text [Text]
enumsOfChunk n = Map.fromList
  [ (Ast.topLevelName stat, map caseName cases)
  | stat@(Ast.EnumDef _ _ _ cases _) <- Ast.modDecls (nChunk n)
  ]
  where
    caseName (Ast.EnumCase _ c _ _) = c

-- | The constructors one name brings when it denotes an enumeration.
--
--   `Nothing` for a name that is not an enum, so a caller can treat the answer
--   as \"nothing extra\" without a second lookup.
constructorsOf :: Enums -> ImportOrigin -> Text -> [Text]
constructorsOf enums origin name = case origin of
  FromNative _ -> []
  FromModule p -> Map.findWithDefault [] name (Map.findWithDefault Map.empty p enums)

-- | The names a native module offers.  `@native` with no module is the whole
--   native scope, which is what the test preamble and a program that wants the
--   library without naming every module import.
nativeTable :: Text -> Either LoadError Table
nativeTable m
  | T.null m = Right $ tableFromList
      -- The whole scope is every native module at once, but each name keeps
      -- the module that declares it: that is what lets a qualified spelling
      -- check that the module it writes really offers the name, and it makes
      -- `@native` and `@native M` one declaration of `x`, not two.
      [ (bName b, Imported (FromNative (bModule b)) (bName b) (nativeKind b))
      | b <- builtins ]
  | null names =
      Left $ LoadError noSpan (T.concat ["there is no native module `", m, "`"])
        [ "native modules: " <> T.intercalate ", " moduleNames ]
  | otherwise = Right $ tableFromList
      [ (n, Imported (FromNative m) n k) | (n, k) <- names ]
  where
    names = [ (bName b, nativeKind b) | b <- builtins, bModule b == m ]

nativeKind :: Builtin -> DeclKind
nativeKind b = case bKind b of
  Op _ -> KindEffect
  Native -> KindFunct
  -- A type-directed native is still a function to the checker: it is a value
  -- applied to an argument, and only `with` changes how it is called.
  TypeDirected -> KindFunct
  Constant -> KindVal

-- | The entries one name of a list asks for.
--
--   A name alone is every declaration of that spelling, because a module may
--   declare a function and a type under one name and exporting the name exports
--   the name.  A kind narrows it to one namespace: `[type cell]` asks for the
--   type, `[funct cell]` for the function, and a module that has only the other
--   one is told so rather than silently given nothing.
namedEntries :: Table -> ExportDecl -> [Imported]
namedEntries t ed =
  [ imp
  | imp <- Map.findWithDefault [] (edName ed) t
  , maybe True (\k -> namespaceOf (imKind imp) == namespaceOf k) (edKind ed)
  ]

-- | An import with its names looked up in the table of its source.  A name the
--   source does not offer is 'Nothing': during the growth of a cycle the source
--   may not have settled yet, and the strict pass reports the ones that never
--   appear.
resolveImport :: Enums -> Map FilePath Table -> Import -> [(Text, Maybe Imported)]
resolveImport enums tables i = case sourceTablePure of
  Nothing -> case iNames i of
    Just (ImportSelect decls) -> [ (edName ed, Nothing) | ed <- decls ]
    _ -> []
  Just t -> case iNames i of
    -- A qualified-only import contributes nothing to the unqualified table.
    Nothing -> []
    -- The wildcard brings the source's whole table, which already holds the
    -- constructors of its enumerations; there is nothing to expand.
    Just ImportWildcard -> [ (n, Just imp) | (n, imp) <- tableEntries t ]
    Just (ImportSelect decls) -> withConstructors enums (map edName decls)
      [ (localOf ed, Just imp)
      | ed <- decls, imp <- namedEntries t ed ]
  where
    sourceTablePure = case iSource i of
      SrcNative m -> either (const Nothing) Just (nativeTable m)
      SrcModule p -> Just (Map.findWithDefault Map.empty p tables)

-- | A name list with the constructors of every enumeration in it.
--
--   Naming an enum names its values: a file that writes `Colour` in a signature
--   and `#Red` in a pattern must be able to write `Red` in an expression, or
--   the type it imported is one it cannot use.  A constructor keeps its
--   declared name even when the type was renamed with `as`, because the two
--   live in different namespaces and `<new name>.Red` is not a spelling the
--   language has.
--
--   The second argument is the names the list writes by itself.  A constructor
--   the list already mentions is left to that entry: `[enum Colour funct Red as
--   Crimson]` asks for `Red` under another name, and adding the declared `Red`
--   as well would undo the rename.  This is also the way out of a clash between
--   two enums that both have a `Red`.
withConstructors :: Enums -> [Text] -> [(Text, Maybe Imported)] -> [(Text, Maybe Imported)]
withConstructors enums spelled = concatMap one
  where
    one (local, Nothing) = [(local, Nothing)]
    one (local, Just imp) = [ (n, Just i) | (n, i) <- entriesOf enums spelled (local, imp) ]

-- | The table entries one name of a list brings.  The same rule as
--   'withConstructors', for a name that is known to exist.
entriesOf :: Enums -> [Text] -> (Text, Imported) -> [(Text, Imported)]
entriesOf enums spelled (local, imp) =
  [ (n, i) | (n, i) <- enumValues enums local imp, n == local || n `notElem` spelled ]

-- | One entry of a name list, together with the values an enum brings.
--
--   A constructor is a value of the enumeration's module: its declared name is
--   the constructor's, and its kind is 'KindFunct', so an importer adds it as a
--   function and two constructors of one name still clash as two values.
--
--   Only an enumeration brings values.  A name may be a function and an
--   enumeration at once, and the function does not own the enumeration's
--   constructors.
enumValues :: Enums -> Text -> Imported -> [(Text, Imported)]
enumValues enums local imp =
  (local, imp) : case imKind imp of
    KindEnum -> [ (c, ctor c) | c <- constructorsOf enums (imOrigin imp) (imName imp) ]
    _ -> []
  where
    ctor c = imp {imName = c, imKind = KindFunct}

localOf :: ExportDecl -> Text
localOf ed = fromMaybe (edName ed) (edAlias ed)

-- | The table a module without an export list offers: its own declarations
--   only.  There are no implicit re-exports; a module that wants an importer to
--   see an imported name writes an export list and names it there.
offerByDefault :: Table -> Table -> Table
offerByDefault own _imported = own

-- | The table a module has of its own declarations and its imports, with a
--   declaration winning over an import of the same name in the same namespace.
--
--   This is the table an export list resolves against, so a module that
--   declares `concat` and also imports `Arrays[concat]` exports its own
--   declaration and does not re-export the import beside it.  The other
--   namespace of the same spelling stays: `funct f` and an imported `type f`
--   are two names.
ownOver :: Table -> Table -> Table
ownOver own imported = mergeTables own (Map.mapWithKey dropShadowed imported)
  where
    dropShadowed name imps =
      [ imp | imp <- imps, not (shadowedBy own name imp) ]

-- | Does a declaration in @own@ take this import's unqualified spelling in its
--   namespace?
shadowedBy :: Table -> Text -> Imported -> Bool
shadowedBy own name imp =
  any ((== namespaceOf (imKind imp)) . namespaceOf . imKind)
      (Map.findWithDefault [] name own)

-- | The source module a qualified export group names.
exportModuleSource :: Map FilePath Node -> Node -> Span -> Maybe Text -> Text -> Either LoadError Source
exportModuleSource nodes n sp mpkg m =
  case matches of
    [] -> Left $ LoadError sp (T.concat [
        "the module `", shown, "` is not imported by a qualified import"
      ]) [T.concat ["write `", importSpelling, "`"]]
    [src] -> Right $ case qsSource src of
      SrcNative "" | Nothing <- mpkg -> SrcNative (last segs)
      source -> source
    _ -> Left $ LoadError sp (T.concat [
        "`", shown, "` names more than one imported module"
      ]) ["name one with `as` in its import"]
  where
    segs = case mpkg of
      Nothing -> [m]
      Just p -> [p, m]
    shown = case mpkg of
      Nothing -> m
      Just p -> T.concat ["@", p, " ", m]
    importSpelling = case mpkg of
      Nothing -> T.concat ["import ", m]
      Just p -> T.concat ["import @", p, " ", m]
    matches = nubBy sameSource
      [ s
      | s <- importedSpellings nodes n
      , qsSegments s == segs
      ]
    sameSource a b = qsSource a == qsSource b

-- | The table a qualified export reads from, if the source has settled.
exportSourceTable :: Map FilePath Table -> Source -> Maybe Table
exportSourceTable tables = \case
  SrcModule path -> Just (Map.findWithDefault Map.empty path tables)
  SrcNative m -> either (const Nothing) Just (nativeTable m)

strictExportSourceTable :: Map FilePath Table -> Span -> Source -> Either LoadError Table
strictExportSourceTable tables sp = \case
  SrcModule path -> Right (Map.findWithDefault Map.empty path tables)
  SrcNative m -> case nativeTable m of
    Left e -> Left e {leSpan = sp}
    Right t -> Right t

sourceLabel :: Source -> Text
sourceLabel = \case
  SrcModule path -> T.concat ["the module `", T.pack (baseName path), "`"]
  SrcNative m | T.null m -> "`@native`"
  SrcNative m -> T.concat ["`@native ", m, "`"]

exportItemPureEntries
  :: Map FilePath Node
  -> Map FilePath Table
  -> Node
  -> Table
  -> [Text]
  -> ExportItem
  -> [(Span, (Text, Imported))]
exportItemPureEntries nodes tables n visible spelled = \case
  ExportName ed ->
    [ (edSpan ed, entry)
    | imp <- namedEntries visible ed
    , entry <- entriesOf (enumsOf nodes) spelled (localOf ed, imp)
    ]
  ExportModuleItem sp mpkg m es _ ->
    case exportModuleSource nodes n sp mpkg m of
      Left _ -> []
      Right src -> case exportSourceTable tables src of
        Nothing -> []
        Just t ->
          [ (edSpan ed, entry)
          | ed <- es
          , imp <- namedEntries t ed
          , entry <- entriesOf (enumsOf nodes) spelled (localOf ed, imp)
          ]

exportItemStrictEntries
  :: Map FilePath Node
  -> Map FilePath Table
  -> Node
  -> Table
  -> [Text]
  -> ExportItem
  -> Either LoadError [(Span, (Text, Imported))]
exportItemStrictEntries nodes tables n visible spelled = \case
  ExportName ed -> do
    imps <- selectVisible ed
    pure
      [ (edSpan ed, entry)
      | imp <- imps
      , entry <- entriesOf (enumsOf nodes) spelled (localOf ed, imp)
      ]
  ExportModuleItem sp mpkg m es _ -> do
    src <- exportModuleSource nodes n sp mpkg m
    t <- strictExportSourceTable tables sp src
    concat <$> traverse (selectQualified src t) es
  where
    selectVisible ed = case namedEntries visible ed of
      [] | others@(_ : _) <- Map.findWithDefault [] (edName ed) visible ->
        Left $ LoadError (edSpan ed) (T.concat [
            "`", edName ed, "` is ", kinds others, " here, not ", asked ed
          ]) [ "write the kind it is, or drop the kind and rename it with `as`" ]
      [] -> Left $ LoadError (edSpan ed) (T.concat [
          "`", edName ed, "` is not declared or imported here, so it cannot be exported"
        ]) [ availableVisible ]
      imps -> Right imps

    selectQualified src t ed = case namedEntries t ed of
      [] | others@(_ : _) <- Map.findWithDefault [] (edName ed) t ->
        Left $ LoadError (edSpan ed) (T.concat [
            "`", edName ed, "` in ", sourceLabel src, " is ", kinds others,
            ", not ", asked ed
          ]) [ "write the kind it is, or drop the kind and rename it with `as`" ]
      [] -> Left $ LoadError (edSpan ed) (T.concat [
          "`", edName ed, "` is not offered by ", sourceLabel src
        ]) [availableSource src t]
      imps -> Right
        [ (edSpan ed, entry)
        | imp <- imps
        , entry <- entriesOf (enumsOf nodes) spelled (localOf ed, imp)
        ]

    asked ed = case edKind ed of
      Nothing -> "a name this module has"
      Just k -> kindName k

    kinds = T.intercalate " and " . map kindName . mapKindNub . map imKind

    availableVisible = case [name | name <- Map.keys visible, not ("$" `T.isPrefixOf` name)] of
      [] -> "this module declares and imports nothing"
      names -> "the module declares or imports: " <> T.intercalate ", " names

    availableSource _ t = case Map.keys t of
      [] -> "it offers nothing"
      names -> "it offers: " <> T.intercalate ", " names

-- | Detect two exported names that occupy one namespace under one spelling.
exportConflict :: [(Span, (Text, Imported))] -> Either LoadError ()
exportConflict = go Map.empty
  where
    go _ [] = Right ()
    go seen ((sp, (local, imp)) : rest) =
      case Map.lookup key seen of
        Just prev
          | prev /= imp ->
              Left $ LoadError sp (T.concat [
                  "`", local, "` is exported more than once"
                ]) ["rename one of them with `as`"]
        _ -> go (Map.insert key imp seen) rest
      where
        key = (local, namespaceOf (imKind imp))

-- | The table a module offers, as far as the tables known so far allow.  A name
--   its export list asks for and nothing provides is dropped, not reported: the
--   strict pass does the reporting once the whole component has settled.
publishOf :: Map FilePath Node -> Map FilePath Table -> FilePath -> Table
publishOf nodes tables p = case mhExports (Ast.modHeader (nChunk n)) of
    Nothing -> offerByDefault own imported
    Just items -> tableFromList
      [ entry
      | item <- items
      , (_, entry) <- exportItemPureEntries nodes tables n visible spelled item
      ]
  where
    n = nodes Map.! p
    own = declaredTable nodes p
    spelled = map edName (exportItemEntries (fromMaybe [] (mhExports (Ast.modHeader (nChunk n)))))
    visible = ownOver own imported
    imported = importedOf (enumsOf nodes) tables (nImports n)

-- | The table a module offers, once its component has settled: an export list
--   that names nothing the module has is an error here.
strictPublish :: Map FilePath Node -> Map FilePath Table -> FilePath -> Either LoadError Table
strictPublish nodes tables p = case mhExports (Ast.modHeader (nChunk n)) of
    Nothing -> pure $ offerByDefault own imported
    Just items -> do
      entries <- concat <$> traverse
        (exportItemStrictEntries nodes tables n visible spelled) items
      exportConflict entries
      pure $ tableFromList (map snd entries)
  where
    n = nodes Map.! p
    own = declaredTable nodes p
    spelled = map edName (exportItemEntries (fromMaybe [] (mhExports (Ast.modHeader (nChunk n)))))
    visible = ownOver own imported
    imported = importedOf (enumsOf nodes) tables (nImports n)

-- | One kind per namespace, so a name declared as a function and a type says
--   both.
mapKindNub :: [DeclKind] -> [DeclKind]
mapKindNub = foldr step []
  where
    step k acc
      | any ((== namespaceOf k) . namespaceOf) acc = acc
      | otherwise = k : acc

-- | The names a module's imports bring, as one table.
importedOf :: Enums -> Map FilePath Table -> [Import] -> Table
importedOf enums tables = foldl' add Map.empty
  where
    add acc i = foldl' one acc (resolveImport enums tables i)
    one acc (_, Nothing) = acc
    one acc (local, Just imp) = addEntry local imp acc

addEntry :: Text -> Imported -> Table -> Table
addEntry local imp acc = case Map.lookup local acc of
  Nothing -> Map.insert local [imp] acc
  Just others
    | imp `elem` others -> acc
    | otherwise -> Map.insert local (others <> [imp]) acc

-- | The table a module sees: everything it imports, with two imports of one
--   name reported.
--
--   A declaration of the module itself wins over an import of the same name, so
--   a module that redefines `+` still sees its own `+` unqualified.  The import
--   is not lost, though: it stays in the table under an internal spelling that
--   no source can write, and a qualified use reaches it through that spelling.
--   The tables of the module's own declarations are kept apart
--   ('declaredTable'), because the checker registers them itself; this table is
--   only what came from outside.
strictVisible :: Map FilePath Node -> Map FilePath Table -> FilePath -> Either LoadError Table
strictVisible nodes tables p = do
  imported <- foldlM add Map.empty (nImports n)
  withQualified <- foldlM addQualified imported (nImports n)
  pure $ tableFromList
    [ (reachable name imp, imp)
    | (name, imps) <- Map.toList withQualified
    , imp <- imps
    ]
  where
    n = nodes Map.! p
    own = declaredTable nodes p

    hiddenName name = "$" `T.isPrefixOf` name

    -- A declaration of the module wins over the unqualified spelling of an
    -- import of the same name -- but only in its own namespace: a file that
    -- declares `funct f` may still import `type f`, because a use tells the two
    -- apart by position.
    reachable name imp
      | hiddenName name = name
      | shadowedBy own name imp = hiddenImportName imp
      | otherwise = name

    add acc i = do
      names <- strictImport nodes tables i
      foldlM (insertImport (iSpan i)) acc names

    -- Every exported declaration of every imported module is reachable under
    -- its qualified spelling, so a qualified-only import still has a local
    -- binding for the checker and the interpreter.  The internal spelling
    -- begins with `$`, which no source can write; a declaration that was also
    -- imported unqualified already has a real spelling, so it is not repeated.
    addQualified acc i = do
      exports <- qualifiedExports nodes tables i
      let normal = Set.fromList
            [ imp | (local, imp) <- tableEntries acc, not (hiddenName local) ]
      pure $ foldl' (\a imp ->
          if imp `Set.member` normal
            then a
            else addEntry (hiddenImportName imp) imp a) acc exports

qualifiedExports :: Map FilePath Node -> Map FilePath Table -> Import -> Either LoadError [Imported]
qualifiedExports nodes tables i = do
  t <- sourceTable nodes tables i
  pure [ imp | (_, imp) <- tableEntries t ]

sourceTable :: Map FilePath Node -> Map FilePath Table -> Import -> Either LoadError Table
sourceTable _ tables i = case iSource i of
  SrcNative m
    | T.null m -> Right (either (const Map.empty) id (nativeTable ""))
    | otherwise -> case nativeTable m of
        Left e -> Left e {leSpan = iSpan i}
        Right t -> Right t
  SrcModule p -> Right (Map.findWithDefault Map.empty p tables)

-- | The spelling under which an import that a declaration shadows stays
--   reachable to a qualified use.  `$` cannot begin a source name, so no
--   declaration or import list can collide with it.
hiddenImportName :: Imported -> Text
hiddenImportName imp = case imOrigin imp of
  FromModule path -> T.concat ["$", T.pack path, "::", imName imp]
  FromNative m -> T.concat ["$@", m, "::", imName imp]

-- | The strict form of 'resolveImport': every name an import names must be one
--   the source offers.
--
--   During the growth of a cycle a name may legitimately be missing, so
--   'resolveImport' drops it and the rounds continue.  Once the rounds are
--   over, a name that never appeared is a mistake in the import, and reporting
--   it at the import line is worth more than an `E0007` at a use three
--   functions later: the reader is told what the source does offer, and, when
--   the name exists but is private, that too.
strictImport :: Map FilePath Node -> Map FilePath Table -> Import -> Either LoadError [(Text, Imported)]
strictImport nodes tables i = do
  t <- sourceTable nodes tables i
  case iNames i of
    Nothing -> Right []
    Just ImportWildcard -> Right (tableEntries t)
    Just (ImportSelect decls) -> concat <$> traverse (one t) decls
  where
    spelled = case iNames i of
      Just (ImportSelect ds) -> map edName ds
      _ -> []

    one t ed = case namedEntries t ed of
      [] -> Left $ missing t ed
      imps -> Right [ entry
                    | imp <- imps
                    , entry <- entriesOf (enumsOf nodes) spelled (localOf ed, imp) ]

    missing t ed = LoadError (edSpan ed) (T.concat [
        "`", edName ed, "` is not offered by ", where_
      ]) (notes t)
      where
        where_ = case iSource i of
          SrcModule p -> "the module `" <> T.pack (baseName p) <> "`"
          SrcNative m | T.null m -> "`@native`"
          SrcNative m -> "`@native " <> m <> "`"
        nativeName = case iSource i of
          SrcNative m -> m
          SrcModule _ -> ""

        -- A name that is there in another namespace is a wrong kind, not a
        -- typo: `import lib [type cell]` in a module whose `cell` is a
        -- function is answered with the kind it actually is.
        notes offeredBy =
          case (edKind ed, Map.findWithDefault [] (edName ed) offeredBy) of
          (Just k, others@(_ : _)) ->
            [ T.concat [
                "`", edName ed, "` is ", kinds others, " in ", named,
                ", not ", kindName k
              ] ]
          -- A name the module declares but does not export is a different
          -- mistake from a name it never had: the first asks for the export
          -- list to change, the second for the spelling.
          _ -> case iSource i of
            SrcModule p | Map.member (edName ed) (declaredTable nodes p) ->
              [ T.concat [
                  "`", edName ed, "` is declared in ", T.pack (baseName p),
                  " but not exported: a module offers the names its export list names"
                ] ]
            _ -> [ offered offeredBy ]

        named = case iSource i of
          SrcModule p -> T.pack (baseName p)
          SrcNative _ | T.null nativeName -> "@native"
          SrcNative _ -> T.concat ["`@native ", nativeName, "`"]

        kinds = T.intercalate " and " . map kindName . mapKindNub . map imKind

        offered tbl = case Map.keys tbl of
          [] -> "the source offers nothing"
          names -> "it offers: " <> T.intercalate ", " names

-- | Add one import's names to a table, reporting a clash.
--
--   A table entry is a list, so a name that is a function in one import and a
--   type in another is one name with both.  Two entries of one namespace under
--   one name are a clash, and `as` is the way out.
insertImport :: Span -> Table -> (Text, Imported) -> Either LoadError Table
insertImport sp acc (local, imp) = case Map.lookup local acc of
    Nothing -> Right $ Map.insert local [imp] acc
    -- The same declaration named twice -- a constructor reached both through
    -- its enum and by its own name -- is one name, not a clash.
    Just others | imp `elem` others -> Right acc
      | Just other <- sameNamespace others -> Left $ LoadError sp (T.concat [
            "two imports bring `", local, "`: ", describe other, " and ", describe imp
          ]) [ "write `as` in one of the import lists to keep both names" ]
      | otherwise -> Right $ Map.insert local (others <> [imp]) acc
  where
    sameNamespace others = lookup True
      [ (True, other) | other <- others
      , namespaceOf (imKind other) == namespaceOf (imKind imp) ]
    describe i = T.concat [quote (imOrigin i), " (", kindName (imKind i), ")"]
    quote = \case
      FromModule path -> T.pack (baseName path)
      FromNative m | T.null m -> "@native"
      FromNative m -> T.concat ["@native ", m]

baseName :: FilePath -> String
baseName = reverse . takeWhile (`notElem` ("/\\" :: String)) . reverse

kindName :: DeclKind -> Text
kindName = \case
  KindFunct  -> "a function"
  KindVal    -> "a constant"
  KindType   -> "a type"
  KindEffect -> "an effect"
  KindRow    -> "a row"
  KindEnum   -> "an enumeration"

-- | Grow the tables of a cycle until they stop changing.  Every step only adds
--   names, so the loop settles after at most as many rounds as there are names.
--
--   The grown tables are unioned with the ones already known: a cycle's table is
--   what its own modules offer, and the modules that were settled before it must
--   stay in the map, because a member imports from them as well as from its
--   neighbours.
grow :: Map FilePath Node -> [FilePath] -> Map FilePath Table -> Map FilePath Table
grow nodes paths start = go (0 :: Int) start
  where
    budget = 2 + sum [ Map.size t | t <- Map.elems start ]
               + sum [ length (declared (nChunk (nodes Map.! p))) | p <- paths ]
    go n current
      | n > budget = current
      | otherwise =
          let next = Map.union
                (Map.fromList [ (p, publishOf nodes current p) | p <- paths ])
                current
          in if next == current then current else go (n + 1) next

foldlM :: (b -> a -> Either e b) -> b -> [a] -> Either e b
foldlM _ acc [] = Right acc
foldlM f acc (x : xs) = case f acc x of
  Left e -> Left e
  Right acc' -> foldlM f acc' xs
