{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleInstances #-}

-- | The parts of a program that are about files rather than expressions: the
--   @module@ header, the names it exports, the imports it makes, and the units
--   the loader groups modules into.
--
--   These live in a module of their own because all three levels need them: the
--   parser puts a header on every chunk, the elaborator keeps it in the IR, and
--   the checker keeps it in the typed IR, so a diagnostic can name the module it
--   came from without a side channel.
module Module (
    Module(..)
  , ModuleHeader(..)
  , ExportDecl(..)
  , ExportItem(..)
  , exportItemEntries
  , ImportDecl(..)
  , ImportScope(..)
  , ImportUnit(..)
  , ImportNames(..)
  , Imported(..)
  , ImportOrigin(..)
  , QualifiedAlias(..)
  , Table
  , tableFromList
  , tableEntries
  , mergeTables
  , qualifiedAliases
  , Unit(..)
  , Program(..)
  , DeclKind(..)
  , prettyDeclKind
  , headerExportsAll
  , importUnits
  , namespaceOf
  , parsedHeader
  , moduleAt
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Maybe (listToMaybe)
import GHC.Generics (Generic)
import Sexp (Sexp (..))
import Span (Span)
import Utils (Pretty (..))

-- | A file: its header and its declarations.
--
--   The three levels instantiate @d@ with their own declaration type, so the
--   header survives elaboration and type checking unchanged.
data Module d = Module {
    modHeader :: ModuleHeader
  , modDecls  :: [d]
  } deriving (Eq, Show, Functor, Foldable, Traversable, Generic)

instance Show d => Sexp (Module d) where sexp = show

instance Pretty d => Pretty (Module d) where
  pretty (Module header ds) =
    T.intercalate "\n" (pretty header : map pretty ds)

-- | @module name [d1 ... dn]@, followed by the file's imports.
--
--   A module is one file, and the file is addressed by its own name when
--   another module imports it.  The name written here is what the module calls
--   itself in diagnostics, and the name a program must use to be runnable:
--   @module Main@.
--
--   The export list is optional.  When it is present it is the whole interface:
--   a declaration it does not name is private to the module.  When it is absent
--   the module exports everything it declares and everything it imports from
--   another module; the native names it imported for its own use are not passed
--   on, because `import @native` is how a file gets the library, not a promise
--   to offer it.
--
--   The imports are kept twice: as they were written ('mhImports', which the
--   printer shows and the loader reads) and as they resolve ('mhResolved', for
--   everything after loading).  A resolved name maps the local name a file
--   writes to the module that declares it and the name it is declared under, so
--   a chain of re-exports always points at the declaration itself.  An import
--   that a declaration of the module shadows stays in the table under an
--   internal spelling, so a qualified use can still reach it; that spelling is
--   never written in source.
--
--   'mhPublished' is the other direction -- the names this module offers to an
--   importer -- in the same form.  Both tables are keyed by the name a use
--   writes, which is what a per-module scope is built from.
data ModuleHeader = ModuleHeader {
    mhName      :: Text
  , mhImports   :: [ImportDecl]
  , mhResolved  :: Table
  , mhPublished :: Table
  , mhExports   :: Maybe [ExportItem]
  , mhSpan      :: Span
    -- | The qualified names this file writes, and the declarations they name.
    --
    --   @M::x@ is an alias for a declaration of @M@: the loader fills this
    --   table after the imports settle, and the checker and the interpreter
    --   give each spelling a binding of its own.  It is keyed by the spelling
    --   the file writes, like 'mhResolved', and it is empty until the loader
    --   has resolved the module.
  , mhQualified :: Map Text [QualifiedAlias]
    -- | Documentation attached to the module header, if any.
  , mhDoc       :: Maybe Text
  } deriving (Eq, Show, Generic)

-- | What a qualified spelling stands for.
--
--   'qaLocal' is the spelling the declaration has in this file (an import may
--   rename it), 'qaOrigin' and 'qaName' say where it is declared.  A
--   constructor also names its enumeration, and an operation names the effect
--   that provides it: both are resolved through a declaration rather than a
--   top-level name.
data QualifiedAlias = QualifiedAlias {
    qaLocal  :: Text
  , qaKind   :: DeclKind
  , qaOrigin :: ImportOrigin
  , qaName   :: Text
  , qaEnum   :: Maybe Text
  , qaOp     :: Maybe Text
  } deriving (Eq, Ord, Show, Generic)

-- | The qualified spellings a module header carries, if any.  A module that
--   the loader has not resolved yet has none.
qualifiedAliases :: ModuleHeader -> [(Text, QualifiedAlias)]
qualifiedAliases header =
  [ (q, a) | (q, as) <- Map.toList (mhQualified header), a <- as ]

-- | What a name stands for: where it is declared, what it is called there, and
--   what kind of declaration it is.
data Imported = Imported {
    imOrigin :: ImportOrigin
  , imName   :: Text
  , imKind   :: DeclKind
  } deriving (Eq, Ord, Show, Generic)

instance Sexp Imported where sexp = show

instance Pretty Imported where
  pretty (Imported o n _) = T.concat [pretty o, ".", n]

-- | A table of names, keyed by the name a use writes.
--
--   A name is a list because one name may be declared twice: `funct f` and
--   `type f` are two declarations of one spelling, told apart by the position a
--   use puts them in -- exactly as two declarations of one file are.  Two
--   entries of one namespace under one name are a clash, and no table ever holds
--   them: 'mergeTables' keeps both namespaces, and the loader reports the clash.
--
--   Both directions are one of these: what a file sees of the outside
--   ('mhResolved', which the loader keeps apart from the file's own
--   declarations) and what it offers an importer ('mhPublished').
type Table = Map Text [Imported]

-- | Every entry of a table, with the name a use writes.
--
--   This is the flattened view: one pair per declaration, so a name that stands
--   for a function and a type appears twice, and a caller that walks a resolved
--   table sees both.
tableEntries :: Table -> [(Text, Imported)]
tableEntries t = [ (n, imp) | (n, imps) <- Map.toList t, imp <- imps ]

-- | A table from single entries.  Two declarations of one name, in two
--   namespaces, both stay; the same declaration twice stays once.
tableFromList :: [(Text, Imported)] -> Table
tableFromList = Map.fromListWith joinEntries . map (\(n, i) -> (n, [i]))

-- | Two tables as one.  The entries of a name that both have are joined, so a
--   name declared as a function on one side and a type on the other is one name
--   with both declarations.
mergeTables :: Table -> Table -> Table
mergeTables = Map.unionWith joinEntries

-- | Add the entries of the second list to the first without repeating any.
joinEntries :: [Imported] -> [Imported] -> [Imported]
joinEntries new old = old <> [ i | i <- new, i `notElem` old ]

-- | The namespace a kind belongs to.
--
--   A function and a type may share a name: a use tells them apart by the
--   position it puts the name in, exactly as two declarations of one file do.
--   Two functions (or two types) of one name clash, and that is what the loader
--   reports when two imports bring them.
namespaceOf :: DeclKind -> Text
namespaceOf = \case
  KindFunct  -> "value"
  KindVal    -> "value"
  KindEnum   -> "type"
  KindType   -> "type"
  KindEffect -> "type"
  KindRow    -> "row"

instance Sexp ModuleHeader where sexp = show

instance Pretty ModuleHeader where
  pretty (ModuleHeader n imports _ _ exports _ _ _) = T.intercalate "\n" (T.concat [
        "module ", n,
        maybe "" (\ds -> T.concat [" [", T.unwords (map pretty ds), "]"]) exports
      ] : map pretty imports)

-- | A header as the parser produces it: nothing is resolved yet, so both tables
--   are empty and the loader fills them in.
parsedHeader :: Text -> [ImportDecl] -> Maybe [ExportItem] -> Span -> ModuleHeader
parsedHeader n imports exports sp =
  ModuleHeader n imports Map.empty Map.empty exports sp Map.empty Nothing

-- | Does this header export everything it declares, rather than a list?
headerExportsAll :: ModuleHeader -> Bool
headerExportsAll = \case
  ModuleHeader _ _ _ _ Nothing _ _ _ -> True
  ModuleHeader _ _ _ _ (Just _) _ _ _ -> False

-- | One name in an export or import list.
--
--   The kind is usually omitted, because a name is enough to find the
--   declaration; it is written when a module declares two things under one
--   name, or when the reader wants to be explicit.  @as@ renames the name: in
--   an export list it is the name everyone who imports the module uses, and in
--   an import list it is the name this file uses.
data ExportDecl = ExportDecl {
    edSpan  :: Span
  , edKind  :: Maybe DeclKind
  , edName  :: Text
  , edAlias :: Maybe Text
  } deriving (Eq, Show, Generic)

instance Sexp ExportDecl where sexp = show

instance Pretty ExportDecl where
  pretty (ExportDecl _ k n alias) = T.concat [
      maybe "" ((<> " ") . pretty) k,
      n,
      maybe "" (" as " <>) alias
    ]

-- | One item of an export list: a name the module declares or imports
--   unqualified, or a qualified-import group @M [entries]@ / @\@P M
--   [entries]@ that re-exports declarations without bringing them into the
--   module's unqualified scope.
data ExportItem
  = ExportName ExportDecl
  | ExportModuleItem {
      emSpan    :: Span
    , emPackage :: Maybe Text
    , emModule  :: Text
    , emEntries :: [ExportDecl]
    , emOrigin  :: Maybe ImportOrigin
    } deriving (Eq, Show, Generic)

instance Sexp ExportItem where sexp = show

instance Pretty ExportItem where
  pretty (ExportName ed) = pretty ed
  pretty (ExportModuleItem _ mpkg m es _) = T.concat [
      maybe "" (\p -> T.concat ["@", p, " "]) mpkg,
      m,
      " [",
      T.unwords (map pretty es),
      "]"
    ]

-- | Every export declaration an export list writes, group entries included.
exportItemEntries :: [ExportItem] -> [ExportDecl]
exportItemEntries = concatMap $ \case
  ExportName ed -> [ed]
  ExportModuleItem _ _ _ es _ -> es

-- | The scope marker before an import target.
data ImportScope =
    -- | @import @native ...@: the names come from the native modules.
    ImportNative
    -- | @import @p ...@: the names come from a package.
  | ImportPackage Text
  deriving (Eq, Show, Generic)

-- | What an import does with a module's exports in the unqualified scope.
data ImportNames =
    -- | @import m [f g as h]@: these names enter the unqualified scope.
    ImportSelect [ExportDecl]
    -- | @import m [_]@: every export enters the unqualified scope.
  | ImportWildcard
  deriving (Eq, Show, Generic)

-- | One @import@ line as it was written.
data ImportDecl = ImportDecl {
    idSpan      :: Span
    -- | 'Nothing' is a local file; 'Just' names a package or the native scope.
  , idScope     :: Maybe ImportScope
    -- | An alias for a package scope: @import @p as T@.
  , idScopeAlias :: Maybe Text
    -- | The target.  'Nothing' is only meaningful for a scope without a unit:
    --   @import @p@ introduces the package qualifier, @import @native@ the
    --   whole native scope.
  , idUnit      :: Maybe ImportUnit
  } deriving (Eq, Show, Generic)

instance Sexp ImportDecl where sexp = show

instance Pretty ImportDecl where
  pretty (ImportDecl _ scope scopeAlias unit) = T.concat [
      "import ", scopeText,
      maybe "" (" as " <>) scopeAlias,
      maybe "" (\u -> " " <> pretty u) unit
    ]
    where
      scopeText = case scope of
        Nothing -> ""
        Just ImportNative -> "@native"
        Just (ImportPackage p) -> "@" <> p

-- | What an @import@ names.
data ImportUnit =
    -- | @import a@, @import a [f g as h]@, @import a as A [f]@.  The names
    --   are additive to the qualified table; 'Nothing' keeps every export
    --   qualified only.
    ImportModule Text (Maybe Text) (Maybe ImportNames)
    -- | @import 'lib/' [a b]@: the units inside are looked up under the
    --   directory.
  | ImportDir Text [ImportUnit]
  deriving (Eq, Show, Generic)

instance Sexp ImportUnit where sexp = show

instance Pretty ImportUnit where
  pretty = \case
    ImportModule n alias names -> T.concat [
        n,
        maybe "" (" as " <>) alias,
        maybe "" (\ns -> " " <> pretty ns) names
      ]
    ImportDir d us ->
      T.concat ["'", d, "' [", T.unwords (map pretty us), "]"]

instance Pretty ImportNames where
  pretty = \case
    ImportWildcard -> "[_]"
    ImportSelect ds -> T.concat ["[", T.unwords (map pretty ds), "]"]

-- | Every module an import line names, in the order they are written, with the
--   directory prefix the nesting gave them.
importUnits :: ImportDecl -> [(Text, Maybe Text, Maybe ImportNames)]
importUnits decl = case idUnit decl of
  Nothing -> []
  Just u -> go "" u
  where
    go prefix = \case
      ImportModule n alias names -> [(prefix <> n, alias, names)]
      ImportDir d us -> concatMap (go (joinDir prefix d)) us

-- | Join a directory prefix and a nested path, adding the separator when the
--   directory spelling has no trailing slash.
joinDir :: Text -> Text -> Text
joinDir prefix d
  | T.null prefix = d
  | T.null d = prefix
  | T.last prefix == '/' || T.last prefix == '\\' = T.concat [prefix, d]
  | otherwise = T.concat [prefix, "/", d]

-- | Where an import's names come from.
data ImportOrigin =
    -- | A file, by the path the loader gave it.  The path is what identifies a
    --   module; the @module@ header only names it for a reader.
    FromModule FilePath
    -- | The native table.  An empty name means @import @native@ without a
    --   module, which brings the whole native scope.
  | FromNative Text
  deriving (Eq, Ord, Show, Generic)

instance Sexp ImportOrigin where sexp = show

instance Pretty ImportOrigin where
  pretty = \case
    FromModule p -> T.pack p
    FromNative n -> T.concat ["@native ", n]

-- | A unit of checking: one module, or a cycle of modules checked together.
--
--   A cycle cannot be read in dependency order, so the loader groups its
--   modules into one unit: their type-level declarations are read together,
--   because an alias of one may name an alias of another.  Every module keeps
--   its own declarations and its own tables, though: a cycle does not make two
--   private @helper@s one name, and a module inside it still sees only what it
--   imported.  'unitPaths' lists the files of the unit, which is what an
--   importer of any of them gets.
data Unit d = Unit {
    unitPaths   :: [FilePath]
  , unitModules :: [(FilePath, Module d)]
  } deriving (Eq, Show, Functor, Foldable, Traversable, Generic)

instance Show d => Sexp (Unit d) where sexp = show

instance Pretty d => Pretty (Unit d) where
  pretty unit = T.intercalate "\n\n" [ pretty m | (_, m) <- unitModules unit ]

-- | A whole program in units, with the sources the loader read.
--
--   The units are in dependency order: a unit comes after every unit it
--   imports.  The sources are kept so that a diagnostic from any file can quote
--   the line it is about -- the renderer needs the text, and by the time a type
--   error is reported the file itself is long gone.  'progEntry' is the file the
--   program was started from, which is the only one allowed to say
--   @module Main@.
data Program d = Program {
    progUnits   :: [Unit d]
  , progSources :: [(FilePath, Text)]
  , progEntry   :: FilePath
  } deriving (Eq, Show, Functor, Foldable, Traversable, Generic)

instance Show d => Sexp (Program d) where sexp = show

instance Pretty d => Pretty (Program d) where
  pretty (Program units _ _) = T.intercalate "\n" (map pretty units)

-- | The module a path names, if the program contains it.  The entry file is
--   matched by its own path; an import names a module by the path it resolved
--   to, so the same lookup answers both questions.
moduleAt :: Program d -> FilePath -> Maybe (Module d)
moduleAt prog path = listToMaybe
  [ m | u <- progUnits prog
      , (p, m) <- unitModules u
      , p == path ]

-- | The kind of a declaration, for the kind a list may write before a name.
data DeclKind =
    KindFunct
  | KindVal
  | KindType
  | KindEffect
  | KindRow
  | KindEnum
  deriving (Eq, Ord, Show, Generic)

instance Sexp DeclKind where sexp = show

instance Pretty DeclKind where
  pretty = prettyDeclKind

prettyDeclKind :: DeclKind -> Text
prettyDeclKind = \case
  KindFunct  -> "funct"
  KindVal    -> "val"
  KindType   -> "type"
  KindEffect -> "effect"
  KindRow    -> "row"
  KindEnum   -> "enum"
