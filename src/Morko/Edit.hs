{-# LANGUAGE OverloadedStrings #-}

-- | Editing @morko.av@ as text (design §8.3).
--
--   @morko add@ and @morko remove@ change one dependency and nothing else.  A
--   manifest is a file a person wrote: its comments, its key order and its
--   layout are part of it, so the editor splices the smallest region it can
--   and leaves every other byte alone.  The Av reader supplies the positions,
--   which is what makes the splice exact instead of a guess about indentation.
--
--   Three shapes have to work, because all three appear in real manifests: a
--   table on one line (@registry { tui "^0.1" }@), a table whose entries each
--   own a line, and a table that is not there yet.  An item is written the way
--   the guide writes one: a name that is an Av atom stays bare, a name with
--   @-@ or @.@ is quoted, and entries on one line are separated by one space.
--
--   Removing the last item leaves its table behind, empty.  The splice touches
--   the dependency and nothing else; a table that has become empty is still a
--   table, and a reader accepts it.
module Morko.Edit (
  EditError,
  renderEditError,
  addRegistry,
  addPathDependency,
  addGitDependency,
  removeDependency,
  replaceRegistryRange
) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import qualified Data.Text as T

import Av (Entry(..), Profile(ConfigProfile), Value(..), ValueNode(..))
import qualified Av
import Span (Span(..), noSpan)

-- | What the editor refused to do.
data EditError = EditError Text
  deriving (Eq, Show)

renderEditError :: EditError -> Text
renderEditError (EditError message) = message

-- ---------------------------------------------------------------------------
-- Adding
-- ---------------------------------------------------------------------------

-- | @morko add name@ for the registry: one @tui "^0.1"@ pair.
addRegistry :: Text -> Text -> Text -> Either EditError Text
addRegistry source name range =
  addDependency source name "registry" isTable
    (\item -> "registry { " <> item <> " }")
    (registryPair name range)

-- | @morko add --path@: one @{ name "x"  path "../y" }@ table.
addPathDependency :: Text -> Text -> FilePath -> Either EditError Text
addPathDependency source name path =
  addDependency source name "path" isList
    (\item -> "path [ " <> item <> " ]")
    (pathTable name path)

-- | @morko add --git@: one @{ name "x"  url "..."  rev "..." }@ table.
addGitDependency :: Text -> Text -> Text -> Text -> Either EditError Text
addGitDependency source name url rev =
  addDependency source name "git" isList
    (\item -> "git [ " <> item <> " ]")
    (gitTable name url rev)

-- | Declare one dependency in one of the @deps@ tables, creating the table if
--   the manifest does not have it yet.
addDependency
  :: Text                     -- ^ the manifest text
  -> Text                     -- ^ the package name
  -> Text                     -- ^ which table it belongs in
  -> (ValueNode -> Bool)      -- ^ what that table must be if it exists
  -> (Text -> Text)           -- ^ one item, written as the whole table
  -> Text                     -- ^ the item itself
  -> Either EditError Text
addDependency source name table fits wrap item = do
  let text = loadSource source
  top <- readTop text
  already <- existingName top name
  case already of
    Just holder -> Left $ EditError $
      "`" <> name <> "` is already a dependency in `" <> holder
        <> "`; run `morko remove " <> name <> "` first"
    Nothing -> case findEntry top "deps" of
      Nothing ->
        Right $ append text $ "deps {\n  " <> wrap item <> "\n}\n"
      Just deps@(Value _ (VMap entries)) -> case findEntry (Value noSpan (VMap entries)) table of
        Nothing -> insertInside text deps (wrap item)
        Just existing
          | fits (valueNode existing) -> insertInside text existing item
          | otherwise -> kindError ("deps." <> table) existing
      Just other -> kindError "deps" other

isTable :: ValueNode -> Bool
isTable VMap{} = True
isTable _ = False

isList :: ValueNode -> Bool
isList VList{} = True
isList _ = False

kindError :: Text -> Value -> Either EditError a
kindError key value =
  Left $ EditError ("`" <> key <> "` is " <> Av.valueKind value <> ", not a table")

-- ---------------------------------------------------------------------------
-- Removing
-- ---------------------------------------------------------------------------

-- | @morko remove name@, from whichever table holds it.
removeDependency :: Text -> Text -> Either EditError Text
removeDependency source name = do
  let text = loadSource source
  top <- readTop text
  case findEntry top "deps" of
    Just (Value _ (VMap entries)) -> do
      let deps = Value noSpan (VMap entries)
          found =
            boundsInRegistry text deps name
              <|> boundsInList text deps "path" name
              <|> boundsInList text deps "git" name
      case found of
        Just (start, end) -> Right (cut text (widen text start end))
        Nothing -> Left (unknownMessage name)
    _ -> Left (unknownMessage name)

unknownMessage :: Text -> EditError
unknownMessage name =
  EditError ("`" <> name <> "` is not a dependency of this project")

-- | The offsets of the pair declared under @name@ in @deps.registry@.
boundsInRegistry :: Source -> Value -> Text -> Maybe (Int, Int)
boundsInRegistry text deps name = do
  entry <- registryEntry deps name
  keyRegion <- region text (entryKeySpan entry)
  valueRegion <- region text (valueSpan (entryValue entry))
  pure (regionStart keyRegion, regionEnd valueRegion)

-- | The pair declared under @name@ in @deps.registry@.
registryEntry :: Value -> Text -> Maybe Entry
registryEntry deps name = case findEntry deps "registry" of
  Just (Value _ (VMap entries)) ->
    case [ e | e <- entries, entryKey e == name ] of
      (e : _) -> Just e
      [] -> Nothing
  _ -> Nothing

-- | Rewrite the range of a dependency that is already declared.
--
--   @morko add@ resolves with a placeholder and then records what it found, so
--   the manifest ends up naming a range instead of a wildcard.  The key and
--   everything around it stay as they are; only the quoted range is replaced.
replaceRegistryRange :: Text -> Text -> Text -> Either EditError Text
replaceRegistryRange source name range = do
  let text = loadSource source
  top <- readTop text
  deps <- maybe (Left (unknownMessage name)) Right (findEntry top "deps")
  entry <- maybe (Left (unknownMessage name)) Right (registryEntry deps name)
  found <- maybe (Left (EditError ("the position of `" <> name <> "` cannot be resolved")))
                 Right
                 (region text (valueSpan (entryValue entry)))
  Right (replace text found (quoted range))

-- | The offsets of the table in @deps.path@ or @deps.git@ named @name@.
boundsInList :: Source -> Value -> Text -> Text -> Maybe (Int, Int)
boundsInList text deps table name = do
  value <- findEntry deps table
  item <- case value of
    Value _ (VList items) ->
      case [ v | v <- items, tableName v == Just name ] of
        (v : _) -> Just v
        [] -> Nothing
    _ -> Nothing
  found <- region text (valueSpan item)
  pure (regionStart found, regionEnd found)

tableName :: Value -> Maybe Text
tableName (Value _ (VMap entries)) =
  case [ v | e <- entries, entryKey e == "name", Value _ (VString v) <- [entryValue e] ] of
    (v : _) -> Just v
    [] -> Nothing
tableName _ = Nothing

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

readTop :: Source -> Either EditError Value
readTop text = case Av.parseDocument ConfigProfile "morko.av" (sourceText text) of
  Left err -> Left (EditError ("`morko.av` cannot be read: " <> Av.aeMessage err))
  Right value -> case valueNode value of
    VMap _ -> Right value
    _ -> Left (EditError "`morko.av` is not a table of entries")

findEntry :: Value -> Text -> Maybe Value
findEntry (Value _ (VMap entries)) key =
  case [ entryValue e | e <- entries, entryKey e == key ] of
    (v : _) -> Just v
    [] -> Nothing
findEntry _ _ = Nothing

-- | Which table already declares this name, for the "already a dependency"
--   message.
existingName :: Value -> Text -> Either EditError (Maybe Text)
existingName top name = case findEntry top "deps" of
  Nothing -> Right Nothing
  Just deps@(Value _ (VMap _))
    | Just _ <- declaredIn deps "registry" name -> Right (Just "registry")
    | Just _ <- declaredIn deps "path" name -> Right (Just "path")
    | Just _ <- declaredIn deps "git" name -> Right (Just "git")
    | otherwise -> Right Nothing
  Just other -> kindError "deps" other

declaredIn :: Value -> Text -> Text -> Maybe Value
declaredIn deps table name = case findEntry deps table of
  Just (Value _ (VMap entries)) ->
    case [ entryValue e | e <- entries, entryKey e == name ] of
      (v : _) -> Just v
      [] -> Nothing
  Just (Value _ (VList items)) ->
    case [ v | v <- items, tableName v == Just name ] of
      (v : _) -> Just v
      [] -> Nothing
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Splices
-- ---------------------------------------------------------------------------

-- | Put one item inside a table or a list.
--
--   A one-line table with content gets the item appended after the last entry;
--   a table whose closing delimiter starts its own line gets a line of its
--   own, one level deeper; an empty one-line table keeps its delimiters and
--   receives the item between them.
insertInside :: Source -> Value -> Text -> Either EditError Text
insertInside text value item = case region text (valueSpan value) of
  Nothing -> Left (EditError "the position of a `deps` table cannot be resolved")
  Just (Region open close) ->
    let closeAt = close - 1
        lineStart = startOfLine text closeAt
        beforeClose = slice text lineStart closeAt
        content = slice text (open + 1) closeAt
        -- Where the line's content ends, so the item lands inside the
        -- delimiter that is already there rather than in front of it.
        endOfContent = lineStart + T.length (T.dropWhileEnd isSpace beforeClose)
    in if isBlank beforeClose
         then Right (insertAt text lineStart (beforeClose <> "  " <> item <> "\n"))
         else if isBlank content
           then Right (replace text (Region open close)
                          (delimiterAt text open <> " " <> item <> " "
                             <> delimiterAt text closeAt))
           else Right (insertAt text endOfContent (" " <> item))

-- | Remove a region, widening it so the result has no hole:
--
--   * an item alone on its line takes the whole line, newline included;
--   * an item that shares its line takes the space in front of it;
--   * an item with no space in front of it is removed as it stands.
widen :: Source -> Int -> Int -> Region
widen text start end =
  let lineStart = startOfLine text start
      stop = endOfLineStop text end
      before = slice text lineStart start
      after = slice text end stop
  in if isBlank before && isBlank after
       then Region lineStart (min (stop + 1) (T.length (sourceText text)))
       else case charBefore text start of
         Just c | c == ' ' || c == '\t' -> Region (start - 1) end
         _ -> Region start end

-- ---------------------------------------------------------------------------
-- Positions
-- ---------------------------------------------------------------------------

-- | A half-open region of the source.  A span ends one column past its last
--   character, which is exactly a half-open end.
data Region = Region Int Int
  deriving (Eq, Show)

regionStart :: Region -> Int
regionStart (Region start _) = start

regionEnd :: Region -> Int
regionEnd (Region _ end) = end

data Source = Source
  { sourceText :: Text
  , sourceStarts :: [Int]
  }

loadSource :: Text -> Source
loadSource text = Source text (go 0 (T.splitOn "\n" text))
  where
    go _ [] = []
    go offset (line : rest) = offset : go (offset + T.length line + 1) rest

-- | Resolve a span to a half-open region.  Av never puts a newline inside a
--   token, so a span names one line and the arithmetic is plain.
region :: Source -> Span -> Maybe Region
region text span' = Region <$> offsetOf (spanStartLine span') (spanStartColumn span')
                           <*> offsetOf (spanEndLine span') (spanEndColumn span')
  where
    offsetOf line column = do
      lineStart <- index (line - 1)
      pure (lineStart + max 0 (column - 1))
    index n = case drop n (sourceStarts text) of
      (start : _) -> Just start
      [] -> Nothing

slice :: Source -> Int -> Int -> Text
slice text from to
  | to <= from = ""
  | otherwise = T.take (to - from) (T.drop from (sourceText text))

startOfLine :: Source -> Int -> Int
startOfLine text at = case [ start | start <- sourceStarts text, start <= at ] of
  [] -> 0
  starts -> last starts

-- | The offset of the newline that ends the item's line, or the end of the
--   text when the line is the last one and unterminated.
endOfLineStop :: Source -> Int -> Int
endOfLineStop text at = go (max at 0)
  where
    source = sourceText text
    go i
      | i >= T.length source = T.length source
      | T.index source i == '\n' = i
      | otherwise = go (i + 1)

charBefore :: Source -> Int -> Maybe Char
charBefore text at
  | at <= 0 = Nothing
  | otherwise = Just (T.index (sourceText text) (at - 1))

delimiterAt :: Source -> Int -> Text
delimiterAt text at = T.take 1 (T.drop at (sourceText text))

isBlank :: Text -> Bool
isBlank = T.all isSpace

isSpace :: Char -> Bool
isSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\n'

-- ---------------------------------------------------------------------------
-- Text edits
-- ---------------------------------------------------------------------------

insertAt :: Source -> Int -> Text -> Text
insertAt text at inserted = T.take at source <> inserted <> T.drop at source
  where
    source = sourceText text

replace :: Source -> Region -> Text -> Text
replace text (Region from to) with =
  T.take from source <> with <> T.drop to source
  where
    source = sourceText text

cut :: Source -> Region -> Text
cut text region' = replace text region' ""

-- | @deps@ as a new table at the end of the manifest, with a blank line in
--   front of it.
append :: Source -> Text -> Text
append text appended =
  T.dropWhileEnd (== '\n') (sourceText text) <> "\n\n" <> appended

-- ---------------------------------------------------------------------------
-- Spelling
-- ---------------------------------------------------------------------------

-- | One @name range@ pair.  The key is bare when the name is an Av atom and
--   quoted otherwise, because an atom cannot hold @-@ or @.@: @tui@ is a key,
--   @my-pkg@ and @std.core@ are strings (design §4).
registryPair :: Text -> Text -> Text
registryPair name range = nameKey name <> " " <> quoted range

-- | @{ name "x"  path "../y" }@, with the two spaces the guide uses between
--   the fields of one table.
pathTable :: Text -> FilePath -> Text
pathTable name path =
  "{ name " <> quoted name <> "  path " <> quoted (T.pack path) <> " }"

-- | @{ name "x"  url "https://..."  rev "v1.2" }@.
gitTable :: Text -> Text -> Text -> Text
gitTable name url rev =
  "{ name " <> quoted name <> "  url " <> quoted url <> "  rev " <> quoted rev <> " }"

nameKey :: Text -> Text
nameKey name
  | isAtom name = name
  | otherwise = quoted name

isAtom :: Text -> Bool
isAtom text = case T.uncons text of
  Just (c, rest) -> atomStart c && T.all atomChar rest
  Nothing -> False
  where
    atomStart c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c == '_'
    atomChar c = atomStart c || (c >= '0' && c <= '9')

quoted :: Text -> Text
quoted text = "\"" <> text <> "\""
