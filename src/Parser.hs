{-# LANGUAGE OverloadedStrings #-}
-- {-# OPTIONS_GHC -Wno-unused-top-binds #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Parser(
  Parser,
  chunk,
  parseTokens,
  parseTokensUnposed,
  parseTok,
  parseExp,
  parseFromText,
  parseFromTextNamed,
  parseFromTextInfo,
  parseFromTextInfoWithComments,
  parseChunkFromTextInfo,
  parseTokensNamed,
  parseTokNamed,
  ParseErrorInfo(..),
  parseDiagnostic,
  parseErrorInfo,
  renderParseError,
  renderParseErrorIn,
  sourceMapFor,
  currentPos,
  lastConsumedEnd,
  Parser.exp,
  letExp,
  number,
  floatLiteral,
  intLiteral,
  stringLiteral,
  bool,
  tupleOrExp,
  block,
  blockStat,
  lambda,
  parens,
  effCons,
  effRow,
  typ,
  typAtom,
  typeDef
)
where
import Data.Void
import Data.Text(Text)
import qualified Data.Char as Char

import Text.Megaparsec(
    Parsec,
    runParser,
    many,
    MonadParsec (eof, try, lookAhead, notFollowedBy, observing),
    choice,
    optional,
    some,
    sepBy1,
    (<|>),
    satisfy,
    between,
    VisualStream (showTokens, tokensLength),
    TraversableStream (reachOffset),
    PosState (pstateInput, pstateSourcePos, pstateOffset),
    getParserState, updateParserState,
    State (stateInput, statePosState), PosState (pstateSourcePos),
    SourcePos(..), mkPos, unPos
  )
import Text.Megaparsec.Error (
    ParseErrorBundle,
    ParseError(..),
    ErrorItem(..),
    ErrorFancy(..),
    ShowErrorComponent(..),
    bundleErrors,
    bundlePosState,
    errorOffset
  )
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import qualified Text.Megaparsec.Stream as MP
import ErrorContext (
    Diagnostic(..), diagnostic, primaryLabel, renderDiagnostic,
    Severity(SevError), SourceMap, emptySourceMap, insertSource
  )
import Lexer (
    Token (..),
    Comment,
    lexFile,
    lexFileWithComments,
    Keyword (..), LToken (..)
  )
import Data.Scientific (Scientific)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Control.Monad.Combinators.Expr (makeExprParser, Operator (InfixR))
import Data.Functor (($>), void)
import Span (Span(..), mergeSpan)
import Ast
import CScalar (CScalar(..), cScalarName)
import qualified Data.Text as T
import Utils (Pretty(pretty))
import Data.Foldable (toList)
import Docs (attachDocs)

type Parser = Parsec Void [LToken]

-- | A parse failure, described the way the renderer wants it: a one-line
--   message, the region of the source it is about, and any extra notes.
data ParseErrorInfo = ParseErrorInfo {
    peMessage :: Text
  , peSpan    :: Span
  , peNotes   :: [Text]
  } deriving (Eq, Show)

-- | How one token of the grammar is shown in a message.  Quotes keep a token
--   from blending into the surrounding prose.
renderLToken :: LToken -> Text
renderLToken = pretty . ltToken

-- | The code every syntax error carries.
syntaxErrorCode :: Text
syntaxErrorCode = "E0013"

-- | Turn a parse failure into a 'Diagnostic'.  The caller supplies the source
--   map, because only it knows the text of the file; without one the renderer
--   still prints the header and the location.
parseDiagnostic :: ParseErrorInfo -> Diagnostic
parseDiagnostic e =
  (diagnostic SevError (Just syntaxErrorCode) (peMessage e)) {
      diagLabels = [primaryLabel (peSpan e) ""]
    , diagNotes  = peNotes e
    }

-- | Render a parse failure with no source to quote.
renderParseError :: ParseErrorInfo -> Text
renderParseError = renderDiagnostic emptySourceMap . parseDiagnostic

-- | Describe the first error of a Megaparsec bundle.
--
--   Megaparsec reports an offset into the stream; 'reachOffset' turns it into
--   a position, which becomes the start of the span.  The width of the
--   offending chunk gives the span its extent, so the caret run covers the
--   token rather than a single character.
--
--   The two stages of the front end have different token types (the lexer
--   reads characters, the grammar reads 'LToken's), so the caller supplies the
--   rendering of a token: that is the only thing the description needs.
fromBundle ::
     forall s e.
     (VisualStream s, TraversableStream s, ShowErrorComponent e)
  => (MP.Token s -> Text) -> FilePath -> ParseErrorBundle s e -> ParseErrorInfo
fromBundle renderToken file bundle =
  ParseErrorInfo {peMessage = message, peSpan = span', peNotes = []}
  where
    err    = NE.head (bundleErrors bundle)
    offset = errorOffset err
    (_, st) = reachOffset offset (bundlePosState bundle)
    pos    = pstateSourcePos st
    line   = unPos (sourceLine pos)
    column = unPos (sourceColumn pos)
    fileName = sourceName pos
    span'  = Span
      { spanFile        = T.pack (if null fileName then file else fileName)
      , spanStartLine   = line
      , spanStartColumn = column
      , spanEndLine     = line
      , spanEndColumn   = column + width
      }

    (message, width) = case err of
      TrivialError _ item expected ->
        let (found, w) = case item of
              Nothing         -> ("the input ends unexpectedly", 1)
              Just (Tokens ts) -> ("unexpected `" <> renderChunk ts <> "`", chunkWidth ts)
              Just (Label l)   -> ("unexpected " <> T.pack (NE.toList l), 1)
              Just EndOfInput  -> ("unexpected end of input", 1)
            -- At end of input Megaparsec says it expected "end of input",
            -- which repeats what was just said.
            expected' = [ described
                        | x <- Set.toList expected
                        , let described = describeItem x
                        , not (isEmpty item && described == "end of input")
                        ]
        in (found <> expectedText expected', w)
      FancyError _ xs ->
        (T.intercalate "; " (map describeFancy (Set.toList xs)), 1)

    renderChunk :: NE.NonEmpty (MP.Token s) -> Text
    renderChunk = T.concat . map renderToken . NE.toList

    chunkWidth :: NE.NonEmpty (MP.Token s) -> Int
    chunkWidth ts = max 1 (sum (map (T.length . renderToken) (NE.toList ts)))

    describeItem = \case
      Tokens ts   -> "`" <> renderChunk ts <> "`"
      Label l     -> T.pack (NE.toList l)
      EndOfInput  -> "end of input"

    isEmpty :: Maybe a -> Bool
    isEmpty Nothing  = True
    isEmpty (Just _) = False

    describeFancy :: ErrorFancy e -> Text
    describeFancy = \case
      ErrorFail m           -> T.pack m
      ErrorCustom custom    -> T.pack (showErrorComponent custom)
      ErrorIndentation {}   -> "the indentation is not a multiple of the tab width"

-- | @; expected a, b, c@, with a cap so that a parser with many alternatives
--   does not produce a wall of text.
expectedText :: [Text] -> Text
expectedText [] = ""
expectedText xs =
  "; expected " <> T.intercalate ", " shown
    <> if hidden == 0 then "" else ", or " <> T.pack (show hidden) <> " more"
  where
    shown  = take 4 xs
    hidden = length xs - length shown

instance VisualStream [LToken] where
  showTokens _ = T.unpack . mconcat . map (pretty . ltToken) . toList
  tokensLength _ = sum . map (T.length . pretty . ltToken) . toList

instance TraversableStream [LToken] where
  reachOffset o posState =
    let input = pstateInput posState
        newPos = case drop o input of
          (LToken pos _:_) -> pos
          [] -> pstateSourcePos posState
        posState' = posState {
          pstateOffset = o,
          pstateInput = drop o input,
          pstateSourcePos = newPos
        }
    in (Nothing, posState')

parseTokens :: Text -> Either String [LToken]
parseTokens = parseTokensNamed "<test>"

parseTokensUnposed :: Text -> Either String [Token]
parseTokensUnposed input = map ltToken <$> parseTokensNamed "<test>" input

parseExp :: [LToken] -> Either String Exp
parseExp input = case runParser Parser.exp "<exp>" input of
  Left err -> Left . T.unpack $ renderParseError $ fromBundle renderLToken "<exp>" err
  Right e -> Right e

-- | Parse a stream of tokens that has already been produced.  The tokens carry
--   their own positions, so the error already knows where it is; @file@ is only
--   used when the stream is empty.
parseTok :: Parser a -> [LToken] -> Either String a
parseTok = parseTokNamed ""

parseFromText :: Parser a -> Text -> Either String a
parseFromText = parseFromTextNamed "<test>"

-- | Like 'parseFromText', but records the given name in every 'Span'.
parseFromTextNamed :: FilePath -> Parser a -> Text -> Either String a
parseFromTextNamed file parser txt =
  either (Left . T.unpack . renderParseErrorIn sources) Right $
    parseFromTextInfo file parser txt
  where
    sources = sourceMapFor file txt

-- | Parse a file and keep the structured parse failure.
--
--   The renderer is handy for a command line that only prints the error, but a
--   caller that publishes diagnostics needs the span as well.  Returning
--   'ParseErrorInfo' lets the loader keep the location instead of throwing it
--   away and reporting the failure at the start of the file.
parseFromTextInfo :: FilePath -> Parser a -> Text -> Either ParseErrorInfo a
parseFromTextInfo file parser txt =
  case parseTokensInfo file txt of
    Left err -> Left err
    Right ts -> parseTokInfo file parser ts

-- | Parse a file and also return the comments the lexer skipped, in source
--   order.  The parser sees the same token stream as 'parseFromTextInfo'.
parseFromTextInfoWithComments :: FilePath -> Parser a -> Text -> Either ParseErrorInfo (a, [LToken], [Comment])
parseFromTextInfoWithComments file parser txt =
  case lexFileWithComments file txt of
    Left err -> Left (fromBundle T.singleton file err)
    Right (ts, cs) -> do
      result <- parseTokInfo file parser ts
      pure (result, ts, cs)

-- | Parse a whole chunk and attach its documentation comments.
parseChunkFromTextInfo :: FilePath -> Text -> Either ParseErrorInfo Chunk
parseChunkFromTextInfo file src = do
  (parsed, toks, cs) <- parseFromTextInfoWithComments file chunk src
  pure (attachDocs toks cs parsed)

parseTokensInfo :: FilePath -> Text -> Either ParseErrorInfo [LToken]
parseTokensInfo file input =
  case lexFile file input of
    Left err -> Left (fromBundle T.singleton file err)
    Right ts -> Right ts

parseTokInfo :: FilePath -> Parser a -> [LToken] -> Either ParseErrorInfo a
parseTokInfo file p toks =
  case runParser (p <* eof) file toks of
    Left err -> Left (fromBundle renderLToken file err)
    Right e -> Right e

parseTokensNamed :: FilePath -> Text -> Either String [LToken]
parseTokensNamed file input = parseTokensIn (sourceMapFor file input) file input

-- | The lexer stage, rendered against the source text it is lexing.
parseTokensIn :: SourceMap -> FilePath -> Text -> Either String [LToken]
parseTokensIn sources file input = case lexFile file input of
  Left err -> Left . T.unpack $ renderParseErrorIn sources $
    fromBundle T.singleton file err
  Right ts -> Right ts

parseTokNamed :: FilePath -> Parser a -> [LToken] -> Either String a
parseTokNamed = parseTokIn emptySourceMap

-- | The grammar stage.  @sources@ is what lets the error quote the offending
--   line; the spans themselves come from the tokens, which carry positions.
parseTokIn :: SourceMap -> FilePath -> Parser a -> [LToken] -> Either String a
parseTokIn sources file p toks =
  case runParser (p <* eof) file toks of
    Left err -> Left . T.unpack $ renderParseErrorIn sources $
      fromBundle renderLToken file err
    Right e -> Right e

-- | The same failures as 'renderParseError', but with the source text
--   available so that the offending line is quoted under the carets.
renderParseErrorIn :: SourceMap -> ParseErrorInfo -> Text
renderParseErrorIn sources = renderDiagnostic sources . parseDiagnostic

-- | Expose the structured form of a parse failure, for callers that own a
--   source map and want to render it themselves.
parseErrorInfo ::
     (VisualStream s, TraversableStream s, ShowErrorComponent e)
  => (MP.Token s -> Text) -> FilePath -> ParseErrorBundle s e -> ParseErrorInfo
parseErrorInfo = fromBundle

-- | Build a source map with one file in it, which is what a caller needs in
--   order to render a diagnostic that points into that file.
sourceMapFor :: FilePath -> Text -> SourceMap
sourceMapFor file contents = insertSource (T.pack file) contents emptySourceMap

-- | The end of the last consumed token.  Megaparsec does not maintain this,
--   so 'tok' records it: every consumed token sets 'pstateSourcePos' to the
--   position just after itself.
lastConsumedEnd :: Parser SourcePos
lastConsumedEnd = pstateSourcePos . statePosState <$> getParserState

-- | The position of the next token, or the end of the last consumed one at
--   end of input.  Every token carries its own position, so the token stream
--   is the reliable source here.
currentPos :: Parser SourcePos
currentPos = do
  st <- getParserState
  pure $ case stateInput st of
    (LToken p _ : _) -> p
    [] -> pstateSourcePos (statePosState st)

-- | A span from the first position to the second; the two are ordered so that
--   the result is never empty in the wrong direction.
spanFromPositions :: SourcePos -> SourcePos -> Span
spanFromPositions a b =
  Span {
    spanFile        = T.pack (sourceName a)
  , spanStartLine   = min (unPos $ sourceLine a) (unPos $ sourceLine b)
  , spanStartColumn = if la <= lb then ca else cb
  , spanEndLine     = max la lb
  , spanEndColumn   = if la >= lb then ca else cb
  }
  where
    la = unPos $ sourceLine a
    ca = unPos $ sourceColumn a
    lb = unPos $ sourceLine b
    cb = unPos $ sourceColumn b

-- | Extend a span up to the end of the last token this parser consumed.
--
--   The next token's start is not the end of this node: a node that stops
--   before a `)` or an operator would otherwise own that character, and an
--   editor hovering the node would get a range that covers the following
--   token.  'lastConsumedEnd' is the position just after the last token `tok`
--   accepted.
spanUpToHere :: Span -> Parser Span
spanUpToHere start = do
  end <- lastConsumedEnd
  pure $ mergeSpan start (spanFromPositions end end)

-- | Run a node parser and attach the span covering exactly what it consumed.
loc :: Parser ExpNode -> Parser Exp
loc p = do
  start <- currentPos
  n <- p
  span' <- spanUpToHere (spanFromPositions start start)
  pure $ Exp span' n

-- | Attach a node to a span that already starts at the right place.
withSpanFrom :: Span -> ExpNode -> Parser Exp
withSpanFrom start n = Exp <$> spanUpToHere start <*> pure n

-- | Run a statement parser and attach the span covering exactly what it
--   consumed.  Statements carry their own position so that errors about the
--   statement as a whole (not about a subexpression) can point at the line.
locStat :: Parser BlockStatNode -> Parser BlockStat
locStat p = do
  start <- currentPos
  n <- p
  span' <- spanUpToHere (spanFromPositions start start)
  pure $ BlockStat span' n

tok :: (Token -> Maybe a) -> Parser a
tok f = do
  LToken p t <- satisfy (isJust . f . ltToken)
  -- Record where this token ends, so that a node ending at end of input still
  -- gets a non-empty span.  Tokens never span lines.
  updateParserState $ \st -> st {
      statePosState = (statePosState st) {
        pstateSourcePos = p {sourceColumn = mkPos (unPos (sourceColumn p) + T.length (pretty t))}
      }
    }
  -- 'satisfy' above accepted the token only because @f@ returned 'Just', so
  -- the 'Nothing' branch cannot be reached.  It exists so that a mistake in the
  -- predicate would surface as a parse failure rather than as an exception:
  -- Megaparsec reports the message below with the position of the token.
  case f t of
    Just a -> pure a
    Nothing -> fail $
      "internal error: `tok` accepted `" <> T.unpack (pretty t)
        <> "` but its predicate produced no value"
  -- satisfyMap
  -- where

    -- satisfyMap :: (Token -> Maybe a) -> Parser a
    -- satisfyMap f = do
    --   t <- satisfy (\p -> isJust (f $ ltToken p))
    --   pure $ fromJust $ f t

keyword :: Keyword -> Parser ()
keyword kw = tok test
  where
    test (TKW k) | k == kw = Just ()
    test _ = Nothing

name, qualifiedName, infixName, meta :: Parser Text
name = tok test
  where
    test (TName t) = Just t
    test _ = Nothing

-- | A name a use may qualify: @Name@, @Module::Name@ or @Package::Module::Name@.
--
--   The parser reads any chain of @::@ segments; the loader decides how many
--   segments it accepts and reports a longer chain.  Only a reference is
--   qualified: a declaration, a parameter, a field and a type variable are
--   plain @name@.
qualifiedName = do
  first <- name
  rest <- many (try (symbol TColonColon *> name))
  pure $ T.intercalate "::" (first : rest)

infixName = tok test
  where
    test (TInfixName t) = Just t
    test _ = Nothing

meta = tok test
  where
    test (TTVar t) = Just t
    test _ = Nothing

constantQualifier :: Parser ConstantQualifier
constantQualifier = tok test
  where
    test = \case
      (TKW KWVal) -> Just Val
      (TKW KWVar) -> Just Var
      (TKW KWImm) -> Just Imm
      _ -> Nothing

symbol :: Token -> Parser ()
symbol t = tok test
  where
    test x | x == t = Just ()
    test _ = Nothing

intLiteral :: Parser Integer
intLiteral = tok test
  where
    test (TInt n) = Just n
    test (THexInt n) = Just n
    test _ = Nothing

floatLiteral :: Parser Scientific
floatLiteral = tok test
  where
    test (TFloat n) = Just n
    test (THexFloat n) = Just n
    test _ = Nothing

stringLiteral :: Parser Text
stringLiteral = tok test
  where
    test (TString s) = Just s
    test _ = Nothing

bool :: Parser Bool
bool = tok test
  where
    test (TKW KWTrue) = Just True
    test (TKW KWFalse) = Just False
    test _ = Nothing

betweenSymbols :: Token -> Token -> Parser a -> Parser a
betweenSymbols l = between (symbol l) . symbol

brackets, braces, sharpBraces, sharpBrackets, parens :: Parser a -> Parser a
brackets = betweenSymbols TSquareL TSquareR
braces = betweenSymbols TBraceL TBraceR
sharpBraces = betweenSymbols TSharpBraceL TBraceR
sharpBrackets = betweenSymbols TSharpSquareL TSquareR
parens = betweenSymbols TParenL TParenR

semisym, colonsym, pipesym, commasym :: Parser ()
semisym = symbol TSemi
colonsym = symbol TColon
pipesym = symbol TPipe
commasym = symbol TComma

chunk :: Parser Chunk
chunk = do
  -- Every file starts with its header.  A file that says nothing about itself
  -- is a mistake rather than an anonymous program: the name is what a
  -- diagnostic quotes, and `module Main` is what makes a file runnable.
  --
  -- "unexpected `funct`" would not say what is missing, and a program without
  -- a header is the first mistake a reader makes once the header is
  -- mandatory, so the failure says what to write instead.
  start <- currentPos
  keyword KWModule <|> fail missingHeader
  n <- name
  exports <- optional exportList
  -- The imports belong to the header: they come before the first declaration,
  -- so a reader sees the file's whole interface before its contents, and the
  -- loader never has to look for an import between two functions.
  --
  -- `many` stops at the first token that is not `import`, which includes the
  -- end of the file: a file may import nothing.
  imports <- many importDecl
  sp <- spanUpToHere (spanFromPositions start start)
  stats <- many topLevelStat <* eof
  pure $ Module (parsedHeader n imports exports sp) stats

-- | The message for a file that does not declare its module.
missingHeader :: String
missingHeader =
  "a file must start with a module header: `module Main` for a program, "
    <> "`module Name` for a module"

-- | @[funct f type T g as h]@: the names a module publishes.  A qualified
--   group @M [length at]@ or @\@P M [length at]@ re-exports names from a
--   module imported qualified without adding them to this module's unqualified
--   scope.
exportList :: Parser [ExportItem]
exportList = brackets (some exportItem)

exportItem :: Parser ExportItem
exportItem = do
  start <- currentPos
  t <- peekToken
  case t of
    Just TAt -> do
      symbol TAt
      pkg <- name
      moduleName <- name
      entries <- exportModuleEntries
      sp <- spanUpToHere (spanFromPositions start start)
      pure $ ExportModuleItem sp (Just pkg) moduleName entries Nothing
    _ -> do
      kind <- optional declKind
      n <- name
      t2 <- peekToken
      case (kind, t2) of
        (Nothing, Just TSquareL) -> do
          entries <- exportModuleEntries
          sp <- spanUpToHere (spanFromPositions start start)
          pure $ ExportModuleItem sp Nothing n entries Nothing
        _ -> do
          alias <- optional (keyword KWAs *> name)
          sp <- spanUpToHere (spanFromPositions start start)
          pure $ ExportName (ExportDecl sp kind n alias)

exportModuleEntries :: Parser [ExportDecl]
exportModuleEntries = do
  symbol TSquareL
  t <- peekToken
  case t of
    Just TUnderscore ->
      fail "`_` is not an export list entry; name the declarations to re-export"
    _ -> pure ()
  entries <- some exportDecl
  _ <- symbol TSquareR
  pure entries

-- | One name of an export or import list, with an optional kind and an
--   optional alias.
--
--   The kind names the namespace, not the declaration: a module may declare a
--   function and a type under one spelling, and `[funct f type f]` is how a list
--   says it means both.  `enum` and `type` are one namespace, so a list that
--   writes either of them asks for the type-level declaration it names; what a
--   kind cannot do is turn a function into a type.
exportDecl :: Parser ExportDecl
exportDecl = do
  start <- currentPos
  kind <- optional declKind
  n <- name
  alias <- optional (keyword KWAs *> name)
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ ExportDecl sp kind n alias

-- | The next token without consuming it.
peekToken :: Parser (Maybe Token)
peekToken = lookAhead (optional (tok Just))

-- | @import m@, @import m [f g as h]@, @import m as M [f]@, @import m [_]@,
--   @import 'dir/' [a b]@, @import @p m@, @import @p as T m as M@,
--   @import @native Numbers@.
--
--   An import with no list brings the module's exports into the qualified
--   table only; the bracketed list adds unqualified names.  `as` after a
--   module renames its qualifier, while `as` inside the brackets renames an
--   imported name.  The old @m#f@ selector is refused with the bracket
--   spelling in the message.
importDecl :: Parser ImportDecl
importDecl = do
  start <- currentPos
  keyword KWImport
  (scope, scopeAlias) <- importScopeOrLocal
  unit <- case scope of
    -- A local import always names a unit.  A scoped import may stop after the
    -- marker (`import @p` or `import @native`); the next token then belongs to
    -- the next import or declaration.
    Nothing -> Just <$> importUnit
    Just _ -> do
      u <- optional importUnit
      case u of
        Just (ImportDir _ _) | scope == Just ImportNative ->
          fail "a native import names a native module, not a directory"
        Just _ -> pure u
        Nothing -> do
          t <- peekToken
          case t of
            Just TSquareL -> fail $ T.unpack $ scopeWildcardMessage scope
            Just TUnderscore -> fail $ T.unpack $ scopeWildcardMessage scope
            _ -> pure Nothing
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ ImportDecl sp scope scopeAlias unit

scopeWildcardMessage :: Maybe ImportScope -> Text
scopeWildcardMessage scope = case scope of
  Just (ImportPackage p) ->
    "`[_]` applies to a named module: write `import @" <> p <> " m [_]`"
  _ -> "`[_]` applies to a named module: write `import @native Numbers [_]`"

-- | Read the optional scope marker: `@native`, `@package`, or neither.
--
--   `@native` is reserved: a package cannot be named `native`.  A package
--   name containing `/` is a path written in the wrong place, and the error
--   shows the directory spelling.
importScopeOrLocal :: Parser (Maybe ImportScope, Maybe Text)
importScopeOrLocal = do
  t <- peekToken
  case t of
    Just TAt -> do
      symbol TAt
      p <- name
      if p == "native"
        then do
          t2 <- peekToken
          case t2 of
            Just (TKW KWAs) ->
              fail "`@native` cannot have an alias; alias a native module: `import @native Numbers as N`"
            _ -> pure (Just ImportNative, Nothing)
        else if "/" `T.isInfixOf` p || "\\" `T.isInfixOf` p
          then fail $ T.unpack $ packageSlashMessage p
          else do
            alias <- optional (keyword KWAs *> name)
            pure (Just (ImportPackage p), alias)
    _ -> pure (Nothing, Nothing)

packageSlashMessage :: Text -> Text
packageSlashMessage p =
  T.concat [
      "a package name cannot contain `/`: write `import @", pkg,
      " '", dir, "' [", modName, "]`"
    ]
  where
    (pkg, rest0) = T.breakOn "/" p
    rest = T.drop 1 rest0
    parts = filter (not . T.null) (T.splitOn "/" rest)
    dir = T.concat [T.intercalate "/" parts, "/"]
    modName = case reverse parts of
      (lastPart : _) -> capitalize lastPart
      [] -> "Module"
    capitalize t = case T.uncons t of
      Nothing -> t
      Just (c, cs) -> T.cons (Char.toUpper c) cs

importUnit :: Parser ImportUnit
importUnit = choice [
    ImportDir <$> stringLiteral <*> brackets (some importUnit),
    importModule
  ]

-- | @m@, @m as M@, @m [f g as h]@, @m as M [_]@.
importModule :: Parser ImportUnit
importModule = do
  n <- name
  t <- peekToken
  case t of
    Just TSharp -> do
      ed <- lookAhead (symbol TSharp *> exportDecl)
      fail $ T.unpack $ T.concat [
          "`#` is no longer accepted in an import; write `import ",
          n, " [", pretty ed, "]`"
        ]
    _ -> pure ()
  alias <- optional (keyword KWAs *> name)
  names <- optional importNames
  t2 <- peekToken
  case t2 of
    Just TUnderscore ->
      fail "`_` is only an import wildcard in brackets: write `[_]`"
    _ -> pure ()
  pure $ ImportModule n alias names

-- | @[f g as h]@ or @[_]@.  The wildcard is the sole element and takes no
--   kind.
importNames :: Parser ImportNames
importNames = do
  symbol TSquareL
  t <- peekToken
  case t of
    Just TUnderscore -> do
      _ <- lookAhead $ do
        _ <- symbol TUnderscore
        t2 <- peekToken
        case t2 of
          Just TSquareR -> pure ()
          _ -> fail "`_` must be the only element of an import list"
      _ <- symbol TUnderscore
      _ <- symbol TSquareR
      pure ImportWildcard
    _ -> do
      ds <- some importItem
      _ <- symbol TSquareR
      pure (ImportSelect ds)

-- | One item of an import list, with the same kind and alias grammar as an
--   export item.
importItem :: Parser ExportDecl
importItem = do
  start <- currentPos
  t <- peekToken
  case t of
    Just TUnderscore ->
      fail "`_` must be the only element of an import list"
    _ -> pure ()
  kinded <- optional $ try $ lookAhead $ do
    _ <- declKind
    _ <- symbol TUnderscore
    pure ()
  case kinded of
    Just () -> fail "`_` cannot take a kind in an import list; write `[_]` alone"
    Nothing -> pure ()
  kind <- optional declKind
  n <- name
  alias <- optional (keyword KWAs *> name)
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ ExportDecl sp kind n alias


declKind :: Parser DeclKind
declKind = choice [
    KindFunct  <$ keyword KWFunct,
    KindVal    <$ keyword KWVal,
    KindType   <$ keyword KWType,
    KindEffect <$ keyword KWEffect,
    KindRow    <$ keyword KWRow,
    KindEnum   <$ keyword KWEnum
  ]

topLevelStat :: Parser TopLevelStat
topLevelStat = locTop $ choice [opaqueDef, foreignDef, typeDef, enumDef, effDef, rowDef, functDef, constDef]

-- | Run a declaration parser and give the result the span it covers.  The
--   declaration parsers build their node without a position, so the start is
--   recorded here once instead of in each of them.
locTop :: Parser (Span -> TopLevelStat) -> Parser TopLevelStat
locTop p = do
  start <- currentPos
  mk <- p
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ mk sp

typeDef :: Parser (Span -> TopLevelStat)
typeDef = do
  keyword KWType
  n <- name
  ts <- fromMaybe mempty <$> optional typeParams
  -- es <- fromMaybe mempty <$> optional effParams
  symbol TAssign
  t <- typ
  pure $ \sp -> TypeDef sp n ts t Nothing

typeParams :: Parser TypeParams
typeParams = TypeParams <$> brackets (some name)

-- | @opaque type Name[params] = representation@.
opaqueDef :: Parser (Span -> TopLevelStat)
opaqueDef = do
  keyword KWOpaque
  keyword KWType
  n <- name
  ts <- fromMaybe mempty <$> optional typeParams
  symbol TAssign
  t <- typ
  pure $ \sp -> OpaqueTypeDef sp n ts t Nothing

-- | @foreign 'library' effect Name ops end@ or @foreign 'library' type Name
--   close@.  The string is the logical library name from the manifest.
foreignDef :: Parser (Span -> TopLevelStat)
foreignDef = do
  keyword KWForeign
  lib <- stringLiteral
  choice [
      try $ do
        keyword KWEffect
        n <- name
        ops <- sepBy1Trailing foreignOp semisym
        keyword KWEnd
        pure $ \sp -> ForeignEffectDef sp lib n ops Nothing,
      do
        keyword KWType
        n <- name
        close <- name
        pure $ \sp -> ForeignTypeDef sp lib n close Nothing
    ]

-- | @'c_symbol' as op : ...@.
foreignOp :: Parser ForeignOperation
foreignOp = do
  start <- currentPos
  sym <- stringLiteral
  keyword KWAs
  n <- name
  _ <- colonsym
  t <- effectOpType
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ ForeignOperation sp sym n t Nothing

-- | @enum Maybe[T] | None | Some (val x : T)@: a declared enumeration.
--
--   Each case is introduced by @|@, so a declaration with no cases cannot be
--   told apart from a misspelling; at least one case is required.  A field's
--   type is required, because a field of a constructor is not a fresh
--   variable: the constructor is one function for the whole enum, so a field
--   without a type would have no type at all.
enumDef :: Parser (Span -> TopLevelStat)
enumDef = do
  keyword KWEnum
  n <- name
  ts <- fromMaybe mempty <$> optional typeParams
  cs <- some enumCase
  pure $ \sp -> EnumDef sp n ts cs Nothing

enumCase :: Parser EnumCase
enumCase = do
  start <- currentPos
  pipesym
  cn <- name
  fields <- many $ parens $ do
    q <- optional constantQualifier
    fn <- name
    _ <- optional colonsym
    (q, fn,) <$> typ
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ EnumCase sp cn fields Nothing

-- | @match e to clauses@.  The subject is a block, so @match (say 1; v) to ...@
--   reads the way every other block-taking form does.
matchExp :: Parser Exp
matchExp = do
  start <- currentPos
  keyword KWMatch
  subject <- blockExp
  keyword KWTo
  cs <- some matchClause
  withSpanFrom (spanFromPositions start start) (NMatch subject cs)

-- | A block seen as an expression.  The node is the same one `( ... )` builds,
--   so the checker and the interpreter need no separate case for it.
blockExp :: Parser Exp
blockExp = do
  start <- currentPos
  withSpanFrom (spanFromPositions start start) . NParen =<< block

-- | One clause: the patterns it accepts, an optional guard and the block it
--   selects.
--
--   A primitive clause (@| 1 2 3 as n@) is several patterns in one clause, and
--   the alias belongs to the clause: it names the value whichever of the
--   alternatives matched, so it becomes the alias of every alternative.
matchClause :: Parser MatchClause
matchClause = do
  pipesym
  -- `as` is a keyword, so a pattern cannot take it as a binder; here it
  -- belongs to the clause.  A pattern is therefore only tried when the next
  -- token is not `as`.
  ps <- some (try (notFollowedBy (keyword KWAs) *> patternNoAs))
  alias <- optional $ do
    keyword KWAs
    name
  guard' <- optional (keyword KWIf *> Parser.exp)
  symbol TMatchArrow
  b <- block
  let ps' = maybe ps (\n -> map (withAlias' n) ps) alias
  pure $ MatchClause ps' guard' b
  where
    withAlias' n p = MkPattern (patSpan p) (PAs p n)

-- | A pattern that may carry a trailing @as@.
pattern :: Parser Pattern
pattern = do
  p <- patternNoAs
  m <- optional (keyword KWAs *> name)
  pure $ maybe p (withAlias p) m

withAlias :: Pattern -> Text -> Pattern
withAlias p n = MkPattern (patSpan p) (PAs p n)

-- | A pattern without a trailing @as@.  Nested positions use the full
--   'pattern', so @(a as x)@ still binds both names.
patternNoAs :: Parser Pattern
patternNoAs = patternTuple

-- | @a, b@ is a tuple pattern.  A comma is looser than the split arrows, so
--   @a, b <-| c@ is a pair whose second component ends with @c@.
patternTuple :: Parser Pattern
patternTuple = do
  l <- patternStarts
  m <- optional (commasym *> patternNoAs)
  case m of
    Nothing -> pure l
    Just r ->
      let xs = flattenTuple l <> flattenTuple r
          sp = mergeSpan (patSpan l) (patSpan r)
      in pure $ MkPattern sp (PTuple xs)
  where
    flattenTuple p = case patNode p of
      PTuple ps -> ps
      _ -> [p]

-- | @front |-> rest@ is right-associative and @rest <-| back@ is
--   left-associative, as the grammar says: a chain of prefixes reads left to
--   right, and each prefix narrows what the next one sees.
patternStarts :: Parser Pattern
patternStarts = do
  l <- patternSuffix
  starts l <|> ends l <|> pure l
  where
    starts l = do
      symbol TStartsArrow
      r <- patternStarts
      pure $ MkPattern (mergeSpan (patSpan l) (patSpan r)) (PStarts l r)
    ends l = do
      symbol TEndsArrow
      r <- patternSuffix
      more (MkPattern (mergeSpan (patSpan l) (patSpan r)) (PEnds l r))
    more p =
      (do
        symbol TEndsArrow
        r <- patternSuffix
        more (MkPattern (mergeSpan (patSpan p) (patSpan r)) (PEnds p r)))
      <|> pure p

-- | The suffixes of a pattern: a cast to a narrower type.
patternSuffix :: Parser Pattern
patternSuffix = do
  p <- patternAtom
  m <- optional (colonsym *> annotType)
  pure $ maybe p (\t -> MkPattern (patSpan p) (PCast p t)) m

patternAtom :: Parser Pattern
patternAtom = locPattern $ choice [
    try (PInt <$> intLiteral),
    try (PFloat <$> floatLiteral),
    try (PString <$> stringLiteral),
    try (PNil <$ nil),
    try (PBoolean <$> bool),
    try (uncurry PVal <$> (keyword KWVal *> valPath)),
    try (uncurry PArray <$> brackets arrayPatternTail),
    recordPattern,
    try charCon,
    try (PWildcard <$ symbol TUnderscore),
    try (do
      symbol TParenL
      p <- pattern
      symbol TParenR
      pure $ PParen p),
    try (PName <$> name)
  ]

-- | @#{x; kind = #Some v; ...}@: a record pattern in a @match@ clause.
--   Fields are @name@ or @name = pattern@; a trailing @...@ makes the pattern
--   partial and must be last.  At least one field is required.
recordPattern :: Parser PatternNode
recordPattern = do
  symbol TSharpBraceL
  first <- recordPatternField
  (fields, partial) <- loop [first]
  pure $ PRecord (reverse fields) partial
  where
    loop acc = do
      mt <- peekToken
      case mt of
        Just (TBraceR) -> symbol TBraceR >> pure (acc, False)
        Just (TSemi) -> do
          symbol TSemi
          mt' <- peekToken
          case mt' of
            Just TEllipsis -> do
              symbol TEllipsis
              symbol TBraceR
              pure (acc, True)
            Just TBraceR -> symbol TBraceR >> pure (acc, False)
            _ -> do
              f <- recordPatternField
              loop (f : acc)
        _ -> fail "a record pattern field must be followed by `;` or `}`"

recordPatternField :: Parser PatternField
recordPatternField = do
  start <- currentPos
  n <- name
  sp <- spanUpToHere (spanFromPositions start start)
  mpat <- optional $ do
    symbol TAssign
    pattern
  pure $ PatternField sp n mpat

-- | @val r@a@b@: the path whose value the pattern compares against.
valPath :: Parser (Exp, [Text])
valPath = do
  start <- currentPos
  n <- qualifiedName
  base <- withSpanFrom (spanFromPositions start start) (NName n)
  path <- many (symbol TAt *> name)
  pure (base, path)

-- | The inside of an array pattern: @[]@, @[a b]@ (exactly two), @[a; rest]@
--   (head and tail) or @[a b; rest]@ (at least two).
arrayPatternTail :: Parser ([Pattern], Maybe Pattern)
arrayPatternTail = do
  heads <- many pattern
  tailP <- optional (semisym *> pattern)
  pure (heads, tailP)

-- | @#Some x y@, @#None@.
charCon :: Parser PatternNode
charCon = do
  symbol TSharp
  n <- qualifiedName
  -- `#Some x as whole` is the constructor pattern and then an alias of the
  -- whole clause, not `Some` applied to three fields: `as` belongs to the
  -- clause, so a field is only tried when the next token is not `as`.
  args <- many (try (notFollowedBy (keyword KWAs) *> patternNoAs))
  pure $ PCon n args

locPattern :: Parser PatternNode -> Parser Pattern
locPattern p = do
  start <- currentPos
  n <- p
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ MkPattern sp n

effParams :: Parser EffParams
effParams = do
  symbol TBraceL
  es <- fromMaybe [] <$> optional (some name)
  rs <- fromMaybe [] <$> optional (pipesym *> some name)
  symbol TBraceR
  pure $ EffParams es rs

typ :: Parser Typ
typ = functType
-- typ = makeExprParser typAtom table
--   where
--     table = [[InfixR $ TPair <$ commasym], [InfixR functionOp]]
--     functionOp = do
--       symbol TArrow
--       eff <- optional effRow
--       pure $ \from to -> TFunct from to eff

functType :: Parser Typ
functType = do
  from <- pairType
  m <- optional $ try $ do
    symbol TArrow
    choice [
        try $ do
          row <- arrowEffRow
          to <- functType
          pure (Just row, to),
        do
          to <- functType
          pure (Nothing, to)
      ]
  pure $ case m of
    Nothing -> from
    Just (fx, to) -> TFunct $ Funct from to (fromMaybe (ERSugar [] Nothing) fx)

pairType :: Parser Typ
pairType = do
  l <- typAtom
  r <- optional (commasym *> pairType)
  pure $ maybe l (TPair l) r

arrowEffRow :: Parser EffRow
arrowEffRow =
  try (braces $ ERSugar <$> sepByTrailing effRowEntry semisym <*> optional (pipesym *> meta))
  <|> try (do
    n <- qualifiedName
    -- `T#[...]` applies a row alias.  The bracket itself says so, which is the
    -- one case where a name followed by something is unambiguously a row: a
    -- row followed by a type would be a row alias and a type, which only the
    -- braced form writes.
    m <- optional typeApps
    case m of
      Just apps -> pure $ ERAlias n (Just apps)
      Nothing -> do
        noBareApplication n
        _ <- lookAhead typeAtomStart
        pure $ ERAlias n Nothing)
  <|> try (do
    n <- meta
    _ <- lookAhead typeAtomStart
    pure $ ERVar n)
  where
    typeAtomStart :: Parser ()
    typeAtomStart =
      choice [
        void $ lookAhead name,
        void $ lookAhead meta,
        void $ lookAhead (symbol TParenL),
        void $ lookAhead (symbol TSquareL),
        void $ lookAhead (symbol TSharpBraceL),
        void $ lookAhead (keyword KWForall)
      ]

typAtom :: Parser Typ
typAtom = do
  base <- typAtomBase
  -- The pending row of an aggregate, `[T]@R`.  The row is an ordinary effect
  -- row, so every shape it has elsewhere (a variable, a row alias, a sugared
  -- list with a tail) is available here too.
  pending <- optional $ try $ symbol TAt *> effRow
  pure $ maybe base (TPending base) pending

-- | A type atom, with no pending row attached.
typAtomBase :: Parser Typ
typAtomBase =
  choice [
    try $ TGenericAlias <$> qualifiedName <*> typeApps,
    try $ TCScalar <$> cScalarTyp,
    TFlat <$> flatName,
    -- `nil` consumes `(` before it discovers that the parentheses are not
    -- empty, and without `try` the choice would not reach the parenthesised
    -- type below.  The effect was that every `(T1, T2)` annotation failed
    -- with "unexpected Int" instead of parsing as a pair type.
    try $ Ast.TNil <$ nil,
    TArray <$> brackets typ,
    try $ TParen <$> parens typ,
    TVar <$> meta,
    TRecord <$> recordType,
    forallType
  ]

-- | A name that is not applied, or a complaint that the application lost its
--   hash.
--
--   A type application is written `Maybe#[Int]`, and `#[` is one token, so a
--   plain `[` after a name can only be a leftover: an array is written `[T]`
--   with nothing in front of it.  Saying so here is the difference between
--   "unexpected `[`" -- which points at a bracket and says nothing -- and the
--   spelling the reader needs.
flatName :: Parser Text
flatName = do
  n <- qualifiedName
  noBareApplication n
  pure n

-- | Complain if a name is followed by a bare `[`.
--
--   An array type is `[T]` with nothing in front of it, and an application is
--   `T#[...]`, so a name glued to a bracket has no reading left.  Without this
--   the name is taken, the bracket is left over, and the failure is reported at
--   a token that has nothing to do with the mistake.
noBareApplication :: Text -> Parser ()
noBareApplication n = do
  bracket <- optional $ lookAhead (symbol TSquareL)
  case bracket of
    Nothing -> pure ()
    Just _ -> fail $ T.unpack $ T.concat [
        "a type application is written `", n, "#[...]`, with a `#` before the brackets"
      ]

cScalarTyp :: Parser CScalar
cScalarTyp = do
  n <- name
  case cScalarName n of
    Just c -> pure c
    Nothing -> fail ("expected a C scalar type, found `" <> T.unpack n <> "`")

recordType :: Parser RecordTyp
recordType = sharpBraces $
  RecordTyp <$> sepBy1Trailing recordTProp semisym

forallType :: Parser Typ
forallType = do
  keyword KWForall
  (ts, es) <- choice [
      -- ts es
      try $ (,) <$> typeParams <*> effParams,
      -- ts
      (, mempty) <$> typeParams,
      -- es
      (mempty, ) <$> effParams
    ]
  symbol THRPArrow
  TForall ts es <$> typ

recordTProp :: Parser RecordTypProp
recordTProp = do
  start <- currentPos
  q <- optional constantQualifier
  n <- name
  _ <- optional colonsym
  t <- typ
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ RecordTypProp sp q n t Nothing

nil :: Parser ()
nil = do
  symbol TParenL
  symbol TParenR
  pure ()

effDef :: Parser (Span -> TopLevelStat)
effDef = do
  keyword KWEffect
  n <- name
  ts <- fromMaybe mempty <$> optional typeParams
  ops <- sepByTrailing effectOp semisym
  keyword KWEnd
  pure $ \sp -> EffectDef sp n ts ops Nothing

effectOp :: Parser EffectOp
effectOp = do
  start <- currentPos
  n <- name
  _ <- colonsym
  t <- effectOpType
  sp <- spanUpToHere (spanFromPositions start start)
  pure $ EffectOp sp n t Nothing

effectOpType :: Parser Funct
effectOpType = do
  from <- pairType
  symbol TArrow
  choice [
      try $ do
        row <- arrowEffRow
        to <- functType
        pure $ Funct from to row,
      do
        to <- functType
        pure $ Funct from to $ ERSugar [] Nothing
    ]

rowDef :: Parser (Span -> TopLevelStat)
rowDef = do
  keyword KWRow
  n <- name
  ts <- fromMaybe mempty <$> optional typeParams
  symbol TAssign
  row <- effRow
  pure $ \sp -> RowDef sp n ts row Nothing

functDef :: Parser (Span -> TopLevelStat)
functDef = do
  keyword KWFunct
  n <- name
  ts <- fromMaybe mempty <$> optional typeParams
  es <- fromMaybe mempty <$> optional effParams
  args <- functArgs
  colonsym
  try $ do
    fx <- optional effRow
    -- A leading name or type variable may be a row or the result type itself:
    -- `: Main ()` is the row `Main` and the type `()`, `: Int = 1` is the type
    -- `Int` and no row, and ``: `T = ...`` is the type variable `T` and no
    -- row.  The definition only knows which one it read after it looks for the
    -- type, so it decides here and drops the row when there is none.
    let bareResult row whenBare = do
          out <- optional typ
          symbol TAssign
          b <- block
          case out of
            Just t -> pure $ \sp -> FunctDef sp n ts es args row t b Nothing
            Nothing -> pure $ \sp -> FunctDef sp n ts es args Nothing whenBare b Nothing
    case fx of
      -- A C scalar name is a type, not a row alias, so `: CInt32 = ...` reads
      -- it as the result rather than as a row with no type.
      Just (ERAlias a Nothing)
        | Just c <- cScalarName a -> bareResult Nothing (TCScalar c)
      Just (ERAlias a apps) -> bareResult fx (maybe (TFlat a) (TGenericAlias a) apps)
      Just (ERVar v) -> bareResult fx (TVar v)
      _ -> do
        out <- typ
        symbol TAssign
        b <- block
        pure $ \sp -> FunctDef sp n ts es args fx out b Nothing

functArgs :: Parser [FunctArg]
functArgs = some functArg

effRow :: Parser EffRow
effRow =
  choice [
    ERVar <$> meta,
    -- A name in row position is a row alias, with or without an application:
    -- `Main` and `Chatty#[Int]` both name a row.  A bare `[` after the name is
    -- only a leftover of a type application, so it is reported rather than
    -- left for the bracket to fail at.
    try $ do
      n <- qualifiedName
      apps <- optional typeApps
      case apps of
        Just ts -> pure $ ERAlias n (Just ts)
        Nothing -> noBareApplication n >> pure (ERAlias n Nothing),
    braces $ ERSugar <$> sepByTrailing effRowEntry semisym <*> optional (pipesym *> meta)
  ]

effRowEntry :: Parser EffRowEntry
effRowEntry =
  choice [
    EREEffCons <$> effCons,
    EREEffRow <$> (symbol TEllipsis *> effRow)
  ]

effCons :: Parser EffCons
effCons = (EVar <$> meta) <|> (EffCons <$> eCons)

eCons :: Parser ECons
eCons = do
  n <- qualifiedName
  -- An effect is applied with a hash too: `Loop#[Int]`.  Saying so beats
  -- letting the name through and failing at the bracket.
  noBareApplication n
  ECons n <$> optional typeApps

-- | @module val name : T = expr@: an immutable top-level constant.
constDef :: Parser (Span -> TopLevelStat)
constDef = do
  keyword KWModule
  keyword KWVal
  n <- name
  colonsym
  t <- typ
  symbol TAssign
  e <- Parser.exp
  pure $ \sp -> ConstDef sp n t e Nothing

block :: Parser Block
block = do
  fast <- observing (blockItems [])
  case fast of
    Right b -> pure b
    Left _ -> blockSpeculative
  where
    -- Parse each statement once.  A block ends with an expression, and the
    -- old grammar discovered that by parsing the expression as a statement,
    -- failing on the missing semicolon, backtracking, and parsing it again.
    -- Reusing the parsed expression keeps a block linear; without this every
    -- nested block re-parsed its whole tail and deeply nested `match`/`if`
    -- expressions took exponential time.
    blockItems acc = do
      s <- blockStat
      m <- optional semisym
      case m of
        Just _ -> blockItems (s : acc)
        Nothing -> case s of
          BExp e -> pure (Block (reverse acc) e)
          _ -> fail "expected `;`"

    -- The shape the block rule had before: it still runs when the fast path
    -- rejects an input, so malformed blocks keep their diagnostics.
    blockSpeculative =
      Block <$> many (try $ blockStat <* semisym) <*> Parser.exp

blockStat :: Parser BlockStat
blockStat =
  choice [
    try $ locStat $ BBindDefNode <$> bindDef,
    try $ locStat $ BAssignNode <$> assign,
    locStat $ BExpNode <$> Parser.exp
  ]

bindDef :: Parser BindDef
bindDef = do
  cq <- constantQualifier
  isRec <- isJust <$> optional (keyword KWRec)
  lp <- lambdaParam
  symbol TAssign
  BindDef isRec (Just cq) lp <$> Parser.exp <*> pure False

-- | A record field is not a block binding: a field cannot be recursive, so
--   `rec` is not accepted after its qualifier.  Its qualifier is optional and
--   means @val@ when omitted.  A field without @=@ is shorthand for @name =
--   name@; it is allowed only in a literal and may not carry a type annotation.
recordBindDef :: Bool -> Parser BindDef
recordBindDef allowShorthand = do
  cq <- optional constantQualifier
  paramStart <- currentPos
  lp <- lambdaParam
  rhs <- optional (symbol TAssign *> Parser.exp)
  case rhs of
    Just e -> pure (BindDef False cq lp e False)
    Nothing -> case lp of
      LambdaParam _ (Just _) ->
        fail "a record shorthand field cannot have a type annotation; write `name = value`"
      LambdaParam n Nothing
        | not allowShorthand ->
            fail "record shorthand is only allowed in a record literal, not in an update"
        | otherwise -> do
            sp <- spanUpToHere (spanFromPositions paramStart paramStart)
            pure (BindDef False cq lp (Exp sp (NName n)) True)

lambdaParam :: Parser LambdaParam
lambdaParam = do
  n <- name
  LambdaParam n <$> optional (optional colonsym *> typ)

assign :: Parser Assign
assign = do
  n <- name
  path <- many $ symbol TAt *> name
  symbol TRebind
  Assign n path <$> Parser.exp

letPattern :: Parser LetPattern
--letPattern = choice [LPATom <$> atomLetPattern, LPParam <$> lambdaParam]
letPattern =
      try (keyword KWRec *> (LPRec <$> lambdaParam))
  <|> do
    first <- atom'
    rest <- many $ commasym *> atom'
    pure $ foldr1 pair (first : rest)
  where
    pair l r = LPATom $ ALPPair l r
    atom' = LPATom <$> atomLetPattern <|> LPParam <$> lambdaParam

atomLetPattern :: Parser AtomLetPattern
atomLetPattern = choice [
    try $ ALPNil <$ nil,
    ALPUnderscore <$ symbol TUnderscore,
    ALPParen <$> parens letPattern,
    -- ALPPair <$> letPattern <* commasym <*> letPattern,
    recordLetPattern
  ]

recordLetPattern :: Parser AtomLetPattern
recordLetPattern = sharpBraces $
  ALPRecord <$> sepBy1Trailing atomLetPatternRecordProp semisym

atomLetPatternRecordProp :: Parser AtomLetPatternRecordProp
atomLetPatternRecordProp = do
  cq <- optional constantQualifier
  lp <- lambdaParam
  alp <- optional $ do
    symbol TAssign
    atomLetPattern
  pure $ AtomLetPatternRecordProp cq lp alp

functArg :: Parser FunctArg
functArg = parens $ do
  arg <- optional $
    NamedFunctArg <$> name <* optional colonsym <*> typ
  pure $ fromMaybe NilArg arg

typeApps :: Parser TypeApps
typeApps = TypeApps <$> sharpBrackets (sepByTrailing typeArg semisym)

-- | The type arguments of @with@ are a plain @[...]@: @parse with [Int] s@.
--   An ordinary type application keeps its @#[...]@ spelling.
withTypeApps :: Parser TypeApps
withTypeApps = TypeApps <$> brackets args
  where
    args = sepByTrailing typeArg semisym

typeArg :: Parser TypeArg
typeArg = makeExprParser typeArgAtom table
  where
    table = [
        [InfixR $ TAPair <$ commasym],
        [InfixR $ TAFunct <$ symbol TArrow]
      ]

typeArgAtom :: Parser TypeArg
typeArgAtom =
  choice [
    try $ TAGenericAlias <$> qualifiedName <*> typeApps,
    try $ TACScalar <$> cScalarTyp,
    TAFlat <$> qualifiedName,
    -- `nil` consumes `(` before it discovers that the parentheses are not
    -- empty, so it needs `try`: otherwise `with [(Int, String)]` fails at the
    -- `Int` and the parenthesised type below is never reached.
    try $ TANil <$ nil,
    try $ TAParen <$> parens typeArg,
    TAArray <$> brackets typeArg,
    TAMeta <$> meta,
    TARecord <$> recordTypeArg
  ]

recordTypeArg :: Parser RecordTypeArg
recordTypeArg = sharpBraces $
  RecordTypeArg <$> sepBy1Trailing recordTypeArgProp semisym

recordTypeArgProp :: Parser RecordTypeArgProp
recordTypeArgProp = do
  q <- optional constantQualifier
  n <- name
  _ <- optional colonsym
  RecordTypeArgProp q n <$> typeArg

effApps :: Parser EffApps
effApps = do
  symbol TBraceL
  es <- sepByTrailing effArg semisym
  rs <- fromMaybe [] <$> optional (pipesym *> some effRow)
  symbol TBraceR
  pure $ EffApps es rs

effArg :: Parser EffArg
effArg = choice [EACons <$> effCons, EARow <$> (symbol TEllipsis *> effRow)]

exp :: Parser Exp
exp = annotExp
  -- e <- applyExp
  -- e' <- parsePostfixOps e
  -- e'' <- parseBackticks e'
  -- parseDollar e''
  -- e <- prefixExp >>= parsePostfix
  -- es <- many $ prefixExp >>= parsePostfix
  -- pure $ foldl EApply e es

-- | @e : T@.  The annotation binds loosest of all, so @f x : Int@ is
--   @(f x) : Int@ and @[1, 2, 3] : [Int]@ annotates the array, not an
--   element.  The one exception is the right operand of @$@, which takes the
--   annotation first: @sayn $ [] : [Int]@ is @sayn ([] : [Int])@, because
--   that is the whole reason to write @$@ instead of parentheses.
--
--   The type is a single atom or an arrow, never a bare comma pair:
--   otherwise @(f x : Int, y)@ would annotate @f x@ with the pair type
--   @(Int, y)@ instead of building a pair.  A pair type needs parentheses,
--   @e : (Int, String)@, which is how a reader writes it anyway.
annotExp :: Parser Exp
annotExp = do
  e <- resumeExp
  m <- optional (colonsym *> annotType)
  case m of
    Nothing -> pure e
    Just t -> withSpanFrom (expSpan e) (NAnnot e t)

annotType :: Parser Typ
annotType = do
  from <- typAtom
  m <- optional $ try $ do
    symbol TArrow
    choice [
        try $ do
          row <- arrowEffRow
          TFunct <$> (Funct from <$> annotType <*> pure row),
        TFunct <$> (Funct from <$> annotType <*> pure (ERSugar [] Nothing))
      ]
  pure $ fromMaybe from m

resumeExp :: Parser Exp
resumeExp = try (loc $ NResume <$> (keyword KWResume *> resumeExp)) <|> dollarExp


dollarExp :: Parser Exp
dollarExp = do
  e <- backtickExp
  -- The right operand is parsed by 'annotExp', so `f $ x : T` annotates `x`;
  -- an annotation that follows the whole chain is then attached by the caller.
  m <- optional (symbol TDollar *> (EDollar e <$> annotExp))
  pure $ fromMaybe e m

backtickExp :: Parser Exp
backtickExp = do
  e <- withExp
  rest <- many ((,) <$> infixName <*> withExp)
  pure $ foldl (\acc (op, r) -> EBacktick op acc r) e rest

withExp :: Parser Exp
withExp = do
  e <- applyExp
  parseWithOps e

applyExp :: Parser Exp
applyExp = do
  f <- accessExp
  args <- many accessExp
  pure $ foldl EApply f args

accessExp :: Parser Exp
accessExp = do
  e <- prefixExp
  e' <- parseAccessOps e
  parseWithArgs e'

-- | @e with [T]@ binds tighter than application: @parse with [Int] s@ is
--   @(parse with [Int]) s@, and @loop with [Int] 5@ is @(loop with [Int]) 5@.
--   The type argument belongs to the name, not to the whole application, so
--   the interpreter can pass it where the name is applied.
parseWithArgs :: Exp -> Parser Exp
parseWithArgs e = do
  m <- optional $ keyword KWWith *> do
    (ts, es) <- choice [
        try $ (,) <$> withTypeApps <*> effApps,
        (, EffApps [] []) <$> withTypeApps,
        (TypeApps [], ) <$> effApps
      ]
    withSpanFrom (expSpan e) (NWith e ts es)
  case m of
    Just e' -> parseWithArgs e'
    Nothing -> pure e

parseAccessOps :: Exp -> Parser Exp
parseAccessOps e = do
  m <- optional $ symbol TAt *> name
  case m of
    Just n -> withSpanFrom (expSpan e) (NPropAccess e n) >>= parseAccessOps
    Nothing -> pure e

parseWithOps :: Exp -> Parser Exp
parseWithOps e = do
  m <- optional $ keyword KWWith *> do
    (ts, es) <- choice [
        try $ (,) <$> withTypeApps <*> effApps,
        (, EffApps [] []) <$> withTypeApps,
        (TypeApps [], ) <$> effApps
      ]
    withSpanFrom (expSpan e) (NWith e ts es)
  case m of
    Just e' -> parseWithOps e'
    Nothing -> pure e

-- applyExp :: Parser Exp
-- applyExp = foldl1 EApply <$> some prefixExp
  -- do
  -- f <- simpleTerm
  -- args <- many simpleTerm
  -- pure $ foldl EApply f args

-- Начало выражения
prefixExp :: Parser Exp
prefixExp =
      try ifExp
  <|> try letExp
  <|> try usingExp
  <|> try under
  <|> try matchExp
  <|> try (loc $ NLiteral <$> literal)
  <|> try parensThing
  <|> loc (NName <$> qualifiedName)

-- Постфикс и инфикс операторы
parsePostfix :: Exp -> Parser Exp
parsePostfix e = do
  -- backtick-инфикс
  e' <- parseBackticks e
  -- $-оператор
  e'' <- parseDollar e'
  -- postfixOps: @ и with
  parsePostfixOps e'' <|> pure e''

-- backtick инфикс
parseBackticks :: Exp -> Parser Exp
parseBackticks e = do
  rest <- many $ (,) <$> infixName <*> prefixExp
  pure $ foldl (\acc (op, r) -> EBacktick op acc r) e rest

-- $-инфикс
parseDollar :: Exp -> Parser Exp
parseDollar e = do
  m <- optional (symbol TDollar *> (EDollar e <$> prefixExp))
  case m of
    Just e' -> parseDollar e'
    Nothing -> pure e

-- postfix опкоды: @Name и with
parsePostfixOps :: Exp -> Parser Exp
parsePostfixOps e = do
  f <- optional (postfixOp e)
  case f of
    Just e' -> parsePostfixOps e'
    Nothing -> pure e

postfixOp :: Exp -> Parser Exp
postfixOp e =
      try $ do
        n <- symbol TAt *> name
        withSpanFrom (expSpan e) (NPropAccess e n)
  <|> (keyword KWWith *> do
        (ts, es) <- choice [
            try $ (,) <$> withTypeApps <*> effApps,
            (, EffApps [] []) <$> withTypeApps,
            (TypeApps [], ) <$> effApps
          ]
        withSpanFrom (expSpan e) (NWith e ts es)
      )

-- if-expression
ifExp :: Parser Exp
ifExp = do
  start <- currentPos
  keyword KWIf
  cond <- Parser.exp
  keyword KWThen
  th <- Parser.exp
  keyword KWElse
  e <- Parser.exp
  withSpanFrom (spanFromPositions start start) (NIfThenElse cond th e)

-- let-expression
letExp :: Parser Exp
letExp = do
  start <- currentPos
  keyword KWLet
  lp <- letPattern
  symbol TAssign
  what <- Parser.exp
  keyword KWIn
  e <- Parser.exp
  withSpanFrom (spanFromPositions start start) (NLet lp what e)

-- | @using name = acquire in body@: the release operation of the handle's
--   type runs on every exit from the body.
usingExp :: Parser Exp
usingExp = do
  start <- currentPos
  keyword KWUsing
  n <- name
  symbol TAssign
  what <- Parser.exp
  keyword KWIn
  e <- Parser.exp
  withSpanFrom (spanFromPositions start start) (NUsing n what e)

-- under-expression
under :: Parser Exp
under = do
  start <- currentPos
  let startSpan = spanFromPositions start start
  keyword KWUnder
  ec <- eCons
  keyword KWTo
  b <- block
  keyword KWHandle
  f <- optional $ try handlerClause
  cs <- many $ try handlerClause
  u <- case f of
        Just f' -> do
          nt <- optional $ do
            _ <- pipesym *> keyword KWThen
            n <- name
            t <- symbol TMatchArrow *> block
            pure (n, t)
          case nt of
            Just (n, t) -> pure $ Under ec b (f' : cs) n t
            -- No 'then' clause: the host handler continues with the identity.
            -- That node has no text of its own, so it borrows the span of the
            -- clause it stands for rather than carrying 'noSpan'.
            Nothing -> do
              end <- currentPos
              let sp = spanFromPositions start end
              pure $ Under ec b (f' : cs) "." (Block [] $ Exp sp (NName "."))
        Nothing -> do
          n <- pipesym *> keyword KWThen *> name
          t <- symbol TMatchArrow *> block
          pure $ Under ec b cs n t
  withSpanFrom startSpan (NUnder u)

parensThing :: Parser Exp
parensThing = do
  start <- currentPos
  symbol TParenL
  -- Parse the contents once.  Trying a tuple first used to parse the first
  -- expression, discover the missing comma, and parse the same expression
  -- again as a block, which doubled every parenthesised level.  A block that
  -- is just an expression is also the first element of a tuple, so the comma
  -- decides which shape to build.
  b <- block
  e <- case b of
    Block [] first -> do
      m <- optional commasym
      case m of
        Nothing -> pure (EParen b)
        Just _ -> do
          second <- Parser.exp
          rest <- many (try $ commasym *> Parser.exp)
          _ <- optional commasym
          pure (foldr1 EPair (first : second : rest))
    _ -> pure (EParen b)
  symbol TParenR
  -- The whole parenthesised region is the node's position: a zero-width
  -- point at the opening bracket would shorten every application written
  -- with parentheses, and a diagnostic about that application would name
  -- the callee and the bracket instead of the call.
  end <- spanUpToHere (spanFromPositions start start)
  pure $ e {expSpan = mergeSpan end (expSpan e)}

-- blockInParens :: Parser Exp
-- blockInParens =
--   try (EParen . Block [] <$> (Parser.exp <* lookAhead semisym))
--   <|> try (do
--     sts <- some $ blockStat <* semisym
--     EParen . Block sts <$> Parser.exp)

expNoComma :: Parser Exp
expNoComma = do
  e <- prefixExp >>= parsePostfix
  es <- many $ try $ notFollowedBy (commasym <|> symbol TParenR) *> (prefixExp >>= parsePostfix)
  pure $ foldl EApply e es

tupleOrExp :: Parser Exp
-- tupleOrExp = do
--   first <- expNoComma
--   cs <- optional commasym
--   case cs of
--     Nothing -> pure first
--     Just _ -> do
--       rest <- try $ sepBy1 expNoComma commasym <* optional commasym
--       pure $ foldr1 EPair (first:rest)
tupleOrExp = do
  first <- expNoComma
  rest <- many (commasym *> expNoComma)
  pure $ case rest of
    [] -> first
    xs -> foldr1 EPair (first:xs)

handlerClause :: Parser HandlerClause
handlerClause = do
  pipesym
  n <- qualifiedName
  args <- many name
  symbol TMatchArrow
  HandlerClause n args <$> block

-- | @p { sep p } [ sep ]@: a separated list whose last separator may be left
--   without an element after it.  The separator and the next element are tried
--   together, so a failed element backtracks to before its separator and the
--   optional one consumes exactly that trailing separator.
sepByTrailing :: Parser a -> Parser () -> Parser [a]
sepByTrailing p sep = do
  first <- optional p
  case first of
    Nothing -> pure []
    Just x -> (x :) <$> rest
  where
    rest = do
      xs <- many (try (sep *> p))
      _ <- optional sep
      pure xs

-- | 'sepByTrailing' with at least one element.
sepBy1Trailing :: Parser a -> Parser () -> Parser [a]
sepBy1Trailing p sep = do
  x <- p
  xs <- many (try (sep *> p))
  _ <- optional sep
  pure (x : xs)

literal :: Parser Literal
literal = choice [
    LAtom <$> atom,
    LArray <$> array,
    LLambda <$> lambda,
    LRecord <$> record
  ]

atom :: Parser Atom
atom = choice [
    AString <$> stringLiteral,
    ANumber <$> number,
    ANil <$ nil,
    ABoolean <$> bool
  ]

number :: Parser Number
number = try (NFloat <$> floatLiteral) <|> NInt <$> intLiteral

array :: Parser ArrayLiteral
array = brackets $ do
  first <- optional (try arrayEntry)
  case first of
    Nothing -> pure (ArrayLiteral [])
    Just entry@(AESpread _) -> ArrayLiteral <$> moreEntries [entry]
    Just entry@(AEExp e1) -> do
      comp <- optional $ try $ do
        gens <- some arrayGenerator
        pure (ArrayComprehension e1 gens)
      case comp of
        Just c -> pure c
        Nothing -> do
          range <- optional $ try $ do
            commasym
            step <- Parser.exp
            semisym
            bound <- Parser.exp
            pure (ArrayRange e1 step bound)
          case range of
            Just r -> pure r
            Nothing -> ArrayLiteral <$> moreEntries [entry]
  where
    moreEntries acc = do
      m <- optional (try commasym)
      case m of
        Nothing -> pure (reverse acc)
        Just _ -> do
          end <- optional (lookAhead (symbol TSquareR))
          case end of
            Just _ -> pure (reverse acc)
            Nothing -> do
              e <- arrayEntry
              moreEntries (e : acc)

arrayEntry :: Parser ArrayEntry
arrayEntry =
  try (AESpread <$> (symbol TEllipsis *> Parser.exp))
    <|> (AEExp <$> Parser.exp)

-- | One generator of an array comprehension: @| pattern in source [if guard]@.
--   The guard belongs to the nearest generator and sees its pattern and every
--   earlier generator's pattern.
arrayGenerator :: Parser ArrayGenerator
arrayGenerator = do
  pipesym
  pat <- letPattern
  keyword KWIn
  src <- Parser.exp
  guard <- optional (try (keyword KWIf *> Parser.exp))
  pure (ArrayGenerator pat src guard)

lambda :: Parser LambdaLiteral
lambda = do
  symbol TBraceL
  ts <- optional typeParams
  es <- optional effParams
  lh <- optional $ try lambdaHead
  b <- block
  symbol TBraceR
  pure $ LambdaLiteral ts es lh b

lambdaHead :: Parser LambdaHead
lambdaHead = do
  lookAhead lambdaHeadStart
  ps <- lambdaParams
  out <- optional $ colonsym *> typ
  symbol TAssign
  pure $ LambdaHead ps out
  where
    lambdaHeadStart :: Parser ()
    lambdaHeadStart = pure ()

lambdaParams :: Parser [LambdaParam]
lambdaParams =
  choice [
    some $ choice [
      -- `parens lambdaParam` consumes `(` before it knows whether the group
      -- holds a parameter; without `try`, `()` never reaches `nil`, and
      -- `(a; b)` never reaches the multi-parameter branch below.
      try (parens lambdaParam),
      -- `nil` also starts with `(`; without `try`, `(a; b)` would fail here
      -- after consuming the paren and never reach the multi-parameter branch.
      try (nil $> LambdaParam "_" Nothing),
      (`LambdaParam` Nothing) <$> name
    ],
    parens $ sepBy1 lambdaParam semisym
  ]

record :: Parser RecordLiteral
record = sharpBraces $ do
  base <- optional (try (Parser.exp <* pipesym))
  props <- sepBy1Trailing (recordBindDef (isNothing base)) semisym
  pure (RecordLiteral base props)