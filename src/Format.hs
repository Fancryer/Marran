{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The canonical layout of a source file: @marran fmt@.
--
--   The formatter reads a file twice.  The parser supplies the structure —
--   which tokens form a group, where a construct begins and ends — and the
--   lexer supplies the text of every token and of every comment.  Nothing is
--   printed from a parsed value: a literal is copied from the source by the
--   span of its first token, so @0x20@ stays hexadecimal and @'\\t'@ keeps its
--   escape.  A comment, which the parser skips, is re-attached at the gap
--   between the tokens that surround it.
--
--   Every renderer consumes the tokens of its node in source order and
--   asserts that the next token really is the one it means to print, so the
--   sequence of tokens in the output is the sequence of tokens in the input
--   (D24).  The layout is a small document algebra ('Doc'): a construct that
--   fits is one line, and one that does not breaks at the places its rule
--   names, with every position given as an absolute column ('At').
module Format (
    formatText
  , formatSource
  , canonicalWidth
  ) where

import Control.Monad (forM, unless, when)
import Control.Monad.State.Strict (StateT (..), get, gets, modify', runStateT)
import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Text.Megaparsec.Pos (SourcePos, sourceColumn, sourceLine, unPos)

import Ast
import Lexer (Keyword (..), LToken (..), Token (TParenL, TParenR, TBraceL, TBraceR,
  TSquareL, TSquareR, TSharpBraceL, TSharpSquareL, TSharp, TAssign, TRebind,
  TPipe, TSemi, TComma, TColon, TColonColon, TAt, TDollar, TEllipsis, TArrow,
  TStartsArrow, TEndsArrow, TRevArrow, TMatchArrow, THRPArrow, TUnderscore,
  TKW, TName, TInfixName, TTVar, TInt, TFloat, THexInt, THexFloat, TString))
import Module
import Parser (ParseErrorInfo (..), chunk, parseFromTextInfo, parseTokensNamed)
import Span (Span (..), noSpan)

-- | The canonical width (D1).
canonicalWidth :: Int
canonicalWidth = 90

-- | The canonical form of a file.  'Left' is the failure the parser reports,
--   which the caller prints the way @check@ prints it.
formatText :: FilePath -> Text -> Either ParseErrorInfo Text
formatText path src = do
  parsed <- parseFromTextInfo path chunk src
  toks <- case parseTokensNamed path src of
    Left message -> Left (internalFailure message)
    Right ts -> Right ts
  let env = buildEnv src toks (scanComments src)
      st0 = St {stEnv = env, stIx = 0, stCIx = 0, stLastLine = 0}
  (doc, st1) <- either (Left . internalFailure) Right (runStateT (docModule parsed) st0)
  let rest = finishComments st1
  pure $ finish (renderDoc canonicalWidth (doc <> rest))

-- | The canonical form of a text, without a file name.
formatSource :: Text -> Either ParseErrorInfo Text
formatSource = formatText "<format>"

-- | A failure that is a bug in this module rather than in the file.  It is
--   still a parse failure, so a caller has one type to handle.
internalFailure :: String -> ParseErrorInfo
internalFailure message =
  ParseErrorInfo {peMessage = T.pack message, peSpan = noSpan, peNotes = []}

-- ---------------------------------------------------------------------------
-- The document algebra
-- ---------------------------------------------------------------------------

-- | A document is text plus the places where a line may break.
data Doc
  = Empty
  | Txt Text
  | Cat Doc Doc
    -- | Set the indentation of the following lines, absolutely.
  | At Int Doc
    -- | Set the indentation of the following lines to the indentation of the
    --   line this document starts on (the "base" of the construct, D4).
  | Base Doc
    -- | Increase the indentation of the following lines by a fixed amount.
  | Nest Int Doc
    -- | A hard break: @n@ newlines, then the indentation of the context.
  | Nl Int
    -- | A space when the enclosing group is one line, a newline otherwise.
  | Soft
    -- | Nothing when the enclosing group is one line, a newline otherwise.
  | SoftZero
    -- | An expression gap: a space while the rest of the line fits, a newline
    --   otherwise.  The author's breaks are 'Nl'; this is the gap the author
    --   kept on one line (D26).
  | SoftFill
    -- | Render the document expanded, whatever the enclosing group decided.
  | Force Doc
    -- | One line when it fits, the expanded form otherwise.
  | Group Doc

instance Semigroup Doc where
  (<>) = Cat

instance Monoid Doc where
  mempty = Empty

txt :: Text -> Doc
txt = Txt

-- | The one-line width of a document, or 'Nothing' when it cannot be one
--   line.
flatWidth :: Doc -> Maybe Int
flatWidth = \case
  Empty -> Just 0
  Txt t -> Just (T.length t)
  Cat a b -> (+) <$> flatWidth a <*> flatWidth b
  At _ x -> flatWidth x
  Base x -> flatWidth x
  Nest _ x -> flatWidth x
  Force _ -> Nothing
  Nl _ -> Nothing
  Soft -> Just 1
  SoftZero -> Just 0
  SoftFill -> Just 1
  Group x -> flatWidth x

-- | Does the document contain a break that cannot be removed?
hasHard :: Doc -> Bool
hasHard = \case
  Empty -> False
  Txt _ -> False
  Soft -> False
  SoftZero -> False
  SoftFill -> False
  Nl _ -> True
  Force _ -> True
  Cat a b -> hasHard a || hasHard b
  At _ x -> hasHard x
  Base x -> hasHard x
  Nest _ x -> hasHard x
  Group x -> hasHard x

-- | A construct whose expanded form is the rule: it is one line only when it
--   really is one line.
strictGroup :: Doc -> Doc
strictGroup d
  | hasHard d = Force d
  | otherwise = Group d

data Mode = Flat | Break
  deriving (Eq)

-- | Render a document to text.  No line carries trailing whitespace: the
--   indentation of a line is written together with its first text, and a
--   blank line has no text at all.
renderDoc :: Int -> Doc -> Text
renderDoc width doc = go 0 0 [(0, Break, doc)]
  where
    go :: Int -> Int -> [(Int, Mode, Doc)] -> Text
    go _ _ [] = T.empty
    go col lbase0 ((ind, mode, d) : rest) =
      let lbase = if col == 0 then ind else lbase0
          startCol = if col == 0 then ind else col
      in case d of
      Empty -> go col lbase rest
      Cat a b -> go col lbase ((ind, mode, a) : (ind, mode, b) : rest)
      At n x -> go col lbase ((n, mode, x) : rest)
      Base x -> go col lbase ((lbase, mode, x) : rest)
      Nest k x -> go col lbase ((ind + k, mode, x) : rest)
      Force x -> go col lbase ((ind, Break, x) : rest)
      Nl n -> T.replicate n "\n" <> go 0 0 rest
      Soft -> case mode of
        Flat -> T.singleton ' ' <> go (col + 1) lbase rest
        Break -> T.singleton '\n' <> go 0 0 rest
      SoftZero -> case mode of
        Flat -> go col lbase rest
        Break -> T.singleton '\n' <> go 0 0 rest
      SoftFill -> case mode of
        Flat -> T.singleton ' ' <> go (col + 1) lbase rest
        Break
          | fits width (width - col - 1) rest ->
              T.singleton ' ' <> go (col + 1) lbase rest
          | otherwise -> T.singleton '\n' <> go 0 0 rest
      Group x
        | hasHard x -> go col lbase ((ind, Break, x) : rest)
        | mode == Flat -> go col lbase ((ind, Flat, x) : rest)
        | fits width (width - startCol) ((ind, Flat, x) : rest) ->
            go col lbase ((ind, Flat, x) : rest)
        | otherwise -> go col lbase ((ind, Break, x) : rest)
      Txt t
        | T.null t -> go col lbase rest
        | col == 0 && ind > 0 ->
            T.replicate ind " " <> t <> go (ind + T.length t) lbase rest
        | otherwise -> t <> go (col + T.length t) lbase rest

-- | Does the rest of the line fit in the remaining width?  The scan stops at
--   the first break, which is what "this group fits on the line" means.
fits :: Int -> Int -> [(Int, Mode, Doc)] -> Bool
fits _ avail _ | avail < 0 = False
fits _ _ [] = True
fits width avail ((ind, mode, d) : rest) = case d of
  Empty -> fits width avail rest
  Cat a b -> fits width avail ((ind, mode, a) : (ind, mode, b) : rest)
  At n x -> fits width avail ((n, mode, x) : rest)
  Base x -> fits width avail ((ind, mode, x) : rest)
  Nest k x -> fits width avail ((ind + k, mode, x) : rest)
  Force _ -> True
  Nl _ -> True
  Soft -> case mode of
    Flat -> fits width (avail - 1) rest
    Break -> True
  SoftZero -> case mode of
    Flat -> fits width avail rest
    Break -> True
  SoftFill -> case mode of
    Flat -> fits width (avail - 1) rest
    Break -> True
  Group x
    | hasHard x -> fits width avail ((ind, Break, x) : rest)
    | otherwise -> fits width avail ((ind, Flat, x) : rest)
  Txt t -> case rest of
    [] | avail - T.length t < 0 -> False
    _ -> fits width (avail - T.length t) rest

-- | The lines of the output: no trailing whitespace, no leading or trailing
--   blank line, no final newline (D28).
finish :: Text -> Text
finish rendered =
  let ls = map (T.dropWhileEnd isSpace) (T.splitOn "\n" rendered)
      noTrailing = reverse (dropWhile T.null (reverse ls))
  in T.intercalate "\n" noTrailing

-- ---------------------------------------------------------------------------
-- The source: tokens, comments, gaps
-- ---------------------------------------------------------------------------

-- | A comment, with the offsets of its text and the lines it spans.
data Cm = Cm
  { cmStart :: !Int
  , cmEnd :: !Int
  , cmLine :: !Int
  , cmEndLine :: !Int
  , cmText :: Text
  }

data Env = Env
  { envSrc :: Text
  , envText :: V.Vector Text
  , envKind :: V.Vector Token
  , envOff :: V.Vector Int
  , envLine :: V.Vector Int
  , envCmts :: V.Vector Cm
  , envFirst :: V.Vector Int
    -- | The line on which the last token ends, for the token that starts on
    --   the given line.
  , envLast :: V.Vector Int
  }

data St = St
  { stEnv :: Env
  , stIx :: !Int
    -- | The index of the first comment that has not been printed.
  , stCIx :: !Int
    -- | The line on which the output's last line of content ended.
  , stLastLine :: !Int
  }

type R = StateT St (Either String)

envR :: R Env
envR = gets stEnv

-- | Scan the two comment forms of the language, skipping a string literal so
--   that @'a //| b'@ is not read as a comment.
scanComments :: Text -> [Cm]
scanComments src = go 0 1 (T.unpack src)
  where
    go _ _ [] = []
    go off line ('\'' : rest) =
      let (delta, line', rest') = skipString 1 line rest
      in go (off + delta) line' rest'
    go off line ('/' : '/' : '|' : rest) =
      let (body, rest') = break (== '\n') rest
          text = "//|" ++ body
      in Cm off (off + length text) line line (T.pack text)
           : go (off + length text) line rest'
    go off line ('/' : '|' : rest) =
      let (inner, after) = breakOnClose rest
          (text, rest') = case after of
            Nothing -> ("/|" ++ inner, [])
            Just rest'' -> ("/|" ++ inner ++ "|\\", rest'')
          endLine = line + countNl text
      in Cm off (off + length text) line endLine (T.pack text)
           : go (off + length text) endLine rest'
    go off line ('\n' : rest) = go (off + 1) (line + 1) rest
    go off line (_ : rest) = go (off + 1) line rest

    countNl = length . filter (== '\n')

    -- The text after the closing @|\\@, or Nothing when the comment never
    -- closes.
    breakOnClose t = case t of
      ('|' : '\\' : more) -> ([], Just more)
      (c : more) ->
        let (inner, after) = breakOnClose more
        in (c : inner, after)
      [] -> ([], Nothing)

    skipString delta line t = case t of
      [] -> (delta, line, [])
      ('\\' : rest) -> case rest of
        [] -> (delta + 2, line, [])
        (_ : rest') -> skipString (delta + 2) line rest'
      ('\'' : rest) -> (delta + 1, line, rest)
      ('\n' : rest) -> skipString (delta + 1) (line + 1) rest
      (_ : rest) -> skipString (delta + 1) line rest

buildEnv :: Text -> [LToken] -> [Cm] -> Env
buildEnv src toks cmts =
  Env
    { envSrc = src
    , envText = V.fromList texts
    , envKind = V.fromList (map ltToken toks)
    , envOff = V.fromList offs
    , envLine = V.fromList lns
    , envCmts = V.fromList cmts
    , envFirst = V.fromList lns
    , envLast = V.fromList (zipWith (\l t -> l + T.count "\n" t) lns texts)
    }
  where
    offs = map (offsetOf . ltPos) toks
    lns = map (unPos . sourceLine . ltPos) toks
    ends = drop 1 offs <> [T.length src]
    commentStarts = map cmStart cmts
    texts = zipWith tokenText offs ends

    offsetOf p = offsetIn src (unPos (sourceLine p)) (unPos (sourceColumn p))

    -- The text of a token is the source from its start to the first of the
    -- next token, the next comment, or the end of the file, with the
    -- whitespace between trimmed away.
    tokenText start limit =
      let stop = case dropWhile (< start) commentStarts of
            (o : _) | o < limit -> o
            _ -> limit
          raw = T.take (stop - start) (T.drop start src)
      in T.dropWhileEnd isSpace raw

-- | Turn a source position into an offset.
offsetIn :: Text -> Int -> Int -> Int
offsetIn src line col =
  let ls = T.splitOn "\n" src
      prefix = if line <= length ls then take (line - 1) ls else ls
  in sum (map (\l -> T.length l + 1) prefix) + col - 1

-- | The token kind that comes next, without consuming it.
peekKind :: R (Maybe Token)
peekKind = do
  st <- get
  let env = stEnv st
  pure $ if stIx st >= V.length (envKind env)
    then Nothing
    else Just (envKind env V.! stIx st)

-- | The source offset of the token that comes next.
peekOffset :: R (Maybe Int)
peekOffset = do
  st <- get
  let env = stEnv st
  pure $ if stIx st >= V.length (envOff env)
    then Nothing
    else Just (envOff env V.! stIx st)

-- | The line on which the next token starts.
peekLine :: R Int
peekLine = do
  st <- get
  let env = stEnv st
  pure $ if stIx st >= V.length (envLine env) then 0 else envLine env V.! stIx st

-- | Print the next token, whatever it is.
takeTok :: R Text
takeTok = do
  st <- get
  let env = stEnv st
  if stIx st >= V.length (envText env)
    then liftLeft "the file ends before its syntax does"
    else do
      let t = envText env V.! stIx st
          lastLine = envLast env V.! stIx st
      modify' (\s -> s {stIx = stIx s + 1, stLastLine = lastLine})
      pure t

liftLeft :: String -> R a
liftLeft = StateT . const . Left

-- | Print the next token, and fail if it is not of the expected kind.
takeKind :: Token -> R Text
takeKind k = do
  m <- peekKind
  case m of
    Just k' | k' == k -> takeTok
    Just k' -> liftLeft ("expected " <> show k <> ", found " <> show k')
    Nothing -> liftLeft ("expected " <> show k <> ", found the end of the file")

-- ---------------------------------------------------------------------------
-- Slots: comments, blank lines and the author's breaks
-- ---------------------------------------------------------------------------

-- | The separator before the next token, with the comments that stand between
--   the previous token and it.  @keep@ says whether a single line break the
--   author wrote is a break in the output (an expression) or only a place a
--   re-flowed construct may break; @flatSep@ is what stands there otherwise.
--   A blank line and a comment are barriers either way (D17, D18, §9.1).
slot :: Bool -> Doc -> R Doc
slot keep flatSep = do
  st <- get
  let env = stEnv st
  if stIx st >= V.length (envOff env)
    then pure Empty
    else do
      let off = envOff env V.! stIx st
          line = envLine env V.! stIx st
      (pre, prevLine) <- drainComments off
      let n = line - prevLine
      pure $ if n >= 2 || (n >= 1 && keep) || not (docNull pre)
        then pre <> Nl (max 1 n)
        else pre <> flatSep

-- | 'slot' that also reports whether a comment stood in the gap.  A comment
--   is a barrier: the construct cannot be one line any more.
slotB :: Bool -> Doc -> R (Doc, Bool, Int)
slotB keep flatSep = do
  st <- get
  let env = stEnv st
  if stIx st >= V.length (envOff env)
    then pure (Empty, False, 0)
    else do
      let off = envOff env V.! stIx st
          line = envLine env V.! stIx st
      (pre, prevLine) <- drainComments off
      let n = line - prevLine
          commented = not (docNull pre)
      let sep
            | n >= 2 || (n >= 1 && keep) || commented = pre <> Nl (max 1 n)
            | otherwise = pre <> flatSep
      pure (sep, commented, n)

-- | The separator inside a delimited group: the author's own line breaks do
--   not decide anything there, but a comment still forces a break.
slotC :: Doc -> R (Doc, Bool)
slotC flatSep = do
  st <- get
  let env = stEnv st
  if stIx st >= V.length (envOff env)
    then pure (Empty, False)
    else do
      let off = envOff env V.! stIx st
          line = envLine env V.! stIx st
      (pre, prevLine) <- drainComments off
      let n = line - prevLine
          commented = not (docNull pre)
      let sep = if commented then pre <> Nl (max 1 n) else pre <> flatSep
      pure (sep, commented)

docNull :: Doc -> Bool
docNull = \case
  Empty -> True
  Cat a b -> docNull a && docNull b
  _ -> False

-- | 'slot' before a child whose document is built after it.
slotDoc :: Bool -> Doc -> R Doc -> R Doc
slotDoc keep flatSep act = do
  pre <- slot keep flatSep
  d <- act
  pure (pre <> d)

-- | Print the comments that come before an offset, and report the line the
--   last of them ended on.  A comment that trails code stays where it was
--   appended; every other comment stands on its own line (D17).
drainComments :: Int -> R (Doc, Int)
drainComments = drain
  where
    drain off = go Empty
      where
        go :: Doc -> R (Doc, Int)
        go acc = do
          st <- get
          let env = stEnv st
          if stCIx st >= V.length (envCmts env)
            then pure (acc, stLastLine st)
            else do
              let c = envCmts env V.! stCIx st
              if cmStart c >= off
                then pure (acc, stLastLine st)
                else do
                  let prev = stLastLine st
                      d
                        | prev == 0 = txt (cmText c)
                        | cmLine c == prev = txt " " <> txt (cmText c)
                        | otherwise = Nl (max 1 (cmLine c - prev)) <> txt (cmText c)
                  modify' (\s -> s {stCIx = stCIx s + 1, stLastLine = cmEndLine c})
                  go (acc <> d)

-- | The comments left after the last token of the file, if any.
finishComments :: St -> Doc
finishComments st =
  let env = stEnv st
      cs = [envCmts env V.! i | i <- [stCIx st .. V.length (envCmts env) - 1]]
      go prev acc = \case
        [] -> acc
        (c : rest) ->
          let d
                | prev == 0 = txt (cmText c)
                | cmLine c == prev = txt " " <> txt (cmText c)
                | otherwise = Nl (cmLine c - prev) <> At (cmColumn env c) (txt (cmText c))
          in go (cmEndLine c) (acc <> d) rest
  in go (stLastLine st) Empty cs

-- | The column a comment starts at, counted from the last line break.
cmColumn :: Env -> Cm -> Int
cmColumn env c = go 0 (cmStart c - 1)
  where
    go n i
      | i < 0 = n
      | otherwise = case T.index (envSrc env) i of
          '\n' -> n
          _ -> go (n + 1) (i - 1)

-- ---------------------------------------------------------------------------
-- Small pieces of syntax
-- ---------------------------------------------------------------------------

-- | The next token, whatever it is, copied from the source.
atomTok :: R Doc
atomTok = txt <$> takeTok

-- | An optional @:@ between a name and its type.  The source writes both
--   @(val v : a)@ and @(val value a)@, and the parser accepts both, so the
--   spelling is read from the tokens.
optionalColon :: R Doc
optionalColon = do
  k <- peekKind
  if k == Just TColon
    then takeKind TColon *> pure (txt " : ")
    else pure (txt " ")

-- | A qualified name: @M::x@ is three tokens and no spaces.
docName :: Text -> R Doc
docName n = case T.splitOn "::" n of
  [_] -> atomTok
  parts -> go parts
  where
    go [x] = atomTok
    go (x : rest) = do
      a <- atomTok
      sep <- takeKind TColonColon
      b <- go rest
      pure (a <> txt sep <> b)

-- | The keyword of a constant qualifier.
docQual :: R Doc
docQual = atomTok

-- | Elements separated by a space that may become a line break.
spaced :: [Doc] -> Doc
spaced = \case
  [] -> Empty
  [x] -> x
  (x : xs) -> x <> Soft <> spaced xs

-- | Elements separated by a token that stands between them: @a; b; c@.
sepList :: Token -> [R Doc] -> R Doc
sepList _ [] = pure Empty
sepList _ [m] = m
sepList k (m : ms) = do
  d <- m
  t <- takeKind k
  rest <- sepList k ms
  pure (d <> txt t <> Soft <> rest)

-- | Names that the grammar separates with spaces rather than a symbol.
sepListSoft :: [R Doc] -> R Doc
sepListSoft [] = pure Empty
sepListSoft [m] = m
sepListSoft (m : ms) = do
  d <- m
  rest <- sepListSoft ms
  pure (d <> Soft <> rest)

semiList :: [R Doc] -> R Doc
semiList = sepList TSemi

commaList :: [R Doc] -> R Doc
commaList = sepList TComma

-- | @open@ at the end of the line, one element per line at @+2@, @close@ at
--   the indent of the construct (D6).  A trailing separator that the parser
--   dropped is written back, so the tokens of the file are the tokens of the
--   output (D24).
enclosed :: Token -> Token -> Token -> [R Doc] -> R Doc
enclosed sep open close items = do
  o <- takeKind open
  body <- sepList sep items
  trail <- optSep sep
  c <- takeKind close
  pure $ Group $ Base (txt o <> Nest 2 (SoftZero <> body <> trail) <> SoftZero <> txt c)

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | A type.  Continuation lines sit two columns past the line on which the
--   construct begins, and a bracketed group closes at that column (D6, §5.12).
docTyp :: Typ -> R Doc
docTyp = \case
  TFlat _ -> atomTok
  TVar _ -> atomTok
  TNil -> tnil
  TArray t -> enclosed TSemi TSquareL TSquareR [docTyp t]
  TRecord rt -> docRecordTyp rt
  TParen t -> docParenTyp t
  TPair l r -> Group <$> commaList [docTyp l, docTyp r]
  TFunct (Funct i o r) -> do
    a <- docTyp i
    arr <- takeKind TArrow
    rowD <- if isNoEffRow r then pure Empty else (<> txt " ") <$> docEffRow r
    b <- docTyp o
    pure $ Group $ a <> Nest 2 (Soft <> txt arr <> txt " " <> rowD <> b)
  TPending t r -> do
    a <- docTyp t
    at <- takeKind TAt
    row <- docEffRow r
    pure (a <> txt at <> row)
  TForall ts es t -> do
    kw <- takeTok
    tps <- docTypeParams ts
    eps <- docEffParams es
    arr <- takeKind THRPArrow
    body <- docTyp t
    pure $ Group $ txt kw <> txt " " <> tps <> eps <> txt " " <> txt arr <> Soft <> body
  TGenericAlias _ tas -> do
    a <- atomTok
    apps <- docTypeApps tas
    pure (a <> apps)

isNoEffRow :: EffRow -> Bool
isNoEffRow (ERSugar [] Nothing) = True
isNoEffRow _ = False

tnil :: R Doc
tnil = do
  o <- takeKind TParenL
  c <- takeKind TParenR
  pure (txt o <> txt c)

-- | @(T)@ and @(T, U)@: a tuple puts its content one column past the open
--   paren and closes the paren at the paren's column; a single type keeps the
--   closing paren on its last line (D5, §5.12).
docParenTyp :: Typ -> R Doc
docParenTyp t = case flattenPair t of
  Just ts -> do
    o <- takeKind TParenL
    parts <- commaList (map docTyp ts)
    c <- takeKind TParenR
    pure $ Group $ txt o <> Nest 1 parts <> SoftZero <> txt c
  Nothing -> do
    o <- takeKind TParenL
    inner <- docTyp t
    c <- takeKind TParenR
    pure (txt o <> inner <> txt c)

flattenPair :: Typ -> Maybe [Typ]
flattenPair = \case
  TPair l r -> (l :) <$> flattenPair r
  _ -> Nothing

docRecordTyp :: RecordTyp -> R Doc
docRecordTyp (RecordTyp ps) =
  enclosed TSemi TSharpBraceL TBraceR (map docRecordTProp ps)

docRecordTProp :: RecordTypProp -> R Doc
docRecordTProp (RecordTypProp _ _ ty) = do
  q <- docQual
  nm <- atomTok
  sep <- optionalColon
  t <- docTyp ty
  pure (q <> txt " " <> nm <> sep <> t)

docTypeApps :: TypeApps -> R Doc
docTypeApps (TypeApps tas) = case tas of
  [] -> pure Empty
  _ -> enclosed TSemi TSharpSquareL TSquareR (map docTypeArg tas)

docTypeArg :: TypeArg -> R Doc
docTypeArg = \case
  TAFlat _ -> atomTok
  TAMeta _ -> atomTok
  TANil -> tnil
  TAArray t -> enclosed TSemi TSquareL TSquareR [docTypeArg t]
  TAParen t -> do
    o <- takeKind TParenL
    inner <- docTypeArg t
    c <- takeKind TParenR
    pure (txt o <> inner <> txt c)
  TAPair l r -> Group <$> commaList [docTypeArg l, docTypeArg r]
  TAFunct i o -> do
    a <- docTypeArg i
    arr <- takeKind TArrow
    b <- docTypeArg o
    pure $ Group $ a <> Nest 2 (Soft <> txt arr <> txt " " <> b)
  TARecord (RecordTypeArg ps) ->
    enclosed TSemi TSharpBraceL TBraceR (map docRecordTArgProp ps)
  TAGenericAlias _ tas -> do
    a <- atomTok
    apps <- docTypeApps tas
    pure (a <> apps)

docRecordTArgProp :: RecordTypeArgProp -> R Doc
docRecordTArgProp (RecordTypeArgProp _ _ ty) = do
  q <- docQual
  nm <- atomTok
  sep <- optionalColon
  t <- docTypeArg ty
  pure (q <> txt " " <> nm <> sep <> t)

-- | @[T U]@: a parameter list, one space past the name it belongs to (D27).
docTypeParams :: TypeParams -> R Doc
docTypeParams (TypeParams ts) = case ts of
  [] -> pure Empty
  _ -> do
    o <- takeKind TSquareL
    body <- sepListSoft (map (const atomTok) ts)
    c <- takeKind TSquareR
    pure $ Group $ txt o <> Nest 2 (SoftZero <> body) <> SoftZero <> txt c

-- | @{E | R}@: the effect parameters of a declaration.
docEffParams :: EffParams -> R Doc
docEffParams (EffParams es rs) = case (es, rs) of
  ([], []) -> pure Empty
  _ -> do
    o <- takeKind TBraceL
    ens <- mapM (const atomTok) es
    pipe <- if null rs
      then pure Empty
      else do
        p <- takeKind TPipe
        rns <- mapM (const atomTok) rs
        pure ((if null es then Empty else txt " ") <> txt p <> txt " " <> spaced rns)
    c <- takeKind TBraceR
    pure (txt o <> spaced ens <> pipe <> txt c)

docEffRow :: EffRow -> R Doc
docEffRow = \case
  ERVar _ -> atomTok
  ERAlias _ Nothing -> atomTok
  ERAlias _ (Just apps) -> do
    a <- atomTok
    as <- docTypeApps apps
    pure (a <> as)
  ERSugar entries tailName -> do
    o <- takeKind TBraceL
    body <- semiList (map docEffRowEntry entries)
    pipe <- case tailName of
      Nothing -> pure Empty
      Just _ -> do
        p <- takeKind TPipe
        t <- atomTok
        pure ((if null entries then SoftZero else Soft) <> txt p <> txt " " <> t)
    c <- takeKind TBraceR
    pure $ Group $ Base (txt o <> Nest 2 (SoftZero <> body <> pipe) <> SoftZero <> txt c)

docEffRowEntry :: EffRowEntry -> R Doc
docEffRowEntry = \case
  EREEffCons c -> docEffCons c
  EREEffRow r -> do
    e <- takeKind TEllipsis
    row <- docEffRow r
    pure (txt e <> txt " " <> row)

docEffCons :: EffCons -> R Doc
docEffCons = \case
  EVar _ -> atomTok
  EffCons (ECons _ apps) -> do
    a <- atomTok
    case apps of
      Nothing -> pure a
      Just tas -> do
        as <- docTypeApps tas
        pure (a <> as)
-- | The width of the first line of a document: what must fit before a break
--   that is already there can happen.
headWidth :: Doc -> Int
headWidth = \case
  Empty -> 0
  Txt t -> T.length t
  Cat a b -> headWidth a + headWidth b
  At _ x -> headWidth x
  Base x -> headWidth x
  Nest _ x -> headWidth x
  Force _ -> 0
  Nl _ -> 0
  Soft -> 1
  SoftZero -> 0
  SoftFill -> 1
  Group x -> headWidth x

-- | A binding's value: on the line that introduces it when its first line
--   fits there, otherwise on the next line two columns in (§5.10).
placeValue :: Doc -> Doc -> Doc
placeValue prefix vd
  | headWidth prefix + 1 + headWidth vd <= canonicalWidth = prefix <> txt " " <> vd
  | otherwise = prefix <> Nest 2 (Nl 1 <> vd)

-- | 'placeValue' for a binding: a break the author wrote after @=@ is kept
--   (D26); otherwise the value stays on the @=@ line while its first line
--   fits there, and starts at @base+2@ when it does not (§5.10).
placeValueAt :: Bool -> Exp -> Doc -> Doc -> Doc -> Doc
placeValueAt hard e gap prefix vd
  | hard = prefix <> Nest 2 (gap <> vd)
  | bracketHeaded e = prefix <> txt " " <> vd
  | otherwise = prefix <> Nest 2 (SoftFill <> vd)

-- | A value that opens with its own delimiter — @[…]@, @#{…}@, @{…}@, @(…@ —
--   keeps that delimiter on the line that carries @=@ (D5, D6, §5.10), and
--   the group breaks inside itself.
bracketHeaded :: Exp -> Bool
bracketHeaded (Exp _ node) = case node of
  NLiteral (LArray _) -> True
  NLiteral (LRecord _) -> True
  NLiteral (LLambda _) -> True
  NParen _ -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- Patterns
-- ---------------------------------------------------------------------------

-- | The offset at which a span ends, as a character offset in the source.
spanEndOffset :: Env -> Span -> Int
spanEndOffset env sp =
  offsetIn (envSrc env) (spanEndLine sp) (spanEndColumn sp)

-- | The index of the last token that starts before an offset.
lastBefore :: V.Vector Int -> Int -> Int
lastBefore v lim = go 0 (V.length v - 1)
  where
    go lo hi
      | lo > hi = hi
      | otherwise =
          let mid = (lo + hi) `div` 2
          in if v V.! mid < lim then go (mid + 1) hi else go lo (mid - 1)

-- | Was the node written between parentheses?  The parser drops the parens of
--   a pattern and of a tuple, so the source tokens are the only witness.
parenWrapped :: Span -> R Bool
parenWrapped sp = do
  st <- get
  let env = stEnv st
      ks = envKind env
      endIx = lastBefore (envOff env) (spanEndOffset env sp)
  if endIx < stIx st
    then pure False
    else if ks V.! stIx st /= TParenL
      then pure False
      else pure (matchingParen ks (stIx st) endIx == Just endIx)

-- | The token that closes the parenthesis opened at @start@, searching no
--   further than @end@.  A node may begin with @(@ and end with @)@ without
--   being one group (@(a), (b)@ is two), so the span alone is not enough.
matchingParen :: V.Vector Token -> Int -> Int -> Maybe Int
matchingParen ks start end = go start 0
  where
    go i d
      | i > end = Nothing
      | otherwise = case ks V.! i of
          TParenL -> go (i + 1) (d + 1)
          TParenR -> if d == 1 then Just i else go (i + 1) (d - 1)
          _ -> go (i + 1) d

-- | A node whose span covers all of its own tokens, so a paren test on the
--   span is meaningful.  The span of @p as n@ and of @p : T@ stops at @p@.
fullSpanNode :: PatternNode -> Bool
fullSpanNode = \case
  PAs _ _ -> False
  PCast _ _ -> False
  _ -> True

-- | A pattern, with the parentheses its author wrote (D24).
docPat :: Pattern -> R Doc
docPat (MkPattern sp node) = do
  wrapped <- if fullSpanNode node then parenWrapped sp else pure False
  if wrapped
    then do
      o <- takeKind TParenL
      inner <- docPatNode node
      c <- takeKind TParenR
      pure (txt o <> inner <> txt c)
    else docPatNode node

docPatNode :: PatternNode -> R Doc
docPatNode = \case
  PInt _ -> atomTok
  PFloat _ -> atomTok
  PString _ -> atomTok
  PBoolean _ -> atomTok
  PWildcard -> atomTok
  PNil -> tnil
  PName _ -> atomTok
  PVal e ns -> do
    kw <- takeTok
    base <- case expNode e of
      NName n -> docName n
      _ -> atomTok
    path <- forM ns $ \_ -> do
      at <- takeKind TAt
      nm <- atomTok
      pure (txt at <> nm)
    pure (txt kw <> txt " " <> base <> mconcat path)
  PArray heads tailP -> do
    o <- takeKind TSquareL
    hs <- mapM docPat heads
    t <- case tailP of
      Nothing -> pure Empty
      Just p -> do
        semi <- takeKind TSemi
        d <- docPat p
        pure (txt semi <> Soft <> d)
    c <- takeKind TSquareR
    pure $ Group $ txt o <> spaced hs <> t <> txt c
  PTuple ps -> Group <$> commaList (map docPat ps)
  PCon n args -> do
    sharp <- takeKind TSharp
    nm <- docName n
    ds <- mapM docPat args
    pure (Group (txt sharp <> nm <> Nest 2 (mconcat (map (\d -> Soft <> d) ds))))
  PAs p n -> do
    d <- docPat p
    kw <- takeKind (TKW KWAs)
    nm <- atomTok
    pure (d <> txt " " <> txt kw <> txt " " <> nm)
  PCast p t -> do
    d <- docPat p
    colon <- takeKind TColon
    ty <- docTyp t
    pure (d <> txt " " <> txt colon <> txt " " <> ty)
  PParen p -> do
    o <- takeKind TParenL
    d <- docPat p
    c <- takeKind TParenR
    pure (txt o <> d <> txt c)
  PStarts l r -> do
    a <- docPat l
    arr <- takeKind TStartsArrow
    b <- docPat r
    pure (a <> txt " " <> txt arr <> txt " " <> b)
  PEnds l r -> do
    a <- docPat l
    arr <- takeKind TEndsArrow
    b <- docPat r
    pure (a <> txt " " <> txt arr <> txt " " <> b)

-- ---------------------------------------------------------------------------
-- Literals
-- ---------------------------------------------------------------------------

docLiteral :: Literal -> R Doc
docLiteral = \case
  LAtom ANil -> tnil
  LAtom _ -> atomTok
  LArray (ArrayLiteral es) ->
    enclosed TComma TSquareL TSquareR (map (\(AEExp e) -> docExp e) es)
  LRecord r -> docRecord r
  LLambda l -> docLambda l

docRecord :: RecordLiteral -> R Doc
docRecord (RecordLiteral mtail props) = do
  o <- takeKind TSharpBraceL
  tailD <- case mtail of
    Nothing -> pure Empty
    Just e -> do
      d <- docExp e
      bar <- takeKind TPipe
      pure (d <> txt " " <> txt bar)
  pd <- semiList (map docBindDef props)
  c <- takeKind TBraceR
  let afterOpen = if isJust mtail then Soft else SoftZero
  pure $ Group $ txt o <> tailD <> Nest 2 (afterOpen <> pd) <> SoftZero <> txt c

-- | @{head = body}@: the head stays on the @{@ line, the body at @base+2@,
--   and the @}@ closes on the body's last line (§5.10).
docLambda :: LambdaLiteral -> R Doc
docLambda (LambdaLiteral mts mes mhead body) = do
  o <- takeKind TBraceL
  tsD <- maybe (pure Empty) docTypeParams mts
  esD <- maybe (pure Empty) docEffParams mes
  headD <- case mhead of
    Nothing -> pure Empty
    Just (LambdaHead ps out) -> do
      psD <- docLambdaParams ps
      outD <- case out of
        Nothing -> pure Empty
        Just t -> do
          colon <- takeKind TColon
          ty <- docTyp t
          pure (txt " " <> txt colon <> txt " " <> ty)
      eq <- takeKind TAssign
      pure (psD <> outD <> txt " " <> txt eq)
  bodyD <- docBlock body
  c <- takeKind TBraceR
  pure $ Group $ txt o <> tsD <> esD <> headD
    <> Nest 2 ((if isJust mhead then Soft else SoftZero) <> bodyD)
    <> txt c

-- | A parameter with no parentheses of its own: a name and an optional type.
docParamName :: LambdaParam -> R Doc
docParamName (LambdaParam _ mt) = do
  nm <- atomTok
  t <- case mt of
    Nothing -> pure Empty
    Just ty -> do
      sep <- optionalColon
      d <- docTyp ty
      pure (sep <> d)
  pure (nm <> t)

-- | The parameters of a lambda head.  The AST drops the parentheses, so the
--   grouping is read from the tokens: @()@, @(a)@, @(a Int)@ and @(a; b)@ are
--   four different spellings of the same list.
docLambdaParams :: [LambdaParam] -> R Doc
docLambdaParams ps = spaced <$> groups ps
  where
    groups [] = pure []
    groups (p : rest) = do
      k <- peekKind
      case k of
        Just TParenL -> do
          o <- takeKind TParenL
          c <- peekKind
          if c == Just TParenR
            then do
              r <- takeKind TParenR
              more <- groups rest
              pure ((txt o <> txt r) : more)
            else do
              (inner, rest') <- untilClose (p : rest)
              r <- takeKind TParenR
              more <- groups rest'
              pure ((txt o <> inner <> txt r) : more)
        _ -> do
          d <- docParamName p
          more <- groups rest
          pure (d : more)

    untilClose [] = pure (Empty, [])
    untilClose (p : rest) = do
      d <- docParamName p
      k <- peekKind
      case k of
        Just TSemi -> do
          semi <- takeKind TSemi
          (more, rest') <- untilClose rest
          pure (d <> txt semi <> Soft <> more, rest')
        _ -> pure (d, rest)

-- ---------------------------------------------------------------------------
-- Expressions
-- ---------------------------------------------------------------------------

-- | An expression.  The breaks its author wrote are kept, and further breaks
--   are added where a line would pass the width (D26); the construct's own
--   rule decides where an operator, an argument and a body go.
docExp :: Exp -> R Doc
docExp (Exp sp node) = case node of
  NName n -> docName n
  NApply _ _ -> docApply (Exp sp node)
  NDollar _ _ -> docDollar (Exp sp node)
  NBacktick _ _ _ -> docBacktick (Exp sp node)
  NLiteral l -> docLiteral l
  NPair _ _ -> docPair (Exp sp node)
  NLet p w b -> docLet p w b
  NPropAccess e n -> do
    d <- docExp e
    at <- takeKind TAt
    nm <- atomTok
    pure (d <> txt at <> nm)
  NIfThenElse {} -> docIf node
  NUnder u -> docUnder u
  NResume e -> do
    kw <- takeTok
    d <- docExp e
    pure (txt kw <> txt " " <> d)
  NParen b -> docParenBlock b
  NWith e ts es -> docWith e ts es
  NAnnot e t -> do
    d <- docExp e
    colon <- takeKind TColon
    ty <- docTyp t
    pure (Group (d <> txt " " <> txt colon <> Soft <> ty))
  NMatch e cs -> docMatch e cs

docWith :: Exp -> TypeApps -> EffApps -> R Doc
docWith e ts es = do
  d <- docExp e
  kw <- takeKind (TKW KWWith)
  tsD <- docTypeApps' ts
  esD <- case es of
    EffApps [] [] -> pure Empty
    _ -> do
      inner <- docEffApps es
      pure (Soft <> inner)
  pure (Group (d <> txt " " <> txt kw <> Soft <> tsD <> esD))
  where
    docTypeApps' (TypeApps []) = pure Empty
    docTypeApps' (TypeApps tas) =
      enclosed TSemi TSquareL TSquareR (map docTypeArg tas)

docEffApps :: EffApps -> R Doc
docEffApps (EffApps args rows) = do
  o <- takeKind TBraceL
  pipe <- if null rows
    then pure Empty
    else do
      p <- takeKind TPipe
      rs <- mapM docEffRow rows
      pure (txt " " <> txt p <> txt " " <> spaced rs)
  c <- takeKind TBraceR
  body <- semiList (map docEffArg args)
  pure $ Group $ txt o <> body <> pipe <> txt c

docEffArg :: EffArg -> R Doc
docEffArg = \case
  EACons c -> docEffCons c
  EARow r -> do
    e <- takeKind TEllipsis
    row <- docEffRow r
    pure (txt e <> row)

-- | An application: the callee and its arguments.  A break the author wrote
--   is kept, and an argument that no longer fits starts a line at @+2@ (D8).
docApply :: Exp -> R Doc
docApply e = do
  let (f, args) = applySpine e
  fd <- docExp f
  ads <- forM args $ \a -> do
    sep <- slot True SoftFill
    d <- docExp a
    pure (sep <> d)
  pure $ Group (fd <> Base (Nest 2 (mconcat ads)))

applySpine :: Exp -> (Exp, [Exp])
applySpine (Exp _ (NApply f x)) =
  let (h, xs) = applySpine f in (h, xs <> [x])
applySpine e = (e, [])

-- | @$@: the operator goes on its own line at @+2@, and an operand that does
--   not fit after it goes one step further (D7).  A chain keeps every
--   operator at the same column.
docDollar :: Exp -> R Doc
docDollar e = do
  let (firstE, rest) = dollarChain e
  fd <- docExp firstE
  ops <- forM rest $ \x -> do
    sep <- slot True SoftFill
    op <- takeKind TDollar
    dGap <- slot True SoftFill
    d <- docExp x
    pure (sep <> Group (txt op <> Nest 2 (dGap <> d)))
  pure $ Group (fd <> Base (Nest 2 (mconcat ops)))

dollarChain :: Exp -> (Exp, [Exp])
dollarChain (Exp _ (NDollar f x)) =
  let (h, xs) = dollarChain x in (f, h : xs)
dollarChain e = (e, [])

-- | A chain of backtick operators, which the parser builds left-nested.
docBacktick :: Exp -> R Doc
docBacktick e = do
  let (firstE, rest) = backtickChain e
  fd <- docExp firstE
  ops <- forM rest $ \(_, x) -> do
    sep <- slot True SoftFill
    op <- takeTok
    dGap <- slot True SoftFill
    d <- docExp x
    pure (sep <> Group (txt op <> Nest 2 (dGap <> d)))
  pure $ Group (fd <> Base (Nest 2 (mconcat ops)))

backtickChain :: Exp -> (Exp, [(Text, Exp)])
backtickChain (Exp _ (NBacktick op l r)) =
  let (h, xs) = backtickChain l in (h, xs <> [(op, r)])
backtickChain e = (e, [])

docPair :: Exp -> R Doc
docPair e = do
  wrapped <- parenWrapped (expSpan e)
  let xs = flattenNPair e
  if wrapped
    then do
      o <- takeKind TParenL
      parts <- commaList (map docExp xs)
      c <- takeKind TParenR
      pure $ Group $ txt o <> Nest 1 parts <> SoftZero <> txt c
    else commaList (map docExp xs)

flattenNPair :: Exp -> [Exp]
flattenNPair = \case
  Exp _ (NPair l r) -> l : flattenNPair r
  e -> [e]

-- ---------------------------------------------------------------------------
-- Blocks and statements
-- ---------------------------------------------------------------------------

-- | A block: statements and the expression they end with.  A body of one
--   expression keeps the author's own breaks; a statement sequence puts one
--   statement per line at the indent of the block (§5.7).
docBlock :: Block -> R Doc
docBlock (Block [] e) = docExp e
docBlock b@(Block _ _) = Group <$> docSeqBlock b

docSeqBlock :: Block -> R Doc
docSeqBlock (Block sts e) = docSeq sts e

-- | The lines of a sequence: the separator that stands before each one and
--   the text of the line itself (@;@ included).  The last line is the
--   expression, and has no @;@.
docLines :: [BlockStat] -> Exp -> R [(Doc, Doc)]
docLines sts e = go Empty sts
  where
    go pending [] = do
      d <- docExp e
      pure [(pending, d)]
    go pending (s : ss) = do
      d <- docStat s
      semi <- takeKind TSemi
      sep <- slot True SoftFill
      rest <- go sep ss
      pure ((pending, d <> txt semi) : rest)

docSeq :: [BlockStat] -> Exp -> R Doc
docSeq sts e = combine <$> docLines sts e
  where
    combine [] = Empty
    combine ((p, x) : rest) = p <> x <> combine rest

docStat :: BlockStat -> R Doc
docStat (BlockStat _ n) = case n of
  BExpNode e -> docExp e
  BBindDefNode b -> docBindDef b
  BAssignNode a -> docAssign a

docBindDef :: BindDef -> R Doc
docBindDef (BindDef _ lp e) = do
  q <- takeTok
  pd <- docParamName lp
  eq <- takeKind TAssign
  (vGap, vCommented, n) <- slotB True SoftFill
  vd <- docExp e
  pure (placeValueAt (vCommented || n >= 1) e vGap
          (txt q <> txt " " <> pd <> txt " " <> txt eq) vd)

docAssign :: Assign -> R Doc
docAssign (Assign n path e) = do
  nm <- docName n
  ps <- forM path $ \_ -> do
    at <- takeKind TAt
    x <- atomTok
    pure (txt at <> x)
  op <- takeKind TRebind
  (vGap, vCommented, n) <- slotB True SoftFill
  vd <- docExp e
  pure (placeValueAt (vCommented || n >= 1) e vGap
          (nm <> mconcat ps <> txt " " <> txt op) vd)

-- | @( … )@.  One expression is a grouping: the closing paren stays on its
--   last line and the continuations sit at @+2@.  Several statements are a
--   block: content one column past the paren, the paren on its own line at
--   the paren's column (D5).
docParenBlock :: Block -> R Doc
docParenBlock b@(Block sts e) = do
  k <- peekKind
  case k of
    Just TParenL -> do
      startsLine <- parenStartsLine
      o <- takeKind TParenL
      (gap, commented, n) <- slotB True (Nl 1)
      lines' <- docLines sts e
      c <- takeKind TParenR
      let nest = if startsLine then 1 else 2
          hard = commented || n >= 1
          lead = if hard then gap else SoftZero
      case lines' of
        [(_, x)] | not commented && null sts ->
          pure (Group (Base (txt o <> Nest 2 x <> txt c)))
        ((_, x0) : more) ->
          let restD = mconcat [sep <> x | (sep, x) <- more]
              firstD = Group (lead <> x0)
          in pure $ Group $ Base (txt o <> Nest nest (firstD <> restD)
                                  <> SoftZero <> txt c)
        [] -> pure (txt o <> txt c)
    _ -> docSeqBlock b

-- | Is the parenthesis that comes next the first token on its line?  A block
--   that starts its line keeps its content one column past the @(@; one that
--   ends a line puts its content at @base+2@ and closes at @base@ (D5).
parenStartsLine :: R Bool
parenStartsLine = do
  st <- get
  let env = stEnv st
  if stIx st <= 0
    then pure True
    else do
      let here = envLine env V.! stIx st
          there = envLine env V.! (stIx st - 1)
      pure (here /= there)

-- | @if c then t else f@.  One line when it fits; otherwise the branch sits
--   at @+2@, @else@ at the base, and an @else if@ stays on one line (D12).
docIf :: ExpNode -> R Doc
docIf (NIfThenElse c t f) = do
  kw <- takeKind (TKW KWIf)
  cd <- docExp c
  tkw <- takeKind (TKW KWThen)
  tGap <- slot True SoftFill
  td <- docExp t
  ekw <- takeKind (TKW KWElse)
  fd <- case expNode f of
    n2@NIfThenElse {} -> do
      (gap, commented, _) <- slotB True Soft
      d <- docIf n2
      pure ((if commented then gap else txt " ") <> d)
    _ -> do
      fGap <- slot True SoftFill
      d <- docExp f
      pure (Nest 2 (fGap <> d))
  pure $ Group $ txt kw <> txt " " <> cd <> txt " " <> txt tkw
    <> Nest 2 (tGap <> td)
    <> Soft <> txt ekw <> fd
docIf _ = pure Empty

-- | @match e to arms@.  One line when the author wrote one and it fits;
--   otherwise one arm per line at the base (D13).
docMatch :: Exp -> [MatchClause] -> R Doc
docMatch e cs = do
  kw <- takeTok
  sd <- docExp e
  to <- takeKind (TKW KWTo)
  arms <- forM cs $ \c -> do
    sep <- slot True Soft
    d <- docMatchClause c
    pure (sep <> d)
  pure $ Group (txt kw <> Nest 2 (Soft <> sd) <> txt " " <> txt to)
    <> Group (mconcat arms)

docMatchClause :: MatchClause -> R Doc
docMatchClause (MatchClause ps guard block) = do
  bar <- takeKind TPipe
  pds <- mapM clausePattern ps
  aliasD <- case clauseAlias ps of
    Nothing -> pure Empty
    Just _ -> do
      kw <- takeKind (TKW KWAs)
      nm <- atomTok
      pure (Soft <> txt kw <> txt " " <> nm)
  guardD <- case guard of
    Nothing -> pure Empty
    Just g -> do
      kw <- takeKind (TKW KWIf)
      d <- docExp g
      pure (Soft <> txt kw <> txt " " <> d)
  arr <- takeKind TMatchArrow
  bodyGap <- slot True SoftFill
  body <- docBlock block
  let headD = Group (txt bar <> Nest 2 (txt " " <> spaced pds <> aliasD <> guardD))
  pure $ Group (headD <> txt " " <> txt arr <> Nest 2 (bodyGap <> body))

-- | The alias of a clause belongs to the clause, not to each of its
--   alternatives, so it is written once after the last pattern.
clauseAlias :: [Pattern] -> Maybe Text
clauseAlias ps = case reverse ps of
  (MkPattern _ (PAs _ n) : _) -> Just n
  _ -> Nothing

clausePattern :: Pattern -> R Doc
clausePattern (MkPattern _ (PAs p _)) = docPat p
clausePattern p = docPat p

-- | @under E to block handle arms@.  @handle@ stands on its own line at the
--   indent of the line the construct begins on, and every arm stands below it
--   (§5.9).
docUnder :: Under -> R Doc
docUnder (Under ec block hcs n t) = do
  kw <- takeTok
  ecD <- docEffCons (EffCons ec)
  to <- takeKind (TKW KWTo)
  subGap <- slot True Soft
  sd <- docBlock block
  hk <- takeKind (TKW KWHandle)
  arms <- forM hcs $ \c -> do
    sep <- slot True (Nl 1)
    d <- docHandlerClause c
    pure (sep <> d)
  thenD <- if n == "." then pure Empty else do
    sep <- slot True (Nl 1)
    bar <- takeKind TPipe
    tkw <- takeKind (TKW KWThen)
    nm <- atomTok
    arr <- takeKind TMatchArrow
    body <- docBlock t
    pure $ sep
      <> Group (txt bar <> txt " " <> txt tkw <> txt " " <> nm <> txt " " <> txt arr
                <> Nest 2 (Soft <> body))
  let headD = Group (txt kw <> txt " " <> ecD <> txt " " <> txt to
                <> Nest 2 (subGap <> sd))
  pure $ Base (headD <> Nl 1 <> txt hk <> mconcat arms <> thenD)

docHandlerClause :: HandlerClause -> R Doc
docHandlerClause (HandlerClause op ns block) = do
  bar <- takeKind TPipe
  nm <- docName op
  args <- mapM (const atomTok) ns
  arr <- takeKind TMatchArrow
  bodyGap <- slot True SoftFill
  body <- docBlock block
  let headD = Group (txt bar <> txt " " <> nm
                <> Nest 2 (mconcat (map (\a -> Soft <> a) args)))
  pure $ Group (headD <> txt " " <> txt arr <> Nest 2 (bodyGap <> body))

-- ---------------------------------------------------------------------------
-- Declarations
-- ---------------------------------------------------------------------------

-- | The separator between two names of a list.  A comment or a blank line
--   ends the line, and anything else is a space (§5.1, §5.2, 9.1).
listSep :: R Doc
listSep = do
  st <- get
  let env = stEnv st
  if stIx st >= V.length (envOff env)
    then pure Empty
    else do
      let off = envOff env V.! stIx st
          line = envLine env V.! stIx st
      (pre, prevLine) <- drainComments off
      let n = line - prevLine
      pure $ if n >= 1 then pre <> Nl (max 1 n) else pre <> Soft

-- | The items of a list that keeps the author's grouping: the names the
--   author left on one line are one group that stays one line when it fits,
--   and a line between two groups is where the list breaks (§5.1).
groupedList :: [a] -> (a -> R Doc) -> R Doc
groupedList [] _ = pure Empty
groupedList xs0 f = do
  items <- collect True xs0
  pure (layout items)
  where
    collect _ [] = pure []
    collect first (x : rest) = do
      pre <- if first then pure Empty else listSep
      line <- peekLine
      d <- f x
      more <- collect False rest
      pure ((pre, line, d) : more)

    layout [] = Empty
    layout ((_, l, d) : rest) = lineGroup l d rest

    lineGroup l d rest =
      let (same, more) = span (\(_, l', _) -> l' == l) rest
      in Group (d <> mconcat [p <> x | (p, _, x) <- same])
        <> case more of
             [] -> Empty
             ((p, l', d') : rest') -> p <> lineGroup l' d' rest'

-- | @[a b c]@: the export list of a module and the names of an import (D15).
docNameList :: [ExportDecl] -> R Doc
docNameList ds = do
  o <- takeKind TSquareL
  gap <- slot True SoftZero
  items <- groupedList ds docExport
  cGap <- slot True SoftZero
  c <- takeKind TSquareR
  pure $ Group $ Base (txt o <> Nest 2 (gap <> items) <> cGap <> txt c)

docExport :: ExportDecl -> R Doc
docExport (ExportDecl _ kind n alias) = do
  kd <- case kind of
    Nothing -> pure Empty
    Just _ -> (<> txt " ") <$> atomTok
  nm <- docName n
  al <- case alias of
    Nothing -> pure Empty
    Just _ -> do
      kw <- takeKind (TKW KWAs)
      a <- atomTok
      pure (txt " " <> txt kw <> txt " " <> a)
  pure (kd <> nm <> al)

docEnumField :: (ConstantQualifier, Text, Typ) -> R Doc
docEnumField (_, _, ty) = do
  o <- takeKind TParenL
  q <- docQual
  nm <- atomTok
  sep <- optionalColon
  t <- docTyp ty
  c <- takeKind TParenR
  pure (txt o <> q <> txt " " <> nm <> sep <> t <> txt c)

docEnumCase :: EnumCase -> R Doc
docEnumCase (EnumCase n fields) = do
  bar <- takeKind TPipe
  nm <- docName n
  fs <- mapM docEnumField fields
  pure $ Group $ txt bar <> txt " " <> nm <> Nest 2 (mconcat (map (\f -> Soft <> f) fs))

docEffectOp :: EffectOp -> R Doc
docEffectOp (EffectOp _ (Funct i o r)) = do
  nm <- atomTok
  colon <- takeKind TColon
  ti <- docTyp i
  arr <- takeKind TArrow
  rowD <- if isNoEffRow r then pure Empty else (<> txt " ") <$> docEffRow r
  to <- docTyp o
  pure $ Group $ nm <> txt " " <> txt colon <> txt " " <> ti
    <> Nest 2 (Soft <> txt arr <> txt " " <> rowD <> to)

-- | A declaration.  Top-level declarations start at column 0, so the ones
--   whose shape is fixed by D10 can name their columns outright.
docDecl :: TopLevelStat -> R Doc
docDecl = \case
  TypeDef _ n tps ty -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    eq <- takeKind TAssign
    tyD <- docTyp ty
    pure $ Group $ txt kw <> txt " " <> nm <> beforeParams tps ts
      <> txt " " <> txt eq <> txt " " <> tyD
  RowDef _ n tps row -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    eq <- takeKind TAssign
    rowD <- docEffRow row
    pure $ Group $ txt kw <> txt " " <> nm <> beforeParams tps ts
      <> txt " " <> txt eq <> txt " " <> rowD
  EnumDef _ n tps cases -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    cds <- forM cases $ \c -> do
      sep <- slot True Soft
      d <- docEnumCase c
      pure (sep <> d)
    pure $ Group $ txt kw <> txt " " <> nm <> beforeParams tps ts <> mconcat cds
  EffectDef _ n tps ops -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    ods <- forM ops $ \op -> do
      sep <- slot True (Nl 1)
      d <- docEffectOp op
      semi <- optSep TSemi
      pure (sep <> d <> semi)
    sep <- slot True (Nl 1)
    end <- takeTok
    pure $ txt kw <> txt " " <> nm <> beforeParams tps ts
      <> Nest 2 (mconcat ods)
      <> sep <> txt end
  FunctDef _ n tps eps args row ty body -> docFunct n tps eps args row ty body

beforeParams :: TypeParams -> Doc -> Doc
beforeParams (TypeParams []) _ = Empty
beforeParams _ d = txt " " <> d

optSep :: Token -> R Doc
optSep k = do
  m <- peekKind
  if m == Just k then txt <$> takeKind k else pure Empty

-- | A function declaration.  One line when the whole declaration fits; the
--   signature alone when only the body does not; and otherwise the signature
--   chops by D10, with the groups, @:@ and @=@ each on their own line.
docFunct :: Text -> TypeParams -> EffParams -> [FunctArg] -> Maybe EffRow -> Typ -> Block -> R Doc
docFunct n tps eps args row ty body = do
  kw <- takeTok
  nm <- docName n
  ts <- docTypeParams tps
  es <- docEffParams eps
  as <- mapM docFunctArg args
  colon <- takeKind TColon
  rowD <- case row of
    Nothing -> pure Empty
    Just r -> (<> txt " ") <$> docEffRow r
  tyD <- docTyp ty
  eq <- takeKind TAssign
  (bodyGap, bodyCommented, _) <- slotB True (Nl 1)
  bodyD <- docBlock body
  let groupDocs = (if nullTypeParams tps then [] else [ts])
        <> (if nullEffParams eps then [] else [es])
        <> as
      nameLine = txt kw <> txt " " <> nm
      headDoc = nameLine <> mconcat [txt " " <> d | d <- groupDocs]
      sigDoc = headDoc <> txt " " <> txt colon <> txt " " <> rowD <> tyD
        <> txt " " <> txt eq
      sigW = headWidth sigDoc
      headW = headWidth headDoc
      wholeW = do
        a <- flatWidth sigDoc
        b <- flatWidth bodyD
        pure (a + 1 + b)
      colonLine = txt colon <> At 4 (txt " " <> rowD <> tyD)
      afterEq
        | not bodyCommented && 4 + headWidth bodyD <= canonicalWidth =
            txt " " <> bodyD
        | otherwise = At 4 (bodyGap <> bodyD)
      chopped = mconcat [Nl 1 <> d | d <- groupDocs]
  pure $ case wholeW of
    Just w | w <= canonicalWidth && not bodyCommented -> sigDoc <> txt " " <> bodyD
    _ | sigW <= canonicalWidth -> sigDoc <> At 2 (bodyGap <> bodyD)
      | headW <= canonicalWidth ->
          headDoc <> At 2 (Nl 1 <> colonLine)
            <> At 2 (Nl 1 <> txt eq) <> afterEq
      | otherwise ->
          nameLine
            <> At 2 chopped
            <> At 2 (Nl 1 <> colonLine)
            <> At 2 (Nl 1 <> txt eq) <> afterEq

nullTypeParams :: TypeParams -> Bool
nullTypeParams (TypeParams ts) = null ts

nullEffParams :: EffParams -> Bool
nullEffParams (EffParams es rs) = null es && null rs

docFunctArg :: FunctArg -> R Doc
docFunctArg NilArg = tnil
docFunctArg (NamedFunctArg _ ty) = do
  o <- takeKind TParenL
  nm <- atomTok
  sep <- optionalColon
  t <- docTyp ty
  c <- takeKind TParenR
  pure (txt o <> nm <> sep <> t <> txt c)

-- ---------------------------------------------------------------------------
-- Let patterns
-- ---------------------------------------------------------------------------

-- | The pattern of a @let@: a name or a parameter, a tuple of them, a record,
--   or a parenthesised group.
docLetPat :: LetPattern -> R Doc
docLetPat = \case
  LPParam lp -> docLetParam lp
  LPATom a -> docLetAtom a

docLetAtom :: AtomLetPattern -> R Doc
docLetAtom = \case
  ALPNil -> tnil
  ALPUnderscore -> atomTok
  ALPPair l r -> do
    a <- docLetPat l
    c <- takeKind TComma
    b <- docLetPat r
    pure (Group (a <> txt c <> Soft <> b))
  ALPParen lp -> do
    o <- takeKind TParenL
    d <- docLetPat lp
    c <- takeKind TParenR
    pure (txt o <> d <> txt c)
  ALPRecord props ->
    enclosed TSemi TSharpBraceL TBraceR (map docLetRecordProp props)

docLetRecordProp :: AtomLetPatternRecordProp -> R Doc
docLetRecordProp (AtomLetPatternRecordProp _ lp alp) = do
  q <- docQual
  pd <- docLetParam lp
  v <- case alp of
    Nothing -> pure Empty
    Just a -> do
      eq <- takeKind TAssign
      d <- docLetAtom a
      pure (txt " " <> txt eq <> txt " " <> d)
  pure (q <> txt " " <> pd <> v)

-- | @let p = e in body@: the value follows @=@ on the same line when it fits
--   there, and the body follows @in@ at the base of the @let@ (D30).
docLet :: LetPattern -> Exp -> Exp -> R Doc
docLet lp w b = do
  kw <- takeKind (TKW KWLet)
  pd <- docLetPat lp
  eq <- takeKind TAssign
  (vGap, vCommented, vn) <- slotB True SoftFill
  vd <- docExp w
  inkw <- takeKind (TKW KWIn)
  bGap <- slot True SoftFill
  bd <- docExp b
  pure $ Group $ placeValueAt (vCommented || vn >= 1) w vGap
      (txt kw <> txt " " <> pd <> txt " " <> txt eq) vd
    <> txt " " <> txt inkw
    <> bGap <> bd

-- | A parameter as a @let@ writes it: a name and, when the author wrote it, a
--   colon and a type.
docLetParam :: LambdaParam -> R Doc
docLetParam = docParamName

-- ---------------------------------------------------------------------------
-- The module
-- ---------------------------------------------------------------------------

-- | A file: the header, its imports and its declarations, with the blank
--   lines the author left between them (D18).
docModule :: Chunk -> R Doc
docModule (Module header decls) = do
  hd <- docHeader header
  body <- forM decls $ \d -> slotDoc True (Nl 1) (docDecl d)
  pure (hd <> mconcat body)

docHeader :: ModuleHeader -> R Doc
docHeader (ModuleHeader n imports _ _ exports _ _) = do
  kw <- takeKind (TKW KWModule)
  nm <- docName n
  exD <- case exports of
    Nothing -> pure Empty
    Just ds -> do
      list <- docNameList ds
      pure (txt " " <> list)
  imps <- forM imports $ \im -> slotDoc True (Nl 1) (docImport im)
  pure (Group (txt kw <> txt " " <> nm <> exD) <> mconcat imps)

-- | One @import@ line (D15).
docImport :: ImportDecl -> R Doc
docImport (ImportDecl _ native munit) = do
  kw <- takeKind (TKW KWImport)
  nat <- if native
    then do
      at <- takeKind TAt
      nm <- atomTok
      pure (txt " " <> txt at <> nm)
    else pure Empty
  unitD <- case munit of
    Nothing -> pure Empty
    Just u -> (txt " " <>) <$> docImportUnit u
  pure (txt kw <> nat <> unitD)

docImportUnit :: ImportUnit -> R Doc
docImportUnit = \case
  ImportModule n Nothing -> docName n
  ImportModule n (Just ds) -> do
    nm <- docName n
    k <- peekKind
    case k of
      Just TSharp -> do
        sharp <- takeKind TSharp
        d <- case ds of
          (x : _) -> docExport x
          [] -> pure Empty
        pure (nm <> txt sharp <> d)
      _ -> do
        list <- docNameList ds
        pure (nm <> txt " " <> list)
  ImportDir _ us -> do
    q <- atomTok
    o <- takeKind TSquareL
    gap <- slot True SoftZero
    units <- groupedList us docImportUnit
    cGap <- slot True SoftZero
    c <- takeKind TSquareR
    pure $ Group $ Base (q <> txt " " <> txt o
      <> Nest 2 (gap <> units) <> cGap <> txt c)
