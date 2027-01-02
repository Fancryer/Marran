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
  , formatHoverType
  , formatHoverCoreType
  , formatHoverDeclaration
  ) where

import Control.Monad (forM)
import Control.Monad.State.Strict (StateT (..), get, modify', runStateT)
import Data.Char (isSpace)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Text.Megaparsec.Pos (sourceColumn, sourceLine, unPos)

import Ast
import qualified Types
import Utils (Pretty(..))
import Lexer (Keyword (..), LToken (..), Token (TParenL, TParenR, TBraceL, TBraceR,
  TSquareL, TSquareR, TSharpBraceL, TSharpSquareL, TSharp, TUnderscore, TAssign, TRebind,
  TPipe, TSemi, TComma, TColon, TColonColon, TAt, TDollar, TEllipsis, TArrow,
  TStartsArrow, TEndsArrow, TMatchArrow, THRPArrow, TKW))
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
    -- | A gap that measures only the first line of what follows: the operator
    --   stays on the line while the next construct's leading fragment fits,
    --   and the construct lays out its own breaks; it starts a line at @+2@
    --   when the payload says the whole operand would fit there, and stays
    --   when a break would buy nothing (D7).  The payload is the operator and
    --   its operand taken together, @-1@ when the operand cannot be one line.
  | SoftLead Int
    -- | Render the document expanded, whatever the enclosing group decided.
  | Force Doc
    -- | One line when it fits, the expanded form otherwise.
  | Group Doc
    -- | The document measured as one line by an enclosing fit test, whatever
    --   breaks it contains: a head that cannot be one line is seen as such
    --   even when its first line would fit (D32).  Rendering is unchanged.
  | Measured Doc
    -- | A hinge: everything past it lays itself out, so a fill's own fit test
    --   stops here.  A group's fit test sees through a hinge, because a group
    --   that is one line must find the whole of its content one line (D32).
  | Hinge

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
  SoftLead _ -> Just 1
  Group x -> flatWidth x
  Measured x -> flatWidth x
  Hinge -> Just 0

-- | Does the document contain a break that cannot be removed?
hasHard :: Doc -> Bool
hasHard = \case
  Empty -> False
  Txt _ -> False
  Soft -> False
  SoftZero -> False
  SoftFill -> False
  SoftLead _ -> False
  Nl _ -> True
  Force _ -> True
  Cat a b -> hasHard a || hasHard b
  At _ x -> hasHard x
  Base x -> hasHard x
  Nest _ x -> hasHard x
  Group x -> hasHard x
  Measured x -> hasHard x
  Hinge -> False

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
      Measured x -> go col lbase ((ind, mode, x) : rest)
      Hinge -> go col lbase rest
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
      SoftLead jump -> case mode of
        Flat -> T.singleton ' ' <> go (col + 1) lbase rest
        Break
          -- The operator and its operand fit where they are.
          | fits width (width - col - 1) rest ->
              T.singleton ' ' <> go (col + 1) lbase rest
          -- Moving the operator to @+2@ would let the operand be one line.
          | jump >= 0 && jump <= width - ind ->
              T.singleton '\n' <> go 0 0 rest
          -- A break buys nothing, so the operator keeps its company.
          | leadFits (width - col - 1) rest ->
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
  Measured x -> case flatWidth x of
    Just w -> fits width (avail - w) rest
    Nothing -> False
  Hinge -> case mode of
    Flat -> fits width avail rest
    Break -> True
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
  SoftLead _ -> case mode of
    Flat -> fits width (avail - 1) rest
    Break -> True
  Group x
    | hasHard x -> fits width avail ((ind, Break, x) : rest)
    | otherwise -> fits width avail ((ind, Flat, x) : rest)
  Txt t -> case rest of
    [] | avail - T.length t < 0 -> False
    _ -> fits width (avail - T.length t) rest

-- | Does the first line of what follows fit in the remaining width?  Unlike
--   'fits' it measures a nested group by its leading fragment: a construct
--   that will lay out its own breaks only needs room for the part that stays
--   on this line (D7).
leadFits :: Int -> [(Int, Mode, Doc)] -> Bool
leadFits avail _ | avail < 0 = False
leadFits _ [] = True
leadFits avail ((ind, mode, d) : rest) = case d of
  Empty -> leadFits avail rest
  Cat a b -> leadFits avail ((ind, mode, a) : (ind, mode, b) : rest)
  At n x -> leadFits avail ((n, mode, x) : rest)
  Base x -> leadFits avail ((ind, mode, x) : rest)
  Nest k x -> leadFits avail ((ind + k, mode, x) : rest)
  Force _ -> True
  Measured x -> case flatWidth x of
    Just w -> leadFits (avail - w) rest
    Nothing -> False
  Hinge -> leadFits avail rest
  Nl _ -> True
  Soft -> True
  SoftZero -> True
  SoftFill -> True
  SoftLead _ -> True
  Group x -> leadFits avail ((ind, mode, x) : rest)
  Txt t -> leadFits (avail - T.length t) rest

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
      in Cm off line line (T.pack text)
           : go (off + length text) line rest'
    go off line ('/' : '|' : rest) =
      let (inner, after) = breakOnClose rest
          (text, rest') = case after of
            Nothing -> ("/|" ++ inner, [])
            Just rest'' -> ("/|" ++ inner ++ "|\\", rest'')
          endLine = line + countNl text
      in Cm off line endLine (T.pack text)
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

-- | 'slot' with the filler left to the caller: @Just n@ when a blank line, a
--   comment or a kept author break is a barrier, so the caller writes 'Nl' @n@.
slotParts :: Bool -> R (Doc, Maybe Int)
slotParts keep = do
  st <- get
  let env = stEnv st
  if stIx st >= V.length (envOff env)
    then pure (Empty, Nothing)
    else do
      let off = envOff env V.! stIx st
          line = envLine env V.! stIx st
      (pre, prevLine) <- drainComments off
      let n = line - prevLine
      pure $ if n >= 2 || (n >= 1 && keep) || not (docNull pre)
        then (pre, Just (max 1 n))
        else (pre, Nothing)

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

-- | The arms of a @match@ or a @handle@: the gap before the first arm decides
--   whether the whole block shares the line with the keyword, and every arm
--   stands on its own line when it does not (B1, B7, D32).  A comment or a
--   blank line before an arm is a barrier: it keeps its place and every arm
--   stands on its own line (B6).
armBlock :: [(Doc, Doc)] -> Doc
armBlock [] = Empty
armBlock ((gap, first) : rest) =
  Measured . Group $
    gap <> Measured first
      <> mconcat [s <> Measured d | (s, d) <- rest]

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
    go [] = pure Empty
    go [_] = atomTok
    go (_ : rest) = do
      a <- atomTok
      sep <- takeKind TColonColon
      b <- go rest
      pure (a <> txt sep <> b)

-- | The keyword of a constant qualifier.
docQual :: R Doc
docQual = atomTok

-- | A qualifier that the source may omit.  When it is present the token is
--   consumed and printed; when it is absent the next token is the name.
docOptQual :: Maybe ConstantQualifier -> R Doc
docOptQual = \case
  Nothing -> pure Empty
  Just _ -> do
    q <- docQual
    pure (q <> txt " ")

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
docTyp t0 = case t0 of
  TFlat _ -> atomTok
  TCScalar _ -> atomTok
  TVar _ -> atomTok
  TNil -> tnil
  TArray t -> enclosed TSemi TSquareL TSquareR [docTyp t]
  TRecord rt -> docRecordTyp rt
  TParen t -> docParenTyp t
  TPair l r -> Group <$> commaList [docTyp l, docTyp r]
  TFunct _ -> docFunctTyp t0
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

-- | A function type: one line when the whole chain fits, otherwise every
--   @->@ stands at @base+2@ and its operand follows it (D7, §5.12).  The
--   chain is one group, so the arrows break together and never fill.
docFunctTyp :: Typ -> R Doc
docFunctTyp t0 = do
  (first, rest) <- arrowChain t0
  pure $ Group $ first
    <> Nest 2 (mconcat [Soft <> txt arr <> txt " " <> rowD <> d
                       | (arr, rowD, d) <- rest])

arrowChain :: Typ -> R (Doc, [(Text, Doc, Doc)])
arrowChain (TFunct (Funct i o r)) = do
  a <- docTyp i
  arr <- takeKind TArrow
  rowD <- if isNoEffRow r then pure Empty else (<> txt " ") <$> docEffRow r
  (b, rest) <- arrowChain o
  pure (a, (arr, rowD, b) : rest)
arrowChain t = do
  d <- docTyp t
  pure (d, [])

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
docRecordTyp (RecordTyp ps) = do
  o <- takeKind TSharpBraceL
  gap <- slot False SoftZero
  body <- go ps
  beforeTrail <- slot False Empty
  trail <- optSep TSemi
  cGap <- slot False SoftZero
  c <- takeKind TBraceR
  pure $ Group $ Base (txt o <> Nest 2 (gap <> body <> beforeTrail <> trail) <> cGap <> txt c)
  where
    go [] = pure Empty
    go [p] = docRecordTProp p
    go (p : rest) = do
      d <- docRecordTProp p
      semi <- takeKind TSemi
      after <- slot False Soft
      more <- go rest
      pure (d <> txt semi <> after <> more)

docRecordTProp :: RecordTypProp -> R Doc
docRecordTProp (RecordTypProp _ mq _ ty _) = do
  q <- docOptQual mq
  nm <- atomTok
  sep <- optionalColon
  t <- docTyp ty
  pure (q <> nm <> sep <> t)

docTypeApps :: TypeApps -> R Doc
docTypeApps (TypeApps tas) = case tas of
  [] -> pure Empty
  _ -> enclosed TSemi TSharpSquareL TSquareR (map docTypeArg tas)

docTypeArg :: TypeArg -> R Doc
docTypeArg = \case
  TAFlat _ -> atomTok
  TACScalar _ -> atomTok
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
docRecordTArgProp (RecordTypeArgProp mq _ ty) = do
  q <- docOptQual mq
  nm <- atomTok
  sep <- optionalColon
  t <- docTypeArg ty
  pure (q <> nm <> sep <> t)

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
  SoftLead _ -> 0
  Group x -> headWidth x
  Measured x -> headWidth x
  Hinge -> 0

-- | 'placeValue' for a binding: a comment or a blank line after @=@ is a
--   barrier and the value takes the next line; otherwise the value stays on
--   the @=@ line while its first line fits there, and starts at @base+2@ when
--   it does not (A1, D26, §5.10).
placeValueAt :: Bool -> Exp -> Doc -> Doc -> Doc -> Doc
placeValueAt hard e gap prefix vd
  | hard = prefix <> Nest 2 (gap <> vd)
  | bracketHeaded e = prefix <> txt " " <> Hinge <> vd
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
    go :: Int -> Int -> Maybe Int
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
  -- @PParen@ prints its own parentheses; the outer span also covers them, so
  -- the generic span test must not consume them a second time.
  PParen _ -> False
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
  PAs p _ -> do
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
  PRecord fs partial -> do
    let dots = if partial
          then [takeKind TEllipsis >>= \d -> pure (txt d)]
          else []
    enclosed TSemi TSharpBraceL TBraceR (map docPatternField fs <> dots)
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

docPatternField :: PatternField -> R Doc
docPatternField (PatternField _ n mpat) = do
  nm <- atomTok
  case mpat of
    Nothing -> pure nm
    Just p -> do
      eq <- takeKind TAssign
      d <- docPat p
      pure $ Group (nm <> txt " " <> txt eq <> Soft <> d)

-- ---------------------------------------------------------------------------
-- Literals
-- ---------------------------------------------------------------------------

docLiteral :: Literal -> R Doc
docLiteral = \case
  LAtom ANil -> tnil
  LAtom _ -> atomTok
  LArray ar -> docArrayLiteral ar
  LRecord r -> docRecord r
  LLambda l -> docLambda l

docArrayLiteral :: ArrayLiteral -> R Doc
docArrayLiteral = \case
  ArrayLiteral entries ->
    enclosed TComma TSquareL TSquareR (map docArrayEntry entries)
  ArrayRange start step bound -> do
    o <- takeKind TSquareL
    s <- docExp start
    comma <- takeKind TComma
    st <- docExp step
    semi <- takeKind TSemi
    b <- docExp bound
    c <- takeKind TSquareR
    pure $ Group $ Base
      (txt o <> Nest 2 (SoftZero <> s <> txt comma <> Soft <> st <> txt semi <> Soft <> b)
       <> SoftZero <> txt c)
  ArrayComprehension element gens -> do
    o <- takeKind TSquareL
    el <- docExp element
    gensD <- mconcat <$> mapM docGenerator gens
    c <- takeKind TSquareR
    pure $ Group $ Base
      (txt o <> Nest 2 (SoftZero <> el <> gensD) <> SoftZero <> txt c)
    where
      docGenerator (ArrayGenerator pat source guard) = do
        pipe <- takeKind TPipe
        patD <- docLetPat pat
        kwIn <- takeKind (TKW KWIn)
        src <- docExp source
        guardD <- case guard of
          Nothing -> pure Empty
          Just g -> do
            kwIf <- takeKind (TKW KWIf)
            gd <- docExp g
            pure (txt " " <> txt kwIf <> txt " " <> gd)
        pure (txt " " <> txt pipe <> txt " " <> patD
          <> txt " " <> txt kwIn <> txt " " <> src <> guardD)

docArrayEntry :: ArrayEntry -> R Doc
docArrayEntry = \case
  AEExp e -> docExp e
  AESpread e -> do
    dots <- takeKind TEllipsis
    d <- docExp e
    pure (txt dots <> txt " " <> d)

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
--   and the @}@ closes on its own line at the base of the line that carries
--   @{@ (§5.10, D35).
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
  pure $ Group $ Group (txt o <> tsD <> esD <> headD) <> Hinge
    <> Nest 2 ((if isJust mhead then Soft else SoftZero) <> bodyD)
    <> SoftZero <> txt c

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

-- | An expression.  The construct's own rule decides where an operator, an
--   argument and a body go; the author's breaks do not (A1, D26), and a break
--   is added only where a line would pass the width.
docExp :: Exp -> R Doc
docExp (Exp sp node) = case node of
  NName n -> docName n
  NApply _ _ -> docApply (Exp sp node)
  NDollar _ _ -> docDollar (Exp sp node)
  NBacktick _ _ _ -> docBacktick (Exp sp node)
  NLiteral l -> docLiteral l
  NPair _ _ -> docPair (Exp sp node)
  NLet p w b -> docLet p w b
  NUsing n w b -> docUsing n w b
  NPropAccess e _ -> do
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

-- | An application: the callee and its arguments.  It is one line when it
--   fits, and an argument that no longer fits starts a line at @+2@ (D8).
docApply :: Exp -> R Doc
docApply e = do
  let (f, args) = applySpine e
  fd <- docExp f
  ads <- forM args $ \a -> do
    sep <- slot False SoftFill
    d <- docExp a
    pure (sep <> d)
  pure $ Group (fd <> Base (Nest 2 (mconcat ads)))

applySpine :: Exp -> (Exp, [Exp])
applySpine (Exp _ (NApply f x)) =
  let (h, xs) = applySpine f in (h, xs <> [x])
applySpine e = (e, [])

-- | @$@: the operator stays on the line that carries the left operand while
--   the right operand's leading fragment fits there, and the operand lays out
--   its own breaks; when even that fragment does not fit, the operator starts
--   a line at @+2@.  An operand that is itself a chain starts on the
--   operator's line and lays itself out (D7).
docDollar :: Exp -> R Doc
docDollar e = do
  let (firstE, rest) = dollarChain e
  fd <- docExp firstE
  ops <- forM rest $ \x ->
    if isChain x
      then do
        sep <- slot False SoftFill
        op <- takeKind TDollar
        (gap, _) <- operandGap
        d <- docExp x
        pure (sep <> txt op <> gap <> d)
      else do
        (pre, forced) <- slotParts False
        op <- takeKind TDollar
        (gap, gapBreak) <- operandGap
        d <- docExp x
        pure (pre <> leadSep forced op gap gapBreak d)
  pure $ Base (Group (fd <> Nest 2 (mconcat ops)))

-- | Is the expression an operator chain?  A chain lays out its own breaks, so
--   an operator before it starts a line when the chain does not fit whole.
isChain :: Exp -> Bool
isChain (Exp _ (NDollar _ _)) = True
isChain (Exp _ (NBacktick _ _ _)) = True
isChain _ = False

-- | The operator's leading gap (D7): an author break or a comment keeps the
--   break; otherwise the operator stays on the line of its left operand while
--   the right operand's leading fragment fits there, and starts a line at
--   @+2@ when that lets the whole operand be one line.
leadSep :: Maybe Int -> Text -> Doc -> Bool -> Doc -> Doc
leadSep (Just n) _ _ _ _ = Nl n
leadSep Nothing op gap gapBreak d =
  SoftLead jump <> txt op <> gap <> d
  where
    jump
      | gapBreak = -1
      | otherwise = case flatWidth d of
          Just w -> T.length op + 1 + w
          Nothing -> -1

-- | The gap after an operator: a space, unless a comment or a blank line
--   stands between the operator and its right operand, which is a barrier.
operandGap :: R (Doc, Bool)
operandGap = do
  (gap, commented, n) <- slotB False Empty
  pure (if commented || n >= 2 then (gap, True) else (txt " ", False))

dollarChain :: Exp -> (Exp, [Exp])
dollarChain (Exp _ (NDollar f x)) =
  let (h, xs) = dollarChain x in (f, h : xs)
dollarChain e = (e, [])

-- | A chain of backtick operators, which the parser builds left-nested.  A
--   chain that fits is one line; when it does not, every operand starts a line
--   at @+2@ and the operator ends the line that carries the operand before it
--   (D7).
docBacktick :: Exp -> R Doc
docBacktick e = do
  let (firstE, rest) = backtickChain e
  fd <- docExp firstE
  ops <- forM rest $ \(_, x) -> do
    sep <- slot False (txt " ")
    op <- takeTok
    (gap, gapBreak) <- operandGap
    d <- docExp x
    pure (sep <> txt op <> (if gapBreak then gap else Soft) <> d)
  pure $ Base (Group (fd <> Nest 2 (mconcat ops)))

backtickChain :: Exp -> (Exp, [(Text, Exp)])
backtickChain e@(Exp _ (NBacktick op _ _)) = spine op e
backtickChain e = (e, [])

-- | The left spine of one operator: a node of another operator is an operand,
--   not a link, so @a == b && c@ chops at @&&@ and keeps @a == b@ whole.
spine :: Text -> Exp -> (Exp, [(Text, Exp)])
spine top (Exp _ (NBacktick op l r))
  | op == top = let (h, xs) = spine top l in (h, xs <> [(op, r)])
spine _ e = (e, [])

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

-- | A block: statements and the expression they end with.  The whole block is
--   one line when it fits, and one statement per line otherwise (§5.7, D34).
--   A comment or a blank line between two statements is a barrier either way:
--   it keeps its place and the block stays expanded.
docBlock :: Block -> R Doc
docBlock (Block [] e) = docExp e
docBlock b@(Block _ _) = Group <$> docSeqBlock b

docSeqBlock :: Block -> R Doc
docSeqBlock (Block sts e) = docSeq sts e

-- | The lines of a sequence: the separator that stands before each one and
--   the text of the line itself (@;@ included).  The last line is the
--   expression, and has no @;@.  A break the author wrote between two
--   statements is not a decision: the block decides by its own width (D34).
docLines :: [BlockStat] -> Exp -> R [(Doc, Doc)]
docLines sts e = go Empty sts
  where
    go pending [] = do
      d <- docExp e
      pure [(pending, d)]
    go pending (s : ss) = do
      d <- docStat s
      semi <- takeKind TSemi
      sep <- slot False Soft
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
docBindDef (BindDef isRec mq lp e shorthand) = do
  q <- docOptQual mq
  recDoc <- if isRec
    then do
      r <- takeKind (TKW KWRec)
      pure (txt r <> txt " ")
    else pure Empty
  pd <- docParamName lp
  if shorthand
    then pure (q <> recDoc <> pd)
    else do
      eq <- takeKind TAssign
      (vGap, vCommented, _) <- slotB False SoftFill
      vd <- docExp e
      pure (placeValueAt vCommented e vGap
              (q <> recDoc <> pd <> txt " " <> txt eq) vd)

docAssign :: Assign -> R Doc
docAssign (Assign n path e) = do
  nm <- docName n
  ps <- forM path $ \_ -> do
    at <- takeKind TAt
    x <- atomTok
    pure (txt at <> x)
  op <- takeKind TRebind
  (vGap, vCommented, _) <- slotB False SoftFill
  vd <- docExp e
  pure (placeValueAt vCommented e vGap
          (nm <> mconcat ps <> txt " " <> txt op) vd)

-- | @( … )@.  Content that is a statement sequence, or a construct whose
--   expanded form starts its lines at its own base (@under@, @let@), reads as
--   a block: it starts on the @(@ line, the following lines sit one column
--   past the paren, and the paren closes on its own line at the paren's
--   column (D5).  Any other single expression is a grouping: it keeps to the
--   paren, its continuations sit at @+2@ and the closing paren ends its last
--   line (§5.7).  The whole thing is one line when it fits (A1).
docParenBlock :: Block -> R Doc
docParenBlock b@(Block sts e) = do
  k <- peekKind
  case k of
    Just TParenL -> do
      o <- takeKind TParenL
      (gap, commented, n) <- slotB False SoftZero
      lines' <- docLines sts e
      c <- takeKind TParenR
      let barrier = commented || n >= 2
          gapD = if barrier then gap else Empty
          body = case lines' of
            [] -> Empty
            ((p, x) : rest) ->
              (if barrier then p else Empty) <> x
                <> mconcat [sep <> d | (sep, d) <- rest]
          blockD = Group (Base (txt o <> Nest 1 (gapD <> body) <> SoftZero <> txt c))
      case lines' of
        [] -> pure (txt o <> txt c)
        [(_, x)] | not barrier, null sts, not (baseHeaded e) ->
          pure (Group (Base (txt o <> Nest 2 x <> txt c)))
        _ -> pure blockD
    _ -> docSeqBlock b

-- | A construct whose expanded form puts lines at the base of the construct
--   rather than wrapping a continuation: inside a parenthesis it keeps its
--   own shape instead of becoming a grouped expression (D5).
baseHeaded :: Exp -> Bool
baseHeaded e = case expNode e of
  NUnder _ -> True
  NLet {} -> True
  NUsing {} -> True
  _ -> False

-- | @if c then t else f@.  One line when it fits; otherwise each branch sits
--   at @+2@ on its own line and @else@ at the base (A1, D12).  A condition
--   that does not fit on the @if@ line breaks before @then@, which then stands
--   at the base (A5).  An @else if@ keeps to the @else@ and collapses on its
--   own when it fits (A3).  A comment or a blank line in a gap is a barrier
--   and breaks the @if@ too (A4, D9.1).
docIf :: ExpNode -> R Doc
docIf (NIfThenElse c t f) = do
  kw <- takeKind (TKW KWIf)
  cd <- docExp c
  (thenGap, _, _) <- slotB False Soft
  tkw <- takeKind (TKW KWThen)
  tGap <- slot False Soft
  td <- docExp t
  elseGap <- slot False Soft
  ekw <- takeKind (TKW KWElse)
  fd <- case expNode f of
    n2@NIfThenElse {} -> do
      (gap, commented, _) <- slotB False SoftFill
      d <- docIf n2
      pure ((if commented then gap else txt " ") <> d)
    _ -> do
      fGap <- slot False Soft
      d <- docExp f
      pure (Nest 2 (fGap <> d))
  pure $ Group $
    Group (txt kw <> txt " " <> Measured cd <> thenGap <> txt tkw)
      <> Nest 2 (tGap <> td)
      <> elseGap <> txt ekw <> fd
docIf _ = pure Empty

-- | @match e to arms@.  One line when the whole of it fits, however the
--   author broke it (A1); otherwise the head fills over three slots —
--   @match@, the subject and @to@ — and the arms follow it all on one line
--   when they fit there, and stand one per line when they do not (B1).  A
--   subject too long for the @match@ line starts at @+2@ and @to@ ends its
--   last line (B5).  A comment or a blank line in a gap is a barrier: it keeps
--   its place and the match stays expanded (B6).
docMatch :: Exp -> [MatchClause] -> R Doc
docMatch e cs = do
  kw <- takeTok
  -- The parser wraps the subject block in a synthetic @NParen@.  Calling
  -- @docExp@ on that wrapper consumed the @(@ of a unit subject @()@ as if
  -- it were an outer parenthesised block, and then failed inside the unit
  -- literal.  The wrapper has no parentheses of its own, so print the block.
  sd <- case expNode e of
    NParen b -> docBlock b
    _ -> docExp e
  toGap <- slot False SoftFill
  to <- takeKind (TKW KWTo)
  arms <- forM cs $ \c -> do
    sep <- slot False Soft
    d <- docMatchClause c
    pure (sep, d)
  pure $ Group $
    Group (txt kw <> Nest 2 (SoftFill <> Measured sd))
      <> toGap <> txt to <> Hinge <> armBlock arms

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
  bodyGap <- slot False SoftFill
  body <- docBlock block
  let headD = Group (txt bar <> Nest 2 (txt " " <> spaced pds <> aliasD <> guardD))
  pure $ Group (headD <> txt " " <> txt arr <> Nest 2 (bodyGap <> Measured body))

-- | The alias of a clause belongs to the clause, not to each of its
--   alternatives, so it is written once after the last pattern.
clauseAlias :: [Pattern] -> Maybe Text
clauseAlias ps = case reverse ps of
  (MkPattern _ (PAs _ n) : _) -> Just n
  _ -> Nothing

clausePattern :: Pattern -> R Doc
clausePattern (MkPattern _ (PAs p _)) = docPat p
clausePattern p = docPat p

-- | @under E to block handle arms@ (B7).  The head has three shapes: the whole
--   head on the @under@ line; the effect on that line and @to@ at its end, the
--   block at @+2@; or, when the effect does not fit after @under@, @under@
--   alone, the effect at @+2@, @to@ at the base and the block at @+2@ (B8).
--   @handle@ always starts its own line in the expanded form, and the arms
--   follow it all on one line when they fit there, and stand one per line when
--   they do not (B1).
docUnder :: Under -> R Doc
docUnder (Under ec block hcs n t) = do
  kw <- takeTok
  ecD <- docEffCons (EffCons ec)
  toGap <- slot False Soft
  to <- takeKind (TKW KWTo)
  subGap <- slot False Soft
  sd <- docBlock block
  handleGap <- slot False Soft
  hk <- takeKind (TKW KWHandle)
  arms <- forM hcs $ \c -> do
    sep <- slot False Soft
    d <- docHandlerClause c
    pure (sep, d)
  thenArm <- if n == "." then pure [] else do
    sep <- slot False (if null hcs then SoftFill else Soft)
    bar <- takeKind TPipe
    tkw <- takeKind (TKW KWThen)
    nm <- atomTok
    arr <- takeKind TMatchArrow
    body <- docBlock t
    pure [ ( sep
           , Group (txt bar <> txt " " <> txt tkw <> txt " " <> nm <> txt " " <> txt arr
                      <> Nest 2 (SoftFill <> Measured body)) ) ]
  pure $ Group $
    Group ( Group (txt kw <> Nest 2 (SoftFill <> Measured ecD) <> toGap <> txt to)
              <> Nest 2 (subGap <> Measured sd) )
      <> Hinge <> handleGap <> txt hk <> armBlock (arms <> thenArm)

docHandlerClause :: HandlerClause -> R Doc
docHandlerClause (HandlerClause op ns block) = do
  bar <- takeKind TPipe
  nm <- docName op
  args <- mapM (const atomTok) ns
  arr <- takeKind TMatchArrow
  bodyGap <- slot False SoftFill
  body <- docBlock block
  let headD = Group (txt bar <> txt " " <> nm
                <> Nest 2 (mconcat (map (\a -> Soft <> a) args)))
  pure $ Group (headD <> txt " " <> txt arr <> Nest 2 (bodyGap <> Measured body))

-- ---------------------------------------------------------------------------
-- Declarations
-- ---------------------------------------------------------------------------

-- | The separator between two names of a list.  A comment or a blank line
--   ends the line; otherwise the list decides by its own width (§5.1, §5.2,
--   §9.1).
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
      pure $ if not (docNull pre) || n >= 2 then pre <> Nl (max 1 n) else pre <> Soft

-- | The items of a name list: one line when the list fits, one name per line
--   otherwise, and a comment or a blank line in a gap is a barrier (§5.1).
groupedList :: [a] -> (a -> R Doc) -> R Doc
groupedList xs f = go True xs
  where
    go _ [] = pure Empty
    go first (x : rest) = do
      pre <- if first then pure Empty else listSep
      d <- f x
      more <- go False rest
      pure (pre <> d <> more)

-- | @[a b c]@: the export list of a module and the names of an import (D15).
docNameList :: [ExportDecl] -> R Doc
docNameList ds = do
  o <- takeKind TSquareL
  gap <- slot False SoftZero
  items <- groupedList ds docExport
  cGap <- slot False SoftZero
  c <- takeKind TSquareR
  pure $ Group $ Base (txt o <> Nest 2 (gap <> items) <> cGap <> txt c)

docExportItems :: [ExportItem] -> R Doc
docExportItems ds = do
  o <- takeKind TSquareL
  gap <- slot False SoftZero
  items <- groupedList ds docExportItem
  cGap <- slot False SoftZero
  c <- takeKind TSquareR
  pure $ Group $ Base (txt o <> Nest 2 (gap <> items) <> cGap <> txt c)

docExportItem :: ExportItem -> R Doc
docExportItem = \case
  ExportName ed -> docExport ed
  ExportModuleItem _ mpkg m es _ -> do
    pkgD <- case mpkg of
      Nothing -> pure Empty
      Just _ -> do
        at <- takeKind TAt
        p <- atomTok
        pure (txt at <> p <> txt " ")
    nm <- docName m
    o <- takeKind TSquareL
    gap <- slot False SoftZero
    items <- groupedList es docExport
    cGap <- slot False SoftZero
    c <- takeKind TSquareR
    pure $ Group $ pkgD <> nm <> txt " "
      <> Base (txt o <> Nest 2 (gap <> items) <> cGap <> txt c)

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

docEnumField :: (Maybe ConstantQualifier, Text, Typ) -> R Doc
docEnumField (mq, _, ty) = do
  o <- takeKind TParenL
  q <- docOptQual mq
  nm <- atomTok
  sep <- optionalColon
  t <- docTyp ty
  c <- takeKind TParenR
  pure (txt o <> q <> nm <> sep <> t <> txt c)

docEnumCase :: EnumCase -> R Doc
docEnumCase (EnumCase _ n fields _) = do
  bar <- takeKind TPipe
  nm <- docName n
  fs <- mapM docEnumField fields
  pure $ Group $ txt bar <> txt " " <> nm <> Nest 2 (mconcat (map (\f -> Soft <> f) fs))

docEffectOp :: EffectOp -> R Doc
docEffectOp (EffectOp _ _ (Funct i o r) _) = do
  nm <- atomTok
  docOpSignature nm i o r

docForeignOp :: ForeignOperation -> R Doc
docForeignOp (ForeignOperation _ _ _ (Funct i o r) _) = do
  sym <- atomTok
  as <- takeKind (TKW KWAs)
  nm <- atomTok
  docOpSignature (sym <> txt " " <> txt as <> txt " " <> nm) i o r

docOpSignature :: Doc -> Typ -> Typ -> EffRow -> R Doc
docOpSignature nm i o r = do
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
  TypeDef _ n tps ty _ -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    eq <- takeKind TAssign
    tyD <- docTyp ty
    pure $ Group $ txt kw <> txt " " <> nm <> beforeParams tps ts
      <> txt " " <> txt eq <> txt " " <> tyD
  RowDef _ n tps row _ -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    eq <- takeKind TAssign
    rowD <- docEffRow row
    pure $ Group $ txt kw <> txt " " <> nm <> beforeParams tps ts
      <> txt " " <> txt eq <> txt " " <> rowD
  EnumDef _ n tps cases _ -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    cds <- forM cases $ \c -> do
      sep <- slot False Soft
      d <- docEnumCase c
      pure (sep <> d)
    pure $ Group $ txt kw <> txt " " <> nm <> beforeParams tps ts <> mconcat cds
  EffectDef _ n tps ops _ -> do
    kw <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    ods <- forM ops $ \op -> do
      sep <- slot False (Nl 1)
      d <- docEffectOp op
      semi <- optSep TSemi
      pure (sep <> d <> semi)
    sep <- slot False (Nl 1)
    end <- takeTok
    pure $ txt kw <> txt " " <> nm <> beforeParams tps ts
      <> Nest 2 (mconcat ods)
      <> sep <> txt end
  ForeignEffectDef _ _ n ops _ -> do
    kw <- takeTok
    lib <- atomTok
    eff <- takeTok
    nm <- docName n
    ods <- forM ops $ \op -> do
      sep <- slot False (Nl 1)
      d <- docForeignOp op
      semi <- optSep TSemi
      pure (sep <> d <> semi)
    sep <- slot False (Nl 1)
    end <- takeTok
    pure $ txt kw <> txt " " <> lib <> txt " " <> txt eff <> txt " " <> nm
      <> Nest 2 (mconcat ods)
      <> sep <> txt end
  ForeignTypeDef _ _ n close _ -> do
    kw <- takeTok
    lib <- atomTok
    tykw <- takeTok
    nm <- docName n
    cl <- docName close
    pure $ txt kw <> txt " " <> lib <> txt " " <> txt tykw <> txt " " <> nm
      <> txt " " <> cl
  OpaqueTypeDef _ n tps ty _ -> do
    kwo <- takeTok
    kwt <- takeTok
    nm <- docName n
    ts <- docTypeParams tps
    eq <- takeKind TAssign
    tyD <- docTyp ty
    pure $ Group $ txt kwo <> txt " " <> txt kwt <> txt " " <> nm
      <> beforeParams tps ts <> txt " " <> txt eq <> txt " " <> tyD
  FunctDef _ n tps eps args row ty body _ -> docFunct n tps eps args row ty body
  ConstDef _ n ty e _ -> do
    modKw <- takeTok
    valKw <- takeKind (TKW KWVal)
    nm <- docName n
    colon <- takeKind TColon
    tyD <- docTyp ty
    eq <- takeKind TAssign
    eD <- docExp e
    pure $ Group $ txt modKw <> txt " " <> txt valKw <> txt " " <> nm
      <> txt " " <> txt colon <> txt " " <> tyD
      <> txt " " <> txt eq <> txt " " <> eD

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
  (bodyGap, bodyCommented, _) <- slotB False (Nl 1)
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
  LPRec lp -> do
    r <- takeKind (TKW KWRec)
    d <- docLetParam lp
    pure (txt r <> txt " " <> d)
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
docLetRecordProp (AtomLetPatternRecordProp mq lp alp) = do
  q <- docOptQual mq
  pd <- docLetParam lp
  v <- case alp of
    Nothing -> pure Empty
    Just a -> do
      eq <- takeKind TAssign
      d <- docLetAtom a
      pure (txt " " <> txt eq <> txt " " <> d)
  pure (q <> pd <> v)

-- | @let p = e in body@: the value follows @=@ on the same line when it fits
--   there, and the body follows @in@ at the base of the @let@ (D30).
docLet :: LetPattern -> Exp -> Exp -> R Doc
docLet lp w b = do
  kw <- takeKind (TKW KWLet)
  pd <- docLetPat lp
  docBinding kw pd w b

docUsing :: Text -> Exp -> Exp -> R Doc
docUsing n w b = do
  kw <- takeKind (TKW KWUsing)
  nm <- docName n
  docBinding kw nm w b

docBinding :: Text -> Doc -> Exp -> Exp -> R Doc
docBinding kw pd w b = do
  eq <- takeKind TAssign
  (vGap, vCommented, vn) <- slotB False SoftFill
  vd <- docExp w
  inkw <- takeKind (TKW KWIn)
  bGap <- slot False SoftFill
  bd <- docExp b
  pure $ Group $ placeValueAt (vCommented || vn >= 2) w vGap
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
  st <- get
  let env = stEnv st
      leading =
        stCIx st < V.length (envCmts env)
          && cmStart (envCmts env V.! stCIx st) < envOff env V.! stIx st
  pre <- if leading then slot False Empty else pure Empty
  hd <- docHeader header
  body <- forM decls $ \d -> slotDoc True (Nl 1) (docDecl d)
  pure (pre <> hd <> mconcat body)

docHeader :: ModuleHeader -> R Doc
docHeader (ModuleHeader n imports _ _ exports _ _ _) = do
  kw <- takeKind (TKW KWModule)
  nm <- docName n
  exD <- case exports of
    Nothing -> pure Empty
    Just ds -> do
      list <- docExportItems ds
      pure (txt " " <> list)
  imps <- forM imports $ \im -> slotDoc True (Nl 1) (docImport im)
  pure (Group (txt kw <> txt " " <> nm <> exD) <> mconcat imps)

-- | One @import@ line (D15).
docImport :: ImportDecl -> R Doc
docImport (ImportDecl _ scope scopeAlias munit) = do
  kw <- takeKind (TKW KWImport)
  scopeD <- case scope of
    Nothing -> pure Empty
    Just (ImportNative) -> do
      at <- takeKind TAt
      nm <- atomTok
      pure (txt " " <> txt at <> nm)
    Just (ImportPackage p) -> do
      at <- takeKind TAt
      nm <- docName p
      pure (txt " " <> txt at <> nm)
  aliasD <- case scopeAlias of
    Nothing -> pure Empty
    Just a -> do
      asKw <- takeKind (TKW KWAs)
      nm <- docName a
      pure (txt " " <> txt asKw <> txt " " <> nm)
  unitD <- case munit of
    Nothing -> pure Empty
    Just u -> (txt " " <>) <$> docImportUnit u
  pure (txt kw <> scopeD <> aliasD <> unitD)

docImportUnit :: ImportUnit -> R Doc
docImportUnit = \case
  ImportModule n alias names -> do
    nm <- docName n
    aliasD <- case alias of
      Nothing -> pure Empty
      Just a -> do
        asKw <- takeKind (TKW KWAs)
        an <- docName a
        pure (txt " " <> txt asKw <> txt " " <> an)
    namesD <- case names of
      Nothing -> pure Empty
      Just ns -> (txt " " <>) <$> docImportNames ns
    pure (nm <> aliasD <> namesD)
  ImportDir _ us -> do
    q <- atomTok
    o <- takeKind TSquareL
    gap <- slot False SoftZero
    units <- groupedList us docImportUnit
    cGap <- slot False SoftZero
    c <- takeKind TSquareR
    pure $ Group $ Base (q <> txt " " <> txt o
      <> Nest 2 (gap <> units) <> cGap <> txt c)

docImportNames :: ImportNames -> R Doc
docImportNames = \case
  ImportSelect ds -> docNameList ds
  ImportWildcard -> do
    o <- takeKind TSquareL
    gap1 <- slot False SoftZero
    u <- takeKind TUnderscore
    gap2 <- slot False SoftZero
    c <- takeKind TSquareR
    pure $ Group $ Base (txt o <> gap1 <> txt u <> gap2 <> txt c)

-- ---------------------------------------------------------------------------
-- Hover signatures
-- ---------------------------------------------------------------------------

-- | Render a source type with the canonical width and explicit line breaks.
--   The signature keeps its source spelling: type aliases stay named and the
--   syntax is the same one the parser read.
formatHoverType :: Typ -> Text
formatHoverType = renderHover . astHoverTypeDoc

-- | Render an elaborated type with the same explicit layout.  Used for local
--   binders, expressions and syntax targets, which have no source spelling of
--   their own.
formatHoverCoreType :: Types.Typ -> Text
formatHoverCoreType = renderHover . coreHoverTypeDoc

-- | Render a declaration hover signature in source spelling.  Functions and
--   constants have their own scheme presentation in the language server; the
--   remaining declaration kinds are declarations as written.
formatHoverDeclaration :: TopLevelStat -> Text
formatHoverDeclaration = renderHover . astHoverDeclarationDoc

renderHover :: Doc -> Text
renderHover doc = finish (renderDoc canonicalWidth doc)

hoverSep :: Text -> [Doc] -> Doc
hoverSep _ [] = Empty
hoverSep _ [d] = d
hoverSep sep (d : ds) = d <> txt sep <> Soft <> hoverSep sep ds

hoverSpaced :: [Doc] -> Doc
hoverSpaced [] = Empty
hoverSpaced [d] = d
hoverSpaced (d : ds) = d <> Soft <> hoverSpaced ds

hoverEnclosed :: Text -> Text -> [Doc] -> Doc
hoverEnclosed open close items =
  Group $ Base $
    txt open
      <> Nest 2 (SoftZero <> hoverSep ";" items)
      <> SoftZero <> txt close

astHoverTypeDoc :: Typ -> Doc
astHoverTypeDoc = \case
  TFlat n -> txt n
  TCScalar c -> txt (pretty c)
  TNil -> txt "()"
  TArray t -> hoverEnclosed "[" "]" [astHoverTypeDoc t]
  TParen t -> case flattenHoverPair t of
    Just ts ->
      Group $ txt "(" <> Nest 1 (hoverSep "," (map astHoverTypeDoc ts))
        <> SoftZero <> txt ")"
    Nothing -> txt "(" <> astHoverTypeDoc t <> txt ")"
  TPair l r -> Group $ hoverSep "," [astHoverTypeDoc l, astHoverTypeDoc r]
  t0@(TFunct _) -> astHoverFunctDoc t0
  TRecord (RecordTyp ps) ->
    hoverEnclosed "#{" "}" (map astHoverRecordPropDoc ps)
  TPending t r -> astHoverTypeDoc t <> txt "@" <> astHoverRowDoc r
  TForall tps eps t ->
    let headDoc = txt "forall " <> astHoverTypeParams tps
          <> astHoverEffParams eps <> txt " ==>"
    in Group $ headDoc <> Soft <> astHoverTypeDoc t
  TVar v -> txt v
  TGenericAlias n apps -> txt n <> astHoverTypeApps apps

flattenHoverPair :: Typ -> Maybe [Typ]
flattenHoverPair = \case
  TPair l r -> (l :) <$> flattenHoverPair r
  _ -> Nothing

astHoverFunctDoc :: Typ -> Doc
astHoverFunctDoc t0 = Group $ first
  <> Nest 2 (mconcat [Soft <> txt "-> " <> rowD <> d | (rowD, d) <- rest])
  where
    (first, rest) = collect t0

    collect (TFunct (Funct i o r)) =
      let (next, more) = collect o
          rowD
            | isEmptyHoverRow r = Empty
            | otherwise = astHoverRowDoc r <> txt " "
      in (astHoverTypeDoc i, (rowD, next) : more)
    collect t = (astHoverTypeDoc t, [])

isEmptyHoverRow :: EffRow -> Bool
isEmptyHoverRow = \case
  ERSugar [] Nothing -> True
  _ -> False

astHoverRecordPropDoc :: RecordTypProp -> Doc
astHoverRecordPropDoc (RecordTypProp _ mq n t _) =
  txt (maybe "val" pretty mq) <> txt " " <> txt n <> txt " : "
    <> astHoverTypeDoc t

astHoverTypeApps :: TypeApps -> Doc
astHoverTypeApps (TypeApps []) = txt "#[]"
astHoverTypeApps (TypeApps args) =
  hoverEnclosed "#[" "]" (map astHoverTypeArgDoc args)

astHoverTypeArgDoc :: TypeArg -> Doc
astHoverTypeArgDoc = \case
  TAFlat n -> txt n
  TACScalar c -> txt (pretty c)
  TANil -> txt "()"
  TAArray t -> hoverEnclosed "[" "]" [astHoverTypeArgDoc t]
  TAParen t -> txt "(" <> astHoverTypeArgDoc t <> txt ")"
  TAPair l r -> Group $ hoverSep "," [astHoverTypeArgDoc l, astHoverTypeArgDoc r]
  TAFunct i o ->
    Group $ astHoverTypeArgDoc i
      <> Nest 2 (Soft <> txt "-> " <> astHoverTypeArgDoc o)
  TARecord (RecordTypeArg props) ->
    hoverEnclosed "#{" "}"
      [ txt (maybe "val" pretty mq) <> txt " " <> txt n <> txt " : "
          <> astHoverTypeArgDoc t
      | RecordTypeArgProp mq n t <- props
      ]
  TAMeta v -> txt v
  TAGenericAlias n apps -> txt n <> astHoverTypeApps apps

astHoverTypeParams :: TypeParams -> Doc
astHoverTypeParams (TypeParams []) = Empty
astHoverTypeParams (TypeParams ts) =
  Group $ txt "[" <> Nest 2 (SoftZero <> hoverSpaced (map txt ts))
    <> SoftZero <> txt "]"

astHoverEffParams :: EffParams -> Doc
astHoverEffParams (EffParams [] []) = Empty
astHoverEffParams (EffParams es rs) =
  txt "{" <> hoverSpaced (map txt es)
    <> (if null rs then Empty else txt " | " <> hoverSpaced (map txt rs))
    <> txt "}"

astHoverRowDoc :: EffRow -> Doc
astHoverRowDoc = \case
  ERVar v -> txt ("`" <> v)
  ERAlias n Nothing -> txt n
  ERAlias n (Just apps) -> txt n <> astHoverTypeApps apps
  ERSugar entries tailVar ->
    let body = hoverSep ";" (map astHoverRowEntryDoc entries)
        tailPart = case tailVar of
          Nothing -> Empty
          Just v
            | null entries -> txt " | `" <> txt v
            | otherwise -> Soft <> txt "| `" <> txt v
    in Group $ Base $
      txt "{" <> Nest 2 (SoftZero <> body <> tailPart) <> SoftZero <> txt "}"

astHoverRowEntryDoc :: EffRowEntry -> Doc
astHoverRowEntryDoc = \case
  EREEffCons (EffCons (ECons n apps)) -> txt n <> maybe Empty astHoverTypeApps apps
  EREEffCons (EVar v) -> txt ("`" <> v)
  EREEffRow r -> txt "..." <> astHoverRowDoc r

astHoverDeclarationDoc :: TopLevelStat -> Doc
astHoverDeclarationDoc = \case
  TypeDef _ n ts t _ ->
    Group $ txt "type " <> txt n <> astHoverDeclParams ts
      <> txt " = " <> astHoverTypeDoc t
  OpaqueTypeDef _ n ts t _ ->
    Group $ txt "opaque type " <> txt n <> astHoverDeclParams ts
      <> txt " = " <> astHoverTypeDoc t
  RowDef _ n ts row _ ->
    Group $ txt "row " <> txt n <> astHoverDeclParams ts
      <> txt " = " <> astHoverRowDoc row
  EnumDef _ n ts cases _ ->
    Group $ txt "enum " <> txt n <> astHoverEnumParams ts
      <> mconcat [Soft <> astHoverEnumCaseDoc c | c <- cases]
  EffectDef _ n ts ops _ ->
    Group $ txt "effect " <> txt n <> astHoverDeclParams ts
      <> Nest 2 (hoverOpsDoc [ txt opName <> txt " : " <> astHoverFunctDoc (TFunct f)
                             | EffectOp _ opName f _ <- ops
                             ])
      <> Soft <> txt "end"
  ForeignEffectDef _ lib n ops _ ->
    Group $ txt "foreign '" <> txt lib <> txt "' effect " <> txt n
      <> Nest 2 (hoverOpsDoc
          [ txt "'" <> txt sym <> txt "' as " <> txt opName <> txt " : "
              <> astHoverFunctDoc (TFunct f)
          | ForeignOperation _ sym opName f _ <- ops
          ])
      <> Soft <> txt "end"
  ForeignTypeDef _ lib n close _ ->
    Group $ txt "foreign '" <> txt lib <> txt "'"
      <> Soft <> txt "type " <> txt n <> txt " " <> txt close
  stat@(FunctDef {}) -> txt (pretty stat)
  ConstDef _ _ t _ _ -> astHoverTypeDoc t

astHoverDeclParams :: TypeParams -> Doc
astHoverDeclParams (TypeParams []) = Empty
astHoverDeclParams (TypeParams ts) = txt " [" <> txt (T.unwords ts) <> txt "]"

astHoverEnumParams :: TypeParams -> Doc
astHoverEnumParams (TypeParams []) = Empty
astHoverEnumParams (TypeParams ts) = txt "[" <> txt (T.unwords ts) <> txt "]"

astHoverEnumCaseDoc :: EnumCase -> Doc
astHoverEnumCaseDoc (EnumCase _ n fields _) =
  Group $ txt "| " <> txt n
    <> Nest 2 (mconcat [Soft <> astHoverEnumFieldDoc field | field <- fields])
  where
    astHoverEnumFieldDoc (mq, f, t) =
      txt "(" <> txt (maybe "val" pretty mq) <> txt " " <> txt f
        <> txt " : " <> astHoverTypeDoc t <> txt ")"

hoverOpsDoc :: [Doc] -> Doc
hoverOpsDoc [] = Empty
hoverOpsDoc [d] = Soft <> d
hoverOpsDoc (d : ds) = Soft <> d <> txt ";" <> hoverOpsDoc ds

coreHoverTypeDoc :: Types.Typ -> Doc
coreHoverTypeDoc = \case
  Types.TInt -> txt "Int"
  Types.TFloat -> txt "Float"
  Types.TBoolean -> txt "Boolean"
  Types.TString -> txt "String"
  Types.TBytes -> txt "Bytes"
  Types.TNil -> txt "()"
  Types.TNothing -> txt "Nothing"
  Types.TCScalar c -> txt (pretty c)
  Types.TFlat n -> txt n
  Types.TArray t r ->
    hoverEnclosed "[" "]" [coreHoverTypeDoc t] <> coreHoverPending r
  Types.TPair l r fx ->
    Group (txt "(" <> Nest 1 (hoverSep "," [coreHoverTypeDoc l, coreHoverTypeDoc r])
      <> SoftZero <> txt ")")
      <> coreHoverPending fx
  Types.TFunct f -> coreHoverFunctDoc f
  Types.TRecord props r ->
    coreHoverRecordDoc props <> coreHoverPending r
  Types.TEnum n args -> coreHoverNamedType n args
  Types.TOpaque _ n args -> coreHoverNamedType n args
  Types.TForeign _ n -> txt n
  Types.TForall ts es rs els rls t ->
    let parts =
          [ "forall "
          , if null ts then "" else "[" <> T.unwords (map Types.tasteDisplay ts) <> "]"
          , if null es && null rs then "" else T.concat
              [ "{", T.unwords (map Types.tasteDisplay es)
              , if null rs then "" else " | " <> T.unwords (map Types.tasteDisplay rs)
              , "}"
              ]
          , case (Map.elems els, Map.elems rls) of
              ([], []) -> ""
              (els', []) -> T.concat [" to {", T.pack (show els'), "}"]
              ([], rls') -> T.concat [" to {|", T.pack (show rls'), "}"]
              (els', rls') -> T.concat [" to {|", T.pack (show els'), " | ", T.pack (show rls'), "}"]
          , " ==>"
          ]
        headDoc = txt (T.concat parts)
    in if null ts && null es && null rs && Map.null els && Map.null rls
         then coreHoverTypeDoc t
         else Group $ headDoc <> Soft <> coreHoverTypeDoc t
  Types.TVar n -> txt (Types.tasteDisplay n)

coreHoverNamedType :: Text -> [Types.TypeArg] -> Doc
coreHoverNamedType n args
  | null args = txt n
  | otherwise = txt n <> hoverEnclosed "#[" "]" (map coreHoverTypeArgDoc args)

coreHoverFunctDoc :: Types.Funct -> Doc
coreHoverFunctDoc (Types.Funct i o r) =
  Group $ coreHoverTypeDoc i
    <> Nest 2 (Soft <> txt "-> " <> rowD <> next
        <> mconcat [Soft <> txt "-> " <> moreRow <> d | (moreRow, d) <- rest])
  where
    rowD
      | isEmptyCoreRow r = Empty
      | otherwise = coreHoverRowDoc r <> txt " "
    (next, rest) = collect o

    collect (Types.TFunct (Types.Funct j k r2)) =
      let (next', more) = collect k
          rowD2
            | isEmptyCoreRow r2 = Empty
            | otherwise = coreHoverRowDoc r2 <> txt " "
      in (coreHoverTypeDoc j, (rowD2, next') : more)
    collect t = (coreHoverTypeDoc t, [])

isEmptyCoreRow :: Types.EffRow -> Bool
isEmptyCoreRow = \case
  Types.RClosed [] -> True
  _ -> False

coreHoverRecordDoc :: [Types.TRecordProp] -> Doc
coreHoverRecordDoc props =
  hoverEnclosed "#{" "}"
    [ txt (pretty m) <> txt " " <> txt n <> txt " : " <> coreHoverTypeDoc t
    | Types.TRecordProp m n t _ _ <- props
    ]

coreHoverPending :: Types.EffRow -> Doc
coreHoverPending = \case
  Types.RClosed [] -> Empty
  r -> txt "@" <> coreHoverRowDoc r

coreHoverRowDoc :: Types.EffRow -> Doc
coreHoverRowDoc = \case
  Types.RClosed cons -> hoverBraces (map coreHoverEffConsDoc cons) Empty
  Types.ROpen cons t ->
    hoverBraces (map coreHoverEffConsDoc cons)
      ((if null cons then txt " | `" else Soft <> txt "| `")
        <> txt (Types.tasteDisplay t))
  Types.RVar t -> txt ("`" <> Types.tasteDisplay t)

hoverBraces :: [Doc] -> Doc -> Doc
hoverBraces cons tailPart =
  Group $ Base $
    txt "{" <> Nest 2 (SoftZero <> hoverSep ";" cons <> tailPart)
      <> SoftZero <> txt "}"

coreHoverEffConsDoc :: Types.EffCons -> Doc
coreHoverEffConsDoc = \case
  Types.EffCons (Types.ECons n args)
    | null args -> txt n
    | otherwise -> txt n <> txt "[" <> hoverSep ";" (map coreHoverTypeArgDoc args) <> txt "]"
  Types.EVar t -> txt ("`" <> Types.tasteDisplay t)

coreHoverTypeArgDoc :: Types.TypeArg -> Doc
coreHoverTypeArgDoc = \case
  Types.TAInt -> txt "Int"
  Types.TAFloat -> txt "Float"
  Types.TABoolean -> txt "Boolean"
  Types.TAString -> txt "String"
  Types.TABytes -> txt "Bytes"
  Types.TANil -> txt "()"
  Types.TANothing -> txt "Nothing"
  Types.TACScalar c -> txt (pretty c)
  Types.TAFlat n -> txt n
  Types.TAArray t -> hoverEnclosed "[" "]" [coreHoverTypeArgDoc t]
  Types.TAPair l r ->
    Group (txt "(" <> Nest 1 (hoverSep "," [coreHoverTypeArgDoc l, coreHoverTypeArgDoc r])
      <> SoftZero <> txt ")")
  Types.TAFunct i o ->
    Group $ coreHoverTypeArgDoc i
      <> Nest 2 (Soft <> txt "-> " <> coreHoverTypeArgDoc o)
  Types.TARecord props ->
    hoverEnclosed "#{" "}"
      [ txt (pretty m) <> txt " " <> txt n <> txt " : " <> coreHoverTypeArgDoc t
      | Types.TARecordProp m n t <- props
      ]
  Types.TAEnum n args -> coreHoverNamedType n args
  Types.TAOpaque _ n args -> coreHoverNamedType n args
  Types.TAForeign _ n -> txt n
  Types.TAVar v -> txt (Types.tasteDisplay v)
