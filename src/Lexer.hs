{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module Lexer (
  Token(..),
  LToken(..),
  Keyword(..),
  keywordNames,
  tokens,
  lexFile,
  lexFileWithComments,
  Comment(..),
  CommentKind(..),
  token
)
where
import Data.Void
import Control.Monad.State.Strict (StateT, runStateT, modify')
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Text(Text)
import qualified Data.Text as T

import Text.Megaparsec(Parsec, choice, some, (<|>), MonadParsec (notFollowedBy, try, eof), satisfy, oneOf, between, optional, many, manyTill, anySingle, SourcePos(..), unPos, getSourcePos, getParserState, runParser, State (stateInput), ParseErrorBundle)
import Text.Megaparsec.Char(space1, char, string)
import qualified Text.Megaparsec.Char.Lexer as L
import GHC.Unicode (isAlphaNum, isDigit, isHexDigit)
import Data.Maybe (fromMaybe)
import Data.Scientific (Scientific, scientific)
import Data.Char (digitToInt)
import Data.Functor (($>), void)
import Utils (Pretty (..))

-- | A comment as the lexer saw it.  The body excludes the comment markers;
--   line comments are one comment per line, block comments keep their
--   internal newlines and indentation.  Columns are one-based and the end
--   position points just after the comment.
data CommentKind = LineComment | BlockComment
  deriving (Eq, Show)

data Comment = Comment
  { cmKind        :: CommentKind
  , cmStartLine   :: Int
  , cmStartColumn :: Int
  , cmEndLine     :: Int
  , cmEndColumn   :: Int
  , cmBody        :: Text
  } deriving (Eq, Show)

-- | The lexer carries its comments in a side channel: the token stream still
--   skips comments exactly as before, while 'lexFileWithComments' returns
--   what was skipped.
type Lexer = StateT [Comment] (Parsec Void Text)

tokens :: Lexer [LToken]
tokens = between sc eof $ many locatedToken

-- | The whole grammar, used when 'tokens' cannot read the file: an
--   unexpected character is reported by every spelling that could have stood
--   there, and a token the groups do not know is still read.
tokensFull :: Lexer [LToken]
tokensFull = between sc eof $ many locatedTokenFull

-- | Lex a file.  The grouped lexer runs first; a failure re-runs the whole
--   grammar, so the message is the one this lexer has always produced and a
--   miss in the grouping costs a second pass, never a meaning.
lexFile :: FilePath -> Text -> Either (ParseErrorBundle Text Void) [LToken]
lexFile file input = fst <$> lexFileWithComments file input

-- | Lex a file and return the comments the lexer skipped alongside the
--   tokens.  Comments are in source order.
lexFileWithComments :: FilePath -> Text -> Either (ParseErrorBundle Text Void) ([LToken], [Comment])
lexFileWithComments file input =
  case runParser (runStateT tokens []) file input of
    Right (ts, cs) -> Right (ts, reverse cs)
    Left _ -> do
      (ts, cs) <- runParser (runStateT tokensFull []) file input
      pure (ts, reverse cs)

sc :: Lexer ()
sc = () <$ many (void space1 <|> lineCommentTok <|> blockCommentTok)

lineCommentTok :: Lexer ()
lineCommentTok = do
  start <- getSourcePos
  _ <- string "//|"
  body <- many (satisfy (/= '\n'))
  end <- getSourcePos
  -- A CRLF file leaves the carriage return at the end of the body; it is
  -- part of the line ending, not the comment text.
  let clean = T.dropWhileEnd (== '\r') (T.pack body)
  modify' (Comment LineComment
    (unPos (sourceLine start)) (unPos (sourceColumn start))
    (unPos (sourceLine end)) (unPos (sourceColumn end))
    clean :)

blockCommentTok :: Lexer ()
blockCommentTok = do
  start <- getSourcePos
  _ <- string "/|"
  body <- manyTill anySingle (string "|\\")
  end <- getSourcePos
  let clean = T.replace "\r" "\n" (T.replace "\r\n" "\n" (T.pack body))
  modify' (Comment BlockComment
    (unPos (sourceLine start)) (unPos (sourceColumn start))
    (unPos (sourceLine end)) (unPos (sourceColumn end))
    clean :)

lexeme :: Lexer a -> Lexer a
lexeme = L.lexeme sc

sym :: Text -> Token -> Lexer Token
sym s t = t <$ L.symbol sc s

kw :: Text -> Keyword -> Lexer Token
kw s k = lexeme $ TKW k <$ try (string s <* notFollowedBy wordChar)

digit, hexDigit :: Lexer Char

digit = satisfy isDigit
hexDigit = satisfy isHexDigit

stripUnderscore :: String -> String
stripUnderscore = filter (/= '_')

parseDecInt :: String -> Integer
parseDecInt =
  foldl (\acc d -> acc * 10 + fromIntegral (digitToInt d)) 0
  . stripUnderscore

parseHexInt :: String -> Integer
parseHexInt =
  foldl (\acc d -> acc * 16 + fromIntegral (digitToInt d)) 0
  . stripUnderscore

intDigitPart :: Lexer String
intDigitPart = do
  prefix <- some digit
  suffix <- many $ char '_' *> some digit
  pure $ prefix <> concat suffix

hexIntDigitPart :: Lexer String
hexIntDigitPart = do
  prefix <- some hexDigit
  suffix <- many $ char '_' *> some hexDigit
  pure $ prefix <> concat suffix

exponentPart :: Lexer String
exponentPart = do
  e <- oneOf ['e', 'E']
  s <- optional $ oneOf ['+', '-']
  ds <- some digit
  pure $ e : maybe "" pure s <> ds

hexExponentPart :: Lexer String
hexExponentPart = do
  p <- oneOf ['p','P']
  s <- optional $ oneOf ['+', '-']
  ds <- some digit
  pure $ p : maybe "" pure s <> ds

parseExponent :: String -> Int
parseExponent [] = 0
parseExponent (_:rest) =
  case rest of
    '-':ds -> negate (parseDecDigits ds)
    '+':ds -> parseDecDigits ds
    ds     -> parseDecDigits ds

-- | The digits of an exponent.  They are produced by @some digit@, so the input
--   is known to be decimal; reading them with a fold keeps the function total
--   instead of relying on 'read'.
parseDecDigits :: String -> Int
parseDecDigits = foldl (\acc d -> acc * 10 + digitToInt d) 0

intLiteral :: Lexer Integer
intLiteral = lexeme $ parseDecInt <$> intDigitPart

hexIntLiteral :: Lexer Integer
hexIntLiteral = lexeme $ char '0' *> oneOf ['x', 'X'] *> (parseHexInt <$> hexIntDigitPart)

floatLiteral :: Lexer Scientific
floatLiteral = lexeme $ do
  a <- intDigitPart
  choice [
    do
      _ <- char '.'
      b <- intDigitPart
      e <- optional exponentPart

      let mantissa = parseDecInt $ a <> b
          scale    = negate $ length $ stripUnderscore b
          base     = scientific mantissa scale

      pure $ maybe base (\ex -> base * (10 ^^ parseExponent ex)) e,
    do
      e <- exponentPart
      pure $ scientific (parseDecInt a) 0 * (10 ^^ parseExponent e)
    ]

hexFloatLiteral :: Lexer Scientific
hexFloatLiteral = lexeme $ do
  _ <- char '0'
  _ <- oneOf ['x', 'X']
  (a, b) <- choice [
    do
      a <- optional hexIntDigitPart
      _ <- char '.'
      (,) (fromMaybe "" a) <$> hexIntDigitPart,
    do (, "") <$> hexIntDigitPart
    ]
  e <- hexExponentPart

  let
    mantissa = parseHexInt $ a <> b
    fracLen  = length $ stripUnderscore b
    base     = scientific mantissa $ (-4) * fracLen
    exp2     = parseExponent e

  pure $ base * (2 ^^ exp2)


-- | Characters that may occur in a name.  An operator is just a name whose
--   characters come from this set, so @+@, @<=@, @|>@ and @<|@ are names, and
--   the lexer needs no special case for any of them.  A name that starts with
--   an operator character consists of operator characters only, so @|val@ is
--   the pipe followed by @val@, not one name.  A lone @|@ is not a name: it is
--   the pipe that separates a record from its base and a row from its tail, so
--   'name' maps exactly that one back to 'TPipe'.
operatorChar :: Char -> Bool
operatorChar = (`elem` ("+/%|&^~<=>.*!?-" :: String))

normalChar :: Char -> Bool
normalChar c = isAlphaNum c || c == '_' || operatorChar c

wordChar :: Lexer Char
wordChar = satisfy normalChar

nameText :: Lexer Text
nameText = do
  c <- wordChar
  rest <-
    if isAlphaNum c || c == '_'
      then many wordChar
      else many (satisfy operatorChar)
  pure $ T.pack (c : rest)

name :: Lexer Token
name = lexeme $ do
  t <- nameText
  pure $ if t == "|" then TPipe else TName t

tvar :: Lexer Token
tvar = lexeme $ TTVar <$> (char '`' *> nameText)

infixName :: Lexer Token
infixName = lexeme $ do
  _ <- char '`'
  first <- nameText
  rest <- many (try (char ':' *> char ':' *> nameText))
  _ <- char '`'
  pure $ TInfixName (T.intercalate "::" (first : rest))

locatedToken :: Lexer LToken
locatedToken = LToken <$> getSourcePos <*> token

locatedTokenFull :: Lexer LToken
locatedTokenFull = LToken <$> getSourcePos <*> tokenFull

token :: Lexer Token
token = do
  st <- getParserState
  case T.uncons (stateInput st) of
    Just (c, _)
      | Just branch <- Map.lookup c tokenGroups -> choice branch
      | normalChar c -> name
    _ -> tokenFull

-- | The token grammar, each spelling tagged with the characters it can start
--   with.  A token is one of these spellings or a name, and the first
--   character already says which spellings are possible: 'token' runs that
--   group instead of the whole list, which is what the lexer used to do for
--   every token.
--
--   A tag is read off the spelling itself (the first character of the
--   literal), so a spelling cannot quietly land in the wrong group; the two
--   backtick forms have no literal spelling, so their tag is written by hand.
--   Numbers may start with more than one character, which is why a tag is a
--   list.
tokenParts :: [([Char], Lexer Token)]
tokenParts =
  concat [
    [ (['`'], try infixName)
    , (['`'], tvar)
    , symPart "@" TAt
    , symPart "#[" TSharpSquareL
    , symPart "[" TSquareL
    , symPart "]" TSquareR
    , symPart "#{" TSharpBraceL
    , symPart "{" TBraceL
    , symPart "}" TBraceR
    , symPart "${" TDollarBraceL
    , symPart "$" TDollar
    -- A constructor pattern writes `#Some x`.  The two long forms above are
    -- tried first, so `#[` and `#{` never reach this.
    , symPart "#" TSharp
    , symPart "(" TParenL
    , symPart ")" TParenR
    , symPart ":=" TRebind
    -- `::` is one token: it separates a module from a name and never appears
    -- inside a name, because a name ends before a colon.
    , symPart "::" TColonColon
    , symPart ":" TColon
    , symPart ";" TSemi
    , symPart "," TComma
    , symPart "..." TEllipsis
    , symPart "=>" TMatchArrow
    , symPart "==>" THRPArrow
    -- `==` and `===` are ordinary names, like `+` or `!=`: `== 1 1` applies
    -- the function `==`.  The `=` below would otherwise split them into two
    -- assignments, so the longer names are tried first.  `==>` is matched
    -- above and never reaches here.
    , (['='], try (lexeme (TName <$> L.symbol sc "===")))
    , (['='], try (lexeme (TName <$> L.symbol sc "==")))
    , symPart "=" TAssign
    , symPart "_" TUnderscore
    , symPart "->" TArrow
    -- The split-pattern arrows are tokens of their own, and they are tried
    -- before `<-` so that `<-|` never becomes `<-` followed by `|`.
    , symPart "|->" TStartsArrow
    , symPart "<-|" TEndsArrow
    , symPart "<-" TRevArrow
    , kwPart KWAs "as"
    , kwPart KWEffect "effect"
    , kwPart KWElse "else"
    , kwPart KWEnd "end"
    , kwPart KWEnum "enum"
    , kwPart KWForeign "foreign"
    ]
    <> map (kwPart KWFalse) ["false", "⊥"]
    <> map (kwPart KWForall) ["forall", "∀"]
    <> [
      kwPart KWFunct "funct"
    , kwPart KWHandle "handle"
    , kwPart KWIf "if"
    ]
    <> map (kwPart KWIn) ["in", "∈"]
    <> [
      kwPart KWImm "imm"
    , kwPart KWLet "let"
    , kwPart KWMatch "match"
    , kwPart KWModule "module"
    , kwPart KWImport "import"
    , kwPart KWOpaque "opaque"
    , kwPart KWRec "rec"
    , kwPart KWResume "resume"
    , kwPart KWRow "row"
    , kwPart KWThen "then"
    , kwPart KWTo "to"
    ]
    <> map (kwPart KWTrue) ["true", "⊤"]
    <> [
      kwPart KWType "type"
    , kwPart KWUsing "using"
    , kwPart KWUnder "under"
    , kwPart KWVal "val"
    , kwPart KWVar "var"
    , kwPart KWWith "with"
    , kwPart KWPattern "pattern"
    , kwPart KWDemands "demands"
    , kwPart KWEnsures "ensures"
    , kwPart KWUnwinds "unwinds"
    , (['0'..'9'], THexFloat <$> try hexFloatLiteral)
    , (['0'..'9'], TFloat <$> try floatLiteral)
    , (['0'..'9'], THexInt <$> try hexIntLiteral)
    , (['0'..'9'], TInt <$> intLiteral)
    -- A signed numeric literal has no space between the minus and the
    -- number; `- 1` is still the partial application of the operator `-`.
    , (['-'], THexFloat . negate <$> try (char '-' *> hexFloatLiteral))
    , (['-'], TFloat . negate <$> try (char '-' *> floatLiteral))
    , (['-'], THexInt . negate <$> try (char '-' *> hexIntLiteral))
    , (['-'], TInt . negate <$> try (char '-' *> intLiteral))
    , (['\''], charString)
    ]
  ]

-- | One tagged spelling, whose first character is the tag.
symPart :: Text -> Token -> ([Char], Lexer Token)
symPart s t = ([T.head s], sym s t)

kwPart :: Keyword -> Text -> ([Char], Lexer Token)
kwPart k s = ([T.head s], kw s k)

-- | The whole choice, in one list.  This is what an unexpected character is
--   reported against: it is the description of what a token may be, so the
--   message lists every spelling that could have stood there.
tokenFull :: Lexer Token
tokenFull = choice (map snd tokenParts <> [name])

-- | The spellings a character can start, in the order 'tokenParts' gives them.
--   Every group ends with 'name' when the character can start one, so the
--   group succeeds exactly where the whole choice would, and with the same
--   token.
tokenGroups :: Map Char [Lexer Token]
tokenGroups = Map.mapWithKey withName
  (Map.fromListWith (flip (++)) [ (c, [p]) | (cs, p) <- tokenParts, c <- cs ])
  where
    withName c ps
      | normalChar c = ps <> [name]
      | otherwise = ps


stringChar :: Lexer Char
stringChar =
  choice [
    string "\\n" $> '\n',
    string "\\t" $> '\t',
    string "\\r" $> '\r',
    string "\\\\" $> '\\',
    string "\\'" $> '\'',
    satisfy (/= '\'')
  ]


charString :: Lexer Token
charString = lexeme $ TString . T.pack <$> between (char '\'') (char '\'') (many stringChar)

data LToken = LToken {ltPos :: SourcePos, ltToken :: Token} deriving (Eq, Show, Ord)

data Token =
  TDollar
  | TAt
  | TColon
  | TColonColon
  | TComma
  | TSemi
  | TEllipsis

  | TParenL       | TParenR
  | TBraceL       | TBraceR
  | TSquareL      | TSquareR
  | TSharpBraceL  | TSharpSquareL | TDollarBraceL
  | TSharp

  | TAssign
  | TRebind
  | TPipe

  | TUnderscore
  | TArrow
  | TStartsArrow
  | TEndsArrow
  | TRevArrow
  | TMatchArrow
  | THRPArrow

  | TKW Keyword        -- ключевые слова
  | TName Text
  | TInfixName Text
  | TTVar Text

  | TInt Integer
  | TFloat Scientific
  | THexInt Integer
  | THexFloat Scientific

  | TString Text
  | TNil
  deriving (Show, Eq, Ord)

instance Pretty Token where
  pretty = \case
    TDollar   -> "$"
    TAt       -> "@"
    TColon    -> ":"
    TColonColon -> "::"
    TComma    -> ","
    TSemi     -> ";"
    TEllipsis -> "..."

    TParenL       -> "("
    TParenR       -> ")"
    TBraceL       -> "{"
    TBraceR       -> "}"
    TSquareL      -> "["
    TSquareR      -> "]"
    TSharpBraceL  -> "#{"
    TSharpSquareL -> "#["
    TDollarBraceL -> "${"
    TSharp        -> "#"

    TAssign -> "="
    TRebind -> ":="
    TPipe   -> "|"

    TUnderscore -> "_"
    TArrow      -> "->"
    TStartsArrow -> "|->"
    TEndsArrow  -> "<-|"
    TRevArrow   -> "<-"
    TMatchArrow -> "=>"
    THRPArrow   -> "==>"

    TKW k         -> pretty k
    TName n       -> n
    TInfixName n  -> "`" <> n <> "`"
    TTVar v       -> "`" <> v

    TInt i      -> T.pack $ show i
    TFloat f    -> T.pack $ show f
    THexInt i   -> T.pack $ show i
    THexFloat f -> T.pack $ show f

    TString s -> "'" <> s <> "'"
    TNil      -> "()"

data Keyword =
  KWAs
  | KWDemands
  | KWEffect
  | KWElse
  | KWEnd
  | KWEnsures
  | KWEnum
  | KWFalse
  | KWForall
  | KWForeign
  | KWFunct
  | KWHandle
  | KWIf
  | KWIn
  | KWImm
  | KWLet
  | KWMatch
  | KWModule
  | KWImport
  | KWOpaque
  | KWPattern
  | KWRec
  | KWResume
  | KWRow
  | KWThen
  | KWTo
  | KWTrue
  | KWType
  | KWUsing
  | KWUnder
  | KWUnwinds
  | KWVal
  | KWVar
  | KWWith
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Every word the lexer reserves, in its ASCII spelling.
--
--   A package name may not be a keyword, and the registry is the only place
--   that decides a name, so the list is derived from the type rather than
--   written out a second time: a new keyword cannot be forgotten here.
keywordNames :: [Text]
keywordNames = map pretty ([minBound .. maxBound] :: [Keyword])

instance Pretty Keyword where
  pretty = \case
    KWAs      -> "as"
    KWEffect  -> "effect"
    KWElse    -> "else"
    KWEnd     -> "end"
    KWEnum    -> "enum"
    KWFalse   -> "false"
    KWForall  -> "forall"
    KWForeign -> "foreign"
    KWFunct   -> "funct"
    KWHandle  -> "handle"
    KWIf      -> "if"
    KWIn      -> "in"
    KWImm     -> "imm"
    KWLet     -> "let"
    KWMatch   -> "match"
    KWModule  -> "module"
    KWImport  -> "import"
    KWOpaque  -> "opaque"
    KWRec     -> "rec"
    KWResume  -> "resume"
    KWRow     -> "row"
    KWThen    -> "then"
    KWTo      -> "to"
    KWTrue    -> "true"
    KWType    -> "type"
    KWUsing   -> "using"
    KWUnder   -> "under"
    KWVal     -> "val"
    KWVar     -> "var"
    KWWith    -> "with"
    KWDemands -> "demands"
    KWEnsures -> "ensures"
    KWPattern -> "pattern"
    KWUnwinds -> "unwinds"