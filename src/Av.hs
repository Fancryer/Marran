{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The data core of Av 0.2, shared by the configuration profile and the
--   interface profile.  The grammar is the subset described in
--   @docs/reference-manual/13-artifacts.md@ §13.1: maps, lists, strings, integers, atoms and
--   comments.  The two profiles differ only in whether the colon is required
--   and whether the top level must be one map.
module Av
  ( Profile(..)
  , Value(..)
  , ValueNode(..)
  , Entry(..)
  , AvError(..)
  , parseDocument
  , parseConfig
  , parseInterface
  , valueKind
  ) where

import Data.Char (chr, isDigit, isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (readHex)
import Span (Span(..), mergeSpan, mergeSpans, noSpan)

-- | Which profile is being read.
data Profile
  = ConfigProfile
  | InterfaceProfile
  deriving (Eq, Show)

-- | A parsed value with the source region it came from.
data Value = Value
  { valueSpan :: Span
  , valueNode :: ValueNode
  } deriving (Eq, Show)

data ValueNode
  = VAtom Text
  | VString Text
  | VInt Integer
  | VList [Value]
  | VMap [Entry]
  deriving (Eq, Show)

-- | One key/value entry.  The key span is kept separately so a duplicate-key
--   diagnostic can point at the second spelling.
data Entry = Entry
  { entryKey     :: Text
  , entryKeySpan :: Span
  , entryValue   :: Value
  } deriving (Eq, Show)

data AvError = AvError
  { aeSpan    :: Span
  , aeMessage :: Text
  } deriving (Eq, Show)

-- | A short description of a value's kind, used by the configuration errors.
valueKind :: Value -> Text
valueKind v = case valueNode v of
  VAtom _ -> "an atom"
  VString _ -> "a string"
  VInt _ -> "an integer"
  VList _ -> "a list"
  VMap _ -> "a map"

-- | Parse one document.  The file name is attached to every span.
parseDocument :: Profile -> FilePath -> Text -> Either AvError Value
parseDocument profile file src = do
  lexemes <- lexAll file (dropBom src)
  case profile of
    ConfigProfile -> parseConfigTop lexemes
    InterfaceProfile -> parseInterfaceTop lexemes

parseConfig :: FilePath -> Text -> Either AvError Value
parseConfig = parseDocument ConfigProfile

parseInterface :: FilePath -> Text -> Either AvError Value
parseInterface = parseDocument InterfaceProfile

dropBom :: Text -> Text
dropBom t = case T.uncons t of
  Just ('\xFEFF', rest) -> rest
  _ -> t

-- Lexing ------------------------------------------------------------------

data Token
  = TAtom Text
  | TString Text
  | TInt Integer
  | TLBrace
  | TRBrace
  | TLBracket
  | TRBracket
  | TColon
  | TComma
  | TEOF
  deriving (Eq, Show)

data Lexeme = Lexeme Token Span
  deriving (Eq, Show)

data LexState = LexState
  { lsFile :: FilePath
  , lsRest :: Text
  , lsLine :: Int
  , lsCol  :: Int
  }

lexAll :: FilePath -> Text -> Either AvError [Lexeme]
lexAll file src = go (LexState file src 1 1)
  where
    go st =
      let st' = skip st
      in case T.uncons (lsRest st') of
        Nothing -> Right [Lexeme TEOF (pointSpan st')]
        Just _ -> do
          (tok, st'') <- lexToken st'
          (Lexeme tok (spanBetween st' st'') :) <$> go st''

skip :: LexState -> LexState
skip st = case T.uncons (lsRest st) of
  Just (c, rest)
    | c == ' ' || c == '\t' || c == '\r' ->
        skip st { lsRest = rest, lsCol = lsCol st + 1 }
    | c == '\n' ->
        skip st { lsRest = rest, lsLine = lsLine st + 1, lsCol = 1 }
    | c == ';' ->
        skip (skipComment st { lsRest = rest, lsCol = lsCol st + 1 })
  _ -> st

skipComment :: LexState -> LexState
skipComment st = case T.uncons (lsRest st) of
  Just ('\n', _) -> st
  Just (_, rest) -> skipComment st { lsRest = rest, lsCol = lsCol st + 1 }
  Nothing -> st

lexToken :: LexState -> Either AvError (Token, LexState)
lexToken st = case T.uncons (lsRest st) of
  Nothing -> Right (TEOF, st)
  Just (c, _)
    | c == '{' -> Right (TLBrace, advance st 1)
    | c == '}' -> Right (TRBrace, advance st 1)
    | c == '[' -> Right (TLBracket, advance st 1)
    | c == ']' -> Right (TRBracket, advance st 1)
    | c == ':' -> Right (TColon, advance st 1)
    | c == ',' -> Right (TComma, advance st 1)
    | c == '"' -> lexString st
    | c == '-' -> lexInt st
    | isDigit c -> lexInt st
    | isAtomStart c -> lexAtom st
    | c == '#' ->
        failAt st "bytes and hexadecimal literals are not accepted in this profile"
    | c == '\'' ->
        failAt st "references are not accepted in this profile"
    | c == '~' || c == '+' || c == '|' || c == '&' || c == '^' || c == '@' ->
        failAt st "the Av borrow algebra is not part of this profile"
    | c == '.' ->
        failAt st "floats are not accepted in this profile"
    | c == '\\' ->
        failAt st "string interpolation is only meaningful inside a string"
    | c == '(' || c == ')' ->
        failAt st "parentheses are not part of the Av data core"
    | otherwise ->
        failAt st ("unexpected character `" <> T.singleton c <> "`")

lexAtom :: LexState -> Either AvError (Token, LexState)
lexAtom st =
  let (name, st') = consumeWhile isAtomChar st
  in if T.null name
       then failAt st "expected an atom"
       else Right (TAtom name, st')

lexInt :: LexState -> Either AvError (Token, LexState)
lexInt st =
  let (negative, st1) = case T.uncons (lsRest st) of
        Just ('-', _) -> (True, advance st 1)
        _ -> (False, st)
      (digits, st2) = consumeWhile isDigit st1
  in if T.null digits
       then Left (AvError (spanBetween st st1) "expected digits after `-`")
       else
         let value = read (T.unpack digits) :: Integer
             signed = if negative then negate value else value
         in case T.uncons (lsRest st2) of
              Just (c, _)
                | c == '.' || c == 'e' || c == 'E' ->
                    failAt st2 "floats are not accepted in this profile"
                | (c == 'x' || c == 'X') && digits == "0" ->
                    failAt st2 "hexadecimal integers are not accepted in this profile"
                | isAtomStart c ->
                    failAt st2 "invalid integer literal"
              _ -> Right (TInt signed, st2)

lexString :: LexState -> Either AvError (Token, LexState)
lexString st0 = go [] (advance st0 1)
  where
    go acc st = case T.uncons (lsRest st) of
      Nothing ->
        Left (AvError (spanBetween st0 st) "unterminated string")
      Just ('"', _) ->
        Right (TString (T.pack (reverse acc)), advance st 1)
      Just ('\n', _) ->
        Left (AvError (spanBetween st0 st) "unterminated string")
      Just ('\\', _) ->
        let st1 = advance st 1
        in case T.uncons (lsRest st1) of
          Nothing ->
            Left (AvError (spanBetween st0 st1) "unterminated escape")
          Just (e, _) -> case e of
            '"'  -> go ('"' : acc) (advance st1 1)
            '\\' -> go ('\\' : acc) (advance st1 1)
            'b'  -> go ('\b' : acc) (advance st1 1)
            'f'  -> go ('\f' : acc) (advance st1 1)
            'n'  -> go ('\n' : acc) (advance st1 1)
            'r'  -> go ('\r' : acc) (advance st1 1)
            't'  -> go ('\t' : acc) (advance st1 1)
            'u'  -> do
              (c, st2) <- hex4 st1
              go (c : acc) st2
            '(' ->
              Left (AvError (spanBetween st1 (advance st1 1))
                    "string interpolation is not accepted in this profile")
            _ ->
              Left (AvError (spanBetween st1 (advance st1 1))
                    ("unknown escape `\\" <> T.singleton e <> "`"))
      Just (c, _) -> go (c : acc) (advance st 1)

hex4 :: LexState -> Either AvError (Char, LexState)
hex4 st =
  let st1 = advance st 1 -- the `u`
      (hex, rest) = T.splitAt 4 (lsRest st1)
      st2 = st1 { lsRest = rest, lsCol = lsCol st1 + 4 }
  in if T.length hex /= 4 || not (T.all isHexDigit hex)
       then Left (AvError (spanBetween st (advance st1 1))
                  "`\\u` needs four hexadecimal digits")
       else case readHex (T.unpack hex) of
         [(n, "")]
           | n <= 0x10FFFF && not (n >= 0xD800 && n <= 0xDFFF) ->
               Right (chr n, st2)
         _ -> Left (AvError (spanBetween st st2) "invalid Unicode escape")

advance :: LexState -> Int -> LexState
advance st n = st
  { lsRest = T.drop n (lsRest st)
  , lsCol = lsCol st + n
  }

consumeWhile :: (Char -> Bool) -> LexState -> (Text, LexState)
consumeWhile p st =
  let (taken, rest) = T.span p (lsRest st)
  in (taken, st { lsRest = rest, lsCol = lsCol st + T.length taken })

isAtomStart :: Char -> Bool
isAtomStart c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z') || c == '_'

isAtomChar :: Char -> Bool
isAtomChar c = isAtomStart c || isDigit c

failAt :: LexState -> Text -> Either AvError a
failAt st msg = Left (AvError (pointSpan st) msg)

pointSpan :: LexState -> Span
pointSpan st =
  Span (T.pack (lsFile st)) (lsLine st) (lsCol st) (lsLine st) (lsCol st)

spanBetween :: LexState -> LexState -> Span
spanBetween a b =
  Span (T.pack (lsFile a)) (lsLine a) (lsCol a) (lsLine b) (lsCol b)

-- Parsing -----------------------------------------------------------------

parseConfigTop :: [Lexeme] -> Either AvError Value
parseConfigTop toks@(Lexeme TLBrace _ : _) = do
  (v, rest) <- parseValue ConfigProfile toks
  expectEof rest
  pure v
parseConfigTop toks = do
  (entries, rest) <- parseEntries ConfigProfile toks
  expectEof rest
  let sp = case entries of
        [] -> spanOf rest
        _  -> mergeSpans (map entrySpan entries)
  pure (Value sp (VMap entries))

parseInterfaceTop :: [Lexeme] -> Either AvError Value
parseInterfaceTop toks@(Lexeme TLBrace _ : _) = do
  (v, rest) <- parseValue InterfaceProfile toks
  expectEof rest
  pure v
parseInterfaceTop (Lexeme _ sp : _) =
  Left (AvError sp "an interface document must be one map, starting with `{`")
parseInterfaceTop [] =
  Left (AvError noSpan "an interface document must be one map, starting with `{`")

parseEntries :: Profile -> [Lexeme] -> Either AvError ([Entry], [Lexeme])
parseEntries profile = go []
  where
    go acc [] = Right (reverse acc, [])
    go acc toks@(Lexeme TEOF _ : _) = Right (reverse acc, toks)
    go acc toks@(Lexeme TRBrace _ : _) = Right (reverse acc, toks)
    go [] (Lexeme TComma sp : _) = Left (AvError sp "unexpected `,`")
    go acc (Lexeme TComma _ : rest) = go acc rest
    go acc toks = do
      (entry, rest) <- parseEntry profile toks
      go (entry : acc) rest

parseEntry :: Profile -> [Lexeme] -> Either AvError (Entry, [Lexeme])
parseEntry _ [] = Left (AvError noSpan "expected a key")
parseEntry _ (Lexeme TEOF sp : _) = Left (AvError sp "expected a key")
parseEntry profile (Lexeme tok keySp : rest) = do
  key <- case tok of
    TAtom k -> Right k
    TString k -> Right k
    _ -> Left (AvError keySp "a key must be an atom or a string")
  rest' <- case (profile, rest) of
    (InterfaceProfile, Lexeme TColon _ : r) -> Right r
    (InterfaceProfile, _) ->
      Left (AvError keySp ("expected `:` after the key `" <> key <> "`"))
    (ConfigProfile, Lexeme TColon _ : r) -> Right r
    (ConfigProfile, _) -> Right rest
  (value, rest'') <- parseValue profile rest'
  pure (Entry key keySp value, rest'')

parseValue :: Profile -> [Lexeme] -> Either AvError (Value, [Lexeme])
parseValue _ [] = Left (AvError noSpan "expected a value")
parseValue profile (Lexeme tok sp : rest) = case tok of
  TAtom t -> Right (Value sp (VAtom t), rest)
  TString t -> Right (Value sp (VString t), rest)
  TInt n -> Right (Value sp (VInt n), rest)
  TLBracket -> parseList profile sp rest
  TLBrace -> parseMap profile sp rest
  _ -> Left (AvError sp ("expected a value, found " <> tokenText tok))

parseList :: Profile -> Span -> [Lexeme] -> Either AvError (Value, [Lexeme])
parseList profile openSp = go []
  where
    go _ [] = Left (AvError openSp "unterminated list")
    go acc (Lexeme TRBracket closeSp : rest) =
      Right (Value (mergeSpan openSp closeSp) (VList (reverse acc)), rest)
    go [] (Lexeme TComma sp : _) = Left (AvError sp "unexpected `,` in a list")
    go acc (Lexeme TComma _ : rest) = go acc rest
    go _ (Lexeme TEOF sp : _) = Left (AvError sp "unterminated list")
    go acc toks = do
      (v, rest) <- parseValue profile toks
      go (v : acc) rest

parseMap :: Profile -> Span -> [Lexeme] -> Either AvError (Value, [Lexeme])
parseMap profile openSp rest = do
  (entries, rest') <- parseEntries profile rest
  case rest' of
    Lexeme TRBrace closeSp : rest'' ->
      Right (Value (mergeSpan openSp closeSp) (VMap entries), rest'')
    Lexeme TEOF sp : _ -> Left (AvError sp "unterminated map")
    _ -> Left (AvError openSp "unterminated map")

expectEof :: [Lexeme] -> Either AvError ()
expectEof (Lexeme TEOF _ : _) = Right ()
expectEof (Lexeme tok sp : _) =
  Left (AvError sp ("unexpected " <> tokenText tok <> " after the document"))
expectEof [] = Right ()

entrySpan :: Entry -> Span
entrySpan e = mergeSpan (entryKeySpan e) (valueSpan (entryValue e))

spanOf :: [Lexeme] -> Span
spanOf (Lexeme _ sp : _) = sp
spanOf [] = noSpan

tokenText :: Token -> Text
tokenText = \case
  TAtom t -> "the atom `" <> t <> "`"
  TString _ -> "a string"
  TInt n -> "the integer " <> T.pack (show n)
  TLBrace -> "`{`"
  TRBrace -> "`}`"
  TLBracket -> "`[`"
  TRBracket -> "`]`"
  TColon -> "`:`"
  TComma -> "`,`"
  TEOF -> "end of file"
