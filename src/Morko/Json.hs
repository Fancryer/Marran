{-# LANGUAGE OverloadedStrings #-}

-- | The smallest JSON reader @morko@ needs to talk to the GitHub API.
--
--   The package manager does not carry a JSON library: it reads a handful of
--   fields out of responses whose shape it is not in charge of, and it writes
--   release and pull-request bodies whose values (a description, a URL) may
--   contain anything.  A parser and a writer are therefore part of the tool
--   rather than a dependency, and both are checked against the shapes the API
--   documents.
--
--   Numbers keep their source spelling.  Nothing here needs floating point:
--   a release id and a status code are integers, and a number that is not one
--   is simply not read by 'asInteger'.
module Morko.Json (
  Json(..),
  parseJson,
  renderJson,
  field,
  asText,
  asBool,
  asInteger,
  asArray
) where

import Data.Char (chr, digitToInt, isDigit, isHexDigit, ord)
import Data.List (intersperse)
import Data.Text (Text)
import qualified Data.Text as T

-- | A JSON value.  An object keeps the order of its keys and a repeated key
--   is kept as two entries; the API does not repeat keys and the reader does
--   not silently prefer one.
data Json
  = JNull
  | JBool Bool
  | JNumber Text
  | JString Text
  | JArray [Json]
  | JObject [(Text, Json)]
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

parseJson :: Text -> Either Text Json
parseJson input = do
  (value, rest) <- parseValue (skipSpace input)
  case T.null (skipSpace rest) of
    True -> Right value
    False -> Left "the JSON document has trailing text"

parseValue :: Text -> Either Text (Json, Text)
parseValue t = case T.uncons t of
  Nothing -> Left "the JSON document ended where a value was expected"
  Just (c, rest)
    | c == '{' -> parseObject rest
    | c == '[' -> parseArray rest
    | c == '"' -> parseString t
    | c == 't' -> literal "true" (JBool True) t
    | c == 'f' -> literal "false" (JBool False) t
    | c == 'n' -> literal "null" JNull t
    | c == '-' || isDigit c -> parseNumber t
    | otherwise -> Left ("unexpected character `" <> T.singleton c <> "` in JSON")

literal :: Text -> Json -> Text -> Either Text (Json, Text)
literal word value t = case T.stripPrefix word t of
  Just rest -> Right (value, rest)
  Nothing -> Left ("expected `" <> word <> "` in JSON")

parseObject :: Text -> Either Text (Json, Text)
parseObject = go [] True
  where
    go fields first t = case T.uncons (skipSpace t) of
      Nothing -> Left "the JSON object is not closed"
      Just ('}', rest)
        | first -> Right (JObject [], rest)
        | otherwise -> Left "a JSON object ends with a comma"
      Just ('"', _) -> do
        (key, afterKey) <- parseString (skipSpace t)
        keyText <- maybe (Left "an object key is a string") Right (asText key)
        afterColon <- expect ':' "a `:` after an object key" (skipSpace afterKey)
        (value, afterValue) <- parseValue (skipSpace afterColon)
        case T.uncons (skipSpace afterValue) of
          Just (',', rest) -> go ((keyText, value) : fields) False rest
          Just ('}', rest) -> Right (JObject (reverse ((keyText, value) : fields)), rest)
          _ -> Left "an object entry is followed by `,` or `}`"
      Just (c, _) -> Left ("unexpected character `" <> T.singleton c <> "` in a JSON object")

parseArray :: Text -> Either Text (Json, Text)
parseArray = go [] True
  where
    go values first t = case T.uncons (skipSpace t) of
      Nothing -> Left "the JSON array is not closed"
      Just (']', rest)
        | first -> Right (JArray [], rest)
        | otherwise -> Left "a JSON array ends with a comma"
      _ -> do
        (value, afterValue) <- parseValue (skipSpace t)
        case T.uncons (skipSpace afterValue) of
          Just (',', rest) -> go (value : values) False rest
          Just (']', rest) -> Right (JArray (reverse (value : values)), rest)
          _ -> Left "an array item is followed by `,` or `]`"

expect :: Char -> Text -> Text -> Either Text Text
expect c what t = case T.uncons t of
  Just (found, rest) | found == c -> Right rest
  _ -> Left ("expected " <> what <> " in JSON")

parseString :: Text -> Either Text (Json, Text)
parseString t0 = case T.uncons t0 of
  Just ('"', rest) -> do
    (chars, after) <- go [] rest
    Right (JString (T.concat (reverse chars)), after)
  _ -> Left "a JSON string starts with `\"`"
  where
    go acc t = case T.uncons t of
      Nothing -> Left "the JSON string is not closed"
      Just ('"', rest) -> Right (acc, rest)
      Just ('\\', rest) -> do
        (piece, after) <- escape rest
        go (piece : acc) after
      Just (c, rest)
        | c < ' ' -> Left "a JSON string contains a raw control character"
        | otherwise -> go (T.singleton c : acc) rest

escape :: Text -> Either Text (Text, Text)
escape t = case T.uncons t of
  Nothing -> Left "a JSON escape is not finished"
  Just (c, rest) -> case c of
    '"' -> Right ("\"", rest)
    '\\' -> Right ("\\", rest)
    '/' -> Right ("/", rest)
    'b' -> Right ("\b", rest)
    'f' -> Right ("\f", rest)
    'n' -> Right ("\n", rest)
    'r' -> Right ("\r", rest)
    't' -> Right ("\t", rest)
    'u' -> unicode rest
    _ -> Left ("unknown JSON escape `\\" <> T.singleton c <> "`")
  where
    unicode rest = do
      (high, after) <- unicode4 rest
      if high >= 0xD800 && high <= 0xDBFF
        then case T.stripPrefix "\\u" after of
          Nothing -> Left "a high surrogate is not followed by another `\\u` escape"
          Just more -> do
            (low, afterLow) <- unicode4 more
            if low >= 0xDC00 && low <= 0xDFFF
              then Right
                ( T.singleton (chr (0x10000 + (high - 0xD800) * 0x400 + (low - 0xDC00)))
                , afterLow
                )
              else Left "a high surrogate is not followed by a low surrogate"
        else if high >= 0xDC00 && high <= 0xDFFF
          then Left "a low surrogate is not preceded by a high surrogate"
          else Right (T.singleton (chr high), after)

    unicode4 source = case T.splitAt 4 source of
      (digits, rest)
        | T.length digits == 4 && T.all isHexDigit digits ->
            Right (T.foldl' (\acc d -> acc * 16 + digitToInt d) 0 digits, rest)
        | otherwise -> Left "`\\u` needs four hexadecimal digits"

parseNumber :: Text -> Either Text (Json, Text)
parseNumber t0 =
  let (sign, t1) = case T.uncons t0 of
        Just ('-', rest) -> ("-", rest)
        _ -> ("", t0)
      (whole, t2) = T.span isDigit t1
      (fraction, t3) = case T.uncons t2 of
        Just ('.', rest) -> let (digits, after) = T.span isDigit rest in ("." <> digits, after)
        _ -> ("", t2)
      (exponentPart, t4) = case T.uncons t3 of
        Just (e, rest) | e == 'e' || e == 'E' ->
          let (sign', rest') = case T.uncons rest of
                Just (s, more) | s == '+' || s == '-' -> (T.singleton s, more)
                _ -> ("", rest)
              (digits, after) = T.span isDigit rest'
          in ("e" <> sign' <> digits, after)
        _ -> ("", t3)
      spelling = sign <> whole <> fraction <> exponentPart
  in if T.null whole
       then Left "a JSON number has no digits"
       else if not (T.null fraction) && T.null (T.drop 1 fraction)
         then Left "a JSON number ends with `.`"
         else if not (T.null exponentPart) && not (T.any isDigit exponentPart)
           then Left "a JSON exponent has no digits"
           else Right (JNumber spelling, t4)

skipSpace :: Text -> Text
skipSpace = T.dropWhile (`elem` (" \t\r\n" :: String))

-- ---------------------------------------------------------------------------
-- Reading fields
-- ---------------------------------------------------------------------------

field :: Text -> Json -> Maybe Json
field key (JObject fields) = lookup key fields
field _ _ = Nothing

asText :: Json -> Maybe Text
asText (JString t) = Just t
asText _ = Nothing

asBool :: Json -> Maybe Bool
asBool (JBool b) = Just b
asBool _ = Nothing

asInteger :: Json -> Maybe Integer
asInteger (JNumber spelling) = case T.stripPrefix "-" spelling of
  Just body -> negate <$> digits body
  Nothing -> digits spelling
  where
    digits body = do
      let (whole, rest) = T.span isDigit body
      if T.null whole || not (T.null rest)
        then Nothing
        else Just (T.foldl' (\acc c -> acc * 10 + fromIntegral (digitToInt c)) 0 whole)
asInteger _ = Nothing

asArray :: Json -> Maybe [Json]
asArray (JArray values) = Just values
asArray _ = Nothing

-- ---------------------------------------------------------------------------
-- Writing
-- ---------------------------------------------------------------------------

-- | A canonical spelling: no spaces, keys in the order given.  It is what the
--   API receives, so a description with a quote cannot become a second field.
renderJson :: Json -> Text
renderJson value = case value of
  JNull -> "null"
  JBool True -> "true"
  JBool False -> "false"
  JNumber spelling -> spelling
  JString t -> "\"" <> escapeText t <> "\""
  JArray [] -> "[]"
  JArray values -> "[" <> T.concat (intersperse "," (map renderJson values)) <> "]"
  JObject [] -> "{}"
  JObject fields ->
    "{"
      <> T.concat
        (intersperse
          ","
          [ "\"" <> escapeText key <> "\":" <> renderJson item | (key, item) <- fields ])
      <> "}"

escapeText :: Text -> Text
escapeText = T.concatMap escapeChar

escapeChar :: Char -> Text
escapeChar c = case c of
  '"' -> "\\\""
  '\\' -> "\\\\"
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  '\b' -> "\\b"
  '\f' -> "\\f"
  _
    | ord c < 0x20 || ord c > 0x7F -> unit (ord c)
    | otherwise -> T.singleton c
  where
    unit n
      | n > 0xFFFF =
          let n' = n - 0x10000
          in hex4 (0xD800 + n' `div` 0x400) <> hex4 (0xDC00 + n' `mod` 0x400)
      | otherwise = hex4 n

hex4 :: Int -> Text
hex4 n = T.pack ['\\', 'u', digit 3, digit 2, digit 1, digit 0]
  where
    alphabet = "0123456789abcdef"
    digit :: Int -> Char
    digit shift = alphabet !! ((n `div` (16 ^ shift)) `mod` 16)
