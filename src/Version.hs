{-# LANGUAGE OverloadedStrings #-}

-- | Versions and version requirements, as @morko.av@ writes them.
--
--   A version is semver 2.0 without build metadata, with one extension: the
--   compiler numbers its releases @0.2.9.5@, so a fourth number follows the
--   patch and is ordered after it.  A version without the fourth number is
--   below every version with the same first three numbers, which is what makes
--   @\">=0.2.9 <0.3\"@ accept every @0.2.9.N@.  A requirement is a space-separated conjunction of
--   comparators, each with an optional operator, and the operators are Cargo's:
--   a bare version is a caret requirement, @^@ and @~@ follow the @0.x@ rules,
--   @=@ is exact for a full version and a range for a partial one, and @*@
--   accepts anything stable.
--
--   A prerelease is only matched by a requirement that names a prerelease of
--   the same @major.minor.patch@ (D16); 'satisfiesAny' drops that gate and is
--   what @--pre@ uses.  Nothing here knows about the registry: this module is
--   the whole of the version arithmetic.
module Version (
  Version,
  PreId(..),
  versionMajor,
  versionMinor,
  versionPatch,
  versionExtra,
  versionPrerelease,
  mkVersion,
  mkVersion4,
  parseVersion,
  renderVersion,
  isPrerelease,
  Range,
  rangeComparators,
  parseRange,
  renderRange,
  satisfies,
  satisfiesAny
) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import qualified Data.Text as T

-- | A version: the numbers, the optional fourth one and the prerelease
--   identifiers.
--
--   The fields are strict and the constructor is hidden, so a version that
--   exists came through 'parseVersion', 'mkVersion' or 'mkVersion4'.
data Version = Version
  { versionMajor :: !Int
  , versionMinor :: !Int
  , versionPatch :: !Int
  , versionExtra :: Maybe Int
  , versionPrerelease :: [PreId]
  } deriving (Eq, Show)

-- | One prerelease identifier: numeric when it is all digits, textual
--   otherwise.  Semver orders a numeric identifier before a textual one.
data PreId = PreNum !Int | PreText !Text deriving (Eq, Show)

instance Ord PreId where
  compare (PreNum a) (PreNum b) = compare a b
  compare (PreNum _) (PreText _) = LT
  compare (PreText _) (PreNum _) = GT
  compare (PreText a) (PreText b) = compare a b

-- | Semver ordering: the numbers first, then a version without a prerelease
--   above every prerelease of the same numbers, then the identifiers one by
--   one, where a shorter list that is a prefix of a longer one is smaller.
instance Ord Version where
  compare a b =
    compare
      (versionMajor a, versionMinor a, versionPatch a, versionExtra a)
      (versionMajor b, versionMinor b, versionPatch b, versionExtra b) <>
      comparePrerelease (versionPrerelease a) (versionPrerelease b)

-- | A stable version is above every prerelease of the same numbers; two
--   prereleases are compared identifier by identifier.
comparePrerelease :: [PreId] -> [PreId] -> Ordering
comparePrerelease [] [] = EQ
comparePrerelease [] _ = GT
comparePrerelease _ [] = LT
comparePrerelease xs ys = compareIds xs ys

-- | Within a prerelease a shorter list that prefixes a longer one is smaller,
--   which is the opposite of the stable-versus-prerelease rule above.
compareIds :: [PreId] -> [PreId] -> Ordering
compareIds [] [] = EQ
compareIds [] _ = LT
compareIds _ [] = GT
compareIds (x : xs) (y : ys) = compare x y <> compareIds xs ys

-- | A version built from parts, for tests and for the resolver's own ranges.
--   The identifiers are not validated; 'parseVersion' is the validating door.
mkVersion :: Int -> Int -> Int -> [PreId] -> Version
mkVersion major minor patch = Version major minor patch Nothing

-- | A version with the fourth number, the shape a compiler release has.
mkVersion4 :: Int -> Int -> Int -> Int -> [PreId] -> Version
mkVersion4 major minor patch extra = Version major minor patch (Just extra)

-- | @\"1.2.3\"@, @\"0.2.9.5\"@, @\"0.3.0-rc.1\"@.  Build metadata is rejected:
--   the manifest forbids it, and a version that cannot be written cannot be
--   compared.
parseVersion :: Text -> Either Text Version
parseVersion input = do
  (core, pre) <- splitPrerelease input
  (major, minor, patch, extra) <- parseCore core
  prerelease <- traverse parsePreId pre
  pure (Version major minor patch extra prerelease)

-- | The canonical text of a version.
renderVersion :: Version -> Text
renderVersion v =
  T.pack
    ( show (versionMajor v)
        ++ "." ++ show (versionMinor v)
        ++ "." ++ show (versionPatch v)
        ++ maybe "" (("." ++) . show) (versionExtra v)
    )
    <> pre
  where
    pre = case versionPrerelease v of
      [] -> ""
      ids -> "-" <> T.intercalate "." (map renderPreId ids)

isPrerelease :: Version -> Bool
isPrerelease = not . null . versionPrerelease

renderPreId :: PreId -> Text
renderPreId (PreNum n) = T.pack (show n)
renderPreId (PreText t) = t

-- | One comparator of a requirement.  A caret, a tilde, a partial exact
--   version and a wildcard are all desugared into these when the range is
--   parsed, so matching is a handful of comparisons.
data Comparator
  = CEq Version
  | CGt Version
  | CGe Version
  | CLt Version
  | CLe Version
  deriving (Eq, Show)

-- | A conjunction of comparators.  An empty conjunction is @*@.
newtype Range = Range {rangeComparators :: [Comparator]} deriving (Eq, Show)

-- | @\"^1.2\"@, @\">=0.2.9 <0.3\"@, @\"*\"@, @\"=1.2.3\"@.  Commas are accepted
--   between comparators as well as spaces, so a requirement copied from Cargo
--   reads the same.
parseRange :: Text -> Either Text Range
parseRange input
  | T.null trimmed = Left "a requirement is empty"
  | trimmed == "*" = Right (Range [])
  | otherwise = Range . concat <$> traverse parseComparator tokens
  where
    trimmed = T.strip input
    tokens = filter (not . T.null) (T.words (T.map commaToSpace trimmed))
    commaToSpace ',' = ' '
    commaToSpace c = c

-- | The text a range was written as, normalised to one space between
--   comparators.  Used by diagnostics and by @morko add@.
renderRange :: Range -> Text
renderRange (Range []) = "*"
renderRange (Range cs) = T.intercalate " " (map renderComparator cs)

renderComparator :: Comparator -> Text
renderComparator (CEq v) = "=" <> renderVersion v
renderComparator (CGt v) = ">" <> renderVersion v
renderComparator (CGe v) = ">=" <> renderVersion v
renderComparator (CLt v) = "<" <> renderVersion v
renderComparator (CLe v) = "<=" <> renderVersion v

-- | Does a version satisfy a requirement, with the prerelease gate of D16?
--
--   A stable version needs only the comparators.  A prerelease also needs some
--   comparator to name a prerelease of the same @major.minor.patch@, so a
--   program does not silently move onto a release candidate because a patch
--   release appeared.
satisfies :: Range -> Version -> Bool
satisfies range version =
  satisfiesAny range version && (not (isPrerelease version) || namesPrerelease range version)

-- | The comparators alone, without the prerelease gate.  This is what
--   @--pre@ asks for: the user has said that a prerelease is acceptable.
satisfiesAny :: Range -> Version -> Bool
satisfiesAny (Range cs) version = all (`holds` version) cs

namesPrerelease :: Range -> Version -> Bool
namesPrerelease (Range cs) version = any sameNames cs
  where
    sameNames comparator =
      let named = comparatorVersion comparator
      in isPrerelease named && coreOf named == coreOf version
    coreOf v = (versionMajor v, versionMinor v, versionPatch v, versionExtra v)

comparatorVersion :: Comparator -> Version
comparatorVersion (CEq v) = v
comparatorVersion (CGt v) = v
comparatorVersion (CGe v) = v
comparatorVersion (CLt v) = v
comparatorVersion (CLe v) = v

holds :: Comparator -> Version -> Bool
holds (CEq bound) v = v == bound
holds (CGt bound) v = v > bound
holds (CGe bound) v = v >= bound
holds (CLt bound) v = v < bound
holds (CLe bound) v = v <= bound

-- | A version as a requirement writes it: the numbers after the first are
--   optional, so @1@ and @1.2@ are meanings of their own.
data Partial = Partial !Int (Maybe Int) (Maybe Int) (Maybe Int) [PreId]

data Operator = Bare | Caret | Tilde | Exact | Greater | GreaterEqual | Less | LessEqual
  deriving (Eq, Show)

parseComparator :: Text -> Either Text [Comparator]
parseComparator token = do
  (operator, rest) <- splitOperator token
  partial <- parsePartial rest
  pure (desugar operator partial)

splitOperator :: Text -> Either Text (Operator, Text)
splitOperator token
  | Just rest <- T.stripPrefix ">=" token = Right (GreaterEqual, rest)
  | Just rest <- T.stripPrefix "<=" token = Right (LessEqual, rest)
  | Just rest <- T.stripPrefix ">" token = Right (Greater, rest)
  | Just rest <- T.stripPrefix "<" token = Right (Less, rest)
  | Just rest <- T.stripPrefix "=" token = Right (Exact, rest)
  | Just rest <- T.stripPrefix "^" token = Right (Caret, rest)
  | Just rest <- T.stripPrefix "~" token = Right (Tilde, rest)
  | T.null token = Left "a requirement is empty"
  | otherwise = Right (Bare, token)

parsePartial :: Text -> Either Text Partial
parsePartial input = do
  (core, pre) <- splitPrerelease input
  numbers <- traverse parseDecimal (T.splitOn "." core)
  (major, rest) <- case numbers of
    [] -> Left ("`" <> input <> "` has no number")
    m : r -> Right (m, r)
  (minor, patch, extra) <- case rest of
    [] -> Right (Nothing, Nothing, Nothing)
    [m] -> Right (Just m, Nothing, Nothing)
    [m, p] -> Right (Just m, Just p, Nothing)
    [m, p, e] -> Right (Just m, Just p, Just e)
    _ -> Left ("`" <> input <> "` has more than four numbers")
  prerelease <- traverse parsePreId pre
  case (prerelease, patch) of
    (_ : _, Nothing) -> Left ("`" <> input <> "` names a prerelease without a patch number")
    _ -> Right (Partial major minor patch extra prerelease)

parseCore :: Text -> Either Text (Int, Int, Int, Maybe Int)
parseCore core = do
  numbers <- traverse parseDecimal (T.splitOn "." core)
  case numbers of
    [major, minor, patch] -> Right (major, minor, patch, Nothing)
    [major, minor, patch, extra] -> Right (major, minor, patch, Just extra)
    _ -> Left ("`" <> core <> "` is not a version: it needs three or four numbers")

parseDecimal :: Text -> Either Text Int
parseDecimal part
  | T.null part = Left "a version has an empty number"
  | not (T.all isDigit part) = Left ("`" <> part <> "` is not a number")
  | T.length part > 1 && T.head part == '0' = Left ("`" <> part <> "` has a leading zero")
  | otherwise = case reads (T.unpack part) of
      [(n, "")] -> Right n
      _ -> Left ("`" <> part <> "` is too large a number")

desugar :: Operator -> Partial -> [Comparator]
desugar operator partial = case operator of
  Bare -> caret partial
  Caret -> caret partial
  Tilde -> tilde partial
  Exact -> exact partial
  Greater -> greater partial
  GreaterEqual -> greaterEqual partial
  Less -> less partial
  LessEqual -> lessEqual partial

-- | @^1.2.3@ is @>=1.2.3 <2.0.0@, @^0.2@ is @>=0.2.0 <0.3.0@ and @^0.0.3@
--   is @>=0.0.3 <0.0.4@: the leftmost non-zero number decides what moves.  The
--   fourth number takes part in that rule only when the first three are zero,
--   so @^0.2.9.5@ still moves to @0.3.0@.
caret :: Partial -> [Comparator]
caret (Partial major minor patch extra pre) = case (minor, patch, extra) of
  (Nothing, _, _) -> [CGe (v major 0 0), CLt (v (major + 1) 0 0)]
  (Just rest, Nothing, _)
    | major == 0 -> [CGe (v 0 rest 0), CLt (v 0 (rest + 1) 0)]
    | otherwise -> [CGe (v major rest 0), CLt (v (major + 1) 0 0)]
  (Just rest, Just fix, extraNumber) ->
    [CGe (Version major rest fix extraNumber pre), upper]
    where
      upper
        | major > 0 = CLt (v (major + 1) 0 0)
        | rest > 0 = CLt (v 0 (rest + 1) 0)
        | fix > 0 = CLt (v 0 0 (fix + 1))
        | Just n <- extraNumber, n > 0 = CLt (Version 0 0 0 (Just (n + 1)) [])
        | otherwise = CLt (v 0 0 1)
  where
    v a b c = Version a b c Nothing []

-- | @~1.2.3@ and @~1.2@ are @>=1.2.3 <1.3.0@; @~1@ is @>=1.0.0 <2.0.0@.
--   A fourth number refines the lower bound and leaves the upper one alone.
tilde :: Partial -> [Comparator]
tilde (Partial major minor patch extra pre) = case (minor, patch) of
  (Nothing, _) -> [CGe (v major 0 0), CLt (v (major + 1) 0 0)]
  (Just rest, Nothing) -> [CGe (v major rest 0), CLt (v major (rest + 1) 0)]
  (Just rest, Just fix) -> [CGe (Version major rest fix extra pre), CLt (v major (rest + 1) 0)]
  where
    v a b c = Version a b c Nothing []

-- | A full @=1.2.3@ is that version; @=1.2@ and @=1@ are ranges, because a
--   requirement that omits numbers cannot single out one version.  A fourth
--   number is part of the exact version, so @=0.2.9@ and @=0.2.9.0@ differ.
exact :: Partial -> [Comparator]
exact (Partial major minor patch extra pre) = case (minor, patch) of
  (Nothing, _) -> [CGe (v major 0 0), CLt (v (major + 1) 0 0)]
  (Just rest, Nothing) -> [CGe (v major rest 0), CLt (v major (rest + 1) 0)]
  (Just rest, Just fix) -> [CEq (Version major rest fix extra pre)]
  where
    v a b c = Version a b c Nothing []

-- | @>1.2.3@ is that version exclusive; @>1.2@ means @>=1.3.0@ and @>1@ means
--   @>=2.0.0@, because @1.2.0@ itself is not greater than @1.2@.  The fourth
--   number is compared like the third.
greater :: Partial -> [Comparator]
greater (Partial major minor patch extra _) = case (minor, patch) of
  (Nothing, _) -> [CGe (v (major + 1) 0 0)]
  (Just rest, Nothing) -> [CGe (v major (rest + 1) 0)]
  (Just rest, Just fix) -> [CGt (Version major rest fix extra [])]
  where
    v a b c = Version a b c Nothing []

greaterEqual :: Partial -> [Comparator]
greaterEqual (Partial major minor patch extra pre) = case (minor, patch) of
  (Nothing, _) -> [CGe (v major 0 0)]
  (Just rest, Nothing) -> [CGe (v major rest 0)]
  (Just rest, Just fix) -> [CGe (Version major rest fix extra pre)]
  where
    v a b c = Version a b c Nothing []

less :: Partial -> [Comparator]
less (Partial major minor patch extra _) = case (minor, patch) of
  (Nothing, _) -> [CLt (v major 0 0)]
  (Just rest, Nothing) -> [CLt (v major rest 0)]
  (Just rest, Just fix) -> [CLt (Version major rest fix extra [])]
  where
    v a b c = Version a b c Nothing []

-- | @<=1.2@ is @<1.3.0@ and @<=1@ is @<2.0.0@: everything the omitted numbers
--   would have covered is included.
lessEqual :: Partial -> [Comparator]
lessEqual (Partial major minor patch extra pre) = case (minor, patch) of
  (Nothing, _) -> [CLt (v (major + 1) 0 0)]
  (Just rest, Nothing) -> [CLt (v major (rest + 1) 0)]
  (Just rest, Just fix) -> [CLe (Version major rest fix extra pre)]
  where
    v a b c = Version a b c Nothing []

-- | Split @1.2.3-rc.1@ into the numbers and the identifiers, rejecting build
--   metadata, which is the only part of semver this language does not use.
splitPrerelease :: Text -> Either Text (Text, [Text])
splitPrerelease input
  | T.any (== '+') input = Left ("`" <> input <> "` has build metadata; a Mårran version has none")
  | otherwise = case T.breakOn "-" input of
      (core, rest)
        | T.null rest -> Right (core, [])
        | otherwise -> Right (core, T.splitOn "." (T.drop 1 rest))

parsePreId :: Text -> Either Text PreId
parsePreId part
  | T.null part = Left "a prerelease has an empty identifier"
  | T.all isDigit part && T.length part > 1 && T.head part == '0' =
      Left ("`" <> part <> "` has a leading zero in a prerelease identifier")
  | T.all isDigit part = case reads (T.unpack part) of
      [(n, "")] -> Right (PreNum n)
      _ -> Left ("`" <> part <> "` is too large a number")
  | T.all allowed part = Right (PreText part)
  | otherwise = Left ("`" <> part <> "` is not a prerelease identifier")
  where
    allowed c = isDigit c || isAsciiLower c || isAsciiUpper c || c == '-'
