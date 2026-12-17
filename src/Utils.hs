{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
module Utils (
  mapFst,
  mapSnd,
  mapFstM,
  mapSndM,
  mapAccumM,
  uniqPreserveOrder,
  flip2,
  flip3,
  doif,
  (|>),
  Zeroed(..),
  Pretty(..),
  TextMap,
  splitQualified,
  qualifyName,
  isQualified,
  simpleModuleName
) where

import Data.Char (isAlpha, isAlphaNum)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map as Data
import qualified Data.Text as Data
import Data.Scientific (Scientific)

(|>) :: a -> (a -> b) -> b
(|>) a f = f a

mapFst :: (a -> t) -> (a, b) -> (t, b)
mapFst f (l, r) = (f l, r)

mapFstM :: Monad m => (a -> m t) -> (a, b) -> m (t, b)
mapFstM f (l, r) = do
  l' <- f l
  pure (l', r)

mapSnd :: (b -> t) -> (a, b) -> (a, t)
mapSnd f (l, r) = (l, f r)

mapSndM :: Monad m => (b -> m c) -> (a, b) -> m (a, c)
mapSndM f (l, r) = do
  r' <- f r
  pure (l, r')

mapAccumM :: Monad m => (s -> a -> m (b, s)) -> s -> [a] -> m ([b], s)
mapAccumM _ s [] = pure ([], s)
mapAccumM f s (x:xs) = do
  (y, s1) <- f s x
  (ys, s2) <- mapAccumM f s1 xs
  pure (y : ys, s2)

uniqPreserveOrder :: Ord a => [a] -> [a]
uniqPreserveOrder lst = reverse $ snd $ foldl go (Set.empty, []) lst
  where
    go (seen, acc) x
      | x `Set.member` seen = (seen, acc)
      | otherwise = (Set.insert x seen, x : acc)

flip2 :: (a -> b -> c -> d) -> b -> c -> a -> d
flip2 f b c a = f a b c

flip3 :: (a -> b -> c -> d) -> c -> b -> a -> d
flip3 f c b a = f a b c

doif :: Bool -> (() -> ()) -> ()
doif p f = if p then f () else () 

class Zeroed a where zeroed :: a

class Pretty a where
  pretty :: a -> Text
  default pretty :: (Show a) => a -> Text
  pretty = T.pack . show

type TextMap a = Data.Map Data.Text a

-- | Split a qualified name at its separator.
--
--   A name may not contain @::@: the lexer ends a name before a colon, so the
--   first separator is the only one, and a name without one is unqualified.
--   The module part is never empty.
splitQualified :: Text -> Maybe (Text, Text)
splitQualified t = case T.breakOn "::" t of
  (m, rest)
    | T.null m || T.null rest -> Nothing
    | otherwise -> Just (m, T.drop 2 rest)

-- | Write a qualified name.
qualifyName :: Text -> Text -> Text
qualifyName m n = T.concat [m, "::", n]

-- | A module name a plain @import a@ form can write: one identifier, not a
--   path.  A nested module needs the directory form, which the loader
--   resolves from a path and the editor's import fix does not build.
simpleModuleName :: Text -> Bool
simpleModuleName name = case T.uncons name of
  Nothing -> False
  Just (first, rest) -> isAlpha first && T.all wordChar rest
  where
    wordChar c = isAlphaNum c || c == '_'

-- | Is this spelling qualified?
isQualified :: Text -> Bool
isQualified t = case splitQualified t of
  Just _ -> True
  Nothing -> False

instance Pretty a => Pretty (Maybe a) where
  pretty (Just a) = pretty a
  pretty _ = T.empty

instance (Pretty a, Pretty b) => Pretty (Either a b) where
  pretty (Left a) = pretty a
  pretty (Right b) = pretty b

instance Pretty Int where pretty = T.pack . show
instance Pretty Integer where pretty = T.pack . show
instance Pretty Float where pretty = T.pack . show
instance Pretty Scientific where pretty = T.pack . show

instance Pretty Text where pretty = id