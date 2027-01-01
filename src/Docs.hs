{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

-- | Documentation comments recovered from the lexer's side channel.
--
--   The lexer still skips comments, but records them in source order.  This
--   module applies the attachment rules from @design/doc-comments.md@: only
--   comments standing on their own line can be documentation, a line-comment
--   run or one block comment is one group, a blank line breaks attachment,
--   and the nearest group directly above an anchor wins.
module Docs
  ( DocGroup(..)
  , docGroups
  , docGroupAt
  , docAt
  , docAtAnchor
  , attachDocs
  ) where

import Control.Monad (guard)
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Megaparsec (SourcePos(..), unPos)

import Ast
import Lexer (Comment(..), CommentKind(..), LToken(..))
import Span (Span(..))

-- | One attached documentation group: a run of adjacent line comments or a
--   single block comment.
data DocGroup = DocGroup
  { dgKind        :: CommentKind
  , dgStartLine   :: Int
  , dgStartColumn :: Int
  , dgEndLine     :: Int
  , dgEndColumn   :: Int
  , dgText        :: Text
  } deriving (Eq, Show)

-- | Group standalone comments.  A comment that shares a line with code is
--   ordinary and never becomes documentation.
docGroups :: [LToken] -> [Comment] -> [DocGroup]
docGroups toks cs = group (filter standalone (sortOn commentPos cs))
  where
    positions =
      [ (unPos (sourceLine pos), unPos (sourceColumn pos))
      | LToken pos _ <- toks
      ]

    commentPos c = (cmStartLine c, cmStartColumn c)

    standalone c =
      not (any beforeOrAfter positions)
      where
        beforeOrAfter (l, col)
          | l == cmStartLine c && col < cmStartColumn c = True
          | l == cmEndLine c && col >= cmEndColumn c = True
          | otherwise = False

    group [] = []
    group (c : rest)
      | cmKind c == BlockComment = blockGroup c : group rest
      | otherwise =
          let (run, remaining) = lineRun (cmEndLine c) rest
          in lineGroup (c : run) : group remaining

    lineRun prev (x : xs)
      | cmKind x == LineComment && cmStartLine x == prev + 1 =
          let (more, remaining) = lineRun (cmEndLine x) xs
          in (x : more, remaining)
      | otherwise = ([], x : xs)
    lineRun _ [] = ([], [])

    lineGroup [] = error "Docs.lineGroup: empty run"
    lineGroup run@(first : _) =
      DocGroup
        { dgKind = LineComment
        , dgStartLine = cmStartLine first
        , dgStartColumn = cmStartColumn first
        , dgEndLine = cmEndLine (last run)
        , dgEndColumn = cmEndColumn (last run)
        , dgText = T.intercalate "\n" (map lineText run)
        }

    lineText c = case T.uncons (cmBody c) of
      Just (' ', rest) -> rest
      _ -> cmBody c

    blockGroup c =
      DocGroup
        { dgKind = BlockComment
        , dgStartLine = cmStartLine c
        , dgStartColumn = cmStartColumn c
        , dgEndLine = cmEndLine c
        , dgEndColumn = cmEndColumn c
        , dgText = cmBody c
        }

-- | The group directly above an anchor, if any.  A blank line between the
--   group and the anchor breaks the attachment; when a line run and a block
--   comment are adjacent, the group that ends directly above the anchor is
--   the nearest one.
docGroupAt :: [DocGroup] -> (Int, Int) -> Maybe DocGroup
docGroupAt groups (line, _) =
  case filter ((== line - 1) . dgEndLine) groups of
    [] -> Nothing
    matches -> Just (last matches)

-- | The text of the documentation attached to an anchor position.
docAt :: [DocGroup] -> (Int, Int) -> Maybe Text
docAt groups pos = dgText <$> docGroupAt groups pos

-- | Like 'docAt', but the anchor must be the first token on its line.  A
--   single-line declaration, enum or record has no place for a per-case or
--   per-field doc, and a trailing comment on the line above does not attach
--   to a node that shares its line with other syntax.
docAtAnchor :: [LToken] -> [DocGroup] -> (Int, Int) -> Maybe Text
docAtAnchor toks groups (line, col) = do
  g <- docGroupAt groups (line, col)
  guard (firstOnLine line col)
  pure (dgText g)
  where
    firstOnLine line col =
      case [ unPos (sourceColumn p)
           | LToken p _ <- toks
           , unPos (sourceLine p) == line
           ] of
        [] -> False
        cols -> col == minimum cols

-- ---------------------------------------------------------------------------
-- Attaching to the parsed tree
-- ---------------------------------------------------------------------------

-- | Attach documentation to a parsed chunk.  Only a declaration, module
--   header, enum case, effect operation or record field whose first token is
--   at the anchor gets the group directly above it.
attachDocs :: [LToken] -> [Comment] -> Chunk -> Chunk
attachDocs toks comments (Module header decls) =
  Module header {mhDoc = docAtAnchor toks groups (spanPoint (mhSpan header))}
    (map attachStat decls)
  where
    groups = docGroups toks comments

    docAtAnchor' sp = docAtAnchor toks groups (spanPoint sp)
    spanPoint sp = (spanStartLine sp, spanStartColumn sp)

    withDoc existing sp = case existing of
      Just _ -> existing
      Nothing -> docAtAnchor' sp

    attachStat = \case
      TypeDef sp n ts t d ->
        TypeDef sp n ts (attachTyp t) (withDoc d sp)
      EffectDef sp n ts ops d ->
        EffectDef sp n ts (map attachEffectOp ops) (withDoc d sp)
      ForeignEffectDef sp lib n ops d ->
        ForeignEffectDef sp lib n (map attachForeignOp ops) (withDoc d sp)
      ForeignTypeDef sp lib n close d ->
        ForeignTypeDef sp lib n close (withDoc d sp)
      OpaqueTypeDef sp n ts t d ->
        OpaqueTypeDef sp n ts (attachTyp t) (withDoc d sp)
      RowDef sp n ts row d ->
        RowDef sp n ts row (withDoc d sp)
      EnumDef sp n ts cases d ->
        EnumDef sp n ts (map attachEnumCase cases) (withDoc d sp)
      FunctDef sp n ts es args row out body d ->
        FunctDef sp n ts es (map attachArg args) row (attachTyp out)
          (attachBlock body) (withDoc d sp)
      ConstDef sp n t e d ->
        ConstDef sp n (attachTyp t) (attachExp e) (withDoc d sp)

    attachArg = \case
      NamedFunctArg n t -> NamedFunctArg n (attachTyp t)
      NilArg -> NilArg

    attachEffectOp (EffectOp sp n f d) =
      EffectOp sp n (attachFunct f) (withDoc d sp)

    attachForeignOp (ForeignOperation sp sym n f d) =
      ForeignOperation sp sym n (attachFunct f) (withDoc d sp)

    attachEnumCase (EnumCase sp n fields d) =
      EnumCase sp n
        [ (q, fname, attachTyp t) | (q, fname, t) <- fields ]
        (withDoc d sp)

    attachRecordProp (RecordTypProp sp q n t d) =
      RecordTypProp sp q n (attachTyp t) (withDoc d sp)

    attachTyp = \case
      TArray t -> TArray (attachTyp t)
      TParen t -> TParen (attachTyp t)
      TPair a b -> TPair (attachTyp a) (attachTyp b)
      TFunct f -> TFunct (attachFunct f)
      TRecord (RecordTyp props) -> TRecord (RecordTyp (map attachRecordProp props))
      TPending t row -> TPending (attachTyp t) row
      TForall ts es t -> TForall ts es (attachTyp t)
      TFlat t -> TFlat t
      TCScalar c -> TCScalar c
      TNil -> TNil
      TVar v -> TVar v
      TGenericAlias t apps -> TGenericAlias t apps

    attachFunct (Funct i o row) = Funct (attachTyp i) (attachTyp o) row

    attachBlock = id
    attachExp = id
