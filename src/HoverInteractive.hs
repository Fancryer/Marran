{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The VS Code interactive hover: a source-spelled signature rendered as
--   syntax-highlighted HTML with clickable type aliases.  A click toggles one
--   alias occurrence, expanding exactly that occurrence by one level while
--   nested aliases remain clickable.  The expanded signature is laid out with
--   the same explicit breaks and canonical width as the ordinary hover
--   signature, so expanding a long alias does not introduce horizontal
--   scrolling.  Other clients keep the fenced @marr@ block from
--   'Documentation.hoverMarkdown'.
module HoverInteractive
  ( renderInteractiveHover
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM)
import Control.Monad.State.Strict (State, get, modify', runState)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import System.FilePath (normalise)
import Text.Megaparsec.Pos (sourceColumn, sourceLine, unPos)

import qualified Ast
import Documentation
  ( Hover(..), commandUri, escapeHtml, hoverMarkdownWithSignature, jsonString
  )
import qualified Format
import qualified Lsp.Analysis as A
import Lexer (LToken(..), Token(..))
import Module
  ( DeclKind(..), ImportOrigin(..), Imported(..), Module(..), ModuleHeader(..),
    QualifiedAlias(..), moduleAt
  )
import qualified Parser as P
import Span (noSpan)
import Utils (Pretty(..))

-- ---------------------------------------------------------------------------
-- Rendering

-- | Render an interactive hover for a VS Code client.  Returns 'Nothing when
--   the signature has no expandable type aliases, so the caller can keep the
--   ordinary fenced @marr@ block.  The expanded list contains occurrence ids
--   from earlier clicks; the ids in an expansion are prefixed by the expanded
--   occurrence's id.
renderInteractiveHover
  :: A.Analysis
  -> Text                 -- ^ document URI for the command links
  -> Int -> Int           -- ^ hover request line and character
  -> FilePath             -- ^ module whose source supplies alias declarations
  -> Hover                -- ^ hover with its source link already resolvable
  -> [Text]               -- ^ expanded alias occurrence ids
  -> Maybe Text
renderInteractiveHover analysis documentUri line character sourceModule hover expanded
  | T.null signature = Nothing
  | otherwise = do
      root <- parseSignatureRoot signature
      let target = Target documentUri line character
          env0 = RenderState
            { rsAnalysis = analysis
            , rsTarget = target
            , rsExpanded = Set.fromList expanded
            , rsContext = normalise sourceModule
            , rsPrefix = ""
            , rsNextId = 0
            }
          (doc, env1) = runState (renderRoot root) env0
          collapsedEnv = env0 {rsExpanded = Set.empty}
          (collapsedDoc, _) = runState (renderRoot root) collapsedEnv
      if rsNextId env1 == 0
        then Nothing
        else do
          let (html, lineWidths) = renderHDoc Format.canonicalWidth doc
              maxWidth = maximum (0 : lineWidths)
              collapsedWidths = snd (renderHDoc Format.canonicalWidth collapsedDoc)
              collapsedWidth = maximum (0 : collapsedWidths)
              lastWidth = case reverse lineWidths of
                w : _ -> w
                [] -> 0
              blockTarget = maximum [hoverBlockWidth, maxWidth, collapsedWidth]
              padded = html <> T.replicate (max 0 (blockTarget - lastWidth)) " "
              blockStyle =
                "background-color:var(--vscode-textCodeBlock-background);"
                  <> "display:inline-block;border-radius:3px;"
          pure (hoverMarkdownWithSignature
            ("<pre><span style=\"" <> blockStyle <> "\">"
              <> padded <> "</span></pre>") hover)
  where
    signature = hoverSignature hover

-- | Minimum width of the signature block in columns.  The block is padded to
--   this width so the code background spans the whole block and keeps the same
--   width when an alias expands; 80 columns fits VS Code's minimum hover width
--   at the default editor font.
hoverBlockWidth :: Int
hoverBlockWidth = 80

data Target = Target
  { targetUri       :: Text
  , targetLine      :: Int
  , targetCharacter :: Int
  }

data SigRoot
  = SigType Ast.Typ
  | SigDecl Ast.TopLevelStat

parseSignatureRoot :: Text -> Maybe SigRoot
parseSignatureRoot signature =
  case P.parseFromTextNamed "hover" P.typ signature of
    Right typ -> Just (SigType typ)
    Left _ -> do
      chunk <- either (const Nothing) Just
        (P.parseFromTextNamed "hover" P.chunk ("module Hover " <> signature))
      case chunk of
        Ast.Module _ (stat : _) -> Just (SigDecl stat)
        _ -> Nothing

-- ---------------------------------------------------------------------------
-- Tokens

data HoverToken = HoverToken
  { htStart :: !Int
  , htEnd   :: !Int
  , htText  :: !Text
  , htKind  :: !Token
  }

lexHover :: Text -> Maybe (V.Vector HoverToken)
lexHover text = do
  toks <- either (const Nothing) Just (P.parseTokensNamed "hover" text)
  pure (V.fromList (makeTokens text toks))

makeTokens :: Text -> [LToken] -> [HoverToken]
makeTokens text = go
  where
    go [] = []
    go (LToken pos tok : rest) =
      let line = unPos (sourceLine pos)
          col = unPos (sourceColumn pos)
          start = offsetAt text line col
          nextStart = case rest of
            LToken nextPos _ : _ ->
              offsetAt text (unPos (sourceLine nextPos)) (unPos (sourceColumn nextPos))
            [] -> T.length text
          raw = T.take (max 0 (nextStart - start)) (T.drop start text)
          stripped = T.stripEnd raw
          shown = if T.null stripped then pretty tok else stripped
          shownText = T.strip shown
          tokenText = if T.null shownText then pretty tok else shownText
          end = start + T.length tokenText
      in HoverToken start end tokenText tok : go rest

offsetAt :: Text -> Int -> Int -> Int
offsetAt text line col =
  let ls = T.splitOn "\n" text
      before = if line <= 1 then [] else take (line - 1) ls
  in sum [T.length l + 1 | l <- before] + max 0 (col - 1)

-- ---------------------------------------------------------------------------
-- Alias declarations and lookup in the declaring module

data AliasDef = AliasDef
  { aliasDefFile   :: FilePath
  , aliasDefParams :: [Text]
  , aliasDefBody   :: Ast.Typ
  }

resolveAlias :: A.Analysis -> FilePath -> Text -> Maybe AliasDef
resolveAlias analysis context rawName =
  case splitQualified rawName of
    Nothing -> localAlias <|> (headerM >>= importedAlias)
    Just (qualifier, localName) ->
      headerM >>= qualifiedAlias qualifier localName
  where
    program = A.analysisElaborated analysis
    contextPath = normalise context
    headerM = modHeader <$> (moduleAt program contextPath <|> moduleAt program context)
    localAlias = sourceAliasAt analysis contextPath rawName
    importedAlias header = do
      entries <- Map.lookup rawName (mhResolved header)
      imported <- find ((== KindType) . imKind) entries
      case imOrigin imported of
        FromModule path -> sourceAliasAt analysis path (imName imported)
        FromNative _ -> Nothing
    qualifiedAlias qualifier localName header = do
      aliases <- Map.lookup (qualifier <> "::" <> localName) (mhQualified header)
      alias <- find ((== KindType) . qaKind) aliases
      case qaOrigin alias of
        FromModule path -> sourceAliasAt analysis path (qaName alias)
        FromNative _ -> Nothing

splitQualified :: Text -> Maybe (Text, Text)
splitQualified name =
  case T.breakOnEnd "::" name of
    (prefix, suffix)
      | not (T.null prefix) && not (T.null suffix) ->
          Just (T.dropEnd 2 prefix, suffix)
    _ -> Nothing

sourceAliasAt :: A.Analysis -> FilePath -> Text -> Maybe AliasDef
sourceAliasAt analysis path name = do
  source <- A.sourceFor analysis path
  chunk <- either (const Nothing) Just (P.parseFromTextNamed path P.chunk source)
  case chunk of
    Ast.Module _ stats -> do
      Ast.TypeDef _ _ (Ast.TypeParams ps) body _ <- listToMaybe
        [ stat
        | stat@(Ast.TypeDef _ n _ _ _) <- stats
        , n == name
        ]
      pure (AliasDef (normalise path) ps body)

trivialAlias :: Text -> AliasDef -> Bool
trivialAlias name def =
  null (aliasDefParams def) && case aliasDefBody def of
    Ast.TFlat n -> n == name
    Ast.TVar n -> n == name
    _ -> False

-- ---------------------------------------------------------------------------
-- Substitution of type arguments

substTyp :: [(Text, Ast.TypeArg)] -> Ast.Typ -> Ast.Typ
substTyp subst = \case
  Ast.TFlat n -> maybe (Ast.TFlat n) astTypeArgToTyp (lookup n subst)
  Ast.TVar n -> maybe (Ast.TVar n) astTypeArgToTyp (lookup n subst)
  Ast.TCScalar c -> Ast.TCScalar c
  Ast.TNil -> Ast.TNil
  Ast.TArray t -> Ast.TArray (substTyp subst t)
  Ast.TParen t -> Ast.TParen (substTyp subst t)
  Ast.TPair l r -> Ast.TPair (substTyp subst l) (substTyp subst r)
  Ast.TFunct (Ast.Funct i o r) ->
    Ast.TFunct (Ast.Funct (substTyp subst i) (substTyp subst o) (substRow subst r))
  Ast.TRecord (Ast.RecordTyp props) ->
    Ast.TRecord (Ast.RecordTyp
      [ Ast.RecordTypProp sp q n (substTyp subst t) d
      | Ast.RecordTypProp sp q n t d <- props
      ])
  Ast.TPending t r -> Ast.TPending (substTyp subst t) (substRow subst r)
  Ast.TForall (Ast.TypeParams ts) es t ->
    let subst' = filter (\(name, _) -> name `notElem` ts) subst
    in Ast.TForall (Ast.TypeParams ts) es (substTyp subst' t)
  Ast.TGenericAlias n apps -> Ast.TGenericAlias n (substApps subst apps)

substRow :: [(Text, Ast.TypeArg)] -> Ast.EffRow -> Ast.EffRow
substRow subst = \case
  Ast.ERSugar entries tailVar ->
    Ast.ERSugar (map (substRowEntry subst) entries) tailVar
  Ast.ERAlias n apps -> Ast.ERAlias n (substApps subst <$> apps)
  row@(Ast.ERVar _) -> row

substRowEntry :: [(Text, Ast.TypeArg)] -> Ast.EffRowEntry -> Ast.EffRowEntry
substRowEntry subst = \case
  Ast.EREEffCons (Ast.EffCons (Ast.ECons n apps)) ->
    Ast.EREEffCons (Ast.EffCons (Ast.ECons n (substApps subst <$> apps)))
  Ast.EREEffCons (Ast.EVar n) -> Ast.EREEffCons (Ast.EVar n)
  Ast.EREEffRow row -> Ast.EREEffRow (substRow subst row)

substApps :: [(Text, Ast.TypeArg)] -> Ast.TypeApps -> Ast.TypeApps
substApps subst (Ast.TypeApps args) =
  Ast.TypeApps (map (substTypeArg subst) args)

substTypeArg :: [(Text, Ast.TypeArg)] -> Ast.TypeArg -> Ast.TypeArg
substTypeArg subst = \case
  Ast.TAFlat n -> maybe (Ast.TAFlat n) id (lookup n subst)
  Ast.TACScalar c -> Ast.TACScalar c
  Ast.TANil -> Ast.TANil
  Ast.TAArray t -> Ast.TAArray (substTypeArg subst t)
  Ast.TAParen t -> Ast.TAParen (substTypeArg subst t)
  Ast.TAPair l r -> Ast.TAPair (substTypeArg subst l) (substTypeArg subst r)
  Ast.TAFunct i o -> Ast.TAFunct (substTypeArg subst i) (substTypeArg subst o)
  Ast.TARecord (Ast.RecordTypeArg props) ->
    Ast.TARecord (Ast.RecordTypeArg
      [ Ast.RecordTypeArgProp q n (substTypeArg subst t)
      | Ast.RecordTypeArgProp q n t <- props
      ])
  Ast.TAMeta n -> maybe (Ast.TAMeta n) id (lookup n subst)
  Ast.TAGenericAlias n apps ->
    Ast.TAGenericAlias n (substApps subst apps)

astTypeArgToTyp :: Ast.TypeArg -> Ast.Typ
astTypeArgToTyp = \case
  Ast.TAFlat n -> Ast.TFlat n
  Ast.TACScalar c -> Ast.TCScalar c
  Ast.TANil -> Ast.TNil
  Ast.TAArray t -> Ast.TArray (astTypeArgToTyp t)
  Ast.TAParen t -> Ast.TParen (astTypeArgToTyp t)
  Ast.TAPair l r -> Ast.TPair (astTypeArgToTyp l) (astTypeArgToTyp r)
  Ast.TAFunct i o ->
    Ast.TFunct (Ast.Funct (astTypeArgToTyp i) (astTypeArgToTyp o) (Ast.ERSugar [] Nothing))
  Ast.TARecord (Ast.RecordTypeArg props) ->
    Ast.TRecord (Ast.RecordTyp
      [ Ast.RecordTypProp noSpan q n (astTypeArgToTyp t) Nothing
      | Ast.RecordTypeArgProp q n t <- props
      ])
  Ast.TAMeta n -> Ast.TVar n
  Ast.TAGenericAlias n apps -> Ast.TGenericAlias n apps

-- ---------------------------------------------------------------------------
-- Interactive document layout

-- | A layout document whose leaves already carry their HTML.  Widths are the
--   visible text widths, not the lengths of the markup.  The algebra mirrors
--   the subset of 'Format.Doc' used by hover signatures.
data HDoc
  = HEmpty
  | HLeaf !Int Text
  | HCat HDoc HDoc
  | HBase HDoc
  | HNest Int HDoc
  | HSoft
  | HSoftZero
  | HGroup HDoc

instance Semigroup HDoc where
  (<>) = HCat

instance Monoid HDoc where
  mempty = HEmpty

data RenderState = RenderState
  { rsAnalysis :: A.Analysis
  , rsTarget   :: Target
  , rsExpanded :: Set Text
  , rsContext  :: FilePath
  , rsPrefix   :: Text
  , rsNextId   :: !Int
  }

data Mode = Flat | Break
  deriving (Eq)

fits :: Int -> Int -> [(Int, Mode, HDoc)] -> Bool
fits _ avail _ | avail < 0 = False
fits _ _ [] = True
fits width avail ((ind, mode, d) : rest) = case d of
  HEmpty -> fits width avail rest
  HCat a b -> fits width avail ((ind, mode, a) : (ind, mode, b) : rest)
  HBase x -> fits width avail ((ind, mode, x) : rest)
  HNest k x -> fits width avail ((ind + k, mode, x) : rest)
  HSoft -> case mode of
    Flat -> fits width (avail - 1) rest
    Break -> True
  HSoftZero -> case mode of
    Flat -> fits width avail rest
    Break -> True
  HGroup x -> fits width avail ((ind, Flat, x) : rest)
  HLeaf w _ -> avail - w >= 0 && fits width (avail - w) rest

-- | Render a document and return its HTML together with the visible width of
--   each line.  The caller pads the block to a stable width so the signature
--   background does not shrink-wrap to changing expanded content.
renderHDoc :: Int -> HDoc -> (Text, [Int])
renderHDoc width doc = go 0 0 [] [(0, Break, doc)]
  where
    go :: Int -> Int -> [Int] -> [(Int, Mode, HDoc)] -> (Text, [Int])
    go col _ widths [] = (T.empty, reverse (col : widths))
    go col lbase0 widths ((ind, mode, d) : rest) =
      let lbase = if col == 0 then ind else lbase0
          startCol = if col == 0 then ind else col
      in case d of
        HEmpty -> go col lbase widths rest
        HCat a b -> go col lbase widths ((ind, mode, a) : (ind, mode, b) : rest)
        HBase x -> go col lbase widths ((lbase, mode, x) : rest)
        HNest k x -> go col lbase widths ((ind + k, mode, x) : rest)
        HSoft -> case mode of
          Flat ->
            let (html, lineWidths) = go (col + 1) lbase widths rest
            in (T.singleton ' ' <> html, lineWidths)
          Break ->
            let (html, lineWidths) = go 0 0 (col : widths) rest
            in (T.singleton '\n' <> html, lineWidths)
        HSoftZero -> case mode of
          Flat -> go col lbase widths rest
          Break ->
            let (html, lineWidths) = go 0 0 (col : widths) rest
            in (T.singleton '\n' <> html, lineWidths)
        HGroup x
          | mode == Flat -> go col lbase widths ((ind, Flat, x) : rest)
          | fits width (width - startCol) ((ind, Flat, x) : rest) ->
              go col lbase widths ((ind, Flat, x) : rest)
          | otherwise -> go col lbase widths ((ind, Break, x) : rest)
        HLeaf w html
          | w == 0 && T.null html -> go col lbase widths rest
          | col == 0 && ind > 0 ->
              let (restHtml, lineWidths) = go (ind + w) lbase widths rest
              in (T.replicate ind " " <> html <> restHtml, lineWidths)
          | otherwise ->
              let (restHtml, lineWidths) = go (col + w) lbase widths rest
              in (html <> restHtml, lineWidths)

-- ---------------------------------------------------------------------------
-- AST to interactive document

renderRoot :: SigRoot -> State RenderState HDoc
renderRoot = \case
  SigType typ -> renderTyp Set.empty typ
  SigDecl stat -> renderStat Set.empty stat

freshOccurrence :: State RenderState Text
freshOccurrence = do
  st <- get
  let n = rsNextId st
      ident = rsPrefix st <> T.pack (show n)
  modify' $ \s -> s {rsNextId = n + 1}
  pure ident

lookupAlias
  :: Set Text
  -> Text
  -> Maybe Ast.TypeApps
  -> State RenderState (Maybe AliasDef)
lookupAlias bound name apps = do
  st <- get
  if name `Set.member` bound
    then pure Nothing
    else do
      let argCount = maybe 0 (\(Ast.TypeApps args) -> length args) apps
      pure $ case resolveAlias (rsAnalysis st) (rsContext st) name of
        Just def
          | length (aliasDefParams def) == argCount
          , not (trivialAlias name def) -> Just def
        _ -> Nothing

renderAliasReference
  :: Set Text
  -> Text
  -> Maybe Ast.TypeApps
  -> State RenderState HDoc
renderAliasReference bound name apps = do
  defM <- lookupAlias bound name apps
  case defM of
    Just def -> do
      occurrenceId <- freshOccurrence
      st <- get
      let href = aliasCommandUri (rsTarget st) (rsExpanded st) occurrenceId
          collapse = occurrenceId `Set.member` rsExpanded st
      argsDoc <- maybe (pure HEmpty) (renderTypeApps bound) apps
      if collapse
        then do
          bodyDoc <- renderExpandedBody occurrenceId def apps
          pure (linkLeaf ("Collapse alias " <> name) name href
            <> argsDoc <> leafText " = " <> bodyDoc)
        else
          pure (linkLeaf ("Expand alias " <> name) name href <> argsDoc)
    Nothing -> do
      argsDoc <- maybe (pure HEmpty) (renderTypeApps bound) apps
      pure (leafText name <> argsDoc)

renderExpandedBody
  :: Text
  -> AliasDef
  -> Maybe Ast.TypeApps
  -> State RenderState HDoc
renderExpandedBody occurrenceId def apps = do
  saved <- get
  let params = aliasDefParams def
      args = maybe [] (\(Ast.TypeApps xs) -> xs) apps
      subst = if length params == length args then zip params args else []
      body = substTyp subst (aliasDefBody def)
  modify' $ \s -> s
    { rsContext = aliasDefFile def
    , rsPrefix = occurrenceId <> "."
    , rsNextId = 0
    }
  bodyDoc <- renderTyp Set.empty body
  modify' $ \s -> s
    { rsContext = rsContext saved
    , rsPrefix = rsPrefix saved
    , rsNextId = rsNextId saved
    }
  pure bodyDoc

renderTyp :: Set Text -> Ast.Typ -> State RenderState HDoc
renderTyp bound = \case
  Ast.TFlat n -> renderAliasReference bound n Nothing
  Ast.TGenericAlias n apps -> renderAliasReference bound n (Just apps)
  Ast.TCScalar c -> pure (leafText (pretty c))
  Ast.TNil -> pure (leafText "()")
  Ast.TArray t -> do
    td <- renderTyp bound t
    pure (hoverEnclosed "[" "]" [td])
  Ast.TParen t -> case flattenHoverPair t of
    Just ts -> do
      ds <- mapM (renderTyp bound) ts
      pure (HGroup (leafText "(" <> HNest 1 (hoverSep "," ds)
        <> HSoftZero <> leafText ")"))
    Nothing -> do
      td <- renderTyp bound t
      pure (leafText "(" <> td <> leafText ")")
  Ast.TPair l r -> do
    ld <- renderTyp bound l
    rd <- renderTyp bound r
    pure (HGroup (hoverSep "," [ld, rd]))
  t0@(Ast.TFunct _) -> renderFunct bound t0
  Ast.TRecord (Ast.RecordTyp props) -> do
    ds <- mapM (renderRecordProp bound) props
    pure (hoverEnclosed "#{" "}" ds)
  Ast.TPending t r -> do
    td <- renderTyp bound t
    rd <- renderRow bound r
    pure (td <> leafText "@" <> rd)
  Ast.TForall (Ast.TypeParams ts) eps t -> do
    let bound' = bound <> Set.fromList ts
        headDoc = leafText "forall " <> renderTypeParams ts
          <> renderEffParams eps <> leafText " ==>"
    td <- renderTyp bound' t
    pure (HGroup (headDoc <> HSoft <> td))
  Ast.TVar v -> pure (leafText v)

flattenHoverPair :: Ast.Typ -> Maybe [Ast.Typ]
flattenHoverPair = \case
  Ast.TPair l r -> (l :) <$> flattenHoverPair r
  _ -> Nothing

renderFunct :: Set Text -> Ast.Typ -> State RenderState HDoc
renderFunct bound t0 = do
  let (firstTyp, rest) = collectFunct t0
  firstDoc <- renderTyp bound firstTyp
  restDocs <- forM rest $ \(row, typ) -> do
    rowDoc <- if isEmptyHoverRow row
      then pure HEmpty
      else do
        rd <- renderRow bound row
        pure (rd <> leafText " ")
    td <- renderTyp bound typ
    pure (HSoft <> leafText "-> " <> rowDoc <> td)
  pure (HGroup (firstDoc <> HNest 2 (mconcat restDocs)))
  where
    collectFunct (Ast.TFunct (Ast.Funct i o r)) =
      let (next, more) = collectFunct o
      in (i, (r, next) : more)
    collectFunct t = (t, [])

isEmptyHoverRow :: Ast.EffRow -> Bool
isEmptyHoverRow = \case
  Ast.ERSugar [] Nothing -> True
  _ -> False

renderRecordProp
  :: Set Text
  -> Ast.RecordTypProp
  -> State RenderState HDoc
renderRecordProp bound (Ast.RecordTypProp _ mq n t _) = do
  td <- renderTyp bound t
  let modifier = maybe "val" pretty mq
  pure (leafText (modifier <> " " <> n <> " : ") <> td)

renderTypeApps :: Set Text -> Ast.TypeApps -> State RenderState HDoc
renderTypeApps _ (Ast.TypeApps []) = pure (leafText "#[]")
renderTypeApps bound (Ast.TypeApps args) = do
  ds <- mapM (renderTypeArg bound) args
  pure (hoverEnclosed "#[" "]" ds)

renderTypeArg :: Set Text -> Ast.TypeArg -> State RenderState HDoc
renderTypeArg bound = \case
  Ast.TAFlat n -> renderAliasReference bound n Nothing
  Ast.TAGenericAlias n apps -> renderAliasReference bound n (Just apps)
  Ast.TACScalar c -> pure (leafText (pretty c))
  Ast.TANil -> pure (leafText "()")
  Ast.TAArray t -> do
    td <- renderTypeArg bound t
    pure (hoverEnclosed "[" "]" [td])
  Ast.TAParen t -> do
    td <- renderTypeArg bound t
    pure (leafText "(" <> td <> leafText ")")
  Ast.TAPair l r -> do
    ld <- renderTypeArg bound l
    rd <- renderTypeArg bound r
    pure (HGroup (hoverSep "," [ld, rd]))
  Ast.TAFunct i o -> do
    idoc <- renderTypeArg bound i
    odoc <- renderTypeArg bound o
    pure (HGroup (idoc <> HNest 2 (HSoft <> leafText "-> " <> odoc)))
  Ast.TARecord (Ast.RecordTypeArg props) -> do
    ds <- forM props $ \(Ast.RecordTypeArgProp mq n t) -> do
      td <- renderTypeArg bound t
      let modifier = maybe "val" pretty mq
      pure (leafText (modifier <> " " <> n <> " : ") <> td)
    pure (hoverEnclosed "#{" "}" ds)
  Ast.TAMeta v -> pure (leafText v)

renderRow :: Set Text -> Ast.EffRow -> State RenderState HDoc
renderRow bound = \case
  Ast.ERVar v -> pure (leafText "`" <> leafText v)
  Ast.ERAlias n Nothing -> pure (leafText n)
  Ast.ERAlias n (Just apps) -> do
    appsDoc <- renderTypeApps bound apps
    pure (leafText n <> appsDoc)
  Ast.ERSugar entries tailVar -> do
    entryDocs <- mapM (renderRowEntry bound) entries
    let body = hoverSep ";" entryDocs
        tailPart = case tailVar of
          Nothing -> HEmpty
          Just v
            | null entries -> leafText " | `" <> leafText v
            | otherwise -> HSoft <> leafText "| `" <> leafText v
    pure (HGroup (HBase
      (leafText "{" <> HNest 2 (HSoftZero <> body <> tailPart)
        <> HSoftZero <> leafText "}")))

renderRowEntry :: Set Text -> Ast.EffRowEntry -> State RenderState HDoc
renderRowEntry bound = \case
  Ast.EREEffCons (Ast.EffCons (Ast.ECons n apps)) -> do
    appsDoc <- maybe (pure HEmpty) (renderTypeApps bound) apps
    pure (leafText n <> appsDoc)
  Ast.EREEffCons (Ast.EVar v) -> pure (leafText "`" <> leafText v)
  Ast.EREEffRow row -> do
    rd <- renderRow bound row
    pure (leafText "..." <> rd)

renderStat :: Set Text -> Ast.TopLevelStat -> State RenderState HDoc
renderStat bound = \case
  Ast.TypeDef _ n (Ast.TypeParams ts) t _ -> do
    td <- renderTyp (bound <> Set.fromList ts) t
    pure (HGroup (leafText "type " <> leafText n <> declParams ts
      <> leafText " = " <> td))
  Ast.OpaqueTypeDef _ n (Ast.TypeParams ts) t _ -> do
    td <- renderTyp (bound <> Set.fromList ts) t
    pure (HGroup (leafText "opaque " <> leafText "type " <> leafText n
      <> declParams ts <> leafText " = " <> td))
  Ast.RowDef _ n (Ast.TypeParams ts) row _ -> do
    rd <- renderRow (bound <> Set.fromList ts) row
    pure (HGroup (leafText "row " <> leafText n <> declParams ts
      <> leafText " = " <> rd))
  Ast.EnumDef _ n (Ast.TypeParams ts) cases _ -> do
    let bound' = bound <> Set.fromList ts
    caseDocs <- mapM (renderEnumCase bound') cases
    pure (HGroup (leafText "enum " <> leafText n
      <> enumParams ts
      <> mconcat [HSoft <> c | c <- caseDocs]))
  Ast.EffectDef _ n (Ast.TypeParams ts) ops _ -> do
    let bound' = bound <> Set.fromList ts
    opDocs <- mapM (renderEffectOp bound') ops
    pure (HGroup (leafText "effect " <> leafText n <> declParams ts
      <> HNest 2 (hoverOpsDoc opDocs) <> HSoft <> leafText "end"))
  Ast.ForeignEffectDef _ lib n ops _ -> do
    opDocs <- mapM (renderForeignOp bound) ops
    pure (HGroup (leafText "foreign " <> leafText ("'" <> lib <> "'")
      <> leafText " effect " <> leafText n
      <> HNest 2 (hoverOpsDoc opDocs) <> HSoft <> leafText "end"))
  Ast.ForeignTypeDef _ lib n close _ ->
    pure (HGroup (leafText "foreign " <> leafText ("'" <> lib <> "'")
      <> HSoft <> leafText "type " <> leafText n <> leafText " "
      <> leafText close))
  stat@(Ast.FunctDef {}) -> pure (leafText (pretty stat))
  Ast.ConstDef _ _ t _ _ -> renderTyp bound t

declParams :: [Text] -> HDoc
declParams [] = HEmpty
declParams ts = leafText " [" <> leafText (T.unwords ts) <> leafText "]"

enumParams :: [Text] -> HDoc
enumParams [] = HEmpty
enumParams ts = leafText "[" <> leafText (T.unwords ts) <> leafText "]"

renderEnumCase :: Set Text -> Ast.EnumCase -> State RenderState HDoc
renderEnumCase bound (Ast.EnumCase _ n fields _) = do
  fieldDocs <- mapM (renderEnumField bound) fields
  pure (HGroup (leafText "| " <> leafText n
    <> HNest 2 (mconcat [HSoft <> f | f <- fieldDocs])))

renderEnumField
  :: Set Text
  -> (Maybe Ast.ConstantQualifier, Text, Ast.Typ)
  -> State RenderState HDoc
renderEnumField bound (mq, f, t) = do
  td <- renderTyp bound t
  let modifier = maybe "val" pretty mq
  pure (leafText ("(" <> modifier <> " " <> f <> " : ")
    <> td <> leafText ")")

renderEffectOp :: Set Text -> Ast.EffectOp -> State RenderState HDoc
renderEffectOp bound (Ast.EffectOp _ opName f _) = do
  fd <- renderFunct bound (Ast.TFunct f)
  pure (leafText opName <> leafText " : " <> fd)

renderForeignOp :: Set Text -> Ast.ForeignOperation -> State RenderState HDoc
renderForeignOp bound (Ast.ForeignOperation _ sym opName f _) = do
  fd <- renderFunct bound (Ast.TFunct f)
  pure (leafText ("'" <> sym <> "'") <> leafText " as "
    <> leafText opName <> leafText " : " <> fd)

hoverOpsDoc :: [HDoc] -> HDoc
hoverOpsDoc [] = HEmpty
hoverOpsDoc [d] = HSoft <> d
hoverOpsDoc (d : ds) = HSoft <> d <> leafText ";" <> hoverOpsDoc ds

renderTypeParams :: [Text] -> HDoc
renderTypeParams [] = HEmpty
renderTypeParams ts =
  HGroup (leafText "[" <> HNest 2 (HSoftZero <> hoverSpaced (map leafText ts))
    <> HSoftZero <> leafText "]")

renderEffParams :: Ast.EffParams -> HDoc
renderEffParams (Ast.EffParams [] []) = HEmpty
renderEffParams (Ast.EffParams es rs) =
  leafText "{" <> hoverSpaced (map leafText es)
    <> (if null rs then HEmpty else leafText " | " <> hoverSpaced (map leafText rs))
    <> leafText "}"

hoverSep :: Text -> [HDoc] -> HDoc
hoverSep _ [] = HEmpty
hoverSep _ [d] = d
hoverSep sep (d : ds) = d <> leafText sep <> HSoft <> hoverSep sep ds

hoverSpaced :: [HDoc] -> HDoc
hoverSpaced [] = HEmpty
hoverSpaced [d] = d
hoverSpaced (d : ds) = d <> HSoft <> hoverSpaced ds

hoverEnclosed :: Text -> Text -> [HDoc] -> HDoc
hoverEnclosed open close items =
  HGroup $ HBase $
    leafText open
      <> HNest 2 (HSoftZero <> hoverSep ";" items)
      <> HSoftZero <> leafText close

-- ---------------------------------------------------------------------------
-- HTML leaves

leafText :: Text -> HDoc
leafText t
  | T.null t = HEmpty
  | otherwise = HLeaf (T.length t) (renderPlainTokens t)

linkLeaf :: Text -> Text -> Text -> HDoc
linkLeaf title label href =
  HLeaf (T.length label)
    ("<a href=\"" <> href <> "\" title=\"" <> escapeHtml title <> "\">"
      <> escapeHtml label <> "</a>")

renderPlainTokens :: Text -> Text
renderPlainTokens text = case lexHover text of
  Nothing -> escapeHtml text
  Just toks -> go 0 0
    where
      tokenCount = V.length toks
      go i pos
        | i >= tokenCount = escapeHtml (T.drop pos text)
        | otherwise =
            let tok = toks V.! i
                gap = escapeHtml
                  (T.take (max 0 (htStart tok - pos)) (T.drop pos text))
            in gap <> renderToken tok <> go (i + 1) (htEnd tok)

aliasCommandUri :: Target -> Set Text -> Text -> Text
aliasCommandUri target expanded occurrenceId =
  commandUri "marr.expandAlias"
    [ jsonString (targetUri target)
    , T.pack (show (targetLine target))
    , T.pack (show (targetCharacter target))
    , jsonString occurrenceId
    , "[" <> T.intercalate "," (map jsonString (Set.toList expanded)) <> "]"
    ]

renderToken :: HoverToken -> Text
renderToken tok =
  let escaped = escapeHtml (htText tok)
  in case tokenStyle (htKind tok) of
       Nothing -> escaped
       Just style -> "<span style=\"" <> style <> "\">" <> escaped <> "</span>"

tokenStyle :: Token -> Maybe Text
tokenStyle = \case
  TKW _ -> Just "color:var(--vscode-symbolIcon-keywordForeground);"
  TTVar _ -> Just "color:var(--vscode-symbolIcon-typeParameterForeground);"
  TInfixName _ -> Just "color:var(--vscode-symbolIcon-functionForeground);"
  TName _ -> Just "color:var(--vscode-symbolIcon-classForeground);"
  TInt _ -> Just "color:var(--vscode-symbolIcon-numberForeground);"
  TFloat _ -> Just "color:var(--vscode-symbolIcon-numberForeground);"
  THexInt _ -> Just "color:var(--vscode-symbolIcon-numberForeground);"
  THexFloat _ -> Just "color:var(--vscode-symbolIcon-numberForeground);"
  TString _ -> Just "color:var(--vscode-symbolIcon-stringForeground);"
  TPipe -> operatorStyle
  TArrow -> operatorStyle
  TStartsArrow -> operatorStyle
  TEndsArrow -> operatorStyle
  TRevArrow -> operatorStyle
  TMatchArrow -> operatorStyle
  THRPArrow -> operatorStyle
  TAssign -> operatorStyle
  TRebind -> operatorStyle
  TDollar -> operatorStyle
  TAt -> operatorStyle
  TSharp -> operatorStyle
  _ -> Nothing
  where
    operatorStyle = Just "color:var(--vscode-symbolIcon-operatorForeground);"
