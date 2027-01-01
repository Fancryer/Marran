{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Scope (
  enterScope,
  leaveScope,
  keepSubst,
  isTopLevel,
  findBinding,
  findBindingWithRow,
  findType,
  findEnum,
  enumOfConstructor,
  constructorNames,
  findEff,
  findHandler,
  findEffOps,
  findOpaque,
  hasLocalOpaque,
  findForeign,
  findForeignEffect,
  hasBinding,
  hasType,
  hasEff,
  hasHandler,
  addBinding,
  addBindingWithRow,
  addBindingWithTypeDirected,
  setTypeDirected,
  setConstant,
  bindLocal,
  bindLocalWithRow,
  findOperations,
  operationNames,
  addType,
  addEnum,
  addEffect,
  addOpaque,
  addForeign,
  addForeignEffect,
  addHandler,
  setCurrentModule,
  bindingNames,
  typeNames,
  effectNames,
  qualifiedNames,
  qualifiedOnlyNames,
  privateNames,
  globalScope,
  nativeScope,
  allNativeEntries
)
where

import Types (
    HandlerSig,
    Mutability(..),
    Typ(..),
    TypeArg(..),
    EffDef(..),
    OpaqueDef(..),
    ForeignTypeDef(..),
    ForeignEffectDef(..),
    Funct(..),
    TypeScheme,

    EffRow(RClosed, ROpen, RVar),
    Scheme(Scheme),
    Expr(..), NativeLambdaSign (..), tfunc, _a,
    Taste,
    pattern NLambda,
    enumCases, enumCaseName
  )
import TypedIR (Scope(..), ValueBinding(..), EnumDef(..), EnumCase(..))
import Control.Monad (forM, unless)
import qualified Data.Text as T
import qualified Builtins
import qualified Data.Map as Map
import CScalar (CScalar(..), cScalarConversionNames, cScalarIsFloat, cScalarNames)
import Control.Monad.Except (Except, throwError)
import Unify (TypeCheckM, TypeCheckError (SameScopeBindingShadowing, InferenceError), freshBoundM, freshMetaM, throwTypeCheckError)
import qualified Data.Maybe as Maybe
import Data.Text (Text)
import qualified Eff
import Eff (label)

enterScope :: Scope -> Scope
enterScope scope = Scope
  Map.empty
  Map.empty
  Map.empty
  scope.enums
  Nothing
  scope.typeSubst
  scope.typeArgSubst
  scope.effSubst
  scope.rowSubst
  scope.rowLacks
  scope.effLacks
  (Just scope)
  []
  []
  []
  Map.empty
  Map.empty
  Map.empty
  scope.currentModule

leaveScope :: Scope -> Except String Scope
leaveScope sc = case sc.parent of
  Nothing -> throwError "Cannot leave empty scope"
  Just p -> pure p

-- | Выйти из внутренней области: вернуть внешнюю, сохранив накопленные подстановки.
--   Унификация записывает результат в Scope, поэтому при выходе из области
--   нельзя просто взять родителя: подстановки были бы потеряны.
keepSubst :: Scope -> Scope -> Scope
keepSubst inner outer = outer {
    typeSubst    = inner.typeSubst,
    typeArgSubst = inner.typeArgSubst,
    effSubst     = inner.effSubst,
    rowSubst     = inner.rowSubst
  }

isTopLevel :: Bool -> Scope -> Bool
isTopLevel canBeGlobal sc = case sc.parent of
  Nothing -> canBeGlobal
  Just p -> isTopLevel False p

findBinding :: Bool -> Scope -> Text -> Maybe (TypeScheme, Expr, Mutability)
findBinding uptop sc name =
  (\(ValueBinding scheme expr mut _ _ _) -> (scheme, expr, mut)) <$>
    findBindingWithRow uptop sc name

-- | Like 'findBinding', but also returns the pending row of the binding.
findBindingWithRow :: Bool -> Scope -> Text -> Maybe ValueBinding
findBindingWithRow uptop sc name =
  case (Map.lookup name sc.values, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findBindingWithRow True p name
    _ -> Nothing

findType :: Bool -> Scope -> Text -> Maybe Typ
findType uptop sc name =
  case (Map.lookup name sc.types, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findType True p name
    _ -> Nothing

findEnum :: Bool -> Scope -> Text -> Maybe EnumDef
findEnum uptop sc name =
  case (Map.lookup name sc.enums, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findEnum True p name
    _ -> Nothing

-- | The enumeration and the case a constructor name stands for.
--
--   A constructor is a name in the program's scope, so two enums cannot share
--   one; the chain is searched from the innermost scope outwards, like every
--   other name.
enumOfConstructor :: Bool -> Scope -> Text -> Maybe (EnumDef, EnumCase)
enumOfConstructor uptop sc name =
  case found of
    Just r -> Just r
    Nothing -> case (uptop, sc.parent) of
      (True, Just p) -> enumOfConstructor True p name
      _ -> Nothing
  where
    found = case Maybe.listToMaybe
      [ (def, c)
      | def <- Map.elems sc.enums
      , c <- enumCases def
      , enumCaseName c == name
      ] of
      Just r -> Just r
      Nothing -> Nothing

findEff :: Bool -> Scope -> Text -> Maybe EffDef
findEff uptop sc name =
  case (Map.lookup name sc.effects, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findEff True p name
    _ -> Nothing

findHandler :: Bool -> Scope -> Maybe HandlerSig
findHandler uptop sc =
  case (sc.handlerSig, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findHandler True p
    _ -> Nothing

findEffOps :: Bool -> Scope -> Text -> Maybe [(Text, Funct)]
findEffOps uptop sc name =
  case findEff uptop sc name of
    Just (EffDef _ _ ops _ _ _) -> Just ops
    Nothing -> Nothing

findOpaque :: Bool -> Scope -> Text -> Text -> Maybe OpaqueDef
findOpaque uptop sc moduleName name =
  case (Map.lookup (moduleName, name) sc.opaques, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findOpaque True p moduleName name
    _ -> Nothing

-- | Does the module being checked declare an opaque type?  Inside such a
--   module the representation is transparent, so a value of a structural type
--   can still carry an opaque wrapper that has to be removed at a boundary.
hasLocalOpaque :: Scope -> Bool
hasLocalOpaque scope = go scope
  where
    go :: Scope -> Bool
    go sc =
      any ((== sc.currentModule) . fst) (Map.keys sc.opaques)
        || maybe False go sc.parent

findForeign :: Bool -> Scope -> Text -> Maybe ForeignTypeDef
findForeign uptop sc name =
  case (Map.lookup name sc.foreigns, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findForeign True p name
    _ -> Nothing

findForeignEffect :: Bool -> Scope -> Text -> Maybe ForeignEffectDef
findForeignEffect uptop sc name =
  case (Map.lookup name sc.foreignEffects, uptop, sc.parent) of
    (s@(Just _), _, _) -> s
    (Nothing, True, Just p) -> findForeignEffect True p name
    _ -> Nothing

hasBinding :: Bool -> Scope -> Text -> Bool
hasBinding uptop scope name = Maybe.isJust $ findBinding uptop scope name

hasType :: Bool -> Scope -> Text -> Bool
hasType uptop scope name = Maybe.isJust $ findType uptop scope name

hasEff :: Bool -> Scope -> Text -> Bool
hasEff uptop scope name = Maybe.isJust $ findEff uptop scope name

hasHandler :: Bool -> Scope -> Bool
hasHandler uptop scope = Maybe.isJust $ findHandler uptop scope

-- | All value names visible from here, nearest scope first and without
--   duplicates.  This is what a "did you mean?" suggestion searches: a name
--   bound in an inner scope must not be suggested twice, and it must win over
--   an outer binding of the same name.
bindingNames :: Scope -> [Text]
bindingNames = namesOf values

-- | All type names visible from here, for a suggestion about a type.
typeNames :: Scope -> [Text]
typeNames = namesOf types

-- | All effect names visible from here.
effectNames :: Scope -> [Text]
effectNames = namesOf effects

-- | All constructor names visible from here, nearest scope first and without
--   duplicates.  The constructors of an enumeration are values, so two
--   enumerations cannot share one; a nested scope may still introduce a
--   declaration with the same spelling.
constructorNames :: Scope -> [Text]
constructorNames = go
  where
    go :: Scope -> [Text]
    go scope =
      let here = concatMap (map enumCaseName . enumCases) (Map.elems scope.enums)
          outer = maybe [] go scope.parent
      in here <> filter (`notElem` here) outer

-- | The qualified spellings the imports would resolve if they were written,
--   nearest scope first and without duplicates.  Unlike 'bindingNames' these
--   are hints, not reachable names: the loader resolves a qualified use only
--   when the source writes it, so the hint is how a reader learns the spelling.
qualifiedNames :: Scope -> [Text]
qualifiedNames = go
  where
    go :: Scope -> [Text]
    go scope =
      let here = scope.qualifiedHints
          outer = maybe [] go scope.parent
      in here <> filter (`notElem` here) outer

-- | The qualified-only imported names, each with one spelling that reaches it.
qualifiedOnlyNames :: Scope -> [(Text, Text)]
qualifiedOnlyNames = go
  where
    go :: Scope -> [(Text, Text)]
    go scope =
      let here = scope.qualifiedOnlyHints
          outer = maybe [] go scope.parent
      in here <> filter (\(n, _) -> n `notElem` map fst here) outer

-- | The names an import left out because the module does not export them,
--   each with the module that declares it, nearest scope first.
privateNames :: Scope -> [(Text, Text)]
privateNames = go
  where
    go :: Scope -> [(Text, Text)]
    go scope =
      let here = scope.privateHints
          outer = maybe [] go scope.parent
      in here <> filter (\(n, _) -> n `notElem` map fst here) outer

-- | The keys of one of the three maps, walking the chain of enclosing scopes
--   and keeping the first occurrence of every name.
namesOf :: (Scope -> Map.Map Text a) -> Scope -> [Text]
namesOf field = go
  where
    go scope =
      let here = Map.keys (field scope)
          outer = maybe [] go scope.parent
      in here <> filter (`notElem` here) outer

addBinding :: Text -> TypeScheme -> Expr -> Mutability -> Scope -> TypeCheckM Scope
addBinding name typ expr mut = addBindingWithRow name typ expr mut Eff.empty

-- | Add a binding together with its pending row.  Most callers (declarations,
--   builtins, operation names) have no delayed computation to force and use
--   'addBinding'; the statement checker uses this one for @val@, @var@ and
--   @imm@ bindings.
addBindingWithRow :: Text -> TypeScheme -> Expr -> Mutability -> EffRow -> Scope -> TypeCheckM Scope
addBindingWithRow name typ expr mut row scope =
  addBindingWithTypeDirected name typ expr mut False row scope

-- | Add a binding and record whether applying it needs its type arguments at
--   run time.  A type-directed native always does; a user function or lambda
--   inherits the property from its body, and an importer has to know it or a
--   `with` call would erase the representations the callee needs.
addBindingWithTypeDirected
  :: Text -> TypeScheme -> Expr -> Mutability -> Bool -> EffRow -> Scope
  -> TypeCheckM Scope
addBindingWithTypeDirected name typ expr mut td row scope =
  if hasBinding False scope name then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow a `" <> name <> "` binding in the same scope!"
  else
    pure $ scope {values = Map.insert name (ValueBinding typ expr mut row td False) scope.values}

-- | Mark an existing binding as type-directed (or not).  The declaration pass
--   computes the property for every function before any body is checked, so a
--   recursive or mutually recursive call already sees it.
setTypeDirected :: Text -> Bool -> Scope -> Scope
setTypeDirected name td scope =
  scope {values = Map.adjust (\b -> b {vbTypeDirected = td}) name scope.values}

-- | Mark a binding as a @module val@ constant.
setConstant :: Text -> Scope -> Scope
setConstant name scope =
  scope {values = Map.adjust (\b -> b {vbConstant = True}) name scope.values}

-- | Insert a binding, shadowing whatever the current scope already has under
--   that name.
--
--   The checker's own bookkeeping uses this, not programs: an operation name
--   is a legitimate collision (two effects may declare the same operation, and
--   a row then decides which one a use means), while a user declaration that
--   repeats a name in one scope is a mistake 'addBinding' reports.
bindLocal :: Text -> TypeScheme -> Expr -> Mutability -> Scope -> Scope
bindLocal name typ expr mut scope =
  scope {values = Map.insert name (ValueBinding typ expr mut Eff.empty False False) scope.values}

-- | Like 'bindLocal', but keeps the pending row of the binding.
--
--   The checker uses this to put a recursive binding in place before its
--   right-hand side is checked: the placeholder is a stand-in for the value
--   being defined, so it has to carry the same row the final binding will.
bindLocalWithRow :: Text -> TypeScheme -> Expr -> Mutability -> EffRow -> Scope -> Scope
bindLocalWithRow name typ expr mut row scope =
  scope {values = Map.insert name (ValueBinding typ expr mut row False False) scope.values}

-- | The operations this name denotes, from the innermost scope that declares
--   any.
--
--   An operation is not a value binding: `effect A` and `effect B` may both
--   declare `ping`, and which one a use means is decided by the row, not by the
--   order of declarations.  A real binding of the same name — an argument, or
--   the operation a row licensed — shadows this, and callers look in
--   'findBinding' first.
findOperations :: Bool -> Scope -> Text -> [(Text, [Taste], Funct)]
findOperations uptop scope name = go scope
  where
    go :: Scope -> [(Text, [Taste], Funct)]
    go sc = case here sc of
      [] -> case (uptop, sc.parent) of
        (True, Just p) -> go p
        _ -> []
      found -> found

    here :: Scope -> [(Text, [Taste], Funct)]
    here sc =
      [ (effN, params, opType)
      | (effN, EffDef _ params ops _ _ _) <- Map.toList sc.effects
      , (opN, opType) <- ops
      , opN == name
      ]

-- | Every operation name the declared effects in scope provide, for a "did you
--   mean?" hint when a name is not bound.
operationNames :: Scope -> [Text]
operationNames = go
  where
    go :: Scope -> [Text]
    go sc =
      let here' =
            [ opN
            | EffDef _ _ ops _ _ _ <- Map.elems sc.effects
            , (opN, _) <- ops
            ]
          outer = maybe [] go sc.parent
      in here' <> filter (`notElem` here') outer

addType :: Text -> Typ -> Scope -> TypeCheckM Scope
addType name typ scope =
  if hasType False scope name then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow a `" <> name <> "` type in the same scope!"
  else
    pure $ scope {types = Map.insert name typ scope.types}

-- | Register a declared enumeration: the name denotes an opaque type (its
--   arguments are the parameters the declaration quantifies), and the
--   declaration itself is kept so that a @match@ can be checked for
--   exhaustiveness.
addEnum :: EnumDef -> Scope -> TypeCheckM Scope
addEnum def@(EnumDef name params _ _) scope =
  if hasType False scope name then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow a `" <> name <> "` type in the same scope!"
  else if Map.member name scope.enums then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow an `" <> name <> "` enumeration in the same scope!"
  else
    pure $ scope {
        types = Map.insert name (TEnum name (map TAVar params)) scope.types,
        enums = Map.insert name def scope.enums
      }

addEffect :: EffDef -> Scope -> TypeCheckM Scope
addEffect effDef@(EffDef name _ _ _ _ _) scope =
  if hasEff False scope name then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow an `" <> name <> "` effect in the same scope!"
  else
    pure $ scope {effects = Map.insert name effDef scope.effects}

addOpaque :: Text -> OpaqueDef -> Scope -> TypeCheckM Scope
addOpaque local def scope =
  if hasType False scope local then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow a `" <> local <> "` type in the same scope!"
  else
    pure $ scope {
        types = Map.insert local
          (TOpaque (opaqueModule def) (opaqueName def) (map TAVar (opaqueParams def)))
          scope.types,
        opaques = Map.insert (opaqueModule def, opaqueName def) def scope.opaques
      }

addForeign :: Text -> ForeignTypeDef -> Scope -> TypeCheckM Scope
addForeign local def scope =
  if hasType False scope local then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow a `" <> local <> "` type in the same scope!"
  else
    pure $ scope {
        types = Map.insert local (TForeign (foreignLibrary def) (foreignName def)) scope.types,
        foreigns = Map.insert local def scope.foreigns
      }

addForeignEffect :: Text -> ForeignEffectDef -> Scope -> TypeCheckM Scope
addForeignEffect local def scope =
  if hasEff False scope local || Map.member local scope.foreignEffects then
    throwTypeCheckError $ SameScopeBindingShadowing $ "Cannot shadow an `" <> local <> "` effect in the same scope!"
  else
    -- The operations are ordinary operation names in their effect row, so
    -- every lookup that reads `effects` sees them; the foreign declaration is
    -- kept beside it so the checker can still tell it cannot be handled by a
    -- Mårran handler and find its release operations.
    let effDef = EffDef local [] [ (n, f) | (n, _, f) <- foreignEffectOps def ] (foreignEffectDoc def) (foreignEffectOpDocs def) (foreignEffectOpSpans def)
    in pure $ scope {
        effects = Map.insert local effDef scope.effects,
        foreignEffects = Map.insert local def scope.foreignEffects
      }

setCurrentModule :: Text -> Scope -> Scope
setCurrentModule name scope = scope {currentModule = name}

addHandler :: HandlerSig -> Scope -> TypeCheckM Scope
addHandler sig scope =
  if hasHandler False scope then
    throwTypeCheckError $ SameScopeBindingShadowing "Cannot shadow an effect handler in the same scope!"
  else
    pure $ scope {handlerSig = Just sig}

-- | The initial scope.
--
--   The type of every builtin lives here; the interpreter gives the same
--   names their values and operations.  'Builtins.builtins' is the list the
--   two sides are checked against, so a name that is added on one side only is
--   reported while the scope is built rather than when a program first calls
--   it.
--
--   A program sees only the names of the native modules it imported, so this
--   is the whole native scope and 'nativeScope' is the filtered one.
globalScope :: [Text] -> TypeCheckM Scope
globalScope args = do
  entries <- allNativeEntries
  buildNativeScope args entries (dedupeByLocal entries)

-- | The native names a module may use.  Each spec is
--   @(module, declared name, local spelling)@; the same declaration can be
--   imported under more than one local name, and two modules may offer the
--   same declared name with different types.
nativeScope :: [(Text, Text, Text)] -> [Text] -> TypeCheckM Scope
nativeScope specs args = do
  entries <- allNativeEntries
  buildNativeScope args entries specs

dedupeByLocal :: [(Text, Text, [Taste], [Taste], Typ)] -> [(Text, Text, Text)]
dedupeByLocal = go []
  where
    go _ [] = []
    go seen ((m, n, _, _, _) : rest)
      | n `elem` seen = go seen rest
      | otherwise = (m, n, n) : go (n : seen) rest

-- | Every native declaration with its module and its signature.
allNativeEntries :: TypeCheckM [(Text, Text, [Taste], [Taste], Typ)]
allNativeEntries = do
  boundSay <- freshBoundM
  boundSayn <- freshBoundM
  boundEsay <- freshBoundM
  boundEsayn <- freshBoundM
  boundTrace <- freshBoundM
  boundForce <- freshBoundM
  boundWhnf <- freshBoundM

  boundError <- freshBoundM
  -- `parse` is the first type-directed builtin: its type argument is the type
  -- of the value it returns, and `with` supplies it at the call site.
  boundParse <- freshBoundM
  -- `exit` never returns, so its result is the bottom of every type.
  boundExit <- freshBoundM

  -- The polymorphic names of the native modules.
  --
  -- A record's fields are inferred at a single type ('Infer.inferRecord'), so
  -- a record could not hold a polymorphic field; these names are therefore
  -- plain functions of a module.  Every variable below is a meta that the
  -- scheme quantifies, so each use gets fresh ones.  A row variable is a meta
  -- for the same reason, and also because 'Unify.applyEffRowSubst' resolves
  -- rows through 'rowSubst' only for metas: a rigid row variable in a scheme
  -- would never be freshened.
  polyEntries <- do
    -- `Functions`
    idT <- freshMetaM
    constA <- freshMetaM
    constB <- freshMetaM
    flipA <- freshMetaM
    flipB <- freshMetaM
    flipC <- freshMetaM
    flipR <- freshMetaM
    compA <- freshMetaM
    compB <- freshMetaM
    compC <- freshMetaM
    compR <- freshMetaM
    appA <- freshMetaM
    appB <- freshMetaM
    appR <- freshMetaM
    curryA <- freshMetaM
    curryB <- freshMetaM
    curryC <- freshMetaM
    curryR <- freshMetaM
    uncurryA <- freshMetaM
    uncurryB <- freshMetaM
    uncurryC <- freshMetaM
    uncurryR <- freshMetaM

    -- `Arrays`
    headT <- freshMetaM
    headR <- freshMetaM
    tailT <- freshMetaM
    tailR <- freshMetaM
    emptyT <- freshMetaM
    emptyR <- freshMetaM
    alenT <- freshMetaM
    alenR <- freshMetaM
    mapA <- freshMetaM
    mapB <- freshMetaM
    mapR <- freshMetaM
    mapR0 <- freshMetaM
    filterT <- freshMetaM
    filterR <- freshMetaM
    filterR0 <- freshMetaM
    anyT <- freshMetaM
    anyR <- freshMetaM
    anyR0 <- freshMetaM
    allT <- freshMetaM
    allR <- freshMetaM
    allR0 <- freshMetaM
    foldlA <- freshMetaM
    foldlB <- freshMetaM
    foldlR <- freshMetaM
    foldlR0 <- freshMetaM
    foldrA <- freshMetaM
    foldrB <- freshMetaM
    foldrR <- freshMetaM
    foldrR0 <- freshMetaM
    concatT <- freshMetaM
    concatR0 <- freshMetaM
    concatR1 <- freshMetaM
    zipA <- freshMetaM
    zipB <- freshMetaM
    zipR0 <- freshMetaM
    zipR1 <- freshMetaM
    zipR2 <- freshMetaM
    atT <- freshMetaM
    atR <- freshMetaM
    takeT <- freshMetaM
    takeR <- freshMetaM
    dropT <- freshMetaM
    dropR <- freshMetaM
    ppT <- freshMetaM
    ppR <- freshMetaM
    apT <- freshMetaM
    apR <- freshMetaM

    -- `Pairs`, `Conv`
    fstL <- freshMetaM
    fstR <- freshMetaM
    sndL <- freshMetaM
    sndR <- freshMetaM
    fstRow <- freshMetaM
    sndRow <- freshMetaM
    showT <- freshMetaM

    -- `Error@try`
    tryA <- freshMetaM
    tryR <- freshMetaM

    -- The comparisons of any two values of one type.  `==` is structural and
    -- decides an enum's pattern match and a `val` pattern in a `match`;
    -- `===` is identity of the value itself, which is what a reader means by
    -- `1 === 1` being false: the two 1s are different values, even though they
    -- are equal.
    eqA <- freshMetaM
    refEqA <- freshMetaM
    neqA <- freshMetaM
    refNeqA <- freshMetaM

    let t = TVar
        -- a function whose latent row is `rw`; an empty row is a pure one
        fn = tfunc
        fnR i o rw = TFunct (Funct i o (RVar rw))
        -- an array of `x` whose elements may cost `rw`
        arr x rw = TArray (TVar x) (RVar rw)
        arrT ty rw = TArray ty (RVar rw)
        -- a builtin whose types and rows are both quantified
        poly name tvs rvs typ = (name, tvs, rvs, typ)

        functions =
          [ poly "id" [idT] [] $ fn (t idT) (t idT)
          , poly "const" [constA, constB] [] $ fn (t constA) (fn (t constB) (t constA))
          -- `flip` applies the function it is given, so its row is `R`; the
          -- row belongs to the final arrow, and building the closures performs
          -- nothing.
          , poly "flip" [flipA, flipB, flipC] [flipR] $
              fn (fn (t flipA) (fnR (t flipB) (t flipC) flipR))
                 (fn (t flipB) (fnR (t flipA) (t flipC) flipR))
          , poly "compose" [compA, compB, compC] [compR] $
              fn (fnR (t compB) (t compC) compR)
                 (fn (fnR (t compA) (t compB) compR)
                     (fnR (t compA) (t compC) compR))
          -- `apply` is the opposite: it applies at once, so the row of the
          -- returned function is paid by the call.
          , poly "apply" [appA, appB] [appR] $
              fn (fnR (t appA) (t appB) appR) (fnR (t appA) (t appB) appR)
          , poly "curry" [curryA, curryB, curryC] [curryR] $
              fn (fnR (TPair (t curryA) (t curryB) (RClosed [])) (t curryC) curryR) $
                fn (t curryA) (fnR (t curryB) (t curryC) curryR)
          , poly "uncurry" [uncurryA, uncurryB, uncurryC] [uncurryR] $
              fn (fn (t uncurryA) (fnR (t uncurryB) (t uncurryC) uncurryR))
                 (fnR (TPair (t uncurryA) (t uncurryB) (RClosed [])) (t uncurryC) uncurryR)
          ]

        arrays =
          -- An empty array performs the catchable `Error`, so `head` and
          -- `tail` carry that effect and a caller can handle "empty" the same
          -- way as a missing `at` index.
          [ poly "head" [headT] [headR] $
              TFunct (Funct (arr headT headR) (t headT) Eff.fxError)
          , poly "tail" [tailT] [tailR] $
              TFunct (Funct (arr tailT tailR) (arr tailT tailR) Eff.fxError)
          , poly "empty" [emptyT] [emptyR] $ fn (arr emptyT emptyR) TBoolean
          , poly "length" [alenT] [alenR] $ fn (arr alenT alenR) TInt
          -- The element row of the input is its own variable, not the row the
          -- function costs: tying them together would make the result of
          -- `map sayn []` depend on the order the two are unified in.
          , poly "map" [mapA, mapB] [mapR, mapR0] $
              fn (fnR (t mapA) (t mapB) mapR)
                 (fnR (arr mapA mapR0) (arr mapB mapR) mapR)
          , poly "filter" [filterT] [filterR, filterR0] $
              fn (fnR (t filterT) TBoolean filterR)
                 (fnR (arr filterT filterR0) (arr filterT filterR0) filterR)
          , poly "any" [anyT] [anyR, anyR0] $
              fn (fnR (t anyT) TBoolean anyR)
                 (fnR (arr anyT anyR0) TBoolean anyR)
          , poly "all" [allT] [allR, allR0] $
              fn (fnR (t allT) TBoolean allR)
                 (fnR (arr allT allR0) TBoolean allR)
          , poly "foldl" [foldlA, foldlB] [foldlR, foldlR0] $
              fn (fn (t foldlB) (fnR (t foldlA) (t foldlB) foldlR))
                 (fn (t foldlB) (fnR (arr foldlA foldlR0) (t foldlB) foldlR))
          , poly "foldr" [foldrA, foldrB] [foldrR, foldrR0] $
              fn (fn (t foldrA) (fnR (t foldrB) (t foldrB) foldrR))
                 (fn (t foldrB) (fnR (arr foldrA foldrR0) (t foldrB) foldrR))
          , poly "concat" [concatT] [concatR0, concatR1] $
              fn (arrT (TArray (TVar concatT) (RVar concatR1)) concatR0) (arr concatT concatR1)
          , poly "zip" [zipA, zipB] [zipR0, zipR1, zipR2] $
              fn (arr zipA zipR0) (fn (arr zipB zipR1) (TPair (TVar zipA) (TVar zipB) (RVar zipR2)))
          -- `at` reports an out-of-range index through `Error`, as the
          -- standard library says.
          , poly "at" [atT] [atR] $ fn (arr atT atR) (TFunct $ Funct TInt (TVar atT) Eff.fxError)
          , poly "take" [takeT] [takeR] $ fn TInt (fn (arr takeT takeR) (arr takeT takeR))
          , poly "drop" [dropT] [dropR] $ fn TInt (fn (arr dropT dropR) (arr dropT dropR))
          -- One element onto an end of an array.  `prepend` and `append`
          -- copy the array, so they are for building a small result, not for
          -- a loop that grows one element at a time; a loop uses a `List` and
          -- `List.to_array`, which is chunked for that reason.
          , poly "prepend" [ppT] [ppR] $ fn (t ppT) (fn (arr ppT ppR) (arr ppT ppR))
          , poly "append" [apT] [apR] $ fn (t apT) (fn (arr apT apR) (arr apT apR))
          , poly "range" [] [] $
              fn TInt (fn TInt (TFunct $ Funct TInt (TArray TInt (RClosed [])) Eff.fxError))
          , poly "range." [] [] $
              fn TFloat (fn TFloat (TFunct $ Funct TFloat (TArray TFloat (RClosed [])) Eff.fxError))
          ]

        pairs =
          [ poly "fst" [fstL, fstR] [fstRow] $ fn (TPair (TVar fstL) (TVar fstR) (RVar fstRow)) (TVar fstL)
          , poly "snd" [sndL, sndR] [sndRow] $ fn (TPair (TVar sndL) (TVar sndR) (RVar sndRow)) (TVar sndR)
          ]

        convs =
          [ poly "show" [showT] [] $ fn (t showT) TString
          ]

        -- `try` runs its body with an `Error` handler installed and hands a
        -- caught message to the second function; the row it costs is the row
        -- of the body without `Error`, which is the same row the handler
        -- calls.  Both arguments are functions and the result is evaluated,
        -- so the row sits on the arrow that returns the result:
        -- `(() -> {Error | R} A) -> (String -> R A) -> R A`.
        errorTry =
          [ poly "try" [tryA] [tryR] $
              fn (TFunct (Funct TNil (t tryA) (ROpen [Eff.label "Error"] tryR)))
                 (TFunct $ Funct
                    (TFunct (Funct TString (t tryA) (RVar tryR)))
                    (t tryA)
                    (RVar tryR))
          ]

        -- `==` compares two values of one type structurally, `===` compares
        -- the values themselves; `!=` and `!==` are their negations.  They are
        -- the only polymorphic operations on a value's content, which is why
        -- an enum's `match` and a `val` pattern use `==` rather than a
        -- comparison the checker synthesises.
        comparisons =
          [ poly "==" [eqA] [] $ fn (t eqA) (fn (t eqA) TBoolean)
          , poly "===" [refEqA] [] $ fn (t refEqA) (fn (t refEqA) TBoolean)
          , poly "!=" [neqA] [] $ fn (t neqA) (fn (t neqA) TBoolean)
          , poly "!==" [refNeqA] [] $ fn (t refNeqA) (fn (t refNeqA) TBoolean)
          ]

    let tag m (n, ts, rs, ty) = (m, n, ts, rs, ty)
    pure $
      map (tag "Functions") functions
      <> map (tag "Arrays") arrays
      <> map (tag "Pairs") pairs
      <> map (tag "Conv") convs
      <> map (tag "Conv") comparisons
      <> map (tag "Error") errorTry

  let tSay = TVar boundSay
      tSayn = TVar boundSayn
      tTrace = TVar boundTrace
      tForce = TVar boundForce
      tWhnf = TVar boundWhnf

      -- Curried shapes, spelled once so that a field of a library record and
      -- the flat name next to it cannot drift apart: both are built from this
      -- one table.
      i2i = tfunc TInt (tfunc TInt TInt)
      i2b = tfunc TInt (tfunc TInt TBoolean)
      i1i = tfunc TInt TInt
      f2f = tfunc TFloat (tfunc TFloat TFloat)
      f2b = tfunc TFloat (tfunc TFloat TBoolean)
      f1f = tfunc TFloat TFloat
      b2b = tfunc TBoolean TBoolean
      s2s = tfunc TString TString
      s2b = tfunc TString (tfunc TString TBoolean)
      s3s = tfunc TString (tfunc TString (tfunc TString TString))

      strings = TArray TString (RClosed [])
      ints = TArray TInt (RClosed [])
      -- `(code, (stdout, stderr))`, the shape a finished process reports.
      processResult = TPair TInt (TPair TString TString (RClosed [])) (RClosed [])
      processBytesResult = TPair TInt (TPair TBytes TBytes (RClosed [])) (RClosed [])
      -- `Nat` handles are raw `Int`s (D2); `net` wraps them in the
      -- transparent `Socket` and `Listener` records.  A peer is a
      -- `(host, port)` pair.
      netPeer = TPair TString TInt (RClosed [])
      netAccept = TPair TInt netPeer (RClosed [])

      -- The arithmetic, the strings and the booleans: monomorphic, so each
      -- entry is one declared type and needs no quantification.
      field m xs = [ (m, n, [], [], t) | (n, t) <- xs ]

      numbersFields = field "Numbers"
        [ ("pred", i1i)
        -- `/` and `%` report a zero divisor through `Error`, so their latent
        -- rows name the effect and a caller pays for it.  `quot` and `rem`
        -- are the pure counterparts: a zero divisor there is a diagnostic,
        -- because the caller already promised the divisor is non-zero.
        , ("+", i2i), ("-", i2i), ("*", i2i)
        , ("/", tfunc TInt (TFunct $ Funct TInt TInt Eff.fxError))
        , ("%", tfunc TInt (TFunct $ Funct TInt TInt Eff.fxError))
        , ("quot", i2i), ("rem", i2i)
        , ("neg", i1i), ("abs", i1i), ("max", i2i), ("min", i2i)
        , (">", i2b), ("<", i2b), ("<=", i2b), (">=", i2b)
        , ("+.", f2f), ("-.", f2f), ("*.", f2f), ("/.", f2f), ("%.", f2f)
        , ("neg.", f1f), ("abs.", f1f), ("max.", f2f), ("min.", f2f)
        , ("<.", f2b), (">.", f2b), ("<=.", f2b), (">=.", f2b)
        , ("to_int", tfunc TFloat TInt), ("to_float", tfunc TInt TFloat)
        , ("compare_float_total", tfunc TFloat (tfunc TFloat TInt))
        , ("sqrt", f1f), ("cbrt", f1f), ("exp", f1f), ("log", f1f)
        , ("log2", f1f), ("log10", f1f)
        , ("pow", f2f)
        , ("sin", f1f), ("cos", f1f), ("tan", f1f)
        , ("asin", f1f), ("acos", f1f), ("atan", f1f), ("atan2", f2f)
        , ("floor", tfunc TFloat TInt), ("ceil", tfunc TFloat TInt)
        , ("round", tfunc TFloat TInt), ("trunc", tfunc TFloat TInt)
        ]

      stringsFields = field "Strings"
        [ ("++", tfunc TString s2s)
        , ("length", tfunc TString TInt)
        , ("is_empty", tfunc TString TBoolean)
        , ("starts_with", s2b), ("ends_with", s2b)
        , ("index_of", tfunc TString (tfunc TString TInt))
        -- start, length, string
        , ("sub", tfunc TInt (tfunc TInt (tfunc TString TString)))
        -- separator, string
        , ("split", tfunc TString (tfunc TString strings))
        , ("join", tfunc TString (tfunc strings TString))
        , ("trim", s2s), ("upper", s2s), ("lower", s2s)
        , ("contains", s2b), ("replace", s3s)
        , ("compare", tfunc TString (tfunc TString TInt))
        , ("chars", tfunc TString strings)
        , ("ord", TFunct $ Funct TString TInt Eff.fxError)
        , ("chr", TFunct $ Funct TInt TString Eff.fxError)
        ]

      booleanFields = field "Booleans"
        [ ("not", b2b)
        , ("||", tfunc TBoolean b2b), ("&&", tfunc TBoolean b2b)
        , ("^", tfunc TBoolean b2b), ("nor", tfunc TBoolean b2b)
        , ("nand", tfunc TBoolean b2b)
        , ("and", tfunc TBoolean b2b)
        , ("or", tfunc TBoolean b2b)
        ]

      -- Byte strings.  The operations work on the opaque `Bytes` type and
      -- never expose the buffer; `of_array` and `to_array` are the only
      -- crossings to `[Int]`.
      bytesFields = field "Bytes"
        [ ("empty", TBytes)
        , ("length", tfunc TBytes TInt)
        , ("at", tfunc TBytes (TFunct $ Funct TInt TInt Eff.fxError))
        , ("slice", tfunc TInt (tfunc TInt (tfunc TBytes TBytes)))
        , ("concat", tfunc (TArray TBytes (RClosed [])) TBytes)
        , ("repeat", tfunc TInt (tfunc TBytes TBytes))
        , ("of_array", TFunct $ Funct (TArray TInt (RClosed [])) TBytes Eff.fxError)
        , ("to_array", tfunc TBytes ints)
        , ("compare", tfunc TBytes (tfunc TBytes TInt))
        , ("append", tfunc TBytes (tfunc TBytes TBytes))
        , ("find", tfunc TBytes (tfunc TBytes TInt))
        , ("split", tfunc TBytes (tfunc TBytes (TArray TBytes (RClosed []))))
        , ("starts_with", tfunc TBytes (tfunc TBytes TBoolean))
        ]

      -- C scalar conversions: `Int`/`Float` cross the FFI boundary only
      -- through an explicit conversion, and the narrowing direction may fail.
      cScalarTypes =
        [ let (toName, fromName) = cScalarConversionNames c
              ctyp = TCScalar c
          in if cScalarIsFloat c
               then [ ("FFI", toName, [], [], TFunct $ Funct TFloat ctyp Eff.fxError)
                    , ("FFI", fromName, [], [], tfunc ctyp TFloat)
                    ]
               else [ ("FFI", toName, [], [], TFunct $ Funct TInt ctyp Eff.fxError)
                    , ("FFI", fromName, [], [], tfunc ctyp TInt)
                    ]
        | c <- [minBound .. maxBound :: CScalar]
        ]

      -- A value the interpreter builds directly.  Its arrows are opened below,
      -- so the row of the argument is charged at the call site.
      native m name typ = (m, name, [], [], typ)

      -- A parameterised builtin: its type variables are quantified by the
      -- scheme, so every instantiation gets fresh ones.
      quantified m name tvs typ = (m, name, tvs, [], typ)

      -- An operation of a built-in effect.  The program sees it as a function
      -- whose latent row names the effects it may perform.  As with a declared
      -- operation and every curried `funct`, the row belongs on the last
      -- arrow of the spine: applying the operation to a prefix builds a
      -- closure and performs nothing until the final argument arrives.
      operation m name input output fx =
        (m, name, [], [], go input output (RClosed (map Eff.label fx)))
        where
          go i (TFunct (Funct i' o' _)) row = tfunc i (go i' o' row)
          go i o row = TFunct $ Funct i o row

      entries =
        numbersFields <> stringsFields <> booleanFields <> bytesFields
        <> concat cScalarTypes
        <> [ quantified "Memory" "force" [boundForce] $ TFunct $ Funct tForce tForce Eff.empty
        , quantified "Memory" "whnf" [boundWhnf] $ TFunct $ Funct tWhnf tWhnf Eff.empty
        , quantified "Output" "say" [boundSay] $ TFunct $ Funct tSay TNil Eff.fxOutput
        , quantified "Output" "sayn" [boundSayn] $ TFunct $ Funct tSayn TNil Eff.fxOutput
        -- Standard error has the same rendering as `say`/`sayn`; the effect
        -- is still `Output`.
        , quantified "Output" "esay" [boundEsay] $
            TFunct $ Funct (TVar boundEsay) TNil Eff.fxOutput
        , quantified "Output" "esayn" [boundEsayn] $
            TFunct $ Funct (TVar boundEsayn) TNil Eff.fxOutput
        -- `trace 'label' v`: the label is ordinary text, the value comes back
        -- unchanged, so it reads `String -> `A -> {Output} `A`.
        , quantified "Output" "trace" [boundTrace] $
            TFunct $ Funct TString (TFunct $ Funct tTrace tTrace Eff.fxOutput) Eff.empty
        , operation "Input" "read_int" TNil TInt ["Input"]
        , operation "Input" "read_string" TNil TString ["Input"]
        , operation "Input" "read_float" TNil TFloat ["Input"]
        , operation "Input" "read_boolean" TNil TBoolean ["Input"]
        -- End of input and the rest of it: `read_string` reports EOF through
        -- `Error`, so a loop that must stop cleanly needs a total test.
        , operation "Input" "input_eof" TNil TBoolean ["Input"]
        , operation "Input" "read_all" TNil TString ["Input"]
        , operation "Input" "read_all_lines" TNil (TArray TString (RClosed [])) ["Input"]
        , ( "Random", "random_int"
          , []
          , []
          , TFunct $ Funct TInt (TFunct $ Funct TInt TInt Eff.fxRandom) Eff.empty
          )
        , operation "Random" "random_float" TNil TFloat ["Random"]
        , operation "Random" "random_boolean" TNil TBoolean ["Random"]
        , operation "Random" "random_string" TInt TString ["Random"]
        , operation "Random" "random_seed" TInt TNil ["Random"]
        , operation "Time" "ms" TNil TInt ["Time"]
        , operation "Time" "sleep" TInt TNil ["Time"]
        , operation "Time" "monotonic_ms" TNil TInt ["Time"]
        , operation "Time" "unix_ms" TNil TInt ["Time"]
        , operation "Time" "local_offset_minutes" TNil TInt ["Time"]
        -- `Env`, `File` and `System`.  A file operation that
        -- can fail names `Error` in its row as well, so a handler for it is
        -- optional but a `try` or `under Error` can catch the failure.
        , operation "Env" "get_env" TString TString ["Env"]
        , operation "Env" "set_env" TString (tfunc TString TNil) ["Env"]
        , operation "Env" "env_has" TString TBoolean ["Env"]
        , operation "Env" "unset_env" TString TNil ["Env"]
        , operation "Env" "env_names" TNil strings ["Env"]
        , operation "File" "read_file" TString TString ["File", "Error"]
        , operation "File" "write_file" TString (tfunc TString TNil) ["File", "Error"]
        , operation "File" "append_file" TString (tfunc TString TNil) ["File", "Error"]
        , operation "File" "exists" TString TBoolean ["File"]
        , operation "File" "is_file" TString TBoolean ["File"]
        , operation "File" "is_dir" TString TBoolean ["File"]
        , operation "File" "walk" TString strings ["File", "Error"]
        , operation "File" "delete_file" TString TNil ["File", "Error"]
        , operation "File" "list_directory" TString strings ["File", "Error"]
        , operation "File" "read_bytes" TString TBytes ["File", "Error"]
        , operation "File" "write_bytes" TString (tfunc TBytes TNil) ["File", "Error"]
        , operation "File" "append_bytes" TString (tfunc TBytes TNil) ["File", "Error"]
        , operation "File" "rename_file" TString (tfunc TString TNil) ["File", "Error"]
        , operation "File" "make_directory" TString TNil ["File", "Error"]
        , operation "File" "make_directory_all" TString TNil ["File", "Error"]
        , operation "File" "remove_directory" TString TNil ["File", "Error"]
        , operation "File" "size" TString TInt ["File", "Error"]
        , operation "File" "modified_ms" TString TInt ["File", "Error"]
        -- `Process`: a child is run directly (no shell) and its output is
        -- captured.  A non-zero exit is an ordinary result, not `Error`.
        , operation "Process" "run" TString (tfunc strings processResult) ["Process", "Error"]
        , operation "Process" "run_in" TString
            (tfunc strings (tfunc TString processResult)) ["Process", "Error"]
        , operation "Process" "run_with_stdin" TString
            (tfunc strings (tfunc TString processResult)) ["Process", "Error"]
        , operation "Process" "run_bytes" TString
            (tfunc strings processBytesResult) ["Process", "Error"]
        , operation "Process" "run_bytes_in" TString
            (tfunc strings (tfunc TString processBytesResult)) ["Process", "Error"]
        -- `Net`: TCP sockets.  Every failure is `Error`, so the source `net`
        -- module can turn it into `Either`; `close` is total and idempotent.
        , operation "Net" "connect" TString (tfunc TInt TInt) ["Net", "Error"]
        , operation "Net" "listen" TString (tfunc TInt TInt) ["Net", "Error"]
        , operation "Net" "accept" TInt netAccept ["Net", "Error"]
        , operation "Net" "local_port" TInt TInt ["Net", "Error"]
        , operation "Net" "resolve" TString strings ["Net", "Error"]
        , operation "Net" "send_bytes" TInt (tfunc TBytes TInt) ["Net", "Error"]
        , operation "Net" "recv_bytes" TInt (tfunc TInt TBytes) ["Net", "Error"]
        , operation "Net" "recv_all" TInt (tfunc TInt TBytes) ["Net", "Error"]
        , operation "Net" "recv_line" TInt (tfunc TInt TBytes) ["Net", "Error"]
        , operation "Net" "peer_address" TInt netPeer ["Net", "Error"]
        , operation "Net" "close" TInt TNil ["Net"]
        , operation "Net" "close_listener" TInt TNil ["Net"]
        -- `args` is an operation, not a constant: the command line is read when
        -- the program asks for it, and a program that does not name `System`
        -- cannot see it.
        , operation "System" "args" TNil strings ["System"]
        , operation "System" "hostname" TNil TString ["System"]
        , operation "System" "system" TString TInt ["System"]
        -- `exit` never returns, like `error`: its result is the bottom type.
        , quantified "System" "exit" [boundExit] $
            TFunct $ Funct TInt (TVar boundExit) (Eff.closedOfFlat "System")
        -- `error` never returns, so its result is the bottom of every type: a
        -- use reads as whatever the surrounding expression needs.  It is also
        -- an operation of the built-in effect `Error` below, which is what
        -- makes a use charge `Error` and lets `under Error to ...` catch it.
        , quantified "Error" "error" [boundError] $
            TFunct $ Funct TString (TVar boundError) (Eff.closedOfFlat "Error")
        -- `assert` performs `Error` only when the condition fails, which the
        -- type cannot express: the call is charged as if it may, and a program
        -- that asserts inside `under Error to ...` pays for the handler.
        , native "Error" "assert" (TFunct $ Funct TBoolean (TFunct $ Funct TString TNil Eff.fxError) Eff.empty)
        -- `parse with [T] s`: the type argument is the type of the result.
        -- It is a hidden argument at run time (see `Builtins.TypeDirected`),
        -- so the visible type is a plain `String -> {Error} `T`.
        , quantified "Conv" "parse" [boundParse] $
            TFunct $ Funct TString (TVar boundParse) Eff.fxError
        ]

      flatNames = map (\(_, n, _, _, _) -> n) (entries <> polyEntries)
      undocumented = [ n | n <- flatNames, n `notElem` Builtins.names ]

  unless (null undocumented) $
    throwTypeCheckError $ InferenceError $ T.concat [
        "internal error: the type checker binds names the builtin table lacks",
        report "the checker binds" undocumented
      ]

  pure (polyEntries <> entries)

report :: Text -> [Text] -> Text
report what ns =
  if null ns then "" else "; " <> what <> ": " <> T.intercalate ", " ns

-- | Give every arrow of a builtin's curried spine a fresh row tail.
openArrows :: Typ -> TypeCheckM (Typ, [Taste])
openArrows = go
  where
    go ty = case ty of
      TFunct (Funct i o fxs) -> do
        r <- freshMetaM
        (o', rs) <- go o
        let (fxs', rs') = case fxs of
              RClosed cs -> (ROpen cs r, r : rs)
              _ -> (fxs, rs)
        pure (TFunct (Funct i o' fxs'), rs')
      _ -> pure (ty, [])

valueOf :: Text -> TypeScheme -> Expr
valueOf name scheme = case scheme._a of
  TFunct (Funct i o fxs) -> NLambda (NativeLambdaSign name i o fxs)
  t -> NLambda (NativeLambdaSign name t t Eff.empty)

buildNativeScope ::
     [Text]
  -> [(Text, Text, [Taste], [Taste], Typ)]
  -> [(Text, Text, Text)]
  -> TypeCheckM Scope
buildNativeScope _args entries specs = do
  let emptyScope = Scope
        Map.empty
        Map.empty
        Map.empty
        Map.empty
        Nothing
        Map.empty
        Map.empty
        Map.empty
        Map.empty
        Map.empty
        Map.empty
        Nothing
        []
        []
        []
        Map.empty
        Map.empty
        Map.empty
        ""

      errorEff = EffDef "Error" [] [
          ("error", Funct TString TNothing Eff.empty)
        ] Nothing Map.empty Map.empty
      errorScope = emptyScope {effects = Map.singleton "Error" errorEff}
      builtinScope = emptyScope {
          parent = Just errorScope
        , types = Map.fromList [(n, TCScalar c) | (n, c) <- cScalarNames]
        }

  bindings <- forM entries $ \(m, n, tvs, rvs, typ) -> do
    (openedTyp, rowVars) <- openArrows typ
    let scheme = Scheme tvs [] (rvs <> rowVars) Map.empty Map.empty openedTyp
        isConst = any (\b -> Builtins.bModule b == m && Builtins.bName b == n
                          && case Builtins.bKind b of
                               Builtins.Constant -> True
                               _ -> False) Builtins.builtins
    pure ((m, n), ValueBinding scheme (valueOf n scheme) Val Eff.empty False isConst)

  let table = Map.fromList bindings
      missing = [ (m, n) | (m, n, _) <- specs, not (Map.member (m, n) table) ]
  unless (null missing) $
    throwTypeCheckError $ InferenceError $ T.concat [
        "internal error: the checker asked for a native name the builtin table lacks",
        report "missing" [ m <> "::" <> n | (m, n) <- missing ]
      ]
  let selected =
        [ (local, binding)
        | (m, n, local) <- specs
        , Just binding <- [Map.lookup (m, n) table]
        ]
  pure builtinScope {values = Map.fromList selected}
