{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Eff (
  empty,
  label,
  elabel,
  labels,
  closedOfFlat,
  closedOfFlatWith,
  isEmpty,
  extractEffects,
  extractTypeEffects,
  typeHasEffect,
  unionEffRows,
  unionEffRowsList,
  appendEff,
  rowHasEffect,
  pureEffDeclWithOps,
  fxInput,
  fxOutput,
  fxEnv,
  fxFile,
  fxRandom,
  fxTime,
  fxSystem,
  fxError,
  fxVar,
  fxRead,
  fxRebind,
  fxCell,
  markerEffects
) where
import Types
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Utils

empty :: EffRow
empty = RClosed []

label :: Text -> EffCons
label = EffCons . elabel

elabel :: Text -> ECons
elabel = flip ECons []

labels :: [Text] -> [EffCons]
labels = map label

closedOfFlat :: Text -> EffRow
closedOfFlat l = RClosed [label l]

-- | The row of one effect, performed with the arguments of this use:
--   @Ask@ with @[`m]@ is @{Ask[`m]}@.
closedOfFlatWith :: Text -> [TypeArg] -> EffRow
closedOfFlatWith l args = RClosed [EffCons (ECons l args)]

isEmpty :: EffRow -> Bool
isEmpty = \case RClosed [] -> True; _ -> False

extractEffects :: EffRow -> [EffCons]
extractEffects = \case
  RClosed fxs' -> fxs'
  ROpen fxs' _ -> fxs'
  _ -> []

rowHasEffect :: EffRow -> EffCons -> Bool
rowHasEffect r = (`elem` extractEffects r)

-- | Every effect that a type mentions: in its components, in its pending
--   row and in the latent row of an arrow.
extractTypeEffects :: Typ -> [EffCons]
extractTypeEffects = \case
  TArray t r -> extractTypeEffects t <> extractEffects r
  TPair l r fx -> extractTypeEffects l <> extractTypeEffects r <> extractEffects fx
  TFunct (Funct i o r) -> extractTypeEffects i <> extractTypeEffects o <> extractEffects r
  TRecord props r ->
    Utils.uniqPreserveOrder $ concatMap (extractTypeEffects . tTyp) props <> extractEffects r
  TEnum _ args -> Utils.uniqPreserveOrder $ concatMap (extractTypeEffects . typeArgToTyp) args
  TOpaque _ _ args -> Utils.uniqPreserveOrder $ concatMap (extractTypeEffects . typeArgToTyp) args
  TForall _ _ _ _ _ t -> extractTypeEffects t
  _ -> []

typeHasEffect :: Typ -> EffCons -> Bool
typeHasEffect t = (`elem` extractTypeEffects t)

appendEff :: EffRow -> EffCons -> EffRow
appendEff r e = case r of
  ROpen cs t -> ROpen (cs <> [e]) t
  RClosed cs -> RClosed $ cs <> [e]
  _ -> r

unionEffRows :: EffRow -> EffRow -> EffRow
unionEffRows r1 r2 =
  let effects1 = extractEffects r1 in
  let effects2 = extractEffects r2 in

  let combinedEffects = sort $ nub $ effects1 <> effects2 in

  case (r1, r2) of
    -- Если хотя бы один ряд открытый - результат открытый
    (ROpen _ v, _) -> ROpen combinedEffects v
    (_, ROpen _ v) -> ROpen combinedEffects v
    -- Оба закрытые
    (RClosed _, RClosed _) -> RClosed combinedEffects
    (RVar v1, RVar v2) ->
      if v1 == v2 then RVar v1 else ROpen [] v1
    (RVar v, r) -> ROpen (extractEffects r) v
    (r, RVar v) -> ROpen (extractEffects r) v

unionEffRowsList :: [EffRow] -> EffRow
unionEffRowsList = foldl unionEffRows $ RClosed []

pureEffDeclWithOps :: Text -> [(Text, Funct)] -> EffDef
pureEffDeclWithOps name ops = EffDef name [] ops Nothing Map.empty Map.empty

-- | The effects the checker produces by itself.
--
--   They have no operations, because nothing can perform them: `var`, `rebind`
--   and a read of a mutable binding add the label to the row, and the checker
--   checks that row at the point of use.  A handler needs an operation to
--   handle, so `under Var` has nothing to do and is refused.
markerEffects :: Set.Set Text
markerEffects = Set.fromList ["Read", "Var", "Rebind", "Cell"]

fxInput, fxOutput, fxEnv, fxFile, fxRandom, fxTime, fxSystem, fxError, fxVar, fxRead, fxRebind, fxCell :: EffRow
fxInput = closedOfFlat "Input"
fxOutput = closedOfFlat "Output"
fxEnv = closedOfFlat "Env"
fxFile = closedOfFlat "File"
fxRandom = closedOfFlat "Random"
fxTime = closedOfFlat "Time"
fxSystem = closedOfFlat "System"
fxError = closedOfFlat "Error"
fxVar = closedOfFlat "Var"
fxRead = closedOfFlat "Read"
fxRebind = closedOfFlat "Rebind"
fxCell = closedOfFlat "Cell"