{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The type entries of the @TYPE@ table, read and written as canonical
--   @ilyn@ text.
--
--   The archive stores a type as the text the @ilyn@ writer would produce for
--   it, and the loader parses that text once instead of carrying a second
--   grammar (@design\/bamse-schema.md@ §4.5).  The writer here is the same
--   encoder the interface files use, so a type in a @TYPE@ entry and the same
--   type in a @.ilyn@ file are the same bytes; the reader is the @Av@ document
--   reader over the type grammar of @docs\/reference-manual\/13-artifacts.md@ §13.2.3.
module TypeText
  ( encodeTypeText
  , encodeTypeTextIn
  , encodeTypeTextInWith
  , encodeTypeRepText
  , decodeTypeText
  , decodeTypeTyp
  , decodeTypeTypWith
  ) where

import Control.Monad.State.Strict (StateT(..), evalStateT, get, put)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

import qualified Av
import qualified Ilyn
import CScalar (cScalarName)
import Span (noSpan)
import Types (ECons(..), EffCons(..), EffRow(..), Funct(..), Mutability(..),
               TRecordProp(..), Taste(..), Typ(..), TypeArg(..), typToTypeArg)
import TypedIR
  (TypeRep(..), TypeRepProp(..), TypeShape(..), typeRepWithEnums)

-- | The canonical text of a type, as the @TYPE@ table carries it.
--
--   An enumeration's reference carries the module that declares it, and a
--   bare 'Typ' does not: 'Ilyn.renderTypeText' refuses such a type rather than
--   writing a reference the loader would have to guess at.
encodeTypeText :: Typ -> Either Text Text
encodeTypeText = Ilyn.renderTypeText

-- | The same text for a type that names enumerations, with the module of each
--   declaration supplied by the caller.
encodeTypeTextIn :: Text -> Map.Map Text Text -> Typ -> Either Text Text
encodeTypeTextIn = Ilyn.renderTypeTextIn

-- | The same with the declaration's type parameters seeded, for a field type
--   of an enumeration.
encodeTypeTextInWith ::
     Text -> Map.Map Text Text -> [Taste] -> Typ -> Either Text Text
encodeTypeTextInWith = Ilyn.renderTypeTextInWith

-- | The canonical text of a run-time type, as a @with@ argument carries it.
--
--   A representation is the value side of the same grammar, so writing it is
--   the inverse of 'decodeTypeText': the shape becomes a 'Typ' and the
--   ordinary encoder writes it.  A shape that the encoder cannot spell -- an
--   unresolved type variable, or a type the language does not build -- is
--   refused, which leaves the declaration to the interpreter.
encodeTypeRepText :: Text -> Map.Map Text Text -> TypeRep -> Either Text Text
encodeTypeRepText own enums (TypeRep shape _) =
  encodeTypeTextIn own enums =<< typOfShape shape
  where
    typOfShape = \case
      ShapeInt -> pure TInt
      ShapeFloat -> pure TFloat
      ShapeBoolean -> pure TBoolean
      ShapeString -> pure TString
      ShapeBytes -> pure TBytes
      ShapeCScalar c -> pure (TCScalar c)
      ShapeNil -> pure TNil
      ShapeArray t -> TArray <$> typOfShape (trShape t) <*> pure (RClosed [])
      ShapePair a b -> TPair
        <$> typOfShape (trShape a)
        <*> typOfShape (trShape b)
        <*> pure (RClosed [])
      ShapeRecord props -> TRecord
        <$> mapM prop props
        <*> pure (RClosed [])
      ShapeEnum n args -> pure (TEnum n args)
      ShapeOpaque m n args -> pure (TOpaque m n args)
      ShapeForeign l n -> pure (TForeign l n)
      ShapeVar v -> Left ("the type argument is the unresolved variable `" <> v <> "`")
      ShapeUnsupported what -> Left ("the type argument is " <> what)
    prop (TypeRepProp m n t) = TRecordProp m n <$> typOfShape (trShape t) <*> pure Nothing <*> pure noSpan

-- | Read a @TYPE@ entry back into the runtime representation of its type.
--
--   The entry names an enumeration but does not repeat its cases, so an
--   enumeration appears in a shape by name; a value that needs the
--   declaration gets it from the @ENUM@ table when that table is handed in.
--   A decoded shape carries no declarations of its own.
decodeTypeText :: Text -> Either Text TypeRep
decodeTypeText src = typeRepWithEnums Map.empty <$> decodeTypeTyp src

-- | Read a @TYPE@ entry as the checker's type, which is what an enumeration
--   declaration is built from.
decodeTypeTyp :: Text -> Either Text Typ
decodeTypeTyp = decodeTypeTypWith Map.empty

-- | 'decodeTypeTyp' with the declaration's parameters bound already.
--
--   An enumeration field's text names the declaration's parameters as @a0@,
--   @a1@, …; seeding those names with the parameter 'Taste's makes the field
--   share them, which is what lets a later substitution recognize the
--   variable.  A name the seed does not hold is a variable of its own.
decodeTypeTypWith :: Map.Map Text Taste -> Text -> Either Text Typ
decodeTypeTypWith seed src = do
  value <- case Av.parseInterface "TYPE" src of
    Left err -> Left ("the entry is not an interface document: " <> Av.aeMessage err)
    Right v -> Right v
  evalStateT (decodeTyp seed value) 0

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

type Reader a = StateT Int (Either Text) a

-- | A binder name becomes a 'Taste' of its own.  The counter keeps two names
--   distinct, because 'Taste' equality compares the identifier and not the
--   spelling.  A type that reaches the runtime has no free variable that
--   matters, so the level is zero.
freshTaste :: Text -> Reader Taste
freshTaste name = do
  n <- get
  put (n + 1)
  pure (Meta name (negate (n + 1)) 0)

decodeTyp :: Map.Map Text Taste -> Av.Value -> Reader Typ
decodeTyp seed v = do
  m <- asMap "a type" v
  tag <- textField "tag" m
  case tag of
    "int" -> pure TInt
    "float" -> pure TFloat
    "boolean" -> pure TBoolean
    "string" -> pure TString
    "bytes" -> pure TBytes
    "unit" -> pure TNil
    "nothing" -> pure TNothing
    "ref" -> flatOf m
    "array" -> TArray <$> (field "elem" m >>= decodeTyp seed)
                      <*> (field "row" m >>= decodeRow seed)
    "pair" -> TPair <$> (field "first" m >>= decodeTyp seed)
                    <*> (field "second" m >>= decodeTyp seed)
                    <*> (field "row" m >>= decodeRow seed)
    "funct" -> TFunct <$> (Funct <$> (field "arg" m >>= decodeTyp seed)
                                  <*> (field "ret" m >>= decodeTyp seed)
                                  <*> (field "row" m >>= decodeRow seed))
    "record" -> TRecord
      <$> (field "fields" m >>= listOf "a record field" (decodeProp seed))
      <*> (field "row" m >>= decodeRow seed)
    "enum" -> TEnum
      <$> (field "ref" m >>= refName)
      <*> (field "types" m >>= listOf "a type argument" (decodeTypeArg seed))
    "opaque" -> do
      (modName, name) <- field "ref" m >>= refModuleName
      args <- field "types" m >>= listOf "a type argument" (decodeTypeArg seed)
      pure (TOpaque modName name args)
    "foreign" -> do
      (library, name) <- field "ref" m >>= refForeign
      pure (TForeign library name)
    "var" -> do
      name <- textField "name" m
      case Map.lookup name seed of
        Just taste -> pure (TVar taste)
        Nothing -> TVar <$> freshTaste name
    "forall" -> notInterned
    other -> failWith ("the tag `" <> other <> "` is not a type")

-- | A type that names a native type.  An enumeration is nominal and appears
--   under its own tag; a standalone reference to one would need a module a
--   type argument does not carry.
flatOf :: Av.Value -> Reader Typ
flatOf m = do
  ref <- field "ref" m >>= asMap "a reference"
  case lookupEntry "native" ref of
    Just (Av.Value _ (Av.VString n)) -> pure $ case cScalarName n of
      Just c -> TCScalar c
      Nothing -> TFlat n
    Just _ -> failWith "a native reference is a string"
    Nothing -> failWith "a standalone reference must name a native type"

decodeProp :: Map.Map Text Taste -> Av.Value -> Reader TRecordProp
decodeProp seed v = do
  m <- asMap "a record field" v
  TRecordProp
    <$> (textField "mut" m >>= decodeMut)
    <*> textField "name" m
    <*> (field "type" m >>= decodeTyp seed)
    <*> pure Nothing
    <*> pure noSpan

decodeMut :: Text -> Reader Mutability
decodeMut = \case
  "val" -> pure Val
  "var" -> pure Var
  "imm" -> pure Imm
  other -> failWith ("`" <> other <> "` is not a mutability")

decodeRow :: Map.Map Text Taste -> Av.Value -> Reader EffRow
decodeRow seed v = do
  m <- asMap "a row" v
  tag <- textField "tag" m
  case tag of
    "closed" -> RClosed <$> (field "effects" m >>= listOf "an effect" (decodeEffect seed))
    "open" -> ROpen
      <$> (field "effects" m >>= listOf "an effect" (decodeEffect seed))
      <*> (textField "tail" m >>= freshTaste)
    "var" -> RVar <$> (textField "name" m >>= freshTaste)
    other -> failWith ("the row tag `" <> other <> "` is not a row")

-- | An effect in a row.  The declaration never travels with the entry; a row
--   only needs the name and the arguments, which are the parts an encoding of
--   a value's type uses.
decodeEffect :: Map.Map Text Taste -> Av.Value -> Reader EffCons
decodeEffect seed v = do
  m <- asMap "an effect" v
  tag <- textField "tag" m
  case tag of
    "var" -> EVar <$> (textField "name" m >>= freshTaste)
    "effect" -> do
      name <- field "ref" m >>= refName
      args <- field "types" m >>= listOf "a type argument" (decodeTypeArg seed)
      pure (EffCons (ECons name args))
    other -> failWith ("the effect tag `" <> other <> "` is not an effect")

decodeTypeArg :: Map.Map Text Taste -> Av.Value -> Reader TypeArg
decodeTypeArg seed v = decodeTyp seed v >>= \case
  typ | Just arg <- typToTypeArg typ -> pure arg
  _ -> failWith "a type argument must not be polymorphic"

refName :: Av.Value -> Reader Text
refName v = asMap "a reference" v >>= textField "name"

refModuleName :: Av.Value -> Reader (Text, Text)
refModuleName v = do
  m <- asMap "a reference" v
  (,) <$> textField "module" m <*> textField "name" m

refForeign :: Av.Value -> Reader (Text, Text)
refForeign v = do
  m <- asMap "a reference" v
  f <- field "foreign" m >>= asMap "a foreign reference"
  (,) <$> textField "library" f <*> textField "name" f

listOf :: Text -> (Av.Value -> Reader a) -> Av.Value -> Reader [a]
listOf what k v = case Av.valueNode v of
  Av.VList items -> mapM k items
  _ -> failWith ("expected a list of " <> what)

field :: Text -> Av.Value -> Reader Av.Value
field name v = do
  m <- asMap ("an object with a `" <> name <> "` field") v
  case lookupEntry name m of
    Just value -> pure value
    Nothing -> failWith ("the `" <> name <> "` field is missing")

textField :: Text -> Av.Value -> Reader Text
textField name v = field name v >>= \value -> case Av.valueNode value of
  Av.VString s -> pure s
  _ -> failWith ("the `" <> name <> "` field is a string")

asMap :: Text -> Av.Value -> Reader Av.Value
asMap what v = case Av.valueNode v of
  Av.VMap _ -> pure v
  _ -> failWith ("expected " <> what)

lookupEntry :: Text -> Av.Value -> Maybe Av.Value
lookupEntry name (Av.Value _ (Av.VMap entries)) =
  case [ e | e <- entries, Av.entryKey e == name ] of
    (e : _) -> Just (Av.entryValue e)
    [] -> Nothing
lookupEntry _ _ = Nothing

failWith :: Text -> Reader a
failWith message = StateT (\_ -> Left message)

notInterned :: Reader a
notInterned = failWith "a polymorphic type is not interned yet"
