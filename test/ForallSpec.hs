{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The scope of the variables a @forall@ binds.
--
--   A @forall@ is a type form, not a value form: the checker does not yet
--   instantiate one to type an expression.  What this module pins down is the
--   earlier step: every group the binder lists names must be visible in the
--   body, and a variable written there must be the same taste as the one in
--   the quantifier rather than a fresh meta.
module ForallSpec (forallSpec) where

import Control.Monad.Except (runExceptT)
import Control.Monad.State.Lazy (evalState)
import qualified Data.Text as T
import Test.Hspec

import Elaborator (initialElabState, elaborateProgram)
import Loader (LoadError (..), loadText)
import Module (Module (..), Program (..), Unit (..))
import Suite (withModuleHeader)
import Types
  ( Chunk
  , EffCons (..)
  , EffRow (..)
  , Funct (..)
  , FunctDecl (..)
  , Taste (..)
  , TopLevelStat (..)
  , Typ (..)
  )
import Utils (Pretty (..))

firstOf :: [a] -> a
firstOf (x : _) = x
firstOf [] = error "ForallSpec: expected a non-empty list"

forallSpec :: Spec
forallSpec = describe "forall binder scope" $ do

  it "uses the bound type, effect and row variables in the body" $ do
    elaborated <- elaborateOrFail $ T.unlines
      [ "type Poly = forall [T]{E | R} ==> `T -> {`E | `R} `T"
      , ""
      , "funct main () : () = ()"
      ]
    case typeDef "Poly" elaborated of
      Just (TForall [t] [e] [r] _ _ body) ->
        case body of
          TFunct (Funct (TVar t1) (TVar t2) (ROpen [EVar e'] r')) -> do
            t1 `shouldBe` t
            t2 `shouldBe` t
            e' `shouldBe` e
            r' `shouldBe` r
          _ -> expectationFailure ("unexpected forall body: " <> show body)
      other -> expectationFailure ("unexpected Poly type: " <> show other)

  it "keeps an effect parameter bound in a function signature" $ do
    elaborated <- elaborateOrFail $ T.unlines
      [ "funct map[T]{E | R} (f T -> {`E | `R} T) (xs [T]) : [T] = xs"
      , ""
      , "funct main () : () = ()"
      ]
    case functDef "map" elaborated of
      Just decl ->
        case fArgs decl of
          ("f", TFunct (Funct (TVar _) (TVar _) (ROpen [EVar (Bound "E" _)] (Bound "R" _)))) : _ ->
            pure ()
          other -> expectationFailure ("unexpected argument type: " <> show other)
      Nothing -> expectationFailure "map was not elaborated"

  it "uses one implicit type variable for every occurrence in a signature" $ do
    -- `x `T`, `y `T` and the result `T` are one variable even though the
    -- declaration does not list `[T]`.  A new declaration starts from a fresh
    -- variable, so two functions that both write `` `T `` do not share it.
    elaborated <- elaborateOrFail $ T.unlines
      [ "funct same (x `T) (y `T) : `T = x"
      , ""
      , "funct other (z `T) : `T = z"
      , ""
      , "funct main () : () = ()"
      ]
    case (functDef "same" elaborated, functDef "other" elaborated) of
      (Just same, Just other) -> do
        let argTyps = [ t | (_, TVar t) <- fArgs same ]
            retTyps = [ t | (_, TVar t) <- [fRet same] ]
        case argTyps <> retTyps of
          [a, b, c] -> do
            a `shouldBe` b
            b `shouldBe` c
          otherTyps -> expectationFailure ("unexpected signature: " <> show otherTyps)
        case ([ t | (_, TVar t) <- fArgs other ], [ t | (_, TVar t) <- [fRet other] ]) of
          ([z1], [z2]) -> do
            z1 `shouldBe` z2
            z1 `shouldNotBe` firstOf argTyps
          otherTyps -> expectationFailure ("unexpected other signature: " <> show otherTyps)
      _ -> expectationFailure "same and other were not elaborated"

  it "rejects a bare row variable in a forall body" $ do
    result <- elaborate $ T.unlines
      [ "type Poly = forall [T]{E | R} ==> T -> R T -> {E} T"
      , ""
      , "funct main () : () = ()"
      ]
    case result of
      Left message -> message `shouldSatisfy` T.isInfixOf "Unknown row alias: R"
      Right _ -> expectationFailure "a bare row variable was accepted"

-- | Elaborate a test program, failing the test with the diagnostic.
elaborateOrFail :: T.Text -> IO Chunk
elaborateOrFail src =
  elaborate src >>= \case
    Right chunk -> pure chunk
    Left message -> expectationFailure (T.unpack message) >> fail "elaboration failed"

elaborate :: T.Text -> IO (Either T.Text Chunk)
elaborate src = do
  loaded <- loadText "test.marr" (withModuleHeader src)
  pure $ case loaded of
    Left e -> Left (leMessage e)
    Right parsed ->
      case evalState (runExceptT (elaborateProgram parsed)) initialElabState of
        Left e -> Left (pretty e)
        Right program ->
          case lookup (progEntry program)
              [ (path, chunk) | unit <- progUnits program, (path, chunk) <- unitModules unit ] of
            Just chunk -> Right chunk
            Nothing -> Left "the elaborated program has no entry module"

typeDef :: T.Text -> Chunk -> Maybe Typ
typeDef name (Module _ decls) =
  case [ t | STypeDef _ n _ t _ <- decls, n == name ] of
    t : _ -> Just t
    [] -> Nothing

functDef :: T.Text -> Chunk -> Maybe FunctDecl
functDef name (Module _ decls) =
  case [ d | SFunctDef _ d _ <- decls, fName d == name ] of
    d : _ -> Just d
    [] -> Nothing
