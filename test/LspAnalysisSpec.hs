{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module LspAnalysisSpec (lspAnalysisSpec) where

import Control.Monad (forM_)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.List (sort)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory,
                         removePathForcibly)
import System.FilePath (normalise, takeFileName, (</>))
import Test.Hspec

import Module (Program(..))
import Loader (diskModulesIn, loadText)
import Morko.Lock (Lock(..), LockPackage(..), LockSource(..), renderLock)
import Version (mkVersion)
import qualified StdlibSources
import Suite (Frontend(..), FrontendFailure(..), elaborateProgramDiagnostics, frontendSource)
import Lsp.Analysis
import HoverInteractive (renderInteractiveHover)
import Lsp.Position

lspAnalysisSpec :: Spec
lspAnalysisSpec = describe "lsp analysis" $ do
  it "reports a type error as a located diagnostic" $ do
    result <- frontendSource "main.marr" errorSource
    case result of
      Right _ -> expectationFailure "the type error was accepted"
      Left failure -> do
        frontFailureDiagnostics failure `shouldSatisfy` (not . null)
        let located = [ loc | d <- frontFailureDiagnostics failure
                            , Just loc <- [diagnosticLocation failureAnalysis d] ]
        located `shouldSatisfy` (not . null)
        map locationFile located `shouldBe` ["main.marr"]

  it "hovers the type of a typed expression" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    hoverAt analysis "main.marr" position `shouldSatisfy` \case
      Just hover -> "Int" `T.isInfixOf` hoverSignature hover
      Nothing -> False

  it "describes a builtin type and effect" $ do
    intAnalysis <- successfulAnalysis goodSource
    builtinHoverOf intAnalysis (positionOf "Int" goodSource)
      `shouldBe` Just ("Int", "whole numbers, without a bound")
    effectAnalysis <- successfulAnalysis boundLambdaSource
    builtinHoverOf effectAnalysis (positionOf "Output" boundLambdaSource)
      `shouldBe` Just ("Output", "writes text to the output")

  it "describes a built-in row alias" $ do
    analysis <- successfulAnalysis builtinRowSource
    builtinHoverOf analysis (positionOf "Mutation" builtinRowSource)
      `shouldBe` Just ("Mutation", "row alias {Var; Cell; Read; Rebind}")
    builtinHoverOf analysis (positionAfter ": Main" 2 builtinRowSource)
      `shouldBe` Just ("Main", "open row alias {...Mutation; ...Io | `R}")

  it "describes an imported Bytes as the native type it is" $ do
    -- `std.text` re-exports `Bytes` as a one-line alias, but the elaborator
    -- reads the spelling as the built-in byte string.  The hover should say
    -- what `String` says, not "type Bytes".
    analysis <- successfulAnalysis bytesSource
    builtinHoverOf analysis (positionAfter "b Bytes" 2 bytesSource)
      `shouldBe` Just ("Bytes", "an opaque, contiguous byte string")

  it "points a standard-library name at the embedded source" $ do
    analysis <- successfulAnalysis bytesSource
    case definitionAt analysis "main.marr" (positionOf "compare a b" bytesSource) of
      Nothing -> expectationFailure "no definition"
      Just loc ->
        locationFile loc `shouldBe` normalise "packages/std.text/src/bytes.marr"

  it "hovers a local binder instead of the builtin it shadows" $ do
    analysis <- successfulAnalysis shadowBuiltinSource
    let open = positionOf "(pred" shadowBuiltinSource
        binder = Position (posLine open) (posCharacter open + 1)
        equals = positionOf "= pred" shadowBuiltinSource
        use = Position (posLine equals) (posCharacter equals + 2)
        binderToken = Range binder (Position (posLine binder) (posCharacter binder + 4))
        useToken = Range use (Position (posLine use) (posCharacter use + 4))
    hoverAt analysis "main.marr" binder `shouldSatisfy` \case
      Just hover -> T.strip (hoverSignature hover) == "Int" && hoverRange hover == Just binderToken
      Nothing -> False
    hoverAt analysis "main.marr" use `shouldSatisfy` \case
      Just hover -> T.strip (hoverSignature hover) == "Int" && hoverRange hover == Just useToken
      Nothing -> False

  it "hovers only the token under the cursor" $ do
    -- A single-name body used to report the whole rest of the declaration,
    -- because the parser ended an expression at the next token instead of at
    -- the last character it had consumed.
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
        expected = Range position (Position (posLine position) (posCharacter position + 3))
    hoverAt analysis "main.marr" position `shouldSatisfy` \case
      Just hover -> hoverRange hover == Just expected
      Nothing -> False

  it "hovers an infix operand as its own type, not as the operator" $ do
    -- `o `<` 0` used to report the left operand as the partially applied
    -- operator.  The operator's own expression carried the left operand's
    -- span, so the two shared a range and the wrong one won the tie.
    analysis <- successfulAnalysis infixSource
    hoverTextOf analysis (positionAfter "if o" 3 infixSource) `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "`<` 0" 4 infixSource) `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "if 0" 3 infixSource) `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "`<` o" 4 infixSource) `shouldBe` Just "Int"

  it "hovers a lambda parameter that a later argument types" $ do
    -- `compose {f} {g} 2` reads the first lambda against `B -> C` while `B` is
    -- still a metavariable; the second lambda and `2` resolve it later.  The
    -- hover has to see the type the whole call settled on, not the variable
    -- the first lambda started with.
    analysis <- successfulAnalysis composeLambdaSource
    hoverTextOf analysis (positionAfter "compose {x" 9 composeLambdaSource)
      `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "= * x" 4 composeLambdaSource)
      `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "compose {x" 21 composeLambdaSource)
      `shouldBe` Just "Int"

  it "hovers the parameter of a handler clause and of then" $ do
    analysis <- successfulAnalysis handlerSource
    let label = positionAfter "| ask label" 6 handlerSource
        thenParam = positionAfter "| then x" 7 handlerSource
    hoverTextOf analysis label `shouldBe` Just "String"
    hoverTextOf analysis thenParam `shouldBe` Just "Int"

  it "hovers the parameters of a lambda bound to a name" $ do
    -- The lambda is not an argument of a call, so nothing after it fixes its
    -- parameter types; the body does.  A curried `{a b = ...}` is two lambdas.
    analysis <- successfulAnalysis boundLambdaSource
    hoverTextOf analysis (positionAfter "val h = {x" 9 boundLambdaSource)
      `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "= + x" 4 boundLambdaSource)
      `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "val add = {a" 11 boundLambdaSource)
      `shouldBe` Just "Int"
    hoverTextOf analysis (positionAfter "val add = {a" 13 boundLambdaSource)
      `shouldBe` Just "Int"

  it "hovers syntax targets and leaves branch pipes and match to alone" $ do
    analysis <- successfulAnalysis syntaxHoverSource
    let textAt p = maybe "" hoverSignature (hoverAt analysis "main.marr" p)
        rangeAt p = hoverAt analysis "main.marr" p >>= hoverRange
    textAt (positionOf "if true" syntaxHoverSource) `shouldBe` "Int"
    rangeAt (positionOf "if true" syntaxHoverSource) `shouldBe`
      Just (rangeOfText "if true then n else 0" syntaxHoverSource)
    textAt (positionAfter "then n" 5 syntaxHoverSource) `shouldBe` "Int"
    rangeAt (positionAfter "then n" 5 syntaxHoverSource) `shouldBe`
      Just (rangeOfText "n else" syntaxHoverSource `rangeTaking` 1)
    textAt (positionAfter "else 0" 5 syntaxHoverSource) `shouldBe` "Int"
    rangeAt (positionAfter "else 0" 5 syntaxHoverSource) `shouldBe`
      Just (rangeOfText "0" syntaxHoverSource `rangeTaking` 1)
    textAt (positionOf "match n to" syntaxHoverSource) `shouldBe` "Int"
    rangeAt (positionOf "match n to" syntaxHoverSource) `shouldBe`
      Just (rangeSpanning (rangeOfText "match n to" syntaxHoverSource)
        "| _ => n" syntaxHoverSource)
    textAt (positionOf "if true =>" syntaxHoverSource) `shouldBe` "Boolean"
    rangeAt (positionOf "if true =>" syntaxHoverSource) `shouldBe`
      Just (rangeTaking (rangeOfText "true =>" syntaxHoverSource) 4)
    textAt (positionAfter "| x if" 2 syntaxHoverSource) `shouldBe` "Int"
    rangeAt (positionAfter "| x if" 2 syntaxHoverSource) `shouldBe`
      Just (rangeOfText "x" syntaxHoverSource `rangeTaking` 1)
    textAt (positionOf "let result" syntaxHoverSource) `shouldBe` "Int"
    rangeAt (positionOf "let result" syntaxHoverSource) `shouldBe`
      Just (rangeOfText "let result = n in result" syntaxHoverSource)
    textAt (positionAfter "in result" 3 syntaxHoverSource) `shouldBe` "Int"
    textAt (positionOf "=> n" syntaxHoverSource) `shouldBe` "Int"
    let Position arrowLine arrowCol = positionOf "=> n" syntaxHoverSource
    rangeAt (positionOf "=> n" syntaxHoverSource) `shouldBe`
      Just (Range (Position arrowLine (arrowCol + 3)) (Position arrowLine (arrowCol + 4)))
    -- `to` in `match ... to` is not a target; branch `|` stays in backlog.
    hoverAt analysis "main.marr" (positionAfter "match n to" 8 syntaxHoverSource)
      `shouldBe` Nothing
    hoverAt analysis "main.marr" (positionOf "| x if" syntaxHoverSource)
      `shouldBe` Nothing

  it "hovers every path segment including the left of :=" $ do
    analysis <- successfulAnalysis pathHoverSource
    let docAt p = hoverAt analysis "main.marr" p >>= hoverDoc
        sigAt p = fmap hoverSignature (hoverAt analysis "main.marr" p)
    sigAt (positionOf "p@x" pathHoverSource) `shouldBe` Just "#{var x : Int; val y : Int}"
    sigAt (positionAfter "p@x" 2 pathHoverSource) `shouldBe` Just "Int"
    docAt (positionAfter "p@x" 2 pathHoverSource) `shouldBe` Just "X doc."
    sigAt (positionOf "p@x :=" pathHoverSource) `shouldSatisfy` \case
      Just signature -> "#{var x : Int; val y : Int}" `T.isPrefixOf` signature
      Nothing -> False
    sigAt (positionAfter "p@x :=" 2 pathHoverSource) `shouldBe` Just "Int"
    docAt (positionAfter "p@x :=" 2 pathHoverSource) `shouldBe` Just "X doc."

  it "hovers every segment of a nested path including left of :=" $ do
    analysis <- successfulAnalysis nestedPathHoverSource
    let docAt p = hoverAt analysis "main.marr" p >>= hoverDoc
        sigAt p = fmap hoverSignature (hoverAt analysis "main.marr" p)
    sigAt (positionOf "r@f1@f2" nestedPathHoverSource)
      `shouldBe` Just "#{var f1 : #{var f2 : Int}}"
    sigAt (positionAfter "r@f1@f2" 2 nestedPathHoverSource)
      `shouldBe` Just "Inner"
    docAt (positionAfter "r@f1@f2" 2 nestedPathHoverSource) `shouldBe` Just "F1 doc."
    sigAt (positionAfter "r@f1@f2" 5 nestedPathHoverSource) `shouldBe` Just "Int"
    docAt (positionAfter "r@f1@f2" 5 nestedPathHoverSource) `shouldBe` Just "F2 doc."
    sigAt (positionOf "r@f1@f2 :=" nestedPathHoverSource)
      `shouldBe` Just "#{var f1 : #{var f2 : Int}}"
    sigAt (positionAfter "r@f1@f2 :=" 2 nestedPathHoverSource)
      `shouldBe` Just "Inner"
    docAt (positionAfter "r@f1@f2 :=" 2 nestedPathHoverSource) `shouldBe` Just "F1 doc."
    sigAt (positionAfter "r@f1@f2 :=" 5 nestedPathHoverSource) `shouldBe` Just "Int"
    docAt (positionAfter "r@f1@f2 :=" 5 nestedPathHoverSource) `shouldBe` Just "F2 doc."

  it "hovers patterns in match, let, comprehension and lambda" $ do
    analysis <- successfulAnalysis patternTargetSource
    let textAt p = maybe "" hoverSignature (hoverAt analysis "main.marr" p)
        rangeAt p = hoverAt analysis "main.marr" p >>= hoverRange
    textAt (positionAfter "| 0 =>" 2 patternTargetSource) `shouldBe` "Int"
    rangeAt (positionAfter "| 0 =>" 2 patternTargetSource) `shouldBe`
      Just (rangeToken "| 0 =>" 2 1 patternTargetSource)
    textAt (positionAfter "| x if" 2 patternTargetSource) `shouldBe` "Int"
    rangeAt (positionAfter "| x if" 2 patternTargetSource) `shouldBe`
      Just (rangeToken "| x if" 2 1 patternTargetSource)
    textAt (positionOf "let (a, b)" patternTargetSource) `shouldBe` "Int"
    textAt (positionAfter "let (a, b)" 5 patternTargetSource) `shouldBe` "Int"
    rangeAt (positionAfter "let (a, b)" 5 patternTargetSource) `shouldBe`
      Just (rangeToken "let (a, b)" 5 1 patternTargetSource)
    textAt (positionAfter "let (a, b)" 8 patternTargetSource) `shouldBe` "String"
    rangeAt (positionAfter "let (a, b)" 8 patternTargetSource) `shouldBe`
      Just (rangeToken "let (a, b)" 8 1 patternTargetSource)
    textAt (positionAfter "let #{val v}" 10 patternTargetSource) `shouldBe` "Int"
    textAt (positionAfter "| y in" 2 patternTargetSource) `shouldBe` "Int"
    rangeAt (positionAfter "| y in" 2 patternTargetSource) `shouldBe`
      Just (rangeToken "| y in" 2 1 patternTargetSource)
    textAt (positionAfter "xs if true" 3 patternTargetSource) `shouldBe` "Boolean"
    rangeAt (positionAfter "xs if true" 3 patternTargetSource) `shouldBe`
      Just (rangeToken "xs if true" 6 4 patternTargetSource)
    textAt (positionAfter "{x = + x" 1 patternTargetSource) `shouldBe` "Int"
    rangeAt (positionAfter "{x = + x" 1 patternTargetSource) `shouldBe`
      Just (rangeToken "{x = + x" 1 1 patternTargetSource)
    textAt (positionOf "if true =>" patternTargetSource) `shouldBe` "Boolean"
    rangeAt (positionOf "if true =>" patternTargetSource) `shouldBe`
      Just (rangeToken "if true =>" 3 4 patternTargetSource)

  it "hovers record pattern fields with their docs and pending rows" $ do
    analysis <- successfulAnalysis recordPatternHoverSource
    let docAt p = hoverAt analysis "main.marr" p >>= hoverDoc
        sigAt p = fmap hoverSignature (hoverAt analysis "main.marr" p)
    sigAt (positionOf "x = n" recordPatternHoverSource) `shouldBe` Just "Int"
    docAt (positionOf "x = n" recordPatternHoverSource) `shouldBe` Just "X coord."
    sigAt (positionAfter "x = n" 4 recordPatternHoverSource) `shouldBe` Just "Int"
    sigAt (positionOf "label;" recordPatternHoverSource) `shouldBe` Just "String"
    docAt (positionOf "label;" recordPatternHoverSource) `shouldBe` Just "Label text."
    sigAt (positionOf "inner = #{" recordPatternHoverSource) `shouldBe`
      Just "Point"
    docAt (positionOf "inner = #{" recordPatternHoverSource) `shouldBe` Just "Inner box."
    sigAt (positionOf "x = m" recordPatternHoverSource) `shouldBe` Just "Int"
    docAt (positionOf "x = m" recordPatternHoverSource) `shouldBe` Just "X coord."
    sigAt (positionOf "items = xs" recordPatternHoverSource) `shouldBe` Just "[Int]@`R"
    docAt (positionOf "items = xs" recordPatternHoverSource) `shouldBe` Just "Items doc."
    sigAt (positionAfter "items = xs" 8 recordPatternHoverSource) `shouldBe` Just "[Int]@{ | `R}"

  it "hovers a qualified infix operator" $ do
    analysis <- successfulAnalysis qualifiedInfixHoverSource
    let hover = hoverAt analysis "main.marr"
          (positionAfter "`N::+`" 4 qualifiedInfixHoverSource)
    (hover >>= hoverDefinedIn) `shouldBe` Just "@native Numbers"
    fmap hoverSignature hover `shouldSatisfy` \case
      Just signature -> "Int" `T.isInfixOf` signature
      Nothing -> False

  it "hovers using and in on the whole using expression" $ do
    analysis <- successfulAnalysis usingHoverSource
    let rangeAt p = hoverAt analysis "main.marr" p >>= hoverRange
        textAt p = maybe "" hoverSignature (hoverAt analysis "main.marr" p)
    textAt (positionOf "using db" usingHoverSource) `shouldBe` "CInt32"
    rangeAt (positionOf "using db" usingHoverSource) `shouldBe`
      Just (rangeOfText "using db = open 'file' in exec (db, 'select 1')" usingHoverSource)
    textAt (positionOf "in exec" usingHoverSource) `shouldBe` "CInt32"
    rangeAt (positionOf "in exec" usingHoverSource) `shouldBe`
      Just (rangeOfText "using db = open 'file' in exec (db, 'select 1')" usingHoverSource)

  it "hovers match and handler arrows on the whole right-hand side" $ do
    matchAnalysis <- successfulAnalysis syntaxHoverSource
    let matchArrow = positionOf "=> x" syntaxHoverSource
        matchRange = hoverAt matchAnalysis "main.marr" matchArrow >>= hoverRange
    hoverTextOf matchAnalysis matchArrow `shouldBe` Just "Int"
    matchRange `shouldBe` Just (rangeToken "=> x" 3 1 syntaxHoverSource)
    handlerAnalysis <- successfulAnalysis handlerSource
    let clauseArrow = positionOf "=> resume" handlerSource
    hoverTextOf handlerAnalysis clauseArrow `shouldBe` Just "Int"
    (hoverAt handlerAnalysis "main.marr" clauseArrow >>= hoverRange)
      `shouldBe` Just (rangeOfText "resume (length label)" handlerSource)
    let thenArrow = positionOf "=> x)" handlerSource
    hoverTextOf handlerAnalysis thenArrow `shouldBe` Just "Int"
    (hoverAt handlerAnalysis "main.marr" thenArrow >>= hoverRange)
      `shouldBe` Just (rangeToken "=> x)" 3 1 handlerSource)

  it "preserves pending rows in every hover type" $ do
    analysis <- successfulAnalysis pendingHoverSource
    let textAt p = maybe "" hoverSignature (hoverAt analysis "main.marr" p)
    textAt (positionOf "if true" pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionAfter "then xs" 5 pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionAfter "else xs" 5 pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionOf "match xs" pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionAfter "match xs" 6 pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionAfter "let rest" 4 pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionOf "in rest" pendingHoverSource) `shouldBe` "[Int]@{ | `R}"
    textAt (positionOf "b@items" pendingHoverSource) `shouldSatisfy` T.isInfixOf "items"
    textAt (positionAfter "b@items" 2 pendingHoverSource) `shouldBe` "[Int]@{Read}"
    (hoverAt analysis "main.marr" (positionAfter "b@items" 2 pendingHoverSource) >>= hoverDoc)
      `shouldBe` Just "Items doc."

  it "hovers handler keywords without answering on the clause pipe" $ do
    analysis <- successfulAnalysis handlerSource
    let handle = positionOf "handle" handlerSource
        bar = positionOf "| then" handlerSource
        thenWord = positionAfter "| then" 2 handlerSource
        toWord = positionOf "to use" handlerSource
    hoverAt analysis "main.marr" handle `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "Int"
        && fmap rangeStart (hoverRange hover) == Just (positionOf "under Ask" handlerSource)
      Nothing -> False
    hoverAt analysis "main.marr" (positionOf "under Ask" handlerSource) `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "Int"
      Nothing -> False
    let Range toStart _ = rangeOfText "to use ()" handlerSource
        toRange = Range (Position (posLine toStart) (posCharacter toStart + 3))
          (Position (posLine toStart) (posCharacter toStart + 9))
    hoverAt analysis "main.marr" toWord `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "Int"
        && hoverRange hover == Just toRange
      Nothing -> False
    hoverAt analysis "main.marr" thenWord `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "Int"
        && hoverRange hover == Just (rangeOfText "then x" handlerSource)
      Nothing -> False
    let clauseArrow = positionOf "=> resume" handlerSource
    hoverAt analysis "main.marr" clauseArrow `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "Int" && hoverRange hover /= Nothing
      Nothing -> False
    hoverAt analysis "main.marr" bar `shouldBe` Nothing
    let opPos = positionAfter "| ask label" 2 handlerSource
        labelPos = positionAfter "| ask label" 6 handlerSource
    hoverAt analysis "main.marr" opPos `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "String -> Int"
        && hoverRange hover == Just (rangeTaking (rangeOfText "ask label" handlerSource) 3)
      Nothing -> False
    hoverAt analysis "main.marr" labelPos `shouldSatisfy` \case
      Just hover -> hoverSignature hover == "String"
        && hoverRange hover == Just (rangeTaking (rangeOfText "label =>" handlerSource) 5)
      Nothing -> False

  it "reads a name up to a string, not into it" $ do
    -- A quote starts a string.  The scanner used to treat an apostrophe as a
    -- name character, so `sayn'hi'` read as one name and a hover or a rename
    -- covered the string as well.
    identifierAt "sayn'hi'" (Position 0 3) `shouldBe` Just (Nothing, "sayn")

  it "keeps the operator characters that belong to a name" $ do
    -- An alphanumeric name may contain operator characters, as in the lexer.
    -- Only a quote ends one.
    identifierAt "x+1" (Position 0 0) `shouldBe` Just (Nothing, "x+1")

  it "splits an operator run from a following alphanumeric name" $ do
    -- `+x` is two tokens: the operator name `+` and the name `x`.  Treating
    -- the whole run of name characters as one name would make a hover or a
    -- rename cover both.
    identifierAt "+x" (Position 0 0) `shouldBe` Just (Nothing, "+")
    identifierAt "+x" (Position 0 1) `shouldBe` Just (Nothing, "x")
    identifierAt "++x" (Position 0 1) `shouldBe` Just (Nothing, "++")

  it "reads a package qualifier as two segments" $ do
    identifierAt "M::d" (Position 0 3) `shouldBe` Just (Just "M", "d")
    identifierAt "p::m::d" (Position 0 6) `shouldBe` Just (Just "p::m", "d")

  it "selects the name token of a document symbol" $ do
    analysis <- successfulAnalysis goodSource
    case [ symbol | symbol <- documentSymbols analysis "main.marr"
                  , symbolName symbol == "add" ] of
      [symbol] -> do
        symbolSelection symbol `shouldBe`
          Range (Position 3 6) (Position 3 9)
        let Range start end = symbolRange symbol
        (start <= Position 3 6 && Position 3 9 <= end) `shouldBe` True
      _ -> expectationFailure "expected one symbol named add"

  it "checks a module that is not Main, while a run still refuses it" $ do
    result <- frontendSource "list.marr" librarySource
    case result of
      Left failure -> expectationFailure (frontFailureText failure)
      Right _ -> pure ()
    -- The library rule belongs to running a file, not to reading it.
    loadText "list.marr" librarySource >>= (`shouldSatisfy` isLeft)

  it "publishes a syntax error at the token that caused it" $ do
    result <- frontendSource "bad.marr" syntaxErrorSource
    case result of
      Right _ -> expectationFailure "the syntax error was accepted"
      Left failure -> do
        let analysis = failureAnalysisFor "bad.marr" syntaxErrorSource
            locations = [ loc | d <- frontFailureDiagnostics failure
                             , Just loc <- [diagnosticLocation analysis d] ]
        locations `shouldSatisfy` (not . null)
        map (posLine . rangeStart . locationRange) locations `shouldBe` [3]
        map (posCharacter . rangeStart . locationRange) locations `shouldBe` [26]

  it "hovers a binding that nothing uses" $ do
    -- A `val` and a `let` binder have no typed use to borrow from, and the
    -- function-parameter table does not know them.  Their typed statement still
    -- carries the bound expression, whose type is the binder's type.
    analysis <- successfulAnalysis unusedBindingSource
    let valPosition = positionOf "unused" unusedBindingSource
        letPosition = positionOf "temporary" unusedBindingSource
    hoverAt analysis "main.marr" valPosition `shouldSatisfy` \case
      Just hover -> T.strip (hoverSignature hover) == "Int"
      Nothing -> False
    hoverAt analysis "main.marr" letPosition `shouldSatisfy` \case
      Just hover -> T.strip (hoverSignature hover) == "Int"
      Nothing -> False

  it "describes a top-level name by its scheme, not by an instantiated meta" $ do
    -- A hover used to show the type the checker picked at this use, which for
    -- a polymorphic name is a row of internal metas (`_ -> { | `_}`).
    analysis <- successfulAnalysis polySource
    let position = positionOf "id x" polySource
    hoverAt analysis "main.marr" position `shouldSatisfy` \case
      Just hover ->
        not ("`_" `T.isInfixOf` hoverSignature hover)
          && hoverDefinedIn hover == Just "@native Functions"
      Nothing -> False

  it "keeps the variables a signature writes" $ do
    -- The elaborator gives an inferred type variable a negative number and
    -- the spelling the source wrote.  It used to be printed as a hole, so a
    -- signature read `Either#[_; _]` and a quantifier lost every name.
    analysis <- successfulAnalysis polymorphicSource
    let declaration = positionAfter "funct is_left" 6 polymorphicSource
        binder = positionAfter "(e " 1 polymorphicSource
        use = positionAfter "match e" 6 polymorphicSource
    hoverTextOf analysis declaration `shouldBe`
      Just "forall [L R] ==> Either#[L; R] -> Boolean"
    hoverTextOf analysis binder `shouldBe` Just "Either#[L; R]"
    hoverTextOf analysis use `shouldBe` Just "Either#[L; R]"

  it "keeps local type aliases in a function signature" $ do
    analysis <- successfulAnalysis aliasSignatureSource
    hoverTextOf analysis (positionAfter "funct parse" 6 aliasSignatureSource)
      `shouldBe` Just "Spec -> [String] -> Either#[String; Parsed]"

  it "keeps local type aliases in record, field, constructor and operation signatures" $ do
    analysis <- successfulAnalysis nestedAliasHoverSource
    let signatureAt = hoverTextOf analysis
    signatureAt (positionAfter "type DateTime" 5 nestedAliasHoverSource)
      `shouldBe` Just "type DateTime = #{val date : Date; val clock : Clock; val offset_minutes : Int}"
    signatureAt (positionAfter "funct use (dt " 14 nestedAliasHoverSource)
      `shouldBe` Just "type DateTime = #{val date : Date; val clock : Clock; val offset_minutes : Int}"
    signatureAt (positionOf "date Date" nestedAliasHoverSource) `shouldBe` Just "Date"
    signatureAt (positionOf "start Date" nestedAliasHoverSource) `shouldBe` Just "Date"
    signatureAt (positionOf "One (value DateTime)" nestedAliasHoverSource)
      `shouldBe` Just "DateTime -> Wrapped"
    signatureAt (positionOf "stamp :" nestedAliasHoverSource)
      `shouldBe` Just "DateTime -> String"
    signatureAt (positionAfter "dt@date" 3 nestedAliasHoverSource)
      `shouldBe` Just "Date"

  it "renders interactive alias links and expands one occurrence at a time" $ do
    analysis <- successfulAnalysis nestedAliasHoverSource
    let position = positionAfter "type DateTime" 5 nestedAliasHoverSource
        interactive expanded = do
          hover <- hoverAt analysis "main.marr" position
          renderInteractiveHover analysis "file:///main.marr"
            (posLine position) (posCharacter position) "main.marr" hover expanded
        collapsed = fromMaybe "" (interactive [])
        expandedDate = fromMaybe "" (interactive ["0"])
        expandedBoth = fromMaybe "" (interactive ["0", "1"])
    collapsed `shouldSatisfy` T.isInfixOf "<pre><span style="
    collapsed `shouldSatisfy` T.isInfixOf "background-color:var(--vscode-textCodeBlock-background)"
    collapsed `shouldSatisfy` T.isInfixOf "command:marr.expandAlias"
    collapsed `shouldSatisfy` T.isInfixOf "Expand alias Date"
    collapsed `shouldSatisfy` T.isInfixOf "Expand alias Clock"
    expandedDate `shouldSatisfy` T.isInfixOf "Collapse alias Date"
    expandedDate `shouldSatisfy` T.isInfixOf ">year</span>"
    expandedDate `shouldSatisfy` T.isInfixOf ">month</span>"
    expandedDate `shouldSatisfy` T.isInfixOf "Expand alias Clock"
    -- The signature background is padded to a stable block width, so it spans
    -- the whole block rather than shrink-wrapping each state.
    let blockWidth markdown =
          maximum (0 : map T.length (T.splitOn "\n" (rawVisibleSignature markdown)))
    blockWidth collapsed `shouldBe` 80
    blockWidth expandedDate `shouldBe` 80
    blockWidth expandedBoth `shouldBe` 80
    -- The expanded signature is reflowed with the same explicit breaks, so a
    -- reopened hover does not grow a long horizontal line.
    visibleSignature expandedDate `shouldBe` T.intercalate "\n"
      [ "type DateTime = #{"
      , "  val date : Date = #{val year : Int; val month : Int; val day : Int};"
      , "  val clock : Clock;"
      , "  val offset_minutes : Int"
      , "}"
      ]
    visibleSignature expandedBoth `shouldBe` T.intercalate "\n"
      [ "type DateTime = #{"
      , "  val date : Date = #{val year : Int; val month : Int; val day : Int};"
      , "  val clock : Clock = #{"
      , "    val hour : Int;"
      , "    val minute : Int;"
      , "    val second : Int;"
      , "    val millisecond : Int"
      , "  };"
      , "  val offset_minutes : Int"
      , "}"
      ]
    -- A signature with no expandable alias keeps the ordinary fenced block.
    let dateHover = hoverAt analysis "main.marr"
          (positionAfter "type Date" 5 nestedAliasHoverSource)
        dateInteractive = do
          hover <- dateHover
          renderInteractiveHover analysis "file:///main.marr" 0 0 "main.marr" hover []
    dateInteractive `shouldBe` Nothing

  it "substitutes type arguments and nests alias expansion ids" $ do
    analysis <- successfulAnalysis parameterizedAliasSource
    let position = positionAfter "type Holder" 5 parameterizedAliasSource
        interactive expanded = do
          hover <- hoverAt analysis "main.marr" position
          renderInteractiveHover analysis "file:///main.marr"
            (posLine position) (posCharacter position) "main.marr" hover expanded
        collapsed = fromMaybe "" (interactive [])
        expandedBox = fromMaybe "" (interactive ["0"])
        expandedBoth = fromMaybe "" (interactive ["0", "0.0"])
    collapsed `shouldSatisfy` T.isInfixOf "Expand alias Box"
    expandedBox `shouldSatisfy` T.isInfixOf "Collapse alias Box"
    expandedBox `shouldSatisfy` T.isInfixOf ">value</span>"
    expandedBox `shouldSatisfy` T.isInfixOf "Expand alias Inner"
    expandedBox `shouldSatisfy` (not . T.isInfixOf ">T</span>")
    expandedBoth `shouldSatisfy` T.isInfixOf "Collapse alias Inner"
    expandedBoth `shouldSatisfy` T.isInfixOf ">n</span>"
    -- A function signature keeps the same alias links and argument substitution.
    let functionPosition = positionAfter "funct take" 6 parameterizedAliasSource
        functionHover = hoverAt analysis "main.marr" functionPosition
        expandedFunction = do
          hover <- functionHover
          renderInteractiveHover analysis "file:///main.marr"
            (posLine functionPosition) (posCharacter functionPosition)
            "main.marr" hover ["0"]
    fromMaybe "" expandedFunction `shouldSatisfy` T.isInfixOf "Collapse alias Box"
    fromMaybe "" expandedFunction `shouldSatisfy` T.isInfixOf ">value</span>"

  it "lays out hover signatures with explicit line breaks" $ do
    analysis <- successfulAnalysis longHoverSource
    hoverTextOf analysis (positionAfter "type Wide" 5 longHoverSource)
      `shouldBe` Just (T.intercalate "\n"
        [ "type Wide = #{"
        , "  val alpha : Int;"
        , "  val beta : Int;"
        , "  val gamma : Int;"
        , "  val delta : Int;"
        , "  val epsilon : Int;"
        , "  val zeta : Int;"
        , "  val eta : Int;"
        , "  val theta : Int"
        , "}"
        ])
    hoverTextOf analysis (positionAfter "funct many" 6 longHoverSource)
      `shouldBe` Just (T.intercalate "\n"
        ("String" : replicate 10 "  -> String"))
    case hoverAt analysis "main.marr" (positionAfter "type Wide" 5 longHoverSource) of
      Nothing -> expectationFailure "no wide declaration hover"
      Just hover ->
        T.isInfixOf "type Wide = #{\n  val alpha : Int;" (hoverMarkdown hover)
          `shouldBe` True

  it "prints enumeration type parameters without backticks" $ do
    analysis <- successfulAnalysis aliasSignatureSource
    hoverTextOf analysis (positionAfter "enum Maybe" 5 aliasSignatureSource)
      `shouldBe` Just "enum Maybe[T] | None | Some (val value : T)"
    hoverTextOf analysis (positionOf "Some 1" aliasSignatureSource)
      `shouldBe` Just "T -> Maybe#[T]"

  it "keeps the order a declaration gives its type parameters" $ do
    -- `Bound name 0` made every declared parameter the same variable, so the
    -- quantifier kept one name and read the rest in the order the body
    -- happened to mention them (`forall A C B`).
    analysis <- successfulAnalysis polymorphicSource
    let position = positionAfter "funct pick" 6 polymorphicSource
    hoverTextOf analysis position `shouldSatisfy` \case
      Just text -> "forall [A B C] ==>" `T.isPrefixOf` text
      Nothing -> False

  it "hovers a module name as the module, not as a declaration" $ do
    -- `module Either` is a header, not the enum of the same spelling.
    analysis <- successfulAnalysis polymorphicSource
    let position = positionAfter "module Either" 7 polymorphicSource
    hoverAt analysis "main.marr" position `shouldSatisfy` \case
      Just hover ->
        hoverSignature hover == "module Either"
          && hoverRange hover == Just (Range (Position 0 7) (Position 0 13))
      Nothing -> False
    definitionAt analysis "main.marr" position `shouldBe` Nothing

  it "resolves each declaration's own documentation" $ do
    analysis <- successfulAnalysis docHoverSource
    let docAt position = hoverAt analysis "main.marr" position >>= hoverDoc
    docAt (positionAfter "module Main" 7 docHoverSource) `shouldBe` Just "Module doc."
    docAt (positionAfter "funct value" 6 docHoverSource) `shouldBe` Just "Value doc."
    docAt (positionAfter "enum Colour" 5 docHoverSource) `shouldBe` Just "Enum doc."
    docAt (positionAfter "| Red" 2 docHoverSource) `shouldBe` Just "The red case."
    docAt (positionAfter "effect Ping" 7 docHoverSource) `shouldBe` Just "Effect doc."
    docAt (positionAfter "ping :" 0 docHoverSource) `shouldBe` Just "ping doc."
    docAt (positionAfter "type Point" 5 docHoverSource) `shouldBe` Just "Record doc."
    docAt (positionAfter "val x" 4 docHoverSource) `shouldBe` Just "X doc."

  it "wraps a hover in a Mårran code block that keeps backticks literal" $ do
    -- The fence names the language so an editor highlights the signature;
    -- it is also longer than any backtick run inside the signature.
    hoverMarkdown (Hover
      { hoverSignature = "Either#[`L; `R]"
      , hoverDefinedIn = Nothing
      , hoverDoc = Nothing
      , hoverExamples = []
      , hoverSource = Nothing
      , hoverRange = Nothing
      }) `shouldBe` "```marr\nEither#[`L; `R]\n```"
    hoverMarkdown (Hover
      { hoverSignature = "Int"
      , hoverDefinedIn = Nothing
      , hoverDoc = Nothing
      , hoverExamples = []
      , hoverSource = Nothing
      , hoverRange = Nothing
      }) `shouldBe` "```marr\nInt\n```"

  it "renders structured hover sections in fixed order and escapes text" $ do
    let hover = Hover
          { hoverSignature = "funct f : Int"
          , hoverDefinedIn = Just "Main.marr"
          , hoverDoc = Just "Use `f` with *care*."
          , hoverExamples = [HoverText "text", HoverCode "f 1"]
          , hoverSource = Just (HoverSource "Main.marr" 1 1)
          , hoverRange = Nothing
          }
        rendered = hoverMarkdown hover
    T.isPrefixOf "```marr\nfunct f : Int\n```" rendered `shouldBe` True
    T.isInfixOf "Defined in Main.marr" rendered `shouldBe` True
    T.isInfixOf "Use \\`f\\` with \\*care\\*." rendered `shouldBe` True
    T.isInfixOf "**Examples**\n\ntext\n\n```marr\nf 1\n```" rendered `shouldBe` True
    T.isSuffixOf
      "[Source](command:marr.openSource?%5B%22Main.marr%22%2C1%2C1%5D)"
      rendered `shouldBe` True
    T.isInfixOf "Defined in" (hoverMarkdown hover {hoverDefinedIn = Nothing})
      `shouldBe` False

  it "fills Defined in, source links, native examples and re-export docs" $ do
    analysis <- successfulAnalysis docHoverSource
    let hoverAt' p = hoverAt analysis "main.marr" p
    case hoverAt' (positionAfter "funct value" 6 docHoverSource) of
      Nothing -> expectationFailure "no declaration hover"
      Just hover -> do
        hoverDefinedIn hover `shouldBe` Just "main.marr"
        hoverDoc hover `shouldBe` Just "Value doc."
        hoverSource hover `shouldBe` Just (HoverSource "main.marr" 6 1)
    case hoverAt' (positionAfter "module Main" 7 docHoverSource) of
      Nothing -> expectationFailure "no module hover"
      Just hover -> do
        hoverDefinedIn hover `shouldBe` Nothing
        hoverDoc hover `shouldBe` Just "Module doc."
        hoverSource hover `shouldBe` Just (HoverSource "main.marr" 2 1)
    case hoverAt' (positionAfter "| Red" 2 docHoverSource) of
      Nothing -> expectationFailure "no constructor hover"
      Just hover -> do
        hoverDoc hover `shouldBe` Just "The red case."
        hoverDefinedIn hover `shouldBe` Just "main.marr"
        fmap hoverSourceFile (hoverSource hover) `shouldBe` Just "main.marr"
    case hoverAt' (positionAfter "val x" 4 docHoverSource) of
      Nothing -> expectationFailure "no field hover"
      Just hover -> do
        hoverDoc hover `shouldBe` Just "X doc."
        fmap hoverSourceFile (hoverSource hover) `shouldBe` Just "main.marr"
    case hoverAt' (positionAfter "ping :" 0 docHoverSource) of
      Nothing -> expectationFailure "no operation hover"
      Just hover -> do
        hoverDoc hover `shouldBe` Just "ping doc."
        fmap hoverSourceFile (hoverSource hover) `shouldBe` Just "main.marr"
    -- Native declarations use the native signature table and example table.
    let numsSource = T.unlines
          [ "module Main"
          , "import @native Numbers [pred] import @native Output [sayn]"
          , ""
          , "funct main () : Int = pred 1"
          ]
    natAnalysis <- successfulAnalysis numsSource
    case hoverAt natAnalysis "main.marr" (positionAfter "pred 1" 0 numsSource) of
      Nothing -> expectationFailure "no native hover"
      Just hover -> do
        hoverDefinedIn hover `shouldBe` Just "@native Numbers"
        hoverDoc hover `shouldBe` Just "decrements a whole number"
        hoverExamples hover `shouldBe` [HoverCode "pred 1", HoverText "0"]
        hoverSignature hover `shouldBe` "Int -> Int"
        hoverSource hover `shouldBe` Nothing
    -- A package declaration names its package and version.
    pkgAnalysis <- successfulAnalysis bytesSource
    case hoverAt pkgAnalysis "main.marr" (positionOf "compare a b" bytesSource) of
      Nothing -> expectationFailure "no package hover"
      Just hover -> do
        hoverDefinedIn hover `shouldBe`
          Just ("Bytes (std.text " <> StdlibSources.version <> ")")
        hoverSource hover `shouldSatisfy` maybe False (\src ->
          hoverSourceFile src == "packages/std.text/src/bytes.marr")
    -- A re-export follows the origin declaration's doc and source.
    dir <- freshDirectory
    let nativeImports = "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        lib = T.unlines
          [ "module Lib [funct f]"
          , nativeImports
          , ""
          , "//| f doc."
          , "funct f () : Int = 1"
          ]
        mainFile = T.unlines
          [ "module Main [funct f]"
          , nativeImports
          , "import lib [f]"
          , ""
          , "funct main () : Int = f ()"
          ]
    TIO.writeFile (dir </> "lib.marr") lib
    TIO.writeFile (dir </> "main.marr") mainFile
    result <- frontendSource (dir </> "main.marr") mainFile
    analysisMain <- case result of
      Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
      Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))
    let libPath = normalise (dir </> "lib.marr")
        mainPath = normalise (dir </> "main.marr")
        slashPath = map (\c -> if c == '\\' then '/' else c)
    case hoverAt analysisMain mainPath (positionAfter "f ()" 0 mainFile) of
      Nothing -> expectationFailure "no re-export hover"
      Just hover -> do
        hoverDoc hover `shouldBe` Just "f doc."
        hoverDefinedIn hover `shouldSatisfy` maybe False (T.isSuffixOf "lib.marr")
        hoverSource hover `shouldSatisfy` maybe False (\src ->
          hoverSourceFile src == slashPath libPath)
    removePathForcibly dir

  it "looks a declaration up for marran doc" $ do
    analysis <- successfulAnalysis docHoverSource
    case documentationByName analysis "value" of
      Left problem -> expectationFailure (T.unpack problem)
      Right hover -> do
        hoverDoc hover `shouldBe` Just "Value doc."
        hoverDefinedIn hover `shouldBe` Just "main.marr"
        hoverSource hover `shouldBe` Just (HoverSource "main.marr" 6 1)
        T.isInfixOf "```marr\n" (hoverMarkdown hover) `shouldBe` True
        T.isInfixOf "Defined in main.marr" (hoverMarkdown hover) `shouldBe` True
    case documentationByName analysis "Main::value" of
      Left problem -> expectationFailure (T.unpack problem)
      Right hover -> hoverDoc hover `shouldBe` Just "Value doc."
    case documentationByName analysis "missing" of
      Left problem -> problem `shouldSatisfy` T.isInfixOf "no declaration named"
      Right _ -> expectationFailure "an unknown name resolved"

  it "does not read a name out of a comment" $ do
    -- A comment is text.  The hover fallback used to scan the line and find a
    -- function name there, and go-to-definition would jump to the declaration.
    analysis <- successfulAnalysis commentedSource
    let position = positionOf "add is" commentedSource
    hoverAt analysis "main.marr" position `shouldBe` Nothing
    definitionAt analysis "main.marr" position `shouldBe` Nothing

  it "finds the declaration a name refers to" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    case definitionAt analysis "main.marr" position of
      Nothing -> expectationFailure "no definition"
      Just loc -> do
        locationFile loc `shouldBe` "main.marr"
        locationRange loc `shouldBe` Range (Position 3 6) (Position 3 9)

  it "labels a type completion with its kind, not with a Haskell name" $ do
    analysis <- successfulAnalysis completionSource
    [ (completionLabel item, completionDetail item)
      | item <- maybe [] id (completionsAt analysis "main.marr")
      , completionLabel item == "Colour"
      ] `shouldBe` [("Colour", Just "enum")]

  it "offers the declarations and builtins a file can see" $ do
    analysis <- successfulAnalysis goodSource
    let labels = maybe [] (map completionLabel) (completionsAt analysis "main.marr")
    labels `shouldContain` ["add"]
    labels `shouldContain` ["main"]
    labels `shouldContain` ["say"]

  it "lists the top-level declarations as document symbols" $ do
    analysis <- successfulAnalysis goodSource
    map symbolName (documentSymbols analysis "main.marr")
      `shouldBe` ["add", "main"]

  it "finds the declaration and every use of a top-level name" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    case referencesAt analysis "main.marr" position True of
      Just references -> do
        map (posLine . rangeStart . referenceRange) references `shouldBe` [3, 5]
        map referenceIsDefinition references `shouldBe` [True, False]
      Nothing -> expectationFailure "no references"

  it "leaves the declaration out when includeDeclaration is false" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
        references = referencesAt analysis "main.marr" position False
    fmap (map (posLine . rangeStart . referenceRange)) references
      `shouldBe` Just [5]

  it "renames the declaration and every use" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    case renameAt analysis "main.marr" position "plus" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        map (posLine . rangeStart . renameRange) edits `shouldBe` [3, 5]
        map renameNewText edits `shouldBe` ["plus", "plus"]

  it "does not touch a parameter that shadows a top-level name" $ do
    analysis <- successfulAnalysis shadowSource
    let position = positionOf "add 1 2" shadowSource
    case renameAt analysis "main.marr" position "plus" of
      Left message -> expectationFailure (T.unpack message)
      Right edits ->
        map (posLine . rangeStart . renameRange) edits `shouldBe` [3, 7]

  it "renames a local parameter and its uses" $ do
    analysis <- successfulAnalysis localSource
    let position = positionOf "x x" localSource
    case renameAt analysis "main.marr" position "z" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        length edits `shouldBe` 3
        map renameNewText edits `shouldBe` ["z", "z", "z"]

  it "renames across files in the same program" $ do
    let mainFile = T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import a [_]"
          , ""
          , "funct main () : Int = helper 1"
          ]
        files =
          [ ("a.marr", T.unlines
              [ "module A"
              , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
              , ""
              , "funct helper (x Int) : Int = + x 1"
              ])
          , ("main.marr", mainFile)
          ]
    dir <- freshDirectory
    forM_ files $ \(name, source) ->
      TIO.writeFile (dir </> name) source
    result <- frontendSource (dir </> "main.marr") mainFile
    analysis <- case result of
      Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
      Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))
    let position = positionOf "helper 1" mainFile
    case renameAt analysis (dir </> "main.marr") position "assist" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        sort (map (takeFileName . renameFile) edits) `shouldBe` ["a.marr", "main.marr"]
        map (posLine . rangeStart . renameRange) edits `shouldBe` [3, 4]
    removePathForcibly dir

  it "renames an explicit import entry with the declaration" $ do
    let mainFile = T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import a [helper]"
          , ""
          , "funct main () : Int = helper 1"
          ]
        files =
          [ ("a.marr", T.unlines
              [ "module A"
              , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
              , ""
              , "funct helper (x Int) : Int = + x 1"
              ])
          , ("main.marr", mainFile)
          ]
    dir <- freshDirectory
    forM_ files $ \(name, source) ->
      TIO.writeFile (dir </> name) source
    result <- frontendSource (dir </> "main.marr") mainFile
    analysis <- case result of
      Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
      Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))
    let position = positionOf "helper 1" mainFile
    case renameAt analysis (dir </> "main.marr") position "assist" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        length edits `shouldBe` 3
        sort (map (takeFileName . renameFile) edits)
          `shouldBe` ["a.marr", "main.marr", "main.marr"]
        sort (map (posLine . rangeStart . renameRange) edits) `shouldBe` [2, 3, 4]
    removePathForcibly dir

  it "hovers, defines, references and renames a package-qualified name with aliases" $ do
    let widgetsSrc = T.unlines
          [ "module Widgets [funct draw]"
          , "funct draw () : Int = 3"
          ]
        mainSrc = T.unlines
          [ "module Main"
          , "import @native Output [sayn]"
          , "import @tui as T Widgets as W"
          , ""
          , "funct main () : {Output} () ="
          , "  sayn (W::draw ());"
          , "  sayn (T::W::draw ())"
          ]
    dir <- freshDirectory
    writeTuiPackage dir widgetsSrc
    TIO.writeFile (dir </> "main.marr") mainSrc
    result <- frontendSource (dir </> "main.marr") mainSrc
    analysis <- case result of
      Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
      Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))
    let mainPath = normalise (dir </> "main.marr")
        position = positionAfter "T::W::draw" 6 mainSrc
    hoverAt analysis mainPath position `shouldSatisfy` \case
      Just hover -> "Int" `T.isInfixOf` hoverSignature hover
      Nothing -> False
    case definitionAt analysis mainPath position of
      Nothing -> expectationFailure "no definition for a package-qualified name"
      Just loc -> takeFileName (locationFile loc) `shouldBe` "Widgets.marr"
    case prepareRenameAt analysis mainPath position of
      Nothing -> expectationFailure "no rename range for a package-qualified name"
      Just (range, current) -> do
        current `shouldBe` "draw"
        rangeStart range `shouldBe` position
    case referencesAt analysis mainPath position True of
      Nothing -> expectationFailure "no references for a package-qualified name"
      Just refs -> do
        length refs `shouldBe` 3
        sort (map (takeFileName . referenceFile) refs)
          `shouldBe` ["Widgets.marr", "main.marr", "main.marr"]
        length [ r | r <- refs, referenceIsDefinition r ] `shouldBe` 1
    case renameAt analysis mainPath position "paint" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        sort (map (takeFileName . renameFile) edits)
          `shouldBe` ["Widgets.marr", "main.marr", "main.marr"]
        map renameNewText edits `shouldBe` ["paint", "paint", "paint"]
    removePathForcibly dir

  it "renames a declaration through a qualified re-export group" $ do
    let aFile = T.unlines
          [ "module A"
          , "import @native Numbers [+]"
          , ""
          , "funct helper (x Int) : Int = + x 1"
          ]
        middleFile = T.unlines
          [ "module Middle [A [funct helper]]"
          , "import A"
          ]
        mainFile = T.unlines
          [ "module Main"
          , "import Middle [helper]"
          , ""
          , "funct main () : Int = helper 1"
          ]
    dir <- freshDirectory
    TIO.writeFile (dir </> "A.marr") aFile
    TIO.writeFile (dir </> "Middle.marr") middleFile
    TIO.writeFile (dir </> "main.marr") mainFile
    result <- frontendSource (dir </> "main.marr") mainFile
    analysis <- case result of
      Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
      Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))
    let middlePath = normalise (dir </> "Middle.marr")
        position = positionOf "helper" middleFile
    case definitionAt analysis middlePath position of
      Nothing -> expectationFailure "no definition for a re-exported name"
      Just loc -> takeFileName (locationFile loc) `shouldBe` "A.marr"
    case renameAt analysis middlePath position "assist" of
      Left message -> expectationFailure (T.unpack message)
      Right edits -> do
        sort (map (takeFileName . renameFile) edits)
          `shouldBe` ["A.marr", "Middle.marr", "main.marr", "main.marr"]
        map renameNewText edits `shouldBe` replicate 4 "assist"
    removePathForcibly dir

  it "offers a selective import for a module already imported qualified-only" $ do
    let mainFile = T.unlines
          [ "module Main"
          , "import a"
          , ""
          , "funct main () : Int = helper 1"
          ]
        files =
          [ ("a.marr", T.unlines
              [ "module A"
              , ""
              , "funct helper (x Int) : Int = x"
              ])
          , ("main.marr", mainFile)
          ]
    dir <- freshDirectory
    forM_ files $ \(name, source) ->
      TIO.writeFile (dir </> name) source
    analysis <- elaboratedAnalysis (dir </> "main.marr") mainFile
    let mainPath = normalise (dir </> "main.marr")
    case importSuggestions analysis mainPath "helper" of
      [suggestion] -> do
        importModuleName suggestion `shouldBe` "a"
        importText suggestion `shouldBe` "import a [helper]\n"
      actions -> expectationFailure ("unexpected suggestions: " <> show actions)
    removePathForcibly dir

  it "offers a package import for a package module already imported qualified-only" $ do
    let widgetsSrc = T.unlines
          [ "module Widgets [funct draw]"
          , "funct draw (x Int) : Int = x"
          ]
        mainFile = T.unlines
          [ "module Main"
          , "import @tui Widgets"
          , ""
          , "funct main () : Int = draw 1"
          ]
    dir <- freshDirectory
    writeTuiPackage dir widgetsSrc
    TIO.writeFile (dir </> "main.marr") mainFile
    analysis <- elaboratedAnalysis (dir </> "main.marr") mainFile
    let mainPath = normalise (dir </> "main.marr")
    disks <- diskModulesIn [] mainPath
    case importSuggestions (withDiskModules disks analysis) mainPath "draw" of
      [suggestion] -> do
        importModuleName suggestion `shouldBe` "@tui Widgets"
        importText suggestion `shouldBe` "import @tui Widgets [draw]\n"
      actions -> expectationFailure ("unexpected suggestions: " <> show actions)
    removePathForcibly dir

  it "hovers and lists opaque and foreign declarations" $ do
    analysis <- successfulAnalysis foreignSyntaxSource
    hoverTextOf analysis (positionAfter "opaque type " (T.length "opaque type ") foreignSyntaxSource)
      `shouldBe` Just "opaque type Id = Int"
    hoverTextOf analysis (positionAfter "foreign 'db' type " (T.length "foreign 'db' type ") foreignSyntaxSource)
      `shouldBe` Just "foreign 'db' type Handle close"
    hoverTextOf analysis (positionAfter "foreign 'db' effect " (T.length "foreign 'db' effect ") foreignSyntaxSource)
      `shouldSatisfy` \case
        Just text -> "foreign 'db' effect Db" `T.isInfixOf` text
        Nothing -> False
    let labels = maybe [] (map completionLabel) (completionsAt analysis "main.marr")
    labels `shouldContain` ["Id", "Handle", "Db"]
    let symbols = map symbolName (documentSymbols analysis "main.marr")
    symbols `shouldContain` ["Id", "Handle", "Db"]

  it "prints a type alias declaration instead of its Haskell constructor" $ do
    analysis <- successfulAnalysis typeAliasSource
    hoverTextOf analysis (positionAfter "type Point" 5 typeAliasSource)
      `shouldBe` Just "type Point = #{val x : Int; val y : Int}"
    hoverTextOf analysis (positionAfter ": Point" 2 typeAliasSource)
      `shouldBe` Just "type Point = #{val x : Int; val y : Int}"

  it "hovers the imported declaration in an import entry, not a same-named local one" $ do
    let nativeImports = "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        helper = T.unlines
          [ "module A"
          , nativeImports
          , ""
          , "funct to_array (x Int) : String = 'imported'"
          ]
        mainFile = T.unlines
          [ "module Main"
          , nativeImports
          , "import a [to_array]"
          , ""
          , "funct to_array (x Int) : Boolean = true"
          , ""
          , "funct main () : {Output} () ="
          , "  sayn (to_array 1);"
          , "  sayn (a::to_array 1)"
          ]
    dir <- freshDirectory
    TIO.writeFile (dir </> "a.marr") helper
    TIO.writeFile (dir </> "main.marr") mainFile
    result <- frontendSource (dir </> "main.marr") mainFile
    analysis <- case result of
      Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
      Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))
    let mainPath = normalise (dir </> "main.marr")
        textAt position = fmap (T.strip . hoverSignature) (hoverAt analysis mainPath position)
    textAt (positionAfter "import a [to_array]" 10 mainFile) `shouldBe` Just "Int -> String"
    textAt (positionAfter "funct to_array" 6 mainFile) `shouldBe` Just "Int -> Boolean"
    textAt (positionAfter "sayn (to_array 1)" 6 mainFile) `shouldBe` Just "Int -> Boolean"
    textAt (positionAfter "sayn (a::to_array 1)" 9 mainFile) `shouldBe` Just "Int -> String"
    removePathForcibly dir

  it "refuses to rename to a reserved word" $ do
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    forM_ ["type", "foreign", "opaque", "using"] $ \word ->
      renameAt analysis "main.marr" position word `shouldSatisfy` \case
        Left _ -> True
        Right _ -> False

  it "refuses a rename the lexer cannot read" $ do
    -- An apostrophe delimits a string; a name may not contain one, so renaming
    -- to `x'` would produce a file that no longer parses.
    analysis <- successfulAnalysis goodSource
    let position = positionOf "add 1 2" goodSource
    renameAt analysis "main.marr" position "x'" `shouldSatisfy` \case
      Left _ -> True
      Right _ -> False

  it "offers the did-you-mean replacement as a quick fix" $ do
    analysis <- elaboratedAnalysis "main.marr" typoSource
    let position = positionOf "addd 1 2" typoSource
    case identifierRangeAt analysis "main.marr" position of
      Nothing -> expectationFailure "no identifier"
      Just range -> do
        let message = "`addd` is not in scope\nnote: did you mean `add`?"
        codeActionsFor analysis "main.marr" message range
          `shouldBe` [RenameQuickFix "Change to `add`" range "add"]

  it "offers an import for a name another module declares" $ do
    let mainFile = T.unlines
          [ "module Main"
          , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
          , "import b"
          , ""
          , "funct main () : Int = helper 1"
          ]
        files =
          [ ("a.marr", T.unlines
              [ "module A"
              , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
              , ""
              , "funct helper (x Int) : Int = + x 1"
              ])
          , ("b.marr", T.unlines
              [ "module B [bee]"
              , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
              , "import a"
              , ""
              , "funct bee () : Int = 1"
              ])
          , ("main.marr", mainFile)
          ]
    dir <- freshDirectory
    forM_ files $ \(name, source) ->
      TIO.writeFile (dir </> name) source
    analysis <- elaboratedAnalysis (dir </> "main.marr") mainFile
    let position = positionOf "helper 1" mainFile
    case identifierRangeAt analysis (dir </> "main.marr") position of
      Nothing -> expectationFailure "no identifier"
      Just range -> case
          codeActionsFor analysis (dir </> "main.marr")
            "`helper` is not in scope" range of
        [ImportQuickFix title suggestion] -> do
          title `shouldBe` "Import `helper` from `a`"
          importModuleName suggestion `shouldBe` "a"
          importText suggestion `shouldBe` "import a [helper]\n"
          importPosition suggestion `shouldBe` Position 3 0
        actions -> expectationFailure ("unexpected actions: " <> show actions)
    removePathForcibly dir

-- The error is about `+`: its first argument is Int and the second Boolean.
errorSource :: T.Text
errorSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : Int = + 1 true"
  ]

goodSource :: T.Text
goodSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : Int = add 1 2"
  ]

docHoverSource :: T.Text
docHoverSource = T.unlines
  [ "//| Module doc."
  , "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "//| Value doc."
  , "funct value () : Int = 1"
  , ""
  , "//| Enum doc."
  , "enum Colour"
  , "//| The red case."
  , "| Red"
  , "| Blue"
  , ""
  , "//| Effect doc."
  , "effect Ping"
  , "//| ping doc."
  , "ping : () -> ()"
  , "end"
  , ""
  , "//| Record doc."
  , "type Point = #{"
  , "  //| X doc."
  , "  val x : Int;"
  , "  val y : Int;"
  , "}"
  ]

successfulAnalysis :: T.Text -> IO Analysis
successfulAnalysis src = frontendSource "main.marr" src >>= \case
  Left failure -> expectationFailure (frontFailureText failure) >> fail "no analysis"
  Right front -> pure (analysisOf (frontElaborated front) (frontTyped front))

-- | The analysis of a program the checker rejects.  The elaborated program is
--   enough for references, rename and code actions.
elaboratedAnalysis :: FilePath -> T.Text -> IO Analysis
elaboratedAnalysis path src = loadText path src >>= \case
  Left err -> expectationFailure (show err) >> fail "no program"
  Right program -> case elaborateProgramDiagnostics program of
    Left ds -> expectationFailure (show ds) >> fail "no program"
    Right elaborated -> pure (analysisOfElaborated elaborated Nothing)

typoSource :: T.Text
typoSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : Int = addd 1 2"
  ]

shadowSource :: T.Text
shadowSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct shadow (add Int) : Int = add"
  , ""
  , "funct main () : Int = add 1 2"
  ]

localSource :: T.Text
localSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct f (x Int) (y Int) : Int = + x x"
  ]

-- | Lambdas bound to a name, whose parameter types only the body fixes.
boundLambdaSource :: T.Text
boundLambdaSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output} () ="
  , "  val h = {x = + x 1};"
  , "  sayn (h 2);"
  , "  val add = {a b = + a b};"
  , "  sayn (add 1 2)"
  ]

-- | Two lambdas whose parameter type is fixed by an argument after them.
composeLambdaSource :: T.Text
composeLambdaSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct compose (f `B -> `C) (g `A -> `B) (x `A) : `C = f (g x)"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (compose {x = * x 2} {x = + x 1} 2)"
  ]

-- | An infix application with the operator reversed on the second test.
infixSource :: T.Text
infixSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Ordering | LT | EQ | GT"
  , ""
  , "funct order (o Int) : Ordering ="
  , "  if o `<` 0 then LT else if 0 `<` o then GT else EQ"
  ]

-- | A handler whose keywords and clauses are not typed expressions.
syntaxHoverSource :: T.Text
syntaxHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct branch (n Int) : Int ="
  , "  if true then n else 0"
  , ""
  , "funct guarded (n Int) : Int ="
  , "  match n to"
  , "  | x if true => x"
  , "  | _ => n"
  , ""
  , "funct bound (n Int) : Int ="
  , "  let result = n in result"
  , ""
  , "funct chosen (n Int) : Int ="
  , "  match n to"
  , "  | _ => n"
  ]

pathHoverSource :: T.Text
pathHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Point = #{"
  , "  //| X doc."
  , "  var x : Int;"
  , "  val y : Int;"
  , "}"
  , ""
  , "funct read (p Point) : {Read} Int = p@x"
  , ""
  , "funct write () : {Var; Cell; Rebind; Read} Point ="
  , "  var p : Point = #{var x = 1; val y = 2};"
  , "  p@x := 5;"
  , "  p"
  ]

nestedPathHoverSource :: T.Text
nestedPathHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Inner = #{"
  , "  //| F2 doc."
  , "  var f2 : Int;"
  , "}"
  , ""
  , "type Outer = #{"
  , "  //| F1 doc."
  , "  var f1 : Inner;"
  , "}"
  , ""
  , "funct write (r Outer) : {Rebind; Read} Outer ="
  , "  r@f1@f2 := 5;"
  , "  r"
  ]

patternTargetSource :: T.Text
patternTargetSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct matched (n Int) : Int ="
  , "  match n to"
  , "  | 0 => 1"
  , "  | x if true => x"
  , "  | _ => 0"
  , ""
  , "funct destructured () : Int ="
  , "  let (a, b) = (1, 'x') in a"
  , ""
  , "funct recordLet (p #{val v : Int}) : Int ="
  , "  let #{val v} = p in v"
  , ""
  , "funct comprehension (xs [Int]) : [Int] ="
  , "  [y | y in xs if true]"
  , ""
  , "funct lambda () : Int ="
  , "  val f = {x = + x 1};"
  , "  f 2"
  ]

recordPatternHoverSource :: T.Text
recordPatternHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Point = #{"
  , "  //| X coord."
  , "  var x : Int;"
  , "  //| Label text."
  , "  val label : String;"
  , "}"
  , ""
  , "type Outer = #{"
  , "  //| Inner box."
  , "  val inner : Point;"
  , "}"
  , ""
  , "type Pending = #{"
  , "  //| Items doc."
  , "  val items : [Int]@`R;"
  , "}"
  , ""
  , "funct pick (p Point) : {Read} Int ="
  , "  match p to"
  , "  | #{x = n; label; ...} => if true then n else 0"
  , ""
  , "funct nested (o Outer) : {Read} Int ="
  , "  match o to"
  , "  | #{inner = #{x = m; ...}; ...} => m"
  , ""
  , "funct first (p Pending) : [Int]@`R ="
  , "  match p to"
  , "  | #{items = xs; ...} => xs"
  ]

qualifiedInfixHoverSource :: T.Text
qualifiedInfixHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers as N [+]"
  , ""
  , "funct total () : Int = 1 `N::+` 2"
  ]

usingHoverSource :: T.Text
usingHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "foreign 'sqlite' effect Sqlite"
  , "  'sqlite3_open' as open : String -> Db;"
  , "  'sqlite3_exec' as exec : (Db, String) -> CInt32;"
  , "  'sqlite3_close' as close : Db -> CInt32"
  , "end"
  , ""
  , "foreign 'sqlite' type Db close"
  , ""
  , "funct run () : {Sqlite} CInt32 ="
  , "  using db = open 'file' in exec (db, 'select 1')"
  ]

pendingHoverSource :: T.Text
pendingHoverSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct choose (xs [Int]@`R) : [Int]@`R ="
  , "  if true then xs else xs"
  , ""
  , "funct matched (xs [Int]@`R) : [Int]@`R ="
  , "  match xs to"
  , "  | all as ys => ys"
  , ""
  , "funct bound (xs [Int]@`R) : [Int]@`R ="
  , "  let rest = xs in rest"
  , ""
  , "type Box = #{"
  , "  //| Items doc."
  , "  val items : [Int]@{Read};"
  , "}"
  , ""
  , "funct field (b Box) : {Read} [Int]@{Read} = b@items"
  ]

handlerSource :: T.Text
handlerSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "effect Ask"
  , "  ask : String -> Int"
  , "end"
  , ""
  , "funct use () : {Ask} Int = ask 'x'"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (under Ask to use ()"
  , "    handle"
  , "    | ask label => resume (length label)"
  , "    | then x => x)"
  ]

-- | Bindings whose names are never read.  There is no typed use to take a
--   type from, so the hover has to read the binding itself.
unusedBindingSource :: T.Text
unusedBindingSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : Int ="
  , "  val unused = 7;"
  , "  let temporary = 8 in 0"
  ]

-- | A use of a polymorphic builtin, whose instantiated type is a bag of metas.
polySource :: T.Text
polySource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct use (x Int) : Int = id x"
  ]

-- | A module whose name is also a type it declares, with signatures that
--   depend on inferred type variables.
aliasSignatureSource :: T.Text
aliasSignatureSource = T.unlines
  [ "module Main"
  , ""
  , "type Spec = #{flags [String]; options [String]}"
  , "type Parsed = #{flags [String]; options [(String, String)]; positional [String]}"
  , ""
  , "enum Either[L R]"
  , "| Left (value L)"
  , "| Right (value R)"
  , ""
  , "enum Maybe[T] | None | Some (value T)"
  , ""
  , "funct parse (spec Spec) (args [String]) : Either#[String; Parsed] = Left 'error'"
  , ""
  , "funct show_maybe () : Maybe#[Int] = Some 1"
  ]

nestedAliasHoverSource :: T.Text
nestedAliasHoverSource = T.unlines
  [ "module Main"
  , ""
  , "type Date = #{year Int; month Int; day Int}"
  , "type Clock = #{hour Int; minute Int; second Int; millisecond Int}"
  , "type DateTime = #{date Date; clock Clock; offset_minutes Int}"
  , "type Span = #{start Date; stop Date}"
  , ""
  , "enum Wrapped"
  , "| One (value DateTime)"
  , "| Empty"
  , ""
  , "effect Stamp"
  , "  stamp : DateTime -> String"
  , "end"
  , ""
  , "funct use (dt DateTime) : DateTime = dt"
  , ""
  , "funct read_date (dt DateTime) : Date = dt@date"
  , ""
  , "funct wrap (dt DateTime) : Wrapped = One dt"
  , ""
  , "funct touch (dt DateTime) : {Stamp} String = stamp dt"
  ]

longHoverSource :: T.Text
longHoverSource = T.unlines
  [ "module Main"
  , ""
  , "type Wide = #{alpha Int; beta Int; gamma Int; delta Int; epsilon Int; zeta Int; eta Int; theta Int}"
  , ""
  , "funct many (alpha String) (beta String) (gamma String) (delta String) (epsilon String) (zeta String) (eta String) (theta String) (iota String) (kappa String) : String = alpha"
  ]

parameterizedAliasSource :: T.Text
parameterizedAliasSource = T.unlines
  [ "module Main"
  , ""
  , "type Inner = #{n Int}"
  , "type Box [T] = #{inner Inner; value T}"
  , "type Holder = #{box Box#[Int]}"
  , ""
  , "funct take (b Box#[Int]) : Int = b@value"
  ]

polymorphicSource :: T.Text
polymorphicSource = T.unlines
  [ "module Either ["
  , "  Either"
  , "  is_left"
  , "  pick"
  , "]"
  , ""
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Either[L R]"
  , "| Left (val l `L)"
  , "| Right (val r `R)"
  , ""
  , "funct is_left (e Either#[`L; `R]) : Boolean ="
  , "  match e to | #Left _ => true | _ => false"
  , ""
  , "funct pick [A B C] (a `A) (b `B) (c `C) : `C = c"
  ]

-- | A program that imports the standard library's byte string.
bytesSource :: T.Text
bytesSource = T.unlines
  [ "module Main"
  , "import bytes [Bytes length compare]"
  , "import ordering [Ordering]"
  , ""
  , "funct size (b Bytes) : Int = length b"
  , "funct same (a Bytes) (b Bytes) : Ordering = compare a b"
  ]

-- | A parameter named after a builtin.  The body uses the parameter, so the
--   builtin `pred` must not win the hover or the rename.
shadowBuiltinSource :: T.Text
shadowBuiltinSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct shadow (pred Int) : Int = pred"
  ]

-- | A module of the standard-library shape: it has declarations and is meant
--   to be imported, so it does not say `module Main`.
librarySource :: T.Text
librarySource = T.unlines
  [ "module List"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct first (x Int) : Int = x"
  ]

-- | Declarations from the FFI surface, used by the hover, completion, symbol
--   and keyword tests.
foreignSyntaxSource :: T.Text
foreignSyntaxSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "opaque type Id = Int"
  , "foreign 'db' type Handle close"
  , "foreign 'db' effect Db"
  , "  'db_close' as close : Handle -> CInt32"
  , "end"
  , ""
  , "funct main () : {Output} () = sayn 'ok'"
  ]

-- | A function name mentioned in a comment.
commentedSource :: T.Text
commentedSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "//| add is mentioned in this comment"
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : Int = add 1 2"
  ]

-- | An enum, whose completion detail must name its kind in Marran's words.
typeAliasSource :: T.Text
typeAliasSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Point = #{val x Int; val y Int}"
  , ""
  , "funct main () : Point = #{val x = 1; val y = 2}"
  ]

completionSource :: T.Text
completionSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Colour | Red | Green"
  , ""
  , "funct main () : Int = 1"
  ]

-- | A stray `)` after a complete expression.
syntaxErrorSource :: T.Text
syntaxErrorSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : Int = + 1 )"
  ]

-- | A temporary package project pinning `tui` and holding one module.
writeTuiPackage :: FilePath -> T.Text -> IO ()
writeTuiPackage dir widgets = do
  let root = dir </> ".marran" </> "packages" </> "tui"
  createDirectoryIfMissing True root
  TIO.writeFile (root </> "Widgets.marr") widgets
  TIO.writeFile (dir </> "morko.lock") (renderLock (Lock [tuiPackage]))

tuiPackage :: LockPackage
tuiPackage =
  LockPackage
    { lockName = "tui"
    , lockVersion = mkVersion 0 1 0 []
    , lockSource =
        RegistryLock
          "https://example.test/tui.tar.gz"
          ("sha256:" <> T.replicate 64 "a")
    , lockModules = "."
    , lockDeps = []
    }

-- | A directory of its own, removed by the caller.
freshDirectory :: IO FilePath
freshDirectory = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      let dir = tmp </> ("marran-lsp-" <> show n)
      exists <- doesDirectoryExist dir
      if exists then go tmp (n + 1) else do
        createDirectoryIfMissing True dir
        pure dir

-- | A failure has no checked programs, but its diagnostic still needs the
--   source map to turn a compiler span into a range.
failureAnalysis :: Analysis
failureAnalysis = Analysis
  (Program [] [("main.marr", errorSource)] "main.marr")
  Nothing
  (Map.singleton "main.marr" errorSource)
  Map.empty
  []

-- | The zero-based position of the first occurrence of a substring.
positionOf :: T.Text -> T.Text -> Position
positionOf needle src = go 0 (T.lines src)
  where
    go _ [] = Position 0 0
    go line (l : ls) = case T.breakOn needle l of
      (prefix, rest)
        | not (T.null rest) -> Position line (utf16Length prefix)
        | otherwise -> go (line + 1) ls

-- | A position inside the first occurrence of a substring.
positionAfter :: T.Text -> Int -> T.Text -> Position
positionAfter needle offset src =
  let Position line column = positionOf needle src
  in Position line (column + offset)

rangeOfText :: T.Text -> T.Text -> Range
rangeOfText needle src =
  let Position line column = positionOf needle src
  in Range (Position line column) (Position line (column + T.length needle))

rangeTaking :: Range -> Int -> Range
rangeTaking (Range start _) n =
  Range start (Position (posLine start) (posCharacter start + n))

rangeToken :: T.Text -> Int -> Int -> T.Text -> Range
rangeToken needle offset len src =
  let Position line column = positionAfter needle offset src
  in Range (Position line column) (Position line (column + len))

rangeSpanning :: Range -> T.Text -> T.Text -> Range
rangeSpanning (Range start _) needle src =
  let range = rangeOfText needle src
  in Range start (rangeEnd range)

-- | The visible signature text of an interactive hover, with HTML tags
--   removed and the trailing documentation sections dropped.
visibleSignature :: T.Text -> T.Text
visibleSignature =
  T.intercalate "\n" . map T.stripEnd . T.splitOn "\n" . rawVisibleSignature

rawVisibleSignature :: T.Text -> T.Text
rawVisibleSignature markdown =
  let html = fst (T.breakOn "\n\nDefined" markdown)
      visible = T.replace "</code></pre>" "" (stripTags html)
  in T.replace "<pre><code>" "" visible
  where
    stripTags text = case T.breakOn "<" text of
      (before, rest)
        | T.null rest -> before
        | otherwise -> before <> stripTags (T.drop 1 (T.dropWhile (/= '>') rest))

-- | The hover text with the surrounding whitespace removed.
hoverTextOf :: Analysis -> Position -> Maybe T.Text
hoverTextOf analysis position =
  fmap (T.strip . hoverSignature) (hoverAt analysis "main.marr" position)

builtinHoverOf :: Analysis -> Position -> Maybe (T.Text, T.Text)
builtinHoverOf analysis position = do
  hover <- hoverAt analysis "main.marr" position
  doc <- hoverDoc hover
  pure (T.strip (hoverSignature hover), doc)

-- | The source map a failure diagnostic needs to turn a span into a range.
failureAnalysisFor :: FilePath -> T.Text -> Analysis
failureAnalysisFor path src = Analysis
  (Program [] [(path, src)] path)
  Nothing
  (Map.singleton path src)
  Map.empty
  []

builtinRowSource :: T.Text
builtinRowSource = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct mutate () : Mutation () ="
  , "  var x = 0;"
  , "  x := 1;"
  , "  ()"
  , ""
  , "funct main () : Main () ="
  , "  mutate ();"
  , "  sayn 'ok'"
  ]
