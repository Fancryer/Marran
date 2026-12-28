{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module LspAnalysisSpec (lspAnalysisSpec) where

import Control.Monad (forM_)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.List (sort)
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
import Suite (Frontend(..), FrontendFailure(..), elaborateProgramDiagnostics, frontendSource)
import Lsp.Analysis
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
      Just hover -> "Int" `T.isInfixOf` hoverText hover
      Nothing -> False

  it "describes a builtin type and effect" $ do
    intAnalysis <- successfulAnalysis goodSource
    hoverTextOf intAnalysis (positionOf "Int" goodSource) `shouldBe`
      Just "Int — whole numbers, without a bound"
    effectAnalysis <- successfulAnalysis boundLambdaSource
    hoverTextOf effectAnalysis (positionOf "Output" boundLambdaSource) `shouldBe`
      Just "Output — writes text to the output"

  it "describes a built-in row alias" $ do
    analysis <- successfulAnalysis builtinRowSource
    hoverTextOf analysis (positionOf "Mutation" builtinRowSource)
      `shouldBe` Just "Mutation — row alias {Var; Cell; Read; Rebind}"
    hoverTextOf analysis (positionAfter ": Main" 2 builtinRowSource)
      `shouldBe` Just "Main — open row alias {...Mutation; ...Io | `R}"

  it "describes an imported Bytes as the native type it is" $ do
    -- `std.text` re-exports `Bytes` as a one-line alias, but the elaborator
    -- reads the spelling as the built-in byte string.  The hover should say
    -- what `String` says, not "type Bytes".
    analysis <- successfulAnalysis bytesSource
    hoverTextOf analysis (positionAfter "b Bytes" 2 bytesSource) `shouldBe`
      Just "Bytes — an opaque, contiguous byte string"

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
      Just hover -> T.strip (hoverText hover) == "Int" && hoverRange hover == Just binderToken
      Nothing -> False
    hoverAt analysis "main.marr" use `shouldSatisfy` \case
      Just hover -> T.strip (hoverText hover) == "Int" && hoverRange hover == Just useToken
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

  it "does not answer for a keyword inside a handler" $ do
    -- The typed-expression fallback answered for every position inside an
    -- expression, so hovering `handle` or a `|` reported the type of the whole
    -- handler.  A keyword is not a value.
    analysis <- successfulAnalysis handlerSource
    let handle = positionOf "handle" handlerSource
        bar = positionOf "| then" handlerSource
        thenWord = positionAfter "| then" 2 handlerSource
    hoverAt analysis "main.marr" handle `shouldBe` Nothing
    hoverAt analysis "main.marr" bar `shouldBe` Nothing
    hoverAt analysis "main.marr" thenWord `shouldBe` Nothing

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
      Just hover -> T.strip (hoverText hover) == "Int"
      Nothing -> False
    hoverAt analysis "main.marr" letPosition `shouldSatisfy` \case
      Just hover -> T.strip (hoverText hover) == "Int"
      Nothing -> False

  it "describes a top-level name by its scheme, not by an instantiated meta" $ do
    -- A hover used to show the type the checker picked at this use, which for
    -- a polymorphic name is a row of internal metas (`_ -> { | `_}`).
    analysis <- successfulAnalysis polySource
    let position = positionOf "id x" polySource
    hoverAt analysis "main.marr" position `shouldSatisfy` \case
      Just hover ->
        not ("`_" `T.isInfixOf` hoverText hover)
          && "builtin" `T.isInfixOf` hoverText hover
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
      Just "forall [L R] ==> Either#[`L; `R] -> Boolean"
    hoverTextOf analysis binder `shouldBe` Just "Either#[`L; `R]"
    hoverTextOf analysis use `shouldBe` Just "Either#[`L; `R]"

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
        hoverText hover == "module Either"
          && hoverRange hover == Just (Range (Position 0 7) (Position 0 13))
      Nothing -> False
    definitionAt analysis "main.marr" position `shouldBe` Nothing

  it "wraps a hover in a code span that keeps backticks literal" $ do
    -- Markdown would read the backtick of `L as the start of a code span.
    hoverMarkdown (Hover "Either#[`L; `R]" Nothing)
      `shouldBe` "`` Either#[`L; `R] ``"
    hoverMarkdown (Hover "Int" Nothing) `shouldBe` "` Int `"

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
      Just hover -> "Int" `T.isInfixOf` hoverText hover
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
        textAt position = fmap (T.strip . hoverText) (hoverAt analysis mainPath position)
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

-- | The hover text with the surrounding whitespace removed.
hoverTextOf :: Analysis -> Position -> Maybe T.Text
hoverTextOf analysis position =
  fmap (T.strip . hoverText) (hoverAt analysis "main.marr" position)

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
