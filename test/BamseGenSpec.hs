{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module BamseGenSpec (bamseGenSpec) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Test.Hspec

import Bamse (ArgTuple(..), Block(..), Constant(..), EnumCase(..), EnumEntry(..),
             EnumField(..), Global(..), HandlerClause(..), HandlerEntry(..),
             Instruction(..), NameEntry(..), Opcode(..),
             PatternEntry(..), PatternKind(..), SpanEntry(..), TypeEntry(..),
             noEntry, typeText)
import BamseGen
  ( AssembledUnit(..), GBlock(..), GEffect(..), GGlobal(..), GHandler(..),
    GHandlerClause(..), GNative(..), GenUnit(..)
  , assembleUnit, genUnit, unclassifiedNatives
  )

import Ilyn (moduleKeyOf)
import Module (Program(..), Unit(..), Module(..))
import Suite (Failure(..), prepareTyped)
import qualified Types
import TypeText (decodeTypeText)
import qualified TypedIR as IR
import TypedIR (TypeRep(..), TypeRepProp(..), TypeShape(..))

firstOf :: [a] -> a
firstOf (x : _) = x
firstOf [] = error "BamseGenSpec: expected a non-empty list"

operands3 :: [a] -> (a, a, a)
operands3 xs = case xs of
  [a, b, c] -> (a, b, c)
  _ -> error "BamseGenSpec: expected three operands"

-- | The generator's own contract: what the compiled subset accepts, what it
--   refuses, and the instruction shape it emits for a call.  The end-to-end
--   agreement with the interpreter lives in @TrollSpec@.
bamseGenSpec :: Spec
bamseGenSpec = describe "BAMSE code generation" $ do

  it "compiles total scalar functions and their caller" $ do
    gen <- generated total
    map gbName (guBlocks gen) `shouldBe` ["inc", "twice", "pick", "main"]

  it "compiles module constants into GLOB entries and LOADGLOBAL" $ do
    gen <- generated constants
    length (guGlobals gen) `shouldBe` 2
    map ggName (guGlobals gen) `shouldBe` ["Main::a", "Main::b"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        mainIdx = firstOf [ i | (i, b) <- zip [0 :: Int ..] (guBlocks gen)
                               , gbName b == "main" ]
        ops = map instrOpcode (blockInstructions asm mainIdx)
    ops `shouldSatisfy` elem OpLoadGlobal
    ops `shouldSatisfy` (not . elem OpStoreGlobal)
    map globalInitBlock (auGlobals asm) `shouldSatisfy` all (/= noEntry)

  it "compiles a recursive function and its caller" $ do
    gen <- generated recursion
    map gbName (guBlocks gen) `shouldBe` ["fact", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        factInsns = map instrOpcode (blockInstructions asm 0)
        isCall op = op == OpCall || op == OpTailCall
    -- The self call is an argument of `*`, not the function's own last act,
    -- so it is an ordinary call that returns to the multiplication.
    filter isCall factInsns `shouldBe` [OpCall]

  -- A native outside the three groups compiles nowhere and silently stays
  -- with the interpreter.  The groups are derived from `Builtins`, so this
  -- check is what makes a new name a deliberate decision.
  it "classifies every builtin native" $ do
    unclassifiedNatives `shouldBe` []

  -- Every syntactic tail position replaces the frame: the branches of an
  -- `if`, a block and the accepting clause of a `match` all funnel into
  -- `TAILCALL`, so a recursive loop keeps the frame stack flat.
  it "calls in a tail position without growing the frame" $ do
    gen <- generated tailCalls
    map gbName (guBlocks gen) `shouldBe` ["sumto", "down", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        isCall op = op == OpCall || op == OpTailCall
        calls idx = filter isCall
          (map instrOpcode (blockInstructions asm idx))
    calls 0 `shouldBe` [OpTailCall]
    calls 1 `shouldBe` [OpTailCall]

  it "compiles a record function and refuses a value pattern" $ do
    gen <- generated unsupported
    -- `label` is refused (a value pattern), but its caller is not: the call
    -- goes through the unit's own import and the interpreter's binding.
    map gbName (guBlocks gen) `shouldBe` ["origin", "main"]

  -- A `match` is a chain of tests, one @MATCH@ per written pattern, and the
  -- @PAT@ table says what each entry matches.  The subject is forced before
  -- the first test, a literal and a constructor are compared against a
  -- constant, and a bound field is a cell of the frame.
  it "compiles a match into tests and fills the pattern table" $ do
    gen <- generated matches
    map gbName (guBlocks gen) `shouldBe` ["radius", "kind", "main"]
    guPatterns gen `shouldBe`
      [ (PatternLiteral, "0")
      , (PatternBind, "m")
      , (PatternWildcard, "_")
      , (PatternConstructor, "#Circle r")
      , (PatternConstructor, "#Dot")
      ]
    let strings = guStrings gen
        strIndex s = fromIntegral
          (maybe 0 id (lookup s (zip strings [0 :: Int ..])))
        asm = assembleUnit strIndex (const noEntry) Map.empty gen
        radiusInsns = blockInstructions asm 0
        kindInsns = blockInstructions asm 1
        patIndex kind text = fromIntegral
          (maybe 0 id (lookup (kind, text)
            [ ((k, t), i)
            | (i, PatternEntry k t) <- zip [0 :: Int ..] (auPatterns asm) ]))
    -- The subject is forced once, where the match stands.
    take 3 (map instrOpcode radiusInsns)
      `shouldBe` [OpLoadLocal, OpForce, OpStoreLocal]
    -- A constructor test names the case constant and its arity and jumps out
    -- on a mismatch; the field is then read from the cell the test accepted.
    let caseIndex = firstOf
          [ i | (i, insn) <- zip [0 :: Int ..] radiusInsns
          , instrOpcode insn == OpCase ]
        (caseConst, arity, failAt) =
          operands3 (instrOperands (radiusInsns !! caseIndex))
    arity `shouldBe` 1
    case auConstants asm !! fromIntegral caseConst of
      CString s -> strings !! fromIntegral s `shouldBe` "Circle"
      other -> expectationFailure ("a case test names " <> show other)
    instrOpcode (radiusInsns !! fromIntegral failAt) `shouldBe` OpMatch
    [ (instrOperands i, instrFlags i)
      | i <- radiusInsns, instrOpcode i == OpCaseField ]
      `shouldBe` [([0], 0)]
    -- One @MATCH@ precedes each written pattern, in source order, and the
    -- operand is the entry's index.
    [ instrOperands i | i <- radiusInsns, instrOpcode i == OpMatch ]
      `shouldBe` [[patIndex PatternConstructor "#Circle r"],
                  [patIndex PatternConstructor "#Dot"]]
    [ instrOperands i | i <- kindInsns, instrOpcode i == OpMatch ]
      `shouldBe` [[patIndex PatternLiteral "0"],
                  [patIndex PatternBind "m"],
                  [patIndex PatternWildcard "_"]]
    -- A literal is compared by a constant; a name binds the subject cell.
    length [ i | i <- kindInsns, instrOpcode i == OpTestConst ]
      `shouldBe` 1
    -- A guard is a condition after the pattern: failing it skips the clause
    -- instead of leaving the match.
    length [ i | i <- kindInsns, instrOpcode i == OpJumpIfNot ]
      `shouldBe` 1

  -- A `var` field's CASEFIELD hands on its box cell without counting a read;
  -- a binder stores that box and the body's LOADVAR counts the read, while a
  -- wildcard leaves the box unused and counts nothing.
  it "reads an enum's var field through LOADVAR when a pattern binds it" $ do
    gen <- generated enumRead
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        names = map gbName (guBlocks gen)
        blockFor name =
          let idx = length (takeWhile (/= name) names)
          in blockInstructions asm idx
        opsFor name = map instrOpcode (blockFor name)
    names `shouldContain` ["peek", "unbox"]
    [ instrFlags i | i <- blockFor "peek", instrOpcode i == OpCaseField ]
      `shouldBe` [0]
    [ instrFlags i | i <- blockFor "unbox", instrOpcode i == OpCaseField ]
      `shouldBe` [0]
    opsFor "peek" `shouldNotContain` [OpLoadVar]
    opsFor "unbox" `shouldContain` [OpLoadVar]

  -- A record pattern in `match` uses FIELDGET; a `var` field binder takes the
  -- `.box` flag (bit 1) to build a linked box, while a plain binder reads the
  -- field's cell and a wildcard leaves the box unused.  The pattern table
  -- records the kind as `record`.
  it "compiles a match record pattern and boxes a var field binder" $ do
    gen <- generated recordPatterns
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        names = map gbName (guBlocks gen)
        blockFor name =
          let idx = length (takeWhile (/= name) names)
          in blockInstructions asm idx
        opsFor name = map instrOpcode (blockFor name)
    names `shouldContain` ["peek", "read"]
    map fst (guPatterns gen) `shouldSatisfy` all (== PatternRecord)
    [ instrFlags i | i <- blockFor "peek", instrOpcode i == OpFieldGet ]
      `shouldBe` [2]
    [ instrFlags i | i <- blockFor "read", instrOpcode i == OpFieldGet ]
      `shouldBe` [2]
    opsFor "peek" `shouldNotContain` [OpLoadVar]
    opsFor "read" `shouldContain` [OpLoadVar]

  -- A binding is a thunk in the interpreter, so a native application in its
  -- right-hand side may not run at binding time.  The generator keeps that
  -- time by emitting the delayed form instead of leaving the caller to the
  -- interpreter.
  it "defers an application that would force an effect at binding time" $ do
    gen <- generated earlyEffect
    map gbName (guBlocks gen) `shouldBe` ["noisy", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
    [ instrOpcode i | i <- auInstructions asm, instrFlags i /= 0 ]
      `shouldBe` [OpCall, OpNative]

  -- The same rule for a callee of this unit: an impure function called in a
  -- binding's right-hand side runs when the binding is forced.
  it "defers a call to an impure local function" $ do
    gen <- generated earlyLocal
    map gbName (guBlocks gen) `shouldBe` ["twice", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
    [ instrOpcode i | i <- auInstructions asm, instrFlags i /= 0 ]
      `shouldBe` [OpCall]

  -- A condition has no deferred form, but the binding around it does: the
  -- right-hand side becomes a block of its own and the binding a delayed call
  -- of it, so the condition runs when the variable is forced.
  it "defers a binding whose condition would force a deferred cell" $ do
    gen <- generated earlyCondition
    map gbName (guBlocks gen) `shouldBe` ["noisyBool", "main", "<lambda>"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        mainInsns = blockInstructions asm 1
    [ (instrOpcode i, firstOf (instrOperands i), instrFlags i)
      | i <- mainInsns, instrOpcode i == OpCall
      , instrFlags i /= 0 ]
      `shouldBe` [(OpCall, 1, 1), (OpCall, 0, 1)]

  -- The interpreter's @imm@ copies the thunk and the cells it closes over, so
  -- two readers run the call twice.  The machine freezes the same cells and
  -- hands out a deferred call of the right-hand side's block: the first force
  -- runs the copy, and a second reader runs it again.
  it "compiles an imm binding into a frozen snapshot" $ do
    gen <- generated immBinding
    map gbName (guBlocks gen) `shouldBe` ["noisy", "main", "<lambda>"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        mainInsns = blockInstructions asm 1
        lambdaInsns = blockInstructions asm 2
    [ (instrOpcode i, instrOperands i, instrFlags i)
      | i <- mainInsns, instrOpcode i == OpFreeze ]
      `shouldBe` [(OpFreeze, [2, 1], 0)]
    [ instrOperands i | i <- lambdaInsns, instrOpcode i == OpLoadCap ]
      `shouldBe` [[0, 0]]

  -- A lambda is a block of its own.  Its parameter is the first slot, the
  -- captured cells follow, and the creation site pushes them before @CLOSURE@.
  it "compiles a lambda into a block with its captures" $ do
    gen <- generated closures
    map gbName (guBlocks gen) `shouldBe` ["make", "main", "<lambda>"]
    map gbArity [last (guBlocks gen)] `shouldBe` [1]
    map gbFreeVars [last (guBlocks gen)] `shouldBe` [1]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        lambdaIdx = length (guBlocks gen) - 1
    blockFreeVars (auBlocks asm !! lambdaIdx) `shouldBe` 1
    -- The creation site in @make@ loads the captured parameter and closes over
    -- the lambda block; the lambda body reads the capture with @LOADCAP@.
    let makeInsns = blockInstructions asm 0
        lambdaInsns = blockInstructions asm lambdaIdx
    [ instrOperands i | i <- makeInsns, instrOpcode i == OpClosure ]
      `shouldBe` [[fromIntegral lambdaIdx, 1]]
    [ instrOperands i | i <- lambdaInsns, instrOpcode i == OpLoadCap ]
      `shouldBe` [[0, 0]]

  -- A type-directed lambda takes its type parameters as leading hidden slots,
  -- exactly as a declared function does, so its block has one parameter per
  -- type parameter before the value argument and the `with [Int]` that
  -- supplies one is the ordinary @TYPEAPP@ over the closure.
  it "gives a type-directed lambda its hidden type parameter slot" $ do
    gen <- generated typedLambda
    map gbName (guBlocks gen) `shouldBe` ["main", "<lambda>"]
    map gbArity (guBlocks gen) `shouldBe` [1, 2]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        mainInsns = blockInstructions asm 0
    [ instrOpcode i | i <- mainInsns, instrOpcode i == OpTypeApp ]
      `shouldBe` [OpTypeApp]

  -- Fewer arguments than the declaration takes build a partial value, not a
  -- call: the callee is pushed as a closure and @CALL@ receives the prefix.
  it "compiles a partial application as a closure and a short call" $ do
    gen <- generated partial
    map gbName (guBlocks gen) `shouldBe` ["add", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        mainInsns = blockInstructions asm 1
    [ instrOperands i | i <- mainInsns, instrOpcode i == OpClosure ]
      `shouldBe` [[0, 0]]
    let firstCall = firstOf [ i | (i, insn) <- zip [0 :: Int ..] mainInsns
                         , instrOpcode insn == OpCall ]
    firstOf (instrOperands (mainInsns !! firstCall)) `shouldBe` 1
    map (instrOpcode . (mainInsns !!)) [firstCall - 2, firstCall - 1]
      `shouldBe` [OpClosure, OpConst]

  -- An element of an array and a component of a pair are thunks in the
  -- interpreter, so an impure call there is planned as a delayed position:
  -- the literal is built now, the call runs when the aggregate is forced.
  it "compiles an array and a pair and delays an impure element" $ do
    gen <- generated aggregates
    map gbName (guBlocks gen) `shouldBe` ["noisy", "build", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        buildInsns = blockInstructions asm 1
        mainInsns = blockInstructions asm 2
    -- The pair is built after its two components, so the array comes first.
    [ instrOpcode i
      | i <- buildInsns
      , instrOpcode i `elem` [OpArray, OpPair]
      ] `shouldBe` [OpArray, OpPair]
    [ instrOperands i | i <- buildInsns, instrOpcode i == OpArray ]
      `shouldBe` [[2]]
    -- The element that performs an output is a deferred call, and the array
    -- it belongs to is two elements long.
    [ instrFlags i
      | i <- mainInsns
      , instrOpcode i == OpCall
      , instrFlags i /= 0
      ] `shouldBe` [1]
    [ instrOperands i | i <- mainInsns, instrOpcode i == OpArray ]
      `shouldBe` [[2]]
    length [ i | i <- mainInsns, instrOpcode i == OpPair ]
      `shouldBe` 0

  -- A record literal is a constructor whose constant names the field layout.
  -- The fields are pushed in canonical sorted order, so the index a read uses
  -- is the position in the record's environment, and the type text is what a
  -- later unit resolves the layout from.
  it "compiles a record literal and a field read" $ do
    gen <- generated records
    map gbName (guBlocks gen) `shouldBe` ["point", "sum", "main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        pointInsns = blockInstructions asm 0
        sumInsns = blockInstructions asm 1
    let ctorIndex = firstOf
          [ i | (i, c) <- zip [0 :: Int ..] (auConstants asm)
          , CCtor _ _ _ _ <- [c] ]
    [ instrOperands i | i <- pointInsns, instrOpcode i == OpConstruct ]
      `shouldBe` [[fromIntegral ctorIndex, 2]]
    [ instrFlags i | i <- sumInsns, instrOpcode i == OpFieldGet ]
      `shouldBe` [0, 0]
    [ instrOperands i | i <- sumInsns, instrOpcode i == OpFieldGet ]
      `shouldBe` [[0, 0], [1, 0]]
    -- The entry decodes back to the layout the constructor needs: the same
    -- field names, in the same order, with the mutability the constant holds.
    case auTypes asm of
      (entry : _) -> case decodeTypeText (typeText entry) of
        Left reason -> expectationFailure (T.unpack reason)
        Right rep -> case trShape rep of
          ShapeRecord props -> do
            map trpName props `shouldBe` ["x", "y"]
            map trpMut props `shouldBe` [Types.Val, Types.Val]
          other -> expectationFailure ("decoded to " <> show other)
      [] -> expectationFailure "expected a type entry"
    -- One layout is interned, its fields are in sorted order, and both the
    -- read indices and the literal follow it.
    map typeText (auTypes asm) `shouldBe`
      [ T.unlines
          [ "{"
          , "  tag: \"record\""
          , "  fields: ["
          , "    {"
          , "      mut: \"val\""
          , "      name: \"x\""
          , "      type: {"
          , "        tag: \"int\""
          , "      }"
          , "    }"
          , "    {"
          , "      mut: \"val\""
          , "      name: \"y\""
          , "      type: {"
          , "        tag: \"int\""
          , "      }"
          , "    }"
          , "  ]"
          , "  row: {"
          , "    tag: \"closed\""
          , "    effects: []"
          , "  }"
          , "}"
          ]
      ]

  -- A constructor is one @CONSTRUCT@: the constant names the case and the
  -- mutability of each field, and the field types are in the @TYPE@ table.  The
  -- declaration also fills the @ENUM@ table, which is where a match will read
  -- the cases from.
  it "compiles enum constructors and fills the enum table" $ do
    gen <- generated enums
    map gbName (guBlocks gen) `shouldBe` ["wrap", "none", "main"]
    let strings = guStrings gen
        strIndex s = fromIntegral
          (maybe 0 id (lookup s (zip strings [0 :: Int ..])))
        asm = assembleUnit strIndex (const noEntry) Map.empty gen
    -- Every constructor instruction pushes as many fields as its constant
    -- declares.
    mapM_
      (\(i, pushed) -> case auConstants asm !! fromIntegral i of
         CCtor _ _ arity muts -> do
           pushed `shouldBe` arity
           fromIntegral pushed `shouldBe` length muts
         other -> expectationFailure ("a constructor names " <> show other))
      [ (i, pushed)
      | insn <- auInstructions asm
      , instrOpcode insn == OpConstruct
      , [i, pushed] <- [instrOperands insn] ]
    case auEnums asm of
      [entry] -> do
        map (strings !!)
            (map (fromIntegral . caseName) (enumCases entry))
          `shouldBe` ["None", "Some", "Both"]
        map (map fieldMutability . caseFields) (enumCases entry)
          `shouldBe` [[], [0], [0, 0]]
        [ [ strings !! fromIntegral (fieldName f)
          | f <- caseFields c ]
          | c <- enumCases entry ]
          `shouldBe` [[], ["value"], ["first", "second"]]
        -- A field is rendered on its own with the declaration's parameters
        -- seeded, so both fields of @Both@ name the same parameter.
        [ [ case decodeTypeText (typeText (auTypes asm !! fromIntegral (fieldType f))) of
              Left reason -> Left reason
              Right rep -> Right (trShape rep)
            | f <- caseFields c ]
          | c <- enumCases entry ]
          `shouldBe` [ [], [Right (ShapeVar "a0")]
                     , [Right (ShapeVar "a0"), Right (ShapeVar "a0")] ]
      other -> expectationFailure
        ("expected one enum entry, got " <> show (length other))

  -- A saturated call of an integer native is one fused instruction: the
  -- native's forcing order, shape check and result cell, without the root
  -- lookup and the partial application.  A partial application is a value the
  -- program can keep, so it keeps the native call.
  it "fuses a saturated integer call and keeps a partial application" $ do
    gen <- generated fusedInt
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        insnsOf name =
          firstOf [ blockInstructions asm i
               | (i, b) <- zip [0 :: Int ..] (guBlocks gen)
               , gbName b == name ]
    map instrOpcode (insnsOf "inc") `shouldBe`
      [OpLoadLocal, OpConst, OpIntAdd, OpReturn]
    let mainInsns = insnsOf "main"
    length [ () | i <- mainInsns, instrOpcode i == OpNative ]
      `shouldBe` 2
    length [ () | i <- mainInsns, instrOpcode i == OpIntAdd ]
      `shouldBe` 0
    -- A comparison fuses to its own instruction.
    map instrOpcode (insnsOf "positive") `shouldBe`
      [OpLoadLocal, OpConst, OpIntGt, OpReturn]
    -- `Conv::==` and `Conv::!=` specialise to the fused integer comparisons
    -- when their instantiated type is `Int -> Int -> Boolean`.
    map instrOpcode (insnsOf "same") `shouldBe`
      [OpLoadLocal, OpLoadLocal, OpIntEq, OpReturn]
    map instrOpcode (insnsOf "different") `shouldBe`
      [OpLoadLocal, OpLoadLocal, OpIntNeq, OpReturn]
    -- Other element types keep the generic native call.
    length [ () | i <- insnsOf "sameFloat", instrOpcode i == OpNative ]
      `shouldBe` 1
    length [ () | i <- insnsOf "sameFloat", instrOpcode i == OpIntEq ]
      `shouldBe` 0
    length [ () | i <- insnsOf "sameString", instrOpcode i == OpNative ]
      `shouldBe` 1
    length [ () | i <- insnsOf "sameString", instrOpcode i == OpIntEq ]
      `shouldBe` 0

  it "interns each used native and effect once" $ do
    gen <- generated total
    map gnArity (guNatives gen) `shouldBe` [2]
    map (map snd . geOps) (guEffects gen) `shouldBe` [[1]]

  it "gives every block a name and every instruction a span" $ do
    gen <- generated total
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
    length (auNames asm) `shouldBe` length (auBlocks asm)
    length (auSpans asm) `shouldBe` length (auInstructions asm)
    map nameBlock (auNames asm)
      `shouldBe` [0 .. fromIntegral (length (auBlocks asm)) - 1]

  -- A diagnostic names the call that failed.  The machine takes the position
  -- from the SPAN entry of the call instruction, so the outer application and
  -- each nested call keep their own spans.
  it "gives a call the span of its application" $ do
    gen <- generated total
    let asm = assembleUnit (const 0) (const 0) Map.empty gen
        i = firstOf [ j | (j, b) <- zip [0 :: Int ..] (guBlocks gen)
                     , snd (gbKey b) == "main" ]
        block = auBlocks asm !! i
        start = fromIntegral (blockCodeOffset block)
        insns = blockInstructions asm i
        spans = [ auSpans asm !! (start + j) | j <- [0 .. length insns - 1] ]
        calls = [ (instrOpcode insn, sp)
                | (insn, sp) <- zip insns spans
                , instrOpcode insn `elem` [OpCall, OpTailCall, OpNative, OpPerform
                                          , OpOperationValue] ]
    -- `sayn (pick true (twice 20) 0)` starts at column 3 of line 12 and the
    -- whole application ends at column 32.  An operation is a value: the name
    -- is read where it stands -- `sayn`, columns 3..7 -- so a lookup failure
    -- (an ambiguous name, or no handler at all) names that position.  The call
    -- that applies the value carries the whole application's span instead,
    -- because a failure inside the operation names the call.  The two are
    -- separate instructions for exactly that reason.
    [ (spanFile sp, spanStartLine sp, spanStartColumn sp, spanEndColumn sp)
      | (op, sp) <- calls, op == OpOperationValue ]
      `shouldBe` [(0, 12, 3, 7)]
    sort [ spanStartColumn sp
         | (op, sp) <- calls, op == OpCall || op == OpTailCall ]
      `shouldBe` [3, 9, 20]

  -- A handler is one HANDLE: the body, every clause and `then` are blocks of
  -- the unit with one shared capture vector, and the HAND table names the
  -- effect, the two component blocks and the operation inside the effect.
  it "compiles a handler into one HANDLE and a HAND entry" $ do
    gen <- generated handler
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        handles = [ i | i <- auInstructions asm, instrOpcode i == OpHandle ]
    length handles `shouldBe` 1
    let blockBy key =
          firstOf [ b | b <- guBlocks gen, gbKey b == key ]
    case (guHandlers gen, auHandlers asm) of
      ([h], [entry]) -> do
        ghEffect h `shouldBe` "Ask"
        map ghcOperation (ghClauses h) `shouldBe` ["ask", "abort"]
        -- One vector is built at installation and every component block
        -- expects exactly it.
        let comps = ghBodyKey h : ghThen h : map ghcBlock (ghClauses h)
        map (gbFreeVars . blockBy) comps
          `shouldBe` replicate (length comps) (length (ghCaptures h))
        -- The entry names the effect's position and the operation's position
        -- inside that effect, not its position in the flattened table.
        let askIndex = firstOf
              [ fromIntegral i
              | (i, GEffect e _) <- zip [0 :: Int ..] (guEffects gen)
              , e == "Ask" ]
        handlerEffect entry `shouldBe` askIndex
        map clauseOperation (handlerClauses entry) `shouldBe` [1, 0]
        map (fromIntegral . clauseArity) (handlerClauses entry)
          `shouldBe` ([1, 1] :: [Int])
        -- Neither clause mentions `resume`, so neither is passed the
        -- operation's continuation.
        map clauseFlags (handlerClauses entry) `shouldBe` [0, 0]
        -- HANDLE names the handler entry and its body block.
        let blockIndexOf key = firstOf
              [ i | (i, b) <- zip [0 :: Int ..] (guBlocks gen)
                  , gbKey b == key ]
            (handlerAt', bodyAt, _contAt) =
              operands3 (instrOperands (firstOf handles))
        handlerAt' `shouldBe` 0
        bodyAt `shouldBe` fromIntegral (blockIndexOf (ghBodyKey h))
        -- `then` is a block of its own, named by the entry.
        handlerThen entry `shouldBe` fromIntegral (blockIndexOf (ghThen h))
        -- The fixture binds the handler, and a binding's right-hand side is a
        -- delayed position, so the instruction allocates a cell instead of
        -- installing the handler where it stands.
        instrFlags (firstOf handles) `shouldBe` 1
      other -> expectationFailure
        ("expected one handler, got " <> show (length (fst other)))

  -- The result of a function is a position the interpreter evaluates at
  -- once, so the handler is installed by the instruction itself.
  it "installs a handler in a forced position" $ do
    gen <- generated handlerForced
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        handles = [ i | i <- auInstructions asm, instrOpcode i == OpHandle ]
    map instrFlags handles `shouldBe` [0]

  -- A clause that mentions `resume` takes the operation's continuation as a
  -- hidden last parameter, and the clause's flag says so.
  it "passes the continuation to a clause that resumes" $ do
    gen <- generated handlerResume
    case guHandlers gen of
      [h] -> case ghClauses h of
        [c] -> do
          ghcFlags c `shouldBe` 1
          let block =
                firstOf [ b | b <- guBlocks gen, gbKey b == ghcBlock c ]
          -- The operation argument and the continuation.
          gbArity block `shouldBe` 2
        other -> expectationFailure
          ("expected one clause, got " <> show (length other))
      other -> expectationFailure
        ("expected one handler, got " <> show (length other))

  -- A type-directed native is applied to a type value before the real
  -- argument.  The machine cannot parse a type text at run time, so the
  -- assembler interns each text in the @TYPE@ table and names a tuple; the
  -- code pushes the native, applies the tuple and only then the text.
  it "compiles a type-directed native into a TYPEAPP over the type table" $ do
    gen <- generated typeDirected
    map gbName (guBlocks gen) `shouldBe` ["main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        insns = blockInstructions asm 0
        shapeAt ty = case decodeTypeText (typeText (auTypes asm !! fromIntegral ty)) of
          Left reason -> error (T.unpack reason)
          Right rep -> trShape rep
        tuples = [ map shapeAt (argTupleTypes t) | t <- auArgTuples asm ]
    -- One @TYPEAPP@ per `with`, each applied to the value the instruction
    -- before it pushed.
    length [ () | i <- insns, instrOpcode i == OpTypeApp ] `shouldBe` 2
    [ instrOpcode (insns !! (j - 1))
      | (j, i) <- zip [0 :: Int ..] insns
      , instrOpcode i == OpTypeApp
      ] `shouldBe` [OpNative, OpNative]
    -- The two type arguments are interned once each and named by a tuple.
    tuples `shouldMatchList`
      [[ShapeInt], [ShapeArray (TypeRep ShapeInt Map.empty)]]
    -- Every @TYPEAPP@ operand is a tuple index, and the tuple holds the type
    -- it names.
    sort [ fromIntegral t | i <- insns, instrOpcode i == OpTypeApp
                          , t <- instrOperands i ]
      `shouldBe` [0 .. length (auArgTuples asm) - 1]
    -- Two type arguments, so exactly two entries (deduplicated texts).
    length (auTypes asm) `shouldBe` 2

  -- The code never builds an enum case, but the type argument names the
  -- declaration: the @ENUM@ table has to carry it so the machine can build
  -- the value the text describes.
  it "writes the declarations a type argument names into the enum table" $ do
    gen <- generated typeDirectedEnum
    let strings = guStrings gen
        strIndex s = fromIntegral
          (maybe 0 id (lookup s (zip strings [0 :: Int ..])))
        asm = assembleUnit strIndex (const noEntry) Map.empty gen
    case auEnums asm of
      [entry] -> do
        strings !! fromIntegral (enumName entry) `shouldBe` "Maybe"
        [ [ strings !! fromIntegral (caseName c) | c <- enumCases entry ] ]
          `shouldBe` [["None", "Some"]]
        -- The field is the declaration's parameter, seeded as `a0`, not a
        -- free variable of the entry.
        [ trShape rep
          | c <- enumCases entry
          , f <- caseFields c
          , Right rep <- [decodeTypeText
              (typeText (auTypes asm !! fromIntegral (fieldType f)))] ]
          `shouldBe` [ShapeVar "a0"]
      other -> expectationFailure
        ("expected one enum entry, got " <> show (length other))

  -- The parse is observable through `Error`, so the compiled code may not run
  -- it before the interpreter would.  The binding becomes a thunk of its own,
  -- and the statement runs when the variable is forced.
  it "defers a parse in a strict position" $ do
    gen <- generated strictParse
    map gbName (guBlocks gen) `shouldBe` ["main", "<lambda>"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        thunkInsns = blockInstructions asm 1
    [ instrOpcode i | i <- thunkInsns, instrOpcode i == OpNative ]
      `shouldBe` [OpNative]


  it "compiles `error` as an operation value and `try` as a native" $ do
    gen <- generated errorEffect
    map (\e -> (geName e, map fst (geOps e))) (guEffects gen)
      `shouldBe` [("Error", ["error"]), ("Output", ["sayn"])]
    [ (gnModule n, gnName n, gnArity n)
      | n <- guNatives gen, gnName n == "try" ]
      `shouldBe` [("Error", "try", 2)]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        boomBlock =
          firstOf [ i | (i, b) <- zip [0 :: Int ..] (guBlocks gen)
               , gbName b == "boom" ]
        insns = blockInstructions asm boomBlock
    map instrOpcode insns `shouldBe` [OpOperationValue, OpConst, OpTailCall]
    -- The operation is the value its name denotes, applied to the message:
    -- the OPVALUE names the effect's one operation, not a native entry, and
    -- the TAILCALL applies one argument.
    [ instrOperands i | i <- insns, instrOpcode i == OpOperationValue ]
      `shouldBe` [[0]]
    [ instrOperands i | i <- insns, instrOpcode i == OpTailCall ]
      `shouldBe` [[1]]

  -- A native whose evaluation can be observed is deferred like an impure
  -- callee: the division in a binding becomes a delayed NATIVE.
  it "defers an observable native in a binding" $ do
    gen <- generated delayedDivision
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
    [ (instrOpcode i, instrFlags i)
      | i <- auInstructions asm, instrFlags i /= 0 ]
      `shouldBe` [(OpNative, 1)]

  -- In a strict position the same application would run before the
  -- interpreter asks for it, so the binding becomes a thunk and the division
  -- runs on the first force.
  it "defers a division in a strict position" $ do
    gen <- generated strictDivision
    map gbName (guBlocks gen) `shouldBe` ["main", "<lambda>"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        thunkInsns = blockInstructions asm 1
    [ instrOpcode i | i <- thunkInsns, instrOpcode i == OpNative ]
      `shouldBe` [OpNative]

  -- A native named as a value is pushed as the root binding the interpreter
  -- made, and the `val` holding it is still a cell of its own, which is what
  -- keeps `===` on the binding false in both engines.
  it "pushes a native used as a value" $ do
    gen <- generated nativeValue
    map gbName (guBlocks gen) `shouldBe` ["main"]
    let asm = assembleUnit (const 0) (const noEntry) Map.empty gen
        ops = map instrOpcode (blockInstructions asm 0)
    ops `shouldContain` [OpNativeValue]
    ops `shouldContain` [OpFresh]

  -- A function of this unit named as a value is the binding the interpreter
  -- made, reached through the unit's own name: the archive names its own
  -- declaration, which the loader accepts without an export.
  it "names its own unit for a local function used as a value" $ do
    gen <- generated ownValue
    map gbName (guBlocks gen) `shouldBe` ["inc", "main"]
    guImports gen `shouldContain` [("Main.marr", "src/Main.marr", "inc")]

-- | A native named as a value is the interpreter's own root binding, and a
--   binding of it is still a cell of its own: `NATIVEVAL` pushes the binding
--   the interpreter made, `FRESH` gives the `val` its separate identity.
nativeValue :: T.Text
nativeValue = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output} () ="
  , "  val f = neg;"
  , "  sayn (=== f neg);"
  , "  sayn (f 7)"
  ]

-- | A function of the same unit is named through the unit's own key, the way
--   an imported declaration is named through its unit's key.
ownValue :: T.Text
ownValue = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct inc (x Int) : Int = + x 1"
  , ""
  , "funct main () : {Output} () ="
  , "  val f = inc;"
  , "  sayn (f 1)"
  ]

-- | A `with` on the type-directed native both at a scalar and at an array
--   type: each is interned once and named by an argument tuple.
typeDirected :: T.Text
typeDirected = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (parse with [Int] '42');"
  , "  sayn (parse with [[Int]] '[1, 2]')"
  ]

-- | The only mention of `Maybe` is the type argument, so the declaration
--   reaches the archive from the `with`, not from a constructor.
typeDirectedEnum :: T.Text
typeDirectedEnum = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Maybe[a]"
  , "  | None"
  , "  | Some (val value a)"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (parse with [Maybe#[Int]] 'Some 5')"
  ]

-- | A parenthesised block is a strict position, where the interpreter has not
--   asked for the value yet: the parse may not run there.
strictParse :: T.Text
strictParse = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  val x = (parse with [Int] '1'; 5);"
  , "  sayn x"
  ]

constants :: T.Text
constants = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "module val a : Int = 40"
  , "module val b : Int = + a 2"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn b"
  ]

total :: T.Text
total = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct inc (x Int) : Int = + x 1"
  , ""
  , "funct twice (x Int) : Int = inc (inc x)"
  , ""
  , "funct pick (c Boolean) (a Int) (b Int) : Int ="
  , "  if c then a else b"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (pick true (twice 20) 0)"
  ]

-- | A saturated integer call is fused; a partial application of the same
--   native is a value the program keeps, so it keeps its @NATIVE@.
fusedInt :: T.Text
fusedInt = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct inc (x Int) : Int = + x 1"
  , ""
  , "funct positive (x Int) : Boolean = > x 0"
  , ""
  , "funct same (x Int) (y Int) : Boolean = x `==` y"
  , ""
  , "funct different (x Int) (y Int) : Boolean = x `!=` y"
  , ""
  , "funct sameFloat (x Float) (y Float) : Boolean = x `==` y"
  , ""
  , "funct sameString (x String) (y String) : Boolean = x `==` y"
  , ""
  , "funct main () : {Output} () ="
  , "  val plusOne = + 1;"
  , "  val isOne = == 1;"
  , "  sayn (plusOne 2);"
  , "  sayn (isOne 1);"
  , "  sayn (inc 2);"
  , "  sayn (positive 2)"
  ]

recursion :: T.Text
recursion = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct fact (n Int) : Int ="
  , "  if < n 1 then 1 else * n (fact (- n 1))"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (fact 5)"
  ]

-- | The two shapes of a tail position: the branch of an @if@ and the clause
--   of a @match@ that accepted the subject.
tailCalls :: T.Text
tailCalls = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct sumto (n Int) (acc Int) : Int ="
  , "  if == n 0 then acc else sumto (pred n) (+ acc n)"
  , ""
  , "funct down (n Int) : Int ="
  , "  match (n) to"
  , "  | 0 => 0"
  , "  | m => down (pred m)"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (sumto 10 0);"
  , "  sayn (down 5)"
  ]

-- | A record and a literal match are inside the subset; a @val@ pattern
--   compares with @==@ and stays with the interpreter, so @label@ and its
--   caller do too.
unsupported :: T.Text
unsupported = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Point = #{val x Int; val y Int}"
  , ""
  , "funct origin () : Point = #{val x = 0; val y = 0}"
  , ""
  , "funct label (expected Int) (n Int) : String ="
  , "  match (n) to"
  , "  | val expected => 'same'"
  , "  | _ => 'other'"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn origin;"
  , "  sayn (label 0 0)"
  ]

-- | A constructor match, a literal match with alternatives, a binding and a
--   guard.  The pattern table is the part of the archive a reader needs to
--   describe the tests, and the operand of each @MATCH@ indexes it.
matches :: T.Text
matches = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Shape"
  , "  | Dot"
  , "  | Circle (val r Int)"
  , ""
  , "funct radius (s Shape) : Int ="
  , "  match (s) to"
  , "  | #Circle r => r"
  , "  | #Dot => 0"
  , ""
  , "funct kind (n Int) : String ="
  , "  match (n) to"
  , "  | 0 => 'zero'"
  , "  | m if < m 0 => 'negative'"
  , "  | _ => 'positive'"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (radius (Circle 3));"
  , "  sayn (radius Dot);"
  , "  sayn (kind 0);"
  , "  sayn (kind (- 0 5));"
  , "  sayn (kind 7)"
  ]

-- | An enumeration with a `var` field, matched once with a wildcard and once
--   with a binding.  Only the binding reaches the field.
enumRead :: T.Text
enumRead = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Mut | Box (var x : Int) | Empty"
  , ""
  , "funct peek (b Mut) : Int ="
  , "  match (b) to"
  , "    | #Box _ => 0"
  , "    | #Empty => 0"
  , ""
  , "funct unbox (b Mut) : {Read} Int ="
  , "  match (b) to"
  , "    | #Box x => x"
  , "    | #Empty => 0"
  , ""
  , "funct main () : {Output; Var; Read; Cell} () ="
  , "  sayn (peek (Box 1));"
  , "  sayn (unbox (Box 2))"
  ]

-- | A record pattern with a `var` field, matched once with a wildcard and once
--   with a binder.  Only the binder reads the field through its linked box.
recordPatterns :: T.Text
recordPatterns = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "type Box = #{ var x : Int; val y : Int }"
  , ""
  , "funct peek (b Box) : Int ="
  , "  match b to"
  , "  | #{x = _; ...} => 0"
  , ""
  , "funct read (b Box) : {Read} Int ="
  , "  match b to"
  , "  | #{x; ...} => x"
  ]

-- | A record literal, a record parameter and a record result.  The literal
--   writes its fields in source order, so the machine has to put them in the
--   canonical order the layout and the reads use.
records :: T.Text
records = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct point (a Int) (b Int) : #{val x Int; val y Int} ="
  , "  #{val y = b; val x = a}"
  , ""
  , "funct sum (r : #{val x Int; val y Int}) : Int ="
  , "  + r@x r@y"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (sum (point 3 4))"
  ]

-- | A nullary constructor, a case with one field and a case with two, and the
--   enumeration as a parameter and a result.  The generator has to publish the
--   declaration in the @ENUM@ table and each constructor as its own constant.
enums :: T.Text
enums = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "enum Maybe[a]"
  , "  | None"
  , "  | Some (val value a)"
  , "  | Both (val first a) (val second a)"
  , ""
  , "funct wrap (x Int) : Maybe#[Int] = Some x"
  , ""
  , "funct none () : Maybe#[Int] = None"
  , ""
  , "funct main () : {Output} () ="
  , "  sayn (wrap 4);"
  , "  sayn (none ());"
  , "  sayn (Some 5);"
  , "  sayn None;"
  , "  sayn (Both 1 2);"
  , "  ()"
  ]

-- | A function takes and returns aggregates, and a literal in @main@ has an
--   element that performs an effect.  The parameter and the result are `[Int]`
--   and a pair, which the machine holds as ordinary values.
aggregates :: T.Text
aggregates = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisy (x Int) : {Output} Int ="
  , "  sayn 'noisy';"
  , "  * x 2"
  , ""
  , "funct build (n Int) : ([Int], Int) = ([n, + n 1], n)"
  , ""
  , "funct main () : {Output} () ="
  , "  val p = build 4;"
  , "  sayn (fst p);"
  , "  sayn (snd p);"
  , "  val xs = [noisy 5, 6];"
  , "  sayn (array_length xs);"
  , "  sayn xs"
  ]

-- | @main@ binds a native application that forces an operation.  The
--   interpreter does not run it until @a@ is used, so the application has to
--   take the delayed form.
earlyEffect :: T.Text
earlyEffect = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisy () : {Output} Int ="
  , "  sayn 'noisy';"
  , "  7"
  , ""
  , "funct main () : {Output} () ="
  , "  val a = + (noisy ()) 1;"
  , "  sayn 'before';"
  , "  sayn a"
  ]

-- | The same for a call to a function of this unit that performs an effect.
earlyLocal :: T.Text
earlyLocal = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct twice (x Int) : {Output} Int ="
  , "  sayn 'twice';"
  , "  * x 2"
  , ""
  , "funct main () : {Output} () ="
  , "  val y = twice 3;"
  , "  sayn 'before';"
  , "  sayn y"
  ]

-- | A deferred call reaches the condition of an @if@, which compiled code
--   evaluates when the binding is created.  There is no deferred form of a
--   branch, so the caller cannot be compiled.
earlyCondition :: T.Text
earlyCondition = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisyBool () : {Output} Boolean ="
  , "  sayn 'cond';"
  , "  true"
  , ""
  , "funct main () : {Output} () ="
  , "  val c = noisyBool ();"
  , "  val d = if c then 1 else 2;"
  , "  sayn 'before';"
  , "  sayn d"
  ]

-- | An @imm@ binding is a snapshot in the interpreter: @b@ gets a copy of the
--   thunk, so forcing @a@ and @b@ runs the imported call twice.  The compiled
--   form has to keep that: freezing the captured cells and deferring the
--   right-hand side gives each reader its own call.
immBinding :: T.Text
immBinding = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct noisy () : {Output} Int ="
  , "  sayn 'noisy';"
  , "  7"
  , ""
  , "funct main () : {Output} () ="
  , "  val a = noisy ();"
  , "  imm b = a;"
  , "  sayn a;"
  , "  sayn b"
  ]

-- | A lambda is a block of its own; the block it is created in captures the
--   parameter and closes over it.
closures :: T.Text
closures = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct make (a Int) : (Int -> Int) = {x = + x a}"
  , ""
  , "funct main () : {Output} () ="
  , "  val f = make 10;"
  , "  sayn (f 1)"
  ]

-- | A type-directed lambda: its own type parameter is a leading hidden slot,
--   and the `with` that supplies it is the ordinary @TYPEAPP@.
typedLambda :: T.Text
typedLambda = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  val read = {[T] (s String) : T = parse with [T] s};"
  , "  sayn (read with [Int] '42')"
  ]

-- | A call with fewer arguments than the declaration takes is a partial
--   application, not a call.
partial :: T.Text
partial = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct add (a Int) (b Int) : Int = + a b"
  , ""
  , "funct main () : {Output} () ="
  , "  val inc = add 1;"
  , "  sayn (inc 2)"
  ]

-- | A handler with an aborting clause and a @then@ block.
handler :: T.Text
handler = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "effect Ask"
  , "  ask : String -> Int;"
  , "  abort : Int -> Int"
  , "end"
  , ""
  , "funct guarded () : {Ask} Int ="
  , "  val n = ask 'only';"
  , "  val never = abort 0;"
  , "  + n never"
  , ""
  , "funct main () : {Output} () ="
  , "  val result = (under Ask to guarded ()"
  , "    handle"
  , "    | ask label => 7"
  , "    | abort n => n"
  , "    | then x => * x 100);"
  , "  sayn result"
  ]

-- | A handler whose clause resumes the handled computation.
handlerResume :: T.Text
handlerResume = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "effect Ask"
  , "  ask : String -> Int"
  , "end"
  , ""
  , "funct body () : {Ask} Int = ask 'q'"
  , ""
  , "funct main () : {Ask} Int ="
  , "  under Ask to body ()"
  , "    handle"
  , "    | ask label => resume (length label)"
  ]

-- | The same handler as the result of the function, where it is evaluated at
--   once instead of being delayed by a call.
handlerForced :: T.Text
handlerForced = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "effect Ask"
  , "  ask : String -> Int;"
  , "  abort : Int -> Int"
  , "end"
  , ""
  , "funct guarded () : {Ask} Int ="
  , "  val n = ask 'only';"
  , "  val never = abort 0;"
  , "  + n never"
  , ""
  , "funct main () : {Ask} Int ="
  , "  under Ask to guarded ()"
  , "    handle"
  , "    | ask label => 7"
  , "    | abort n => n"
  , "    | then x => * x 100"
  ]

-- | `error` is an operation of the built-in `Error` effect, and `try` is a
--   native that installs the handler the operation finds.  Both compile.
errorEffect :: T.Text
errorEffect = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct boom () : {Error} Int = error 'boom'"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn (try {u = boom ()} {e = length e})"
  ]

-- | A division can perform `Error`, so a binding keeps it delayed: the
--   application becomes the cell the binding stores, not a call at binding
--   time.
delayedDivision :: T.Text
delayedDivision = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  val d = 1 `/` 0;"
  , "  sayn 'before';"
  , "  sayn d"
  ]

-- | A statement of a parenthesised block in a binding runs in a strict
--   position, where the interpreter has not asked for it yet, so the
--   declaration stays interpreted.
strictDivision :: T.Text
strictDivision = T.unlines
  [ "module Main"
  , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  val x = (1 `/` 0; 5);"
  , "  sayn x"
  ]

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

blockInstructions :: AssembledUnit -> Int -> [Instruction]
blockInstructions asm i =
  let b = auBlocks asm !! i
      start = fromIntegral (blockCodeOffset b)
  in take (fromIntegral (blockCodeLength b))
          (drop start (auInstructions asm))

generated :: T.Text -> IO GenUnit
generated src =
  prepareTyped "src/Main.marr" src >>= \case
    Left failure ->
      expectationFailure ("the front end rejected the test program: " <> failureText failure)
        >> pure (genUnit Map.empty "" Map.empty Map.empty Map.empty [])
    Right typed ->
      let moduleKeys = Map.fromList
            [ (path, moduleKeyOf "." path)
            | u <- progUnits typed, (path, _) <- unitModules u ]
          mods = [ (moduleKeys Map.! path, m)
                 | u <- progUnits typed, (path, m) <- unitModules u ]
          enumModules = Map.fromList
            [ (Types.enumName def, key)
            | (key, Module _ decls) <- mods
            , IR.SEnumDef def <- decls ]
      in pure (genUnit (Map.fromList [ (k, "Main.marr") | (k, _) <- mods ])
                       "Main.marr" Map.empty enumModules moduleKeys mods)
