{-# LANGUAGE OverloadedStrings #-}
module ExamplesSpec (eSpec) where

import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import System.Environment (setEnv)
import Test.Hspec

import Suite (cases, rejectedProgram, programPath)
import Strict (runProgram, runProgramWithInput, runSource, runSourceWithInput)

-- | The example programs of the paper, as tests.  The event check of the
--   interpreter is enabled, so a mutation event that the declared row does not
--   license fails the corresponding test.
eSpec :: Spec
eSpec = beforeAll_ (setEnv "MARRAN_CHECK_EVENTS" "1") $ describe "example programs" $ do
  forM_ cases $ \(name, expected) ->
    it (name ++ " prints " ++ show expected) $ do
      r <- runProgram name
      case r of
        Left err -> expectationFailure $ "program failed: " ++ err
        Right out -> do
          let ls = lines out
              violations = filter ("EVENT-VIOLATION" `isInfixOf`) ls
              printed = filter (not . isReport) ls
          violations `shouldBe` []
          printed `shouldBe` expected

  it "handle_while returns the value passed to break" $ do
    r <- runProgramWithInput "handle_while" "1\n2\n5\n"
    case r of
      Left err -> expectationFailure $ "program failed: " ++ err
      Right out -> do
        let ls = lines out
            violations = filter ("EVENT-VIOLATION" `isInfixOf`) ls
            printed = filter (not . isReport) ls
        violations `shouldBe` []
        printed `shouldBe` ["7"]

  it "a snapshot cannot capture `resume`" $ do
    r <- runSourceWithInput "snapshot_resume.marr" "" $ T.unlines
      [ "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under E to"
      , "    (ask (); 0)"
      , "  handle"
      , "  | ask c =>"
      , "      imm f = {(x) = resume x};"
      , "      7"
      , "  | then s => s)"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("snapshot cannot capture `resume`" `isInfixOf`)
      Right _ -> expectationFailure "a snapshot of `resume` should fail"

  it "a continuation cannot be resumed after its handler returned" $ do
    r <- runSourceWithInput "resume_gone.marr" "" $ T.unlines
      [ "row M = {Var; Cell; Read; Rebind}"
      , "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct main () : {... M; Output} () ="
      , "  var saved = {(x) = x};"
      , "  (under E to"
      , "    (ask (); 0)"
      , "  handle"
      , "  | ask c =>"
      , "      saved := {(x) = resume x};"
      , "      7"
      , "  | then s => s);"
      , "  sayn (saved 1)"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("after its handler returned" `isInfixOf`)
      Right _ -> expectationFailure "resuming after the handler should fail"

  it "an operation provided by two stacked handlers is ambiguous" $ do
    r <- runSourceWithInput "ambiguous_op.marr" "" $ T.unlines
      [ "effect A"
      , "  ping : () -> Int"
      , "end"
      , ""
      , "effect B"
      , "  ping : () -> Int"
      , "end"
      , ""
      , "funct keep (x () -> {A} Int) : {A} #{ val f : () -> {A} Int } ="
      , "  #{ val f = x }"
      , ""
      , "funct main () : {Output; A; B} () ="
      , "  val r = keep {ping ()};"
      , "  sayn (under A to"
      , "    (under B to"
      , "      (r@f) ()"
      , "    handle"
      , "    | ping c => 2"
      , "    | then s => s)"
      , "  handle"
      , "  | ping c => 1"
      , "  | then s => s)"
      ]
    case r of
      Left err -> err `shouldSatisfy` ("provided by more than one effect" `isInfixOf`)
      Right _ -> expectationFailure "the ambiguous operation should fail"

  it "lets a clause see the handler's lexical environment" $ do
    r <- runSourceWithInput "handler_scope.marr" "" $ T.unlines
      [ "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct asker () : {E} Int ="
      , "  val x = 1;"
      , "  ask ();"
      , "  + x 1"
      , ""
      , "funct run (n Int) : {Output} () ="
      , "  val m = + n 1;"
      , "  sayn (under E to asker ()"
      , "  handle"
      , "  | ask u => resume m"
      , "  | then x => x)"
      , ""
      , "funct main () : {Output} () ="
      , "  run 6"
      ]
    case r of
      Left err -> expectationFailure $ "program failed: " ++ err
      Right out -> filter (not . isReport) (lines out) `shouldBe` ["2"]

  it "charges the effects of the then clause to the handler" $ do
    r <- runSourceWithInput "then_effects.marr" "" $ T.unlines
      [ "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct run () : {Output} () ="
      , "  sayn (under E to"
      , "    (ask (); 0)"
      , "  handle"
      , "  | ask c => 1"
      , "  | then s => (var x = s; x; 0))"
      , ""
      , "funct main () : {Output} () ="
      , "  run ()"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("Read" `isInfixOf`)
        err `shouldSatisfy` ("Var" `isInfixOf`)
      Right out -> expectationFailure $
        "the then clause creates and reads state, so the handler must report it; got output: "
          ++ take 300 out

  it "unifies the result of the then clause with the body" $ do
    r <- runSourceWithInput "then_result.marr" "" $ T.unlines
      [ "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under E to"
      , "    (ask (); 0)"
      , "  handle"
      , "  | ask c => 1"
      , "  | then s => ('hello'))"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("String" `isInfixOf`)
        err `shouldSatisfy` ("Int" `isInfixOf`)
      Right out -> expectationFailure $
        "a then clause that returns a String where the body is an Int must be rejected; got output: "
          ++ take 300 out

  it "unifies the parameter of the then clause with the body" $ do
    r <- runSourceWithInput "then_param.marr" "" $ T.unlines
      [ "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct main () : {Output} () ="
      , "  sayn (under E to"
      , "    (ask (); 'x')"
      , "  handle"
      , "  | ask c => 'y'"
      , "  | then s => (+ 1 s))"
      ]
    case r of
      Left err -> do
        err `shouldSatisfy` ("String" `isInfixOf`)
        err `shouldSatisfy` ("Int" `isInfixOf`)
      Right out -> expectationFailure $
        "the then clause may not use a String body as an Int; got output: "
          ++ take 300 out

  it "accepts a then clause whose mutation effects are declared" $ do
    r <- runSourceWithInput "then_licensed.marr" "" $ T.unlines
      [ "effect E"
      , "  ask : () -> Int"
      , "end"
      , ""
      , "funct main () : {Output; Var; Rebind; Read} () ="
      , "  var x = 0;"
      , "  (under E to"
      , "    (ask (); 0)"
      , "  handle"
      , "  | ask c => 1"
      , "  | then s => (x := + x s; x));"
      , "  sayn x"
      ]
    case r of
      Left err -> expectationFailure $ "the declared row is sufficient: " ++ err
      Right out -> do
        out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)
        out `shouldSatisfy` (not . ("EVENT-VIOLATION" `isInfixOf`))

  describe "aggregate types and escaping state" $ do
    it "gives a non-empty array its array type" $ do
      r <- runSourceWithInput "array_type.marr" "" $ T.unlines
        [ "funct make () : [Int] ="
        , "  [5]"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $
          "an array literal must have type [Int], not the element type: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

    it "lets the empty array take the annotated element type" $ do
      r <- runSourceWithInput "array_empty.marr" "" $ T.unlines
        [ "funct make () : [Int] ="
        , "  []"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $ "the empty array must be usable at [Int]: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

    it "parses a parenthesised pair type" $ do
      r <- runSourceWithInput "pair_type.marr" "" $ T.unlines
        [ "funct make () : (Int, Int) ="
        , "  (5, 6)"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $ "a pair annotation must parse: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

    it "reports Cell when a local var escapes inside an array" $ do
      r <- runSourceWithInput "array_escape.marr" "" $ T.unlines
        [ "funct make () : {Var; Read} [Int]@{Read} ="
        , "  var x = 5;"
        , "  [x]"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Cell" `isInfixOf`)
        Right _ -> expectationFailure
          "the array stores a thunk that reaches the local var, so the block must report Cell"

    it "reports Cell when a local var escapes inside a pair" $ do
      r <- runSourceWithInput "pair_escape.marr" "" $ T.unlines
        [ "funct make () : {Var; Read} (Int, Int)@{Read} ="
        , "  var x = 5;"
        , "  (x, 1)"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Cell" `isInfixOf`)
        Right _ -> expectationFailure
          "a pair stores its components as thunks, so the block must report Cell"

    it "accepts an escaping array when Cell is declared" $ do
      r <- runSourceWithInput "array_escape_ok.marr" "" $ T.unlines
        [ "funct make () : {Var; Read; Cell} [Int]@{Read} ="
        , "  var x = 5;"
        , "  [x]"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $ "the declared row is sufficient: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

    it "keeps Var when the result cannot hold state" $ do
      r <- runSourceWithInput "var_not_cell.marr" "" $ T.unlines
        [ "funct make () : {Var; Read} Int ="
        , "  var x = 5;"
        , "  x"
        , ""
        , "funct main () : {Output; Var; Read} () ="
        , "  sayn (make ())"
        ]
      case r of
        Left err -> expectationFailure $
          "an Int result cannot carry the local var out of the block: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["5"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)

    it "reports Cell when a local var escapes inside an enum" $ do
      -- The enum is nominal: its fields are not in the type, so the checker
      -- has to look them up.  A constructor whose field reaches the local var
      -- carries that var out of the block, exactly as an array does.
      r <- runSourceWithInput "enum_escape.marr" "" $ T.unlines
        [ "enum Box | MkBox (val f : () -> {Read; Rebind} Int)"
        , ""
        , "funct make () : {Var; Read; Rebind} Box ="
        , "  var x = 0;"
        , "  MkBox {x := + x 1; x}"
        , ""
        , "funct main () : {Output; Var; Read; Rebind} () ="
        , "  val b = make ();"
        , "  match b to"
        , "    | #MkBox f => sayn (f ())"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Cell" `isInfixOf`)
        Right _ -> expectationFailure
          "the constructor holds a thunk that reaches the local var, so the block must report Cell"

    it "reports Cell when a constructor allocates a var field" $ do
      -- A `var` field of a constructor is a cell the value owns, just as a
      -- `var` field of a record literal is.
      r <- runSourceWithInput "ctor_cell.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct main () : {Output; Var} () ="
        , "  sayn (MkBox 1)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Cell" `isInfixOf`)
        Right _ -> expectationFailure
          "the constructor allocates a cell for its var field, so the row must charge Cell"

    it "charges Cell through an aliased constructor" $ do
      -- The charge lives on the constructor's last arrow, so binding the
      -- constructor to a name does not lose it.
      r <- runSourceWithInput "ctor_alias_cell.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct make () : {Var} Box ="
        , "  val c = MkBox;"
        , "  c 1"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Cell" `isInfixOf`)
        Right _ -> expectationFailure
          "the alias does not change what the constructor allocates"

    it "charges Cell through a constructor passed as a function" $ do
      r <- runSourceWithInput "ctor_arg_cell.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct apply2 (g Int -> {Var; Cell} Box) : {Var; Cell} Box ="
        , "  g 1"
        , ""
        , "funct main () : {Output; Var} () ="
        , "  sayn (apply2 MkBox)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Cell" `isInfixOf`)
        Right _ -> expectationFailure
          "main receives a Box that owns a cell, so it must declare Cell"

    it "keeps a snapshot of an enum with freezable fields apart from later writes" $ do
      -- The snapshot copies the val record inside the enum and the captured
      -- variable, so the write to `x` afterwards is invisible through `w`.
      r <- runSourceWithInput "enum_isolation.marr" "" $ T.unlines
        [ "enum Wrap[a] | Wrap (val v : a)"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  var x = 7;"
        , "  imm w = Wrap #{ val n = x };"
        , "  x := 99;"
        , "  sayn x;"
        , "  match w to"
        , "    | #Wrap r => sayn r@n"
        ]
      case r of
        Left err -> expectationFailure $
          "a snapshot of an enum with freezable fields must work: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["99", "7"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)
          out `shouldSatisfy` (not . ("EVENT-VIOLATION" `isInfixOf`))

    it "snapshots a record binding with a var field" $ do
      r <- runSourceWithInput "record_snapshot.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  val r = #{ var n = 3 };"
        , "  sayn r@n;"
        , "  imm s = r;"
        , "  r@n := 9;"
        , "  sayn s@n"
        ]
      case r of
        Left err -> expectationFailure $ "a snapshot of a var record must work: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["3", "3"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)
          out `shouldSatisfy` (not . ("EVENT-VIOLATION" `isInfixOf`))

    it "refuses a snapshot of an enum whose type argument carries a mutable record" $ do
      -- A mutable record reaches the enum through its type parameter.  The
      -- declaration cannot rewrite its field type, so the snapshot is refused.
      r <- runSourceWithInput "enum_mutable_arg.marr" "" $ T.unlines
        [ "enum Wrap[a] | Wrap (val v : a)"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  var x = 7;"
        , "  imm w = Wrap #{ var n = x };"
        , "  sayn x"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a snapshot of an enum with mutable content must be refused, but the program printed: "
            ++ take 200 out

    it "refuses a snapshot of an enum whose declared field carries a mutable record" $ do
      r <- runSourceWithInput "enum_decl_mutable_field.marr" "" $ T.unlines
        [ "enum Box | MkBox (val r : #{ var n : Int })"
        , ""
        , "funct main () : {Output; Var; Cell} () ="
        , "  imm b = MkBox #{ var n = 0 };"
        , "  sayn b"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a snapshot of an enum with a mutable field must be refused, but the program printed: "
            ++ take 200 out

    it "refuses a snapshot of an enum containing another unfreezable enum" $ do
      r <- runSourceWithInput "enum_nested_mutable.marr" "" $ T.unlines
        [ "enum Inner | MkInner (var n : Int)"
        , "enum Outer | MkOuter (val i : Inner)"
        , ""
        , "funct main () : {Output; Var; Cell} () ="
        , "  imm o = MkOuter (MkInner 1);"
        , "  sayn o"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a nested mutable enum must be refused, but the program printed: "
            ++ take 200 out

    it "copies the arguments of a snapshot of a partially applied constructor" $ do
      r <- runSourceWithInput "ctor_partial_snapshot.marr" "" $ T.unlines
        [ "enum Box | MkBox (val a : #{ val n : Int }) (val b : Int)"
        , ""
        , "funct main () : {Output} () ="
        , "  val r = #{ val n = 0 };"
        , "  val f = MkBox r;"
        , "  sayn f;"
        , "  imm g = f;"
        , "  match (g 2) to"
        , "    | #MkBox a b => sayn a@n"
        ]
      case r of
        Left err -> expectationFailure $ "a snapshot of a partial constructor must work: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["<partial: MkBox>", "0"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)
          out `shouldSatisfy` (not . ("EVENT-VIOLATION" `isInfixOf`))

    it "refuses a snapshot of a constructor with a var field" $ do
      -- Freezing rewrites the code it captures, but a constructor is a native:
      -- applying it allocates a fresh cell, which the frozen type (no `Cell`)
      -- cannot promise.  Such a snapshot is refused rather than silently
      -- handing out storage behind a pure type.
      r <- runSourceWithInput "imm_ctor.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct main () : {Output; Var} () ="
        , "  imm mk = MkBox;"
        , "  sayn (mk 1)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("allocates storage" `isInfixOf`)
        Right out -> expectationFailure $
          "a frozen constructor would allocate storage, but the program printed: "
            ++ take 200 out

    it "refuses a snapshot of a function that builds a var field" $ do
      r <- runSourceWithInput "imm_ctor_lambda.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct main () : {Output; Var} () ="
        , "  imm f = {(n) = MkBox n};"
        , "  sayn (f 1)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("allocates storage" `isInfixOf`)
        Right out -> expectationFailure $
          "a frozen function that builds a var field is not pure, but the program printed: "
            ++ take 200 out

    it "refuses a snapshot of a value built by a constructor with a var field" $ do
      -- The enum's declaration fixes its field as `var`, so no frozen static
      -- type can describe the copy.
      r <- runSourceWithInput "imm_enum_value.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  imm s = MkBox 2;"
        , "  sayn s"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a snapshot of a var-field enum must be refused, but the program printed: "
            ++ take 200 out

    it "refuses a snapshot of a var-field enum reached through a val binding" $ do
      r <- runSourceWithInput "imm_enum_via_val.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  val b = MkBox 3;"
        , "  imm s = b;"
        , "  sayn s"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a snapshot through a val must refuse a var-field enum, but the program printed: "
            ++ take 200 out

    it "snapshots a value of an enum with val fields" $ do
      r <- runSourceWithInput "imm_enum_freezable.marr" "" $ T.unlines
        [ "enum Box | MkBox (val n : Int)"
        , ""
        , "funct get (b Box) : Int ="
        , "  match (b) to"
        , "    | #MkBox n => n"
        , ""
        , "funct main () : {Output} () ="
        , "  imm s = MkBox 2;"
        , "  sayn s;"
        , "  sayn (get s)"
        ]
      case r of
        Left err -> expectationFailure $ "a snapshot of a freezable enum must work: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["MkBox 2", "2"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)
          out `shouldSatisfy` (not . ("EVENT-VIOLATION" `isInfixOf`))

    it "refuses a generic snapshot of an enum whose field hides mutable state" $ do
      -- The polymorphic function only sees its type parameter `a`, so the
      -- checker cannot see the enumeration.  When the snapshot copies the
      -- value, its field is a thunk whose record carries a `var`; the copy
      -- must refuse it as E0020 rather than freeze it into a `val` record.
      r <- runSourceWithInput "enum_generic_snapshot.marr" "" $ T.unlines
        [ "enum Wrap[a] | Wrap (val v : a)"
        , ""
        , "funct hide[a] (x a) : {Output; Var; Read; Rebind; Cell} a ="
        , "  imm y = x;"
        , "  y"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  var x = 1;"
        , "  sayn (hide (Wrap #{ var n = x }))"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a generic snapshot of a mutable-content enum must be refused, but the program printed: "
            ++ take 200 out

    it "refuses a generic snapshot of a nullary case of an unfreezable enum" $ do
      -- The declaration of Box contains a `var` field in another case; the
      -- enum as a whole cannot be frozen, even when the value is Empty.
      r <- runSourceWithInput "enum_generic_nullary.marr" "" $ T.unlines
        [ "enum Box"
        , "  | Empty"
        , "  | MkBox (var n : Int)"
        , ""
        , "funct hide[a] (x a) : {Output; Var; Read; Rebind; Cell} a ="
        , "  imm y = x;"
        , "  y"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  sayn (hide Empty)"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a generic snapshot of a nullary case of an unfreezable enum must be refused, but the program printed: "
            ++ take 200 out

    it "refuses a generic lazy snapshot that parses an enum with mutable state" $ do
      r <- runSourceWithInput "enum_generic_parse.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct grab[a] (s String) : {Error; Var; Cell; Read; Rebind} a ="
        , "  imm x = parse with [a] s;"
        , "  x"
        , ""
        , "funct main () : {Output; Error; Var; Cell; Read; Rebind} () ="
        , "  sayn (grab with [Box] 'MkBox 2')"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a lazy snapshot that parses a mutable-content enum must be refused, but the program printed: "
            ++ take 200 out

    it "refuses a frozen closure that parses an enum with mutable state" $ do
      r <- runSourceWithInput "enum_generic_closure_parse.marr" "" $ T.unlines
        [ "enum Box | MkBox (var n : Int)"
        , ""
        , "funct grabber[a] (s String) : {Error; Var; Cell; Read; Rebind} () -> {Error} a ="
        , "  imm f = {() = parse with [a] s};"
        , "  f"
        , ""
        , "funct main () : {Output; Error; Var; Cell; Read; Rebind} () ="
        , "  val f = grabber with [Box] 'MkBox 2';"
        , "  sayn (f ())"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("mutable state" `isInfixOf`)
        Right out -> expectationFailure $
          "a frozen closure that parses a mutable-content enum must be refused, but the program printed: "
            ++ take 200 out

  describe "annotations on expressions" $ do
    it "lets an annotation refine an aggregate the checker could not pin down" $ do
      -- `[]` on its own has element type `Nothing`; the annotation says which
      -- array the reader means, and `head` then has something to return.
      r <- runSourceWithInput "annot_empty_array.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val xs = [] : [Int];"
        , "  sayn xs;"
        , "  sayn (1 : Int, 2)"
        ]
      case r of
        Left err -> expectationFailure $ "the annotation must refine the type: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["[]", "(1, 2)"]

    it "rejects an annotation that the expression cannot have" $ do
      r <- runSourceWithInput "annot_mismatch.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn (1 : Boolean)"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0003" `isInfixOf`)
          err `shouldSatisfy` ("1 : Boolean" `isInfixOf`)
        Right _ -> expectationFailure "the checker must reject `1 : Boolean`"

    it "rejects an annotation that hides the latent effects of a function" $ do
      r <- runSourceWithInput "annot_pure_arrow.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn ({(x) = sayn x} : Int -> {} ())"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Output" `isInfixOf`)
        Right _ -> expectationFailure
          "the body prints, so a pure arrow row must be rejected"

    it "annotates the whole application, not its argument" $ do
      -- `inc 1 : Int` is `(inc 1) : Int`.  A weaker precedence would make the
      -- annotation apply to `1` in some positions and to the call in others.
      r <- runSourceWithInput "annot_application.marr" "" $ T.unlines
        [ "funct inc (x Int) : Int = + x 1"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (inc 1 : Int);"
        , "  sayn (let y = 5 in y : Int);"
        , "  sayn ((1, 2) : (Int, Int))"
        ]
      case r of
        Left err -> expectationFailure $ "the annotation must parse and run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["2", "5", "(1, 2)"]

    it "does not disturb the colon of a lambda head" $ do
      r <- runSourceWithInput "annot_lambda_head.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val f = {(x) : Int = + x 1};"
        , "  sayn (f 2);"
        -- An annotation covers the whole expression, so a function that is
        -- annotated has to be bound before it can be applied: there is no
        -- `((f : T) 4)` shape, and `f : T 4` would annotate `f 4`.
        , "  val g = {(x : Int) = x} : Int -> Int;"
        , "  sayn (g 4)"
        ]
      case r of
        Left err -> expectationFailure $ "a lambda head still parses as a head: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3", "4"]

  describe "the `parse` native" $ do
    it "reads the scalar types out of text" $ do
      r <- runSourceWithInput "parse_scalars.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (parse with [Int] '42');"
        , "  sayn (parse with [Float] '3.5');"
        , "  sayn (parse with [Boolean] 'true');"
        , "  sayn (parse with [String] 'hello')"
        ]
      case r of
        Left err -> expectationFailure $ "the program must run: " ++ err
        Right out -> filter (not . isReport) (lines out)
          `shouldBe` ["42", "3.5", "true", "hello"]

    it "reads arrays, pairs and records" $ do
      -- The aggregate spelling is the value literal's own: a string inside an
      -- aggregate is quoted, because the text gives no other way to tell it
      -- from a constructor.
      r <- runSourceWithInput "parse_aggregates.marr" "" $ T.unlines
        [ "type Point = #{val x : Int; val y : Int}"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  sayn (parse with [[Int]] '[1, 2, 3]');"
        , "  sayn (parse with [(Int, String)] '(1, \"one\")');"
        , "  sayn (parse with [Point] '#{x = 1; y = 2}')"
        ]
      case r of
        Left err -> expectationFailure $ "the program must run: " ++ err
        Right out -> filter (not . isReport) (lines out)
          `shouldBe` ["[1, 2, 3]", "(1, one)", "#{val x = 1; val y = 2}"]

    it "reads enum constructors, with and without fields" $ do
      r <- runSourceWithInput "parse_enum.marr" "" $ T.unlines
        [ "enum Opt[a] | Some (val v : a) | None"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  sayn (parse with [Opt#[Int]] 'Some 5');"
        , "  sayn (parse with [Opt#[Int]] 'None')"
        ]
      case r of
        Left err -> expectationFailure $ "the program must run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["Some 5", "None"]

    it "rejects the old `#[...]` spelling after `with`" $ do
      r <- runSourceWithInput "parse_sharp.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (parse with #[Int] '7')"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0013" `isInfixOf`)
        Right _ -> expectationFailure "`with` must spell its type arguments as `[...]`"

    it "rejects text that is not a value of the requested type" $ do
      r <- runSourceWithInput "parse_bad_text.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (parse with [Int] 'nope')"
        ]
      case r of
        Left err ->
          err `shouldSatisfy` ("`parse`: the text is not a value of type Int" `isInfixOf`)
        Right _ -> expectationFailure "the text is not an Int, so `parse` must fail"

    it "checks the record fields against the type" $ do
      r <- runSourceWithInput "parse_record_fields.marr" "" $ T.unlines
        [ "type Point = #{val x : Int; val y : Int}"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  sayn (parse with [Point] '#{x = 1}')"
        ]
      case r of
        Left err ->
          err `shouldSatisfy` ("the record fields do not match the type" `isInfixOf`)
        Right _ -> expectationFailure "a missing field must be reported"

    it "needs a type argument at the call site" $ do
      r <- runSourceWithInput "parse_no_with.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (parse '42')"
        ]
      case r of
        Left err ->
          err `shouldSatisfy` ("`parse` needs a type argument" `isInfixOf`)
        Right _ -> expectationFailure "a use without `with` must be rejected"

    it "rejects a function type before running" $ do
      r <- runSourceWithInput "parse_function.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (parse with [Int -> Int] 'x')"
        ]
      case r of
        Left err ->
          err `shouldSatisfy` ("cannot build a value of a function type" `isInfixOf`)
        Right _ -> expectationFailure "a function has no literal spelling"

    it "passes a type argument that only the caller knows" $ do
      -- A function whose body builds a value from its own type parameter is
      -- type-directed: `with` hands the representation to the callee, so the
      -- caller's `Int` is what the body parses.
      r <- runSourceWithInput "parse_var.marr" "" $ T.unlines
        [ "funct read[a] (s String) : {Error} a ="
        , "  parse with [a] s"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  sayn (read with [Int] '42')"
        ]
      case r of
        Left err -> expectationFailure ("the call should parse as Int: " <> err)
        Right out -> out `shouldSatisfy` ("42" `isInfixOf`)

    it "shares an implicit type variable between the occurrences in one signature" $ do
      -- Without `[T]`, the parameter's `` `T `` and the result's `` `T `` are
      -- still one variable.  Returning the outer `m` in the `Full` branch then
      -- asks for `T = Box[T]`, a recursive type, so the declaration must be
      -- rejected exactly as the `[T]` version is.
      r <- runSourceWithInput "implicit_recursive.marr" "" $ T.unlines
        [ "enum Box[a] | Empty | Full (val v : a)"
        , ""
        , "funct flatten (m Box#[Box#[`T]]) : Box#[`T] ="
        , "  match (m) to"
        , "    | #Empty => Empty"
        , "    | #Full m. => m"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (flatten (Full (Full 5)))"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0004" `isInfixOf`)
        Right out -> expectationFailure $
          "the return type is recursive, not flat; got output: " ++ take 300 out

    it "accepts the same flatten when the field is returned" $ do
      r <- runSourceWithInput "implicit_flatten.marr" "" $ T.unlines
        [ "enum Box[a] | Empty | Full (val v : a)"
        , ""
        , "funct flatten (m Box#[Box#[`T]]) : Box#[`T] ="
        , "  match (m) to"
        , "    | #Empty => Empty"
        , "    | #Full m => m"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (flatten (Full (Full 5)))"
        ]
      case r of
        Left err -> expectationFailure $ "flatten must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["Full 5"]

  describe "scoping and recursion of bindings" $ do
    it "lets an inner `let` shadow an outer one" $ do
      r <- runSourceWithInput "let_shadow.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  let a = 5 in"
        , "  let a = 3 in"
        , "    sayn a"
        ]
      case r of
        Left err -> expectationFailure $
          "an inner `let` must open a scope of its own: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3"]

    it "does not leak a `let` name past `in`" $ do
      r <- runSourceWithInput "let_no_leak.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  let b = 2 in sayn b;"
        , "  sayn b"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("not in scope" `isInfixOf`)
        Right _ -> expectationFailure
          "a `let` binding must not be visible after its body"

    it "lets a `val rec` name see itself" $ do
      r <- runSourceWithInput "recursive_val.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val rec fact : Int -> Int ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) };"
        , "  sayn (fact 5)"
        ]
      case r of
        Left err -> expectationFailure $
          "a `val rec` must be recursive: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["120"]

    it "lets a `let rec` name see itself" $ do
      r <- runSourceWithInput "recursive_let.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  let rec fact : Int -> Int ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) } in"
        , "    sayn (fact 6)"
        ]
      case r of
        Left err -> expectationFailure $
          "a `let rec` must be recursive: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["720"]

    it "allows a recursive `val rec` without a type annotation" $ do
      r <- runSourceWithInput "recursive_val_untyped.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val rec fact ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) };"
        , "  sayn (fact 5)"
        ]
      case r of
        Left err -> expectationFailure $
          "a recursive `val rec` without an annotation must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["120"]

    it "allows a recursive `let rec` without a type annotation" $ do
      r <- runSourceWithInput "recursive_let_untyped.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  let rec fact ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) } in"
        , "    sayn (fact 6)"
        ]
      case r of
        Left err -> expectationFailure $
          "a recursive `let rec` without an annotation must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["720"]

    it "rejects a self-mention in an unannotated `val` without `rec`" $ do
      r <- runSourceWithInput "recursive_val_no_rec.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val fact ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) };"
        , "  sayn (fact 5)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0007" `isInfixOf`)
        Right _ -> expectationFailure
          "an unannotated `val` without `rec` must not be recursive"

    it "reports the migration diagnostic for an annotated self-mention without `rec`" $ do
      r <- runSourceWithInput "recursive_val_migration.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val fact : Int -> Int ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) };"
        , "  sayn (fact 5)"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("add `rec`" `isInfixOf`)
          err `shouldSatisfy` ("write `val rec fact : T = ...`" `isInfixOf`)
        Right _ -> expectationFailure
          "an annotated self-mention without `rec` must ask for `rec`"

    it "reports the migration diagnostic for an annotated `let` self-mention without `rec`" $ do
      r <- runSourceWithInput "recursive_let_migration.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  let fact : Int -> Int ="
        , "    { (n Int) = if == n 0 then 1 else * n (fact (- n 1)) } in"
        , "    sayn (fact 6)"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("add `rec`" `isInfixOf`)
          err `shouldSatisfy` ("write `let rec fact : T = ... in ...`" `isInfixOf`)
        Right _ -> expectationFailure
          "an annotated `let` self-mention without `rec` must ask for `rec`"

    it "keeps `let rec` without a self-mention an alias" $ do
      r <- runSourceWithInput "rec_alias.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val y = 1;"
        , "  let rec x = y in sayn (=== x y)"
        ]
      case r of
        Left err -> expectationFailure $
          "`let rec` without a self-mention must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["true"]

    it "rejects `var rec` and `imm rec`" $ do
      let program m = T.unlines
            [ "funct main () : {Output} () ="
            , "  " <> T.pack m <> " rec x = 1;"
            , "  sayn x"
            ]
      forM_ ["var", "imm"] $ \q -> do
        r <- runSourceWithInput ("rec_" <> q <> ".marr") "" $ program q
        case r of
          Left err -> err `shouldSatisfy` ("`rec` can only be used with `val`" `isInfixOf`)
          Right _ -> expectationFailure
            ("`" <> q <> " rec` must be rejected")

    it "charges the declared row of a recursive `val`" $ do
      r <- runSourceWithInput "recursive_val_row.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val rec loop : Int -> {} Int ="
        , "    { (n Int) = if == n 0 then 0 else (sayn n; loop (- n 1)) };"
        , "  sayn (loop 3)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Output" `isInfixOf`)
        Right _ -> expectationFailure
          "a recursive call must pay the row the annotation declares"

  describe "signed numeric literals" $ do
    it "lexes a sign attached to the number as part of the literal" $ do
      r <- runSourceWithInput "negative_literals.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn (-1);"
        , "  sayn (-3.5);"
        , "  sayn (-0x10)"
        ]
      case r of
        Left err -> expectationFailure $
          "negative literals must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["-1", "-3.5", "-16"]

    it "keeps `- 1` as a partial application of the operator" $ do
      r <- runSourceWithInput "minus_partial.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn ((- 1) 3)"
        ]
      case r of
        Left err -> expectationFailure $
          "`- 1` must remain partial application: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["-2"]

  describe "C scalar types and FFI conversions" $ do
    it "converts integer scalars at their range boundaries" $ do
      r <- runSourceWithInput "c_scalar_int_bounds.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (int_of_cint8 (cint8_of_int (-128)));"
        , "  sayn (int_of_cint8 (cint8_of_int 127));"
        , "  sayn (int_of_cint16 (cint16_of_int (-32768)));"
        , "  sayn (int_of_cint32 (cint32_of_int 2147483647));"
        , "  sayn (int_of_cuint8 (cuint8_of_int 255));"
        , "  sayn (int_of_csize (csize_of_int 18446744073709551615))"
        ]
      case r of
        Left err -> expectationFailure $ "C scalar integer conversions must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "-128", "127", "-32768", "2147483647", "255"
          , "18446744073709551615"
          ]

    it "reports an out-of-range C scalar through `Error`" $ do
      r <- runSourceWithInput "c_scalar_int_range.marr" "" $ T.unlines
        [ "funct attempt (x Int) : {Output} Int ="
        , "  under Error to"
        , "    (int_of_cint8 (cint8_of_int x))"
        , "  handle"
        , "  | error e => sayn e; -1"
        , "  | then v => v"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (attempt 127);"
        , "  sayn (attempt 128);"
        , "  sayn (attempt (-129))"
        ]
      case r of
        Left err -> expectationFailure $ "range errors must be catchable: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "127"
          , "`cint8_of_int`: 128 is out of range for CInt8"
          , "-1"
          , "`cint8_of_int`: -129 is out of range for CInt8"
          , "-1"
          ]

    it "converts floating scalars and keeps the IEEE specials" $ do
      r <- runSourceWithInput "c_scalar_float.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (float_of_cdouble (cdouble_of_float 3.5));"
        , "  sayn (float_of_cfloat (cfloat_of_float 0.1));"
        , "  sayn (float_of_cdouble (cdouble_of_float (0.0 `/.` 0.0)));"
        , "  sayn (float_of_cdouble (cdouble_of_float (1.0 `/.` 0.0)));"
        , "  sayn (float_of_cdouble (cdouble_of_float ((neg. 1.0) `/.` 0.0)));"
        , "  sayn (float_of_cfloat (cfloat_of_float (0.0 `/.` 0.0)))"
        ]
      case r of
        Left err -> expectationFailure $ "C scalar float conversions must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "3.5", "0.10000000149011612", "NaN", "Infinity", "-Infinity", "NaN" ]

    it "elaborates C scalars in records and generic type arguments" $ do
      r <- runSourceWithInput "c_scalar_generic.marr" "" $ T.unlines
        [ "type Raw = #{val tag CInt32; val name String}"
        , ""
        , "funct make_raw (tag CInt32) (name String) : Raw ="
        , "  #{val tag = tag; val name = name}"
        , ""
        , "funct tag_of (r Raw) : CInt32 = r@tag"
        , ""
        , "funct keep [T] (x T) : T = x"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  val raw = make_raw (cint32_of_int (-7)) 'x';"
        , "  sayn (int_of_cint32 (tag_of raw));"
        , "  sayn (int_of_cint32 (keep with [CInt32] raw@tag));"
        , "  sayn raw@name"
        ]
      case r of
        Left err -> expectationFailure $ "C scalar types must elaborate: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["-7", "-7", "x"]

    it "types a generic effect parametrised by a C scalar" $ do
      r <- runSourceWithInput "c_scalar_effect.marr" "" $ T.unlines
        [ "effect Ask[T]"
        , "  ask : CInt32 -> `T"
        , "end"
        , ""
        , "funct read_ask (c CInt32) : {Ask#[CInt32]} CInt32 = ask c"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  val nine = cint32_of_int 9;"
        , "  sayn (int_of_cint32 (under Ask#[CInt32] to read_ask nine"
        , "  handle"
        , "  | ask c => resume c))"
        ]
      case r of
        Left err -> expectationFailure $ "a C scalar effect parameter must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["9"]

  describe "pending rows of local bindings" $ do
    it "gives a closure over a local alias of a var the Read effect" $ do
      r <- runSourceWithInput "alias_closure.marr" "" $ T.unlines
        [ "funct make () : {Var; Read; Cell} () -> {Read} Int ="
        , "  var x = 5;"
        , "  val y = x;"
        , "  {y}"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  sayn (make () ())"
        ]
      case r of
        Left err -> expectationFailure $
          "the closure reads x through y, so its row must contain Read: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["5"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)

    it "rejects a closure annotation that hides the Read of an alias" $ do
      r <- runSourceWithInput "alias_hidden.marr" "" $ T.unlines
        [ "funct make () : {Var; Read; Cell} () -> {} Int ="
        , "  var x = 5;"
        , "  val y = x;"
        , "  {y}"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "the closure reads x through y, so a pure arrow row must be rejected"

  describe "pending rows of parameters" $ do
    it "does not make a parameter of a pure lambda state-bearing" $ do
      r <- runSourceWithInput "param_pure.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val add = {(n) = + n 1};"
        , "  sayn (add 2)"
        ]
      case r of
        Left err -> expectationFailure $
          "`+ n 1` reads nothing, so the lambda needs no Read: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3"]

    it "accepts a state-bearing variable as an argument to a pure function" $ do
      -- The paper's own `line unit q`: the argument row is charged at the call
      -- site, so a pure identity of parameters may receive a `var` value.
      r <- runSourceWithInput "param_var_arg.marr" "" $ T.unlines
        [ "funct twice (unit Int) (qty Int) : Int = + unit qty"
        , ""
        , "funct main () : {Output; Var; Rebind; Read} () ="
        , "  var unit = 10;"
        , "  sayn (twice unit 3);"
        , "  unit := + unit 5;"
        , "  sayn (twice unit 3)"
        ]
      case r of
        Left err -> expectationFailure $
          "passing a var value to a pure function must be allowed: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["13", "18"]

    it "charges the row of a reading thunk to a pure parameter (T-App)" $ do
      r <- runSourceWithInput "param_pure_reject.marr" "" $ T.unlines
        [ "funct force_it (f () -> Int) : Int = f ()"
        , ""
        , "funct main () : {Output; Var; Read} () ="
        , "  var u = 1;"
        , "  sayn (force_it {+ u 1})"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "the thunk reads u, so a pure parameter row must be rejected"

    it "accepts the same thunk when the parameter is row-polymorphic" $ do
      r <- runSourceWithInput "param_row_poly.marr" "" $ T.unlines
        [ "funct force_it (f () -> `R Int) : `R Int = f ()"
        , ""
        , "funct main () : {Output; Var; Read} () ="
        , "  var u = 1;"
        , "  sayn (force_it {+ u 1})"
        ]
      case r of
        Left err -> expectationFailure $
          "a row-polymorphic parameter must accept a reading thunk: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["2"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)

    it "keeps the declared row on every arrow of a curried function" $ do
      -- A partial application is still a delayed computation that costs the
      -- whole row, so `val f = two 1` may not hide the Output.
      r <- runSourceWithInput "param_partial_row.marr" "" $ T.unlines
        [ "funct two (u Int) (q Int) : {Output} Int = sayn u; q"
        , ""
        , "funct main () : {Output} () ="
        , "  val f = two 1;"
        , "  sayn (f 2)"
        ]
      case r of
        Left err -> expectationFailure $ "the row must reach main: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1", "2"]

    it "rejects the same program when main drops the Output" $ do
      r <- runSourceWithInput "param_partial_reject.marr" "" $ T.unlines
        [ "funct two (u Int) (q Int) : {Output} Int = sayn u; q"
        , ""
        , "funct main () : {} () ="
        , "  val f = two 1;"
        , "  f 2;"
        , "  ()"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Output" `isInfixOf`)
        Right _ -> expectationFailure
          "f 2 outputs, so a closed empty row must be rejected"

    it "keeps the row of a curried native on its final arrow" $ do
      -- `/`, `%` and `set_env` are curried.  A partial application is pure
      -- until the missing argument is supplied, so binding it needs no row.
      r <- runSourceWithInput "native_partial_pure.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val q = / 10;"
        , "  val r = % 10;"
        , "  val setter = set_env 'X';"
        , "  sayn 'ok'"
        ]
      case r of
        Left err -> expectationFailure $
          "a partial native application has no effect before it is called: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["ok"]

    it "charges the row of a saturated native call" $ do
      r <- runSourceWithInput "native_saturated_row.marr" "" $ T.unlines
        [ "funct main () : {} () ="
        , "  val q = / 10 2;"
        , "  ()"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Error" `isInfixOf`)
        Right _ -> expectationFailure
          "`/` performs Error, so a pure main must be rejected"

    it "charges Env for a saturated set_env call" $ do
      r <- runSourceWithInput "native_env_row.marr" "" $ T.unlines
        [ "funct main () : {} () ="
        , "  set_env 'X' 'Y';"
        , "  ()"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Env" `isInfixOf`)
        Right _ -> expectationFailure
          "set_env performs Env, so a pure main must be rejected"

    it "places the row of flip and uncurry on their final arrows" $ do
      let header =
            [ "funct f (a Int) (b Int) : {Output} Int = sayn a; sayn b; + a b"
            , ""
            ]
      r <- runSourceWithInput "flip_uncurry_row.marr" "" $ T.unlines $ header ++
        [ "funct main () : {Output} () ="
        , "  sayn ((flip f 1) 2);"
        , "  sayn (uncurry f (1, 2))"
        ]
      case r of
        Left err -> expectationFailure $ "flip and uncurry must accept f: " ++ err
        Right out ->
          filter (not . isReport) (lines out) `shouldBe` ["2", "1", "3", "1", "2", "3"]
      pureFlip <- runSourceWithInput "flip_row_reject.marr" "" $ T.unlines $ header ++
        [ "funct main () : {} Int = (flip f 1) 2" ]
      case pureFlip of
        Left err -> err `shouldSatisfy` ("Output" `isInfixOf`)
        Right _ -> expectationFailure
          "flip of an effectful function performs Output and must be rejected"
      pureUncurry <- runSourceWithInput "uncurry_row_reject.marr" "" $ T.unlines $ header ++
        [ "funct main () : {} Int = uncurry f (1, 2)" ]
      case pureUncurry of
        Left err -> err `shouldSatisfy` ("Output" `isInfixOf`)
        Right _ -> expectationFailure
          "uncurry of an effectful function performs Output and must be rejected"

  describe "pending rows of let names" $ do
    it "charges the row of the right-hand side at a use of a let name" $ do
      -- A `let` name is an alias of the address the right-hand side computes,
      -- so forcing it costs that row, just as forcing a `val` does.  Without
      -- this a closure over `y` was typed as pure and still read the `var`.
      r <- runSourceWithInput "let_alias_reject.marr" "" $ T.unlines
        [ "funct make () : {Var} () -> {} Int ="
        , "  var x = 5;"
        , "  let y = x in"
        , "    {y}"
        , ""
        , "funct main () : {Output} () ="
        , "  val f = make ();"
        , "  sayn (f ())"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "the closure reads x through the alias, so a pure row is wrong"

    it "accepts the same program once the arrow names Read" $ do
      -- `Cell` as well: the closure that escapes reads `x` through the alias,
      -- so the state of `x` does leave the block inside it.
      r <- runSourceWithInput "let_alias_accept.marr" "" $ T.unlines
        [ "funct make () : {Var; Read; Cell} () -> {Read} Int ="
        , "  var x = 5;"
        , "  let y = x in"
        , "    {y}"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  val f = make ();"
        , "  sayn (f ())"
        ]
      case r of
        Left err -> expectationFailure $
          "a row that names Read must license the alias: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["5"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)

    it "keeps the row of a pair pattern from being empty" $ do
      -- The pattern's type is unified with the right-hand side, so an empty
      -- annotation on a pair would drag the row down to `{}`.
      r <- runSourceWithInput "let_pair_row.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read} () ="
        , "  var x = 3;"
        , "  let (a, b) = (x, 1) in"
        , "    sayn (+ a b)"
        ]
      case r of
        Left err -> expectationFailure $
          "a pair pattern over a reading component needs Read, not rejection: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["4"]

    it "destructures a pair that the right-hand side does not spell out" $ do
      -- The interpreter has to force the right-hand side before matching:
      -- `let (a, b) = p` used to fail with "expects a pair, but the value is
      -- an unevaluated expression" whenever `p` was a thunk.
      r <- runSourceWithInput "let_pair_thunk.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val p = (1, 2);"
        , "  let (a, b) = p in"
        , "    sayn (+ a b)"
        ]
      case r of
        Left err -> expectationFailure $
          "a pair pattern must force its right-hand side: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3"]

    it "destructures nested components of a pair" $ do
      -- A component of a pair is a cell of its own; a nested pattern has to
      -- force it before matching, or the interpreter reports that it expects
      -- a pair but sees an unevaluated expression.
      r <- runSourceWithInput "let_pair_nested.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val p = (1, (2, 3));"
        , "  let (a, (b, c)) = p in"
        , "    sayn (+ a (+ b c))"
        ]
      case r of
        Left err -> expectationFailure $
          "a nested component has to be forced: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["6"]

    it "does not force a component that the pattern does not inspect" $ do
      -- Only a destructuring pattern needs the value.  A name pattern keeps
      -- the cell, so a component that would diverge stays unevaluated.
      r <- runSourceWithInput "let_pair_lazy_component.marr" "" $ T.unlines
        [ "funct spin (n Int) : Int = spin n"
        , "funct main () : {Output} () ="
        , "  let (a, b) = (spin 1, 2) in"
        , "    sayn b"
        ]
      case r of
        Left err -> expectationFailure $
          "a name pattern must not force its component: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["2"]

    it "destructures a record that the right-hand side does not spell out" $ do
      r <- runSourceWithInput "let_record_thunk.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read; Cell} () ="
        , "  var x = 7;"
        , "  val r = #{ var f = x };"
        , "  let #{ var f } = r in"
        , "    sayn f"
        ]
      case r of
        Left err -> expectationFailure $
          "a record pattern must force its right-hand side: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["7"]

    it "destructures a nested record field" $ do
      r <- runSourceWithInput "let_record_nested.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val r = #{ val b = #{ val c = 2 } };"
        , "  let #{ val b } = r in"
        , "    sayn b@c"
        ]
      case r of
        Left err -> expectationFailure $
          "a nested record field has to be forced: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["2"]

    it "matches partial, exact, nested and aliased record patterns in match" $ do
      r <- runSourceWithInput "match_record_basic.marr" "" $ T.unlines
        [ "type Inner = #{ val a : Int; val b : String }"
        , "type Outer = #{ val inner : Inner; val flag : Boolean }"
        , ""
        , "funct describe (o Outer) : String ="
        , "  match o to"
        , "  | #{inner = #{a = n; b = s; ...}; flag = true; ...} => s"
        , "  | _ => 'off'"
        , ""
        , "funct main () : {Output} () ="
        , "  val p = #{ val x = 2; val y = 3 };"
        , "  sayn (match p to | #{x = n; ...} => n);"
        , "  sayn (match p to | #{x; y} => + x y);"
        , "  sayn (match p to | #{y = 0; ...} => 1 | #{x = n; ...} => n);"
        , "  sayn (match p to | #{x = n; y = m} as whole => + n whole@x);"
        , "  val o = #{ val inner = #{ val a = 7; val b = 'deep' }; val flag = true };"
        , "  sayn (describe o);"
        , "  sayn (describe #{ val inner = #{ val a = 1; val b = 'no' }; val flag = false });"
        , "  ()"
        ]
      case r of
        Left err -> expectationFailure $ "a record pattern failed to match: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["2", "5", "2", "4", "deep", "off"]

    it "rejects an exact record pattern with a missing or extra field" $ do
      missing <- runSourceWithInput "match_record_missing.marr" "" $ T.unlines
        [ "type P = #{ val x : Int; val y : Int }"
        , "funct bad (p P) : Int ="
        , "  match p to | #{x} => x"
        ]
      case missing of
        Left err -> err `shouldSatisfy` ("omits the field `y`" `isInfixOf`)
        Right _ -> expectationFailure "an exact record pattern missing a field was accepted"
      extra <- runSourceWithInput "match_record_extra.marr" "" $ T.unlines
        [ "type P = #{ val x : Int; val y : Int }"
        , "funct bad (p P) : Int ="
        , "  match p to | #{x; z; ...} => x"
        ]
      case extra of
        Left err -> err `shouldSatisfy` ("this record has no field `z`" `isInfixOf`)
        Right _ -> expectationFailure "a record pattern naming an unknown field was accepted"

    it "rejects duplicate record-pattern binders with E0009" $ do
      duplicate <- runSourceWithInput "match_record_duplicate.marr" "" $ T.unlines
        [ "type P = #{ val x : Int; val y : Int }"
        , "funct bad (p P) : Int ="
        , "  match p to | #{x; y = x; ...} => x"
        ]
      case duplicate of
        Left err -> do
          err `shouldSatisfy` ("E0009" `isInfixOf`)
          err `shouldSatisfy` ("`x` is already bound in this scope" `isInfixOf`)
        Right _ -> expectationFailure "a record pattern binding x twice was accepted"
      sameField <- runSourceWithInput "match_record_same_field.marr" "" $ T.unlines
        [ "type P = #{ val x : Int; val y : Int }"
        , "funct bad (p P) : Int ="
        , "  match p to | #{x; x; ...} => x"
        ]
      case sameField of
        Left err -> err `shouldSatisfy` ("E0009" `isInfixOf`)
        Right _ -> expectationFailure "a record pattern naming a field twice was accepted"

    it "rejects a non-exhaustive refutable record pattern with the catch-all hint" $ do
      r <- runSourceWithInput "match_record_exhaustive.marr" "" $ T.unlines
        [ "type P = #{ val x : Int; val y : Int }"
        , "funct bad (p P) : Int ="
        , "  match p to | #{x = 1; ...} => 1"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0021" `isInfixOf`)
          err `shouldSatisfy` ("add a wildcard `_` clause" `isInfixOf`)
        Right _ -> expectationFailure "a refutable record pattern was taken as exhaustive"

    it "matches a record var field as a mutable alias and charges Read" $ do
      r <- runSourceWithInput "match_record_var.marr" "" $ T.unlines
        [ "type P = #{ var x : Int; val y : Int }"
        , "type Q = #{ var pair : (Int, Int) }"
        , ""
        , "funct touch (p P) : {Read} Int ="
        , "  match p to | #{x; ...} => x"
        , ""
        , "funct bump (p P) : {Read; Rebind} Int ="
        , "  match p to | #{x; ...} => (x := + x 1; x)"
        , ""
        , "funct noRead (p P) : Int ="
        , "  match p to | #{x = _; ...} => 0"
        , ""
        , "funct swap (q Q) : {Read; Rebind} Int ="
        , "  match q to"
        , "  | #{pair = ((a, b) as whole); ...} =>"
        , "      whole := (b, a);"
        , "      a"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  var p = #{var x = 1; val y = 2};"
        , "  sayn (touch p);"
        , "  sayn (bump p);"
        , "  sayn (touch p);"
        , "  sayn (noRead p);"
        , "  sayn (match p to | #{x; ...} => (sayn x; x := * x 10; sayn x; ()));"
        , "  sayn (touch p);"
        , "  var q = #{var pair = (1, 2)};"
        , "  sayn (swap q);"
        , "  sayn (q@pair);"
        , "  ()"
        ]
      case r of
        Left err -> expectationFailure $ "a record var field pattern failed: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["1", "2", "2", "0", "2", "20", "()", "20", "1", "(2, 1)"]

    it "does not leak the alias row out of the let body" $ do
      -- `let y = x in y` reads the var inside the block and returns an Int, so
      -- the block is `{Var; Read}` — no Cell, because nothing holding state
      -- leaves it.
      r <- runSourceWithInput "let_row_scope.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read} () ="
        , "  var x = 5;"
        , "  let y = x in"
        , "    sayn y"
        ]
      case r of
        Left err -> expectationFailure $
          "the row of the alias belongs to the let body: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["5"]

    it "freezes a closure that reads through a let alias" $ do
      -- `imm` has to freeze the row of the let body, or the snapshot would keep
      -- reading the live cell.  `a` sees the new value, `b` keeps the old one.
      r <- runSourceWithInput "let_alias_imm.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read; Cell; Rebind} () ="
        , "  var x = 5;"
        , "  val a = {let y = x in y};"
        , "  imm b = {let y = x in y};"
        , "  x := 42;"
        , "  sayn (a ());"
        , "  sayn (b ())"
        ]
      case r of
        Left err -> expectationFailure $
          "a snapshot of a reading closure must type-check: " ++ err
        Right out -> do
          filter (not . isReport) (lines out) `shouldBe` ["42", "5"]
          out `shouldSatisfy` ("EVENTS: licensed" `isInfixOf`)

  describe "pending rows of aggregates" $ do
    it "rejects an array whose components read state when the row is empty" $ do
      r <- runSourceWithInput "array_row_empty.marr" "" $ T.unlines
        [ "funct make () : [Int] ="
        , "  var x = 5;"
        , "  [x]"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "`[Int]` means `[Int]@{}`, so an element that reads a var must be rejected"

    it "accepts the same array once the row is written" $ do
      r <- runSourceWithInput "array_row_read.marr" "" $ T.unlines
        [ "funct make () : {Var; Read; Cell} [Int]@{Read} ="
        , "  var x = 5;"
        , "  [x]"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $
          "the pending row `@{Read}` must license the element that reads x: " ++ err
        Right _ -> pure ()

    it "accepts a wider row than the components need" $ do
      -- T-Pair and T-Rec let the annotation be any upper bound, not the
      -- smallest one: an array of literals may still be annotated `@{Read}`.
      r <- runSourceWithInput "array_row_wide.marr" "" $ T.unlines
        [ "funct make () : {Read} [Int]@{Read} ="
        , "  [1]"
        , ""
        , "funct main () : {Output; Read} () ="
        , "  val xs = make ();"
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $
          "an annotation is an upper bound, so a smaller component row fits: " ++ err
        Right _ -> pure ()

    it "reads a pair annotation the same way" $ do
      r <- runSourceWithInput "pair_row_read.marr" "" $ T.unlines
        [ "funct make () : {Var; Read; Cell} (Int, Int)@{Read} ="
        , "  var x = 5;"
        , "  (x, 1)"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $
          "a pair annotation must parse and license the component: " ++ err
        Right _ -> pure ()

    it "charges the pending row of a record at a field access" $ do
      -- T-Prop: reading a field costs the record's pending row.  The field is
      -- `val`, so the record is `#{val f : Int}@{Read}` and `r@f` costs Read.
      r <- runSourceWithInput "record_row_prop.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read; Cell} () ="
        , "  var x = 5;"
        , "  val r = #{ val f = x };"
        , "  sayn (r@f)"
        ]
      case r of
        Left err -> expectationFailure $
          "the field holds a thunk that reads x, so the access costs Read: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["5"]

    it "rejects the same field access when the row omits Read" $ do
      r <- runSourceWithInput "record_row_reject.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Cell} () ="
        , "  var x = 5;"
        , "  val r = #{ val f = x };"
        , "  sayn (r@f)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "the pending row of the record contains Read, which main does not declare"

    it "lets a row variable be written on an aggregate" $ do
      r <- runSourceWithInput "array_row_var.marr" "" $ T.unlines
        [ "funct copy (xs [Int]@`R) : [Int]@`R = xs"
        , ""
        , "funct main () : {Output} () ="
        , "  val xs = copy [1];"
        , "  sayn 0"
        ]
      case r of
        Left err -> expectationFailure $
          "a row variable on an aggregate must parse and unify: " ++ err
        Right _ -> pure ()

    it "prints the pending row only when it is not empty" $ do
      emptyRow <- runSourceWithInput "array_row_print_empty.marr" "" $ T.unlines
        [ "funct f () : [Int] = 5"
        ]
      readRow <- runSourceWithInput "array_row_print_read.marr" "" $ T.unlines
        [ "funct f () : [Int]@{Read} = 5"
        ]
      case emptyRow of
        Left err -> do
          err `shouldSatisfy` ("[Int]" `isInfixOf`)
          err `shouldSatisfy` (not . ("@{}" `isInfixOf`))
        Right _ -> expectationFailure "the annotation mismatch must be reported"
      case readRow of
        Left err -> err `shouldSatisfy` ("@{Read}" `isInfixOf`)
        Right _ -> expectationFailure "the annotation mismatch must be reported"

  describe "printing values" $ do
    it "prints array elements, not their addresses" $ do
      -- `stringify` used `pretty` on the element addresses, so `sayn [1, 2]`
      -- printed `[#00000019, #0000001a]`.
      r <- runSourceWithInput "print_array.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn [1, 2];"
        , "  sayn [['a'], ['b', 'c']];"
        , "  sayn [(1, 2), (3, 4)];"
        , "  sayn #{ val xs = [1] }"
        ]
      case r of
        Left err -> expectationFailure $ "printing an array must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["[1, 2]", "[[a], [b, c]]", "[(1, 2), (3, 4)]", "#{val xs = [1]}"]

    it "reads an exponent-only decimal and the string escapes" $ do
      -- `1e3` is a float, not `1` applied to `e3`; a string may spell a
      -- newline and a tab.
      r <- runSourceWithInput "print_literals.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn (to_int 1e3);"
        , "  sayn (length 'a\\nb');"
        , "  sayn (length 'a\\tb')"
        ]
      case r of
        Left err -> expectationFailure $ "the literals must parse and run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1000", "3", "3"]

    it "prints a function by its name, not by its address" $ do
      -- A function used to print as `!closure[&00000000]!`: every function was
      -- the same unreadable word, and a reader could not tell `add1` from `+`.
      r <- runSourceWithInput "print_function.marr" "" $ T.unlines
        [ "funct add1 (x Int) : Int = + x 1"
        , "funct twice (x Int) : Int = add1 (add1 x)"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn add1;"
        , "  sayn twice;"
        , "  sayn +;"
        , "  sayn pred;"
        , "  sayn [add1, twice];"
        , "  sayn (add1, twice)"
        ]
      case r of
        Left err -> expectationFailure $ "printing a function must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["add1", "twice", "+", "pred", "[add1, twice]", "(add1, twice)"]

    it "says that a partial application is not the whole function" $ do
      -- `add 1` is a function, but it is not `add`: printing the bare name would
      -- claim that it takes the arguments it has already been given.
      r <- runSourceWithInput "print_partial.marr" "" $ T.unlines
        [ "funct add (x Int) (y Int) : Int = + x y"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (add 1);"
        , "  sayn (map {x = + x 1});"
        , "  sayn (add 1 2);"
        , "  sayn (== (show (add 1)) '<partial: add>')"
        ]
      case r of
        Left err -> expectationFailure $ "printing a partial application must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["<partial: add>", "<partial: map>", "3", "true"]

    it "prints a lambda as a lambda, since it has no name" $ do
      r <- runSourceWithInput "print_lambda.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val f = {x = + x 1};"
        , "  sayn f;"
        , "  sayn (f 1)"
        ]
      case r of
        Left err -> expectationFailure $ "printing a lambda must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["<lambda>", "2"]

    it "prints a delayed element as its value, not as a thunk" $ do
      -- Array and record fields hold delayed expressions.  A printed value is
      -- the value, so the element is forced on the way out instead of showing
      -- `!vthunk: + 1 2!`.
      r <- runSourceWithInput "print_thunk.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn [+ 1 2, 3];"
        , "  sayn #{val a = + 1 2};"
        , "  sayn (add1, 1)"
        , ""
        , "funct add1 (x Int) : Int = + x 1"
        ]
      case r of
        Left err -> expectationFailure $ "printing a delayed element must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["[3, 3]", "#{val a = 3}", "(add1, 1)"]

    it "`trace` shows the value it is given, after its label" $ do
      -- `app/std.marr` declares `trace : String -> `A -> {Output} `A`, so the
      -- label is part of the call, and the printed value is what the call
      -- returns: `sayn (trace 'x' 5)` prints `x: 5` and then `5`.
      r <- runSourceWithInput "trace_value.marr" "" $ T.unlines
        [ "funct add1 (x Int) : Int = + x 1"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (trace 'calc' (add1 41));"
        , "  sayn (trace 'sum' (+ 1 2));"
        , "  sayn (trace 'fn' add1);"
        , "  sayn (trace 'arr' [+ 1 2, 3]);"
        , "  sayn (trace 'rec' #{val a = + 1 2})"
        ]
      case r of
        Left err -> expectationFailure $ "`trace` must take a label and a value: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["calc: 42", "42", "sum: 3", "3", "fn: add1", "add1",
           "arr: [3, 3]", "[3, 3]", "rec: #{val a = 3}", "#{val a = 3}"]

  describe "effects visible where they are declared" $ do
    it "runs an operation from a function that names the effect in its row" $ do
      r <- runSourceWithInput "effect_in_function.marr" "" $ T.unlines
        [ "effect Doubt"
        , "  ask : Int -> Int"
        , "end"
        , ""
        , "funct twice () : {Doubt} Int = + (ask 1) (ask 2)"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (under Doubt to twice ()"
        , "  handle"
        , "  | ask x => resume x"
        , "  | then s => s)"
        ]
      case r of
        Left err -> expectationFailure $ "the effect must be callable from a function: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3"]

    it "charges the effect of an operation to the caller" $ do
      -- `ask` may only be called where `Doubt` is allowed: the operation's own
      -- declared type says nothing about the effect, so the row does.
      r <- runSourceWithInput "effect_unlicensed.marr" "" $ T.unlines
        [ "effect Doubt"
        , "  ask : Int -> Int"
        , "end"
        , ""
        , "funct twice () : Int = + (ask 1) (ask 2)"
        , ""
        , "funct main () : {Output} () = sayn (twice ())"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Doubt" `isInfixOf`)
        Right out -> expectationFailure $
          "calling an operation without its effect in the row must be rejected; got output: "
            ++ take 300 out

    it "rejects a bare effect name in row position, suggesting `{Doubt}`" $ do
      r <- runSourceWithInput "effect_as_row.marr" "" $ T.unlines
        [ "effect Doubt"
        , "  ask : Int -> Int"
        , "end"
        , ""
        , "funct twice () : Doubt Int = + (ask 1) (ask 2)"
        , ""
        , "funct main () : {Output} () = sayn (twice ())"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("not a row" `isInfixOf`)
          err `shouldSatisfy` ("{Doubt}" `isInfixOf`)
          err `shouldSatisfy` (not . ("Unknown row alias" `isInfixOf`))
        Right out -> expectationFailure $
          "an effect is not a row; got output: " ++ take 300 out

    it "still lets a row alias name a row of effects" $ do
      r <- runSourceWithInput "effect_row_alias.marr" "" $ T.unlines
        [ "effect Doubt"
        , "  ask : Int -> Int"
        , "end"
        , ""
        , "row D = {Doubt}"
        , ""
        , "funct twice () : {...D} Int = + (ask 1) (ask 2)"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (under Doubt to twice ()"
        , "  handle"
        , "  | ask x => resume x"
        , "  | then s => s)"
        ]
      case r of
        Left err -> expectationFailure $ "a row alias over an effect must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3"]

  describe "built-in row aliases" $ do
    it "are visible without a local row declaration" $ do
      r <- runSourceWithInput "builtin_rows.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Numbers [_] import @native Strings [_] import @native Booleans [_] import @native Functions [_] import @native Arrays [head tail empty length as array_length map filter any all foldl foldr concat zip at take drop prepend append] import @native Pairs [_] import @native Conv [_] import @native FFI [_] import @native Memory [_] import @native Output [_] import @native Input [_] import @native Random [_] import @native Time [ms sleep] import @native Env [_] import @native System [_] import @native Error [_]"
        , ""
        , "funct io () : Io () = sayn 'io'"
        , ""
        , "funct main () : Main () ="
        , "  io ();"
        , "  var x = 0;"
        , "  x := 1;"
        , "  sayn x"
        ]
      case r of
        Left err -> expectationFailure $ "built-in row aliases must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["io", "1"]

  describe "an application is written with a hash" $ do
    it "applies a declared type where a bracket alone used to mean a row" $ do
      -- A leading name in a result type is a row, so `Box[Int]` reads as the
      -- row `Box` followed by the array `[Int]`.  The hash is what tells the
      -- reader the bracket applies.
      r <- runSourceWithInput "sharp_application.marr" "" $ T.unlines
        [ "enum Maybe[a] | Some (val v : a) | None"
        , ""
        , "funct value (m Maybe#[Int]) : Int ="
        , "  match (m) to"
        , "    | #Some x => x"
        , "    | #None => 0"
        , ""
        , "funct main () : {Output} () = sayn (value (Some 5))"
        ]
      case r of
        Left err -> expectationFailure $ "a `#[...]` application must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["5"]

    it "says how the hash is written when it is missing" $ do
      r <- runSourceWithInput "sharp_missing.marr" "" $ T.unlines
        [ "enum Maybe[a] | Some (val v : a) | None"
        , ""
        , "funct value (m Maybe[Int]) : Int = 0"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("written `Maybe#[...]`" `isInfixOf`)
          err `shouldSatisfy` ("a `#` before the brackets" `isInfixOf`)
        Right out -> expectationFailure $
          "the bracket alone must be refused; got output: " ++ take 300 out

    it "substitutes into a parameter written bare in a type alias" $ do
      -- `type Pair[a] = (a, a)` writes its parameter the way a declaration
      -- does; only the meta spelling was substituted before.
      r <- runSourceWithInput "alias_bare_param.marr" "" $ T.unlines
        [ "type Pair[a] = (a, a)"
        , "type Boxed[a] = Maybe#[a]"
        , ""
        , "enum Maybe[a] | Some (val v : a) | None"
        , ""
        , "funct mk (n Int) : Pair#[Int] = (n, n)"
        , ""
        , "funct main () : {Output} () = sayn (mk 2)"
        ]
      case r of
        Left err -> expectationFailure $ "a bare parameter must substitute: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["(2, 2)"]

  describe "rows and effects with parameters" $ do
    it "expands a parameterised row with the arguments of its use" $ do
      r <- runSourceWithInput "row_param.marr" "" $ T.unlines
        [ "effect Ask[T]"
        , "  ask : () -> `T"
        , "end"
        , ""
        , "row Asking[T] = {Ask#[T]}"
        , ""
        , "funct f () : Asking#[Int] Int = ask ()"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (under Ask#[Int] to f ()"
        , "  handle"
        , "  | ask u => resume 7)"
        ]
      case r of
        Left err -> expectationFailure $ "a parameterised row must expand: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["7"]

    it "charges a parameterised effect with the arguments of the use" $ do
      -- A use of `ask` performs `Ask[`m]`, not a bare `Ask`: the row the
      -- caller declares is `Ask[Int]`, and the variable the operation
      -- produces is the one that row binds.
      r <- runSourceWithInput "effect_param_charge.marr" "" $ T.unlines
        [ "effect Ask[T]"
        , "  ask : () -> `T"
        , "end"
        , ""
        , "funct f () : {Ask#[Int]} Int = ask ()"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (under Ask#[Int] to f ()"
        , "  handle"
        , "  | ask u => resume 5)"
        ]
      case r of
        Left err -> expectationFailure $ "an applied effect must charge: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["5"]

    it "reports a missing argument in the row that writes the effect" $ do
      r <- runSourceWithInput "effect_arity.marr" "" $ T.unlines
        [ "effect Ask[T]"
        , "  ask : () -> `T"
        , "end"
        , ""
        , "funct f () : {Ask} Int = ask ()"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("declares 1 type argument" `isInfixOf`)
        Right out -> expectationFailure $
          "a bare effect name must be refused; got output: " ++ take 300 out

  describe "declared row variables" $ do
    it "instantiates `{|R}` at every use, including a pure one" $ do
      -- A declared row variable is a binder, like a type parameter.  At a use
      -- it stands for the caller's row; at the definition it stays rigid.
      r <- runSourceWithInput "row_binder_use.marr" "" $ T.unlines
        [ "funct id_row [A] {|R} (x A) : `R A = x"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (id_row 5)"
        ]
      case r of
        Left err -> expectationFailure $ "a declared row variable must instantiate: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["5"]

    it "passes a declared row through a row-polymorphic call chain" $ do
      -- The callback is applied inside `map_right`, where `E` is rigid, and
      -- `map` forwards its own `E` to it.  Both must survive the call.
      r <- runSourceWithInput "row_binder_chain.marr" "" $ T.unlines
        [ "enum Either[L R]"
        , "| Left (val l L)"
        , "| Right (val r R)"
        , ""
        , "funct map [L R C] {| E} (f R -> `E C) (e Either#[L; R]) : `E Either#[L; C] ="
        , "  map_right f e"
        , ""
        , "funct map_right [L R C] {| E} (f R -> `E C) (e Either#[L; R]) : `E Either#[L; C] ="
        , "  match e to | #Right r => Right $ f r | #Left l => Left l"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (map { (x Int) : Int = (sayn x; + x 1) } (Right 41))"
        ]
      case r of
        Left err -> expectationFailure $ "a declared row must pass through: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["41", "Right 42"]

    it "still rejects an effect the caller's row does not allow" $ do
      r <- runSourceWithInput "row_binder_pure.marr" "" $ T.unlines
        [ "funct id_row [A] {|R} (x A) : `R A = x"
        , ""
        , "funct main () : () ="
        , "  id_row (sayn 1)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Output" `isInfixOf`)
        Right out -> expectationFailure $
          "`Output` must be charged to `main`; got output: " ++ take 300 out

    it "reports an eta-expanded call the same way as the direct one" $ do
      -- The lambda's fresh parameter row used to swallow `f`'s row, so
      -- `map {x = f x} xs` looked pure while `map f xs` did not.  Eta
      -- expansion must not change the verdict: a pure array cannot be built
      -- from a function whose row is still open.
      let src eta = T.unlines
            [ "funct pure_use (a [Int]) : [Int] = a"
            , ""
            , "funct use {| R} (f Int -> `R Int) (xs [Int]) : `R [Int] ="
            , "  pure_use (map " <> (if eta then "{x = f x}" else "f") <> " xs)"
            ]
      rDirect <- runSourceWithInput "eta_direct.marr" "" (src False)
      rEta <- runSourceWithInput "eta_lambda.marr" "" (src True)
      case (rDirect, rEta) of
        (Left directErr, Left etaErr) -> do
          directErr `shouldSatisfy` ("bound variable R" `isInfixOf`)
          etaErr `shouldSatisfy` ("bound variable R" `isInfixOf`)
        (Right _, _) -> expectationFailure
          "`map f xs` into a pure array must be rejected"
        (_, Right _) -> expectationFailure
          "`map {x = f x} xs` must be rejected like the direct form"

  describe "what a handler cannot intercept" $ do
    it "refuses to handle a marker effect" $ do
      -- `Var` is a label on a mutable binding, not a declaration with
      -- operations, so there is nothing to intercept.
      r <- runSourceWithInput "under_marker.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Rebind} () ="
        , "  under Var to (var x = 1; sayn x) handle | then a => a"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0016" `isInfixOf`)
          err `shouldSatisfy` ("no operations to intercept" `isInfixOf`)
        Right out -> expectationFailure $
          "a marker effect is not handleable; got output: " ++ take 300 out

    it "refuses to handle an effect with no operations" $ do
      r <- runSourceWithInput "under_empty.marr" "" $ T.unlines
        [ "effect Empty"
        , "end"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (under Empty to 1 handle | then x => x)"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0016" `isInfixOf`)
          err `shouldSatisfy` ("declares no operations" `isInfixOf`)
        Right out -> expectationFailure $
          "an empty effect is not handleable; got output: " ++ take 300 out

  describe "Nothing is the bottom type" $ do
    it "types `[[1], []]` and `[[], [1]]` the same way" $ do
      -- The empty array is `[Nothing]`, and `Nothing <: T`; an ordinary
      -- unification only knows that when the bottom type is on the left, so
      -- the order of the components used to matter.
      r <- runSourceWithInput "empty_arrays.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn [[1], []];"
        , "  sayn [[], [1]]"
        ]
      case r of
        Left err -> expectationFailure $
          "the order of the components must not matter: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["[[1], []]", "[[], [1]]"]

    it "rejects an `Int` where `Nothing` is declared" $ do
      -- `Nothing` is a subtype of everything, but nothing is a subtype of it
      -- except itself: a parameter declared `Nothing` stays empty.
      r <- runSourceWithInput "bottom_param.marr" "" $ T.unlines
        [ "funct f (x Nothing) : Int = 0"
        , ""
        , "funct main () : {Output} () = sayn (f 1)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Nothing" `isInfixOf`)
        Right out -> expectationFailure $
          "an Int is not a Nothing; got output: " ++ take 300 out

  describe "assignment to a path" $ do
    it "writes a field and the right-hand side sees the old value" $ do
      -- P1-3: `r@a := + r@a 1` is a rebinding of the field, not an update of
      -- the record: the right-hand side is delayed, so `r@a` still names the
      -- old cell while it is being built.
      r <- runSourceWithInput "path_assign_old.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Cell; Read; Rebind} () ="
        , "  var r = #{ var a = 1; val b = 10 };"
        , "  r@a := + r@a 1;"
        , "  sayn r@a;"
        , "  sayn r@b"
        ]
      case r of
        Left err -> expectationFailure $ "a path assignment must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["2", "10"]

    it "walks a nested path" $ do
      r <- runSourceWithInput "path_assign_nested.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Cell; Read; Rebind} () ="
        , "  var r = #{ var a = #{ var b = 1 }; val c = 5 };"
        , "  r@a@b := + r@a@b 10;"
        , "  sayn r@a@b;"
        , "  sayn r@c"
        ]
      case r of
        Left err -> expectationFailure $ "a nested path must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["11", "5"]

    it "is seen by a closure that reads the field afterwards" $ do
      -- The write replaces the binding of the field in the record's
      -- environment, like S-Rebind does for a name, so an existing closure
      -- reads the new value.
      r <- runSourceWithInput "path_assign_closure.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Cell; Read; Rebind} () ="
        , "  var r = #{ var a = 1 };"
        , "  val g = {r@a};"
        , "  r@a := 2;"
        , "  sayn (g ());"
        , "  sayn r@a"
        ]
      case r of
        Left err -> expectationFailure $ "the closure must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["2", "2"]

    it "writes a var field of a val record" $ do
      -- The binding of the record and the mutability of the field are separate
      -- questions: `val r` freezes the name `r`, not the `var` fields inside
      -- the record it names, so `r@a := 2` is allowed and `r := ...` is not.
      r <- runSourceWithInput "path_assign_val_record.marr" "" $ T.unlines
        [ "funct main () : {Output; Cell; Read; Rebind} () ="
        , "  val r = #{ var a = 1 };"
        , "  r@a := 2;"
        , "  sayn r@a"
        ]
      case r of
        Left err -> expectationFailure $
          "a field of a `val` record is writable when the field is `var`: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["2"]

    it "refuses to write a val field" $ do
      r <- runSourceWithInput "path_assign_val_field.marr" "" $ T.unlines
        [ "funct main () : {Output; Cell; Read; Rebind} () ="
        , "  var r = #{ val a = 1 };"
        , "  r@a := 2;"
        , "  sayn r@a"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("r@a" `isInfixOf`)
        Right out -> expectationFailure $
          "a `val` field must not be assignable; got output: " ++ take 300 out

    it "refuses to walk into a value that is not a record" $ do
      r <- runSourceWithInput "path_assign_not_record.marr" "" $ T.unlines
        [ "funct main () : {Output; Cell; Read; Rebind} () ="
        , "  var x = 1;"
        , "  x@a := 2;"
        , "  sayn x"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Int" `isInfixOf`)
        Right out -> expectationFailure $
          "an Int has no fields; got output: " ++ take 300 out

    it "refuses an unknown field" $ do
      r <- runSourceWithInput "path_assign_no_field.marr" "" $ T.unlines
        [ "funct main () : {Output; Cell; Read; Rebind} () ="
        , "  var r = #{ var a = 1 };"
        , "  r@nope := 2;"
        , "  sayn r@a"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("nope" `isInfixOf`)
        Right out -> expectationFailure $
          "the record has no field `nope`; got output: " ++ take 300 out

    it "pays Rebind, Cell and the walk in the row" $ do
      -- The row of `r@a := ...` is the row of the right-hand side, the rows of
      -- the records the path walked (a `var` field on the way costs `Read`) and
      -- `Rebind`; the construction of the record itself is `Cell` and `Var`.
      r <- runSourceWithInput "path_assign_row.marr" "" $ T.unlines
        [ "funct main () : {Output; Cell; Read} () ="
        , "  var r = #{ var a = 1 };"
        , "  r@a := 2;"
        , "  sayn r@a"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Rebind" `isInfixOf`)
        Right out -> expectationFailure $
          "the assignment must charge Rebind; got output: " ++ take 300 out

  describe "records are updated, not extended" $ do
    it "keeps the fields of the base" $ do
      r <- runSourceWithInput "record_update.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val base = #{ val a = 1; val b = 2 };"
        , "  val s = #{ base | val c = 3 };"
        , "  sayn s;"
        , "  sayn s@a"
        ]
      case r of
        Left err -> expectationFailure $ "an update must keep the base fields: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["#{val a = 1; val b = 2; val c = 3}", "1"]

    it "replaces a field and leaves the base alone" $ do
      r <- runSourceWithInput "record_update_replace.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val base = #{ val a = 1 };"
        , "  val s = #{ base | val a = 2 };"
        , "  sayn s;"
        , "  sayn base"
        ]
      case r of
        Left err -> expectationFailure $ "a replaced field must update the result: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["#{val a = 2}", "#{val a = 1}"]

    it "adds the type of the base fields to the result" $ do
      -- The type of `s` must name `a`, or `s@a` would not type-check even at
      -- run time.
      r <- runSourceWithInput "record_update_type.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val base = #{ val a = 1 };"
        , "  val s = #{ base | val b = 'x' };"
        , "  sayn s@a"
        ]
      case r of
        Left err -> expectationFailure $ "s@a must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1"]

    it "refuses to change the mutability of a field" $ do
      r <- runSourceWithInput "record_update_mut.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val base = #{ val a = 1 };"
        , "  val s = #{ base | var a = 2 };"
        , "  sayn s"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("var" `isInfixOf`)
        Right out -> expectationFailure $
          "a field must not change mutability; got output: " ++ take 300 out

    it "refuses to update a var field without writing var" $ do
      r <- runSourceWithInput "record_update_var_omitted.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read; Cell; Rebind} () ="
        , "  val base = #{ var a = 1 };"
        , "  val s = #{ base | a = 2 };"
        , "  sayn s"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0015" `isInfixOf`)
          err `shouldSatisfy` ("var" `isInfixOf`)
        Right out -> expectationFailure $
          "an omitted update qualifier means val; got output: " ++ take 300 out

  describe "field qualifiers default to val" $ do
    it "omits val on enum fields, record types, literals, updates, patterns and type arguments" $ do
      r <- runSourceWithInput "field_qualifier_defaults.marr" "" $ T.unlines
        [ "enum Point"
        , "| IPoint (x Int) (y Int)"
        , "| FPoint (x Float) (y Float)"
        , ""
        , "type Rec = #{x Int; y Int}"
        , ""
        , "funct sum (p Point) : Int ="
        , "  match (p) to"
        , "  | #IPoint x y => x `+` y"
        , "  | #FPoint x y => 0"
        , ""
        , "funct main () : {Output; Error} () ="
        , "  val r = #{x = 5; y = 6};"
        , "  val u = #{r | x = 7};"
        , "  let #{x; y} = r in sayn (sum (IPoint x y));"
        , "  sayn u;"
        , "  sayn (parse with [#{x Int; y Int}] '#{x = 1; y = 2}')"
        ]
      case r of
        Left err -> expectationFailure $ "field qualifiers must default to val: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["11", "#{val x = 7; val y = 6}", "#{val x = 1; val y = 2}"]

  describe "record literal shorthand" $ do
    it "expands a bare field to name = name" $ do
      r <- runSourceWithInput "record_shorthand.marr" "" $ T.unlines
        [ "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  val foo = 1;"
        , "  val bar = 2;"
        , "  val r = #{foo; val bar; var baz = 3};"
        , "  sayn r;"
        , "  sayn r@foo;"
        , "  sayn r@bar"
        ]
      case r of
        Left err -> expectationFailure $ "a record shorthand must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["#{val bar = 2; var baz = 3; val foo = 1}", "1", "2"]

    it "refuses shorthand in a record update" $ do
      r <- runSourceWithInput "record_shorthand_update.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val foo = 1;"
        , "  val r = #{x = 2};"
        , "  val u = #{r | foo};"
        , "  sayn u"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0013" `isInfixOf`)
        Right out -> expectationFailure $
          "an update must not accept record shorthand; got output: " ++ take 300 out

    it "refuses shorthand with a type annotation" $ do
      r <- runSourceWithInput "record_shorthand_annot.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  val foo = 1;"
        , "  sayn #{foo Int}"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0013" `isInfixOf`)
        Right out -> expectationFailure $
          "shorthand with an annotation must be rejected; got output: " ++ take 300 out

  describe "builtins are as lazy as the language" $ do
    it "`and` and `or` force both arguments left to right" $ do
      -- Unlike `&&` and `||`, the word connectives are ordinary eager
      -- natives: both arguments are forced, left to right, even when the
      -- first one decides the result.
      r <- runSourceWithInput "eager_boolean.marr" "" $ T.unlines
        [ "funct no () : {Output} Boolean ="
        , "  sayn 'no';"
        , "  false"
        , ""
        , "funct yes () : {Output} Boolean ="
        , "  sayn 'yes';"
        , "  true"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (and (no ()) (yes ()));"
        , "  sayn (or (yes ()) (no ()))"
        ]
      case r of
        Left err -> expectationFailure $ "`and` and `or` must force both arguments: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["no", "yes", "false", "yes", "no", "true"]

    it "`and true x` is the value of `x`" $ do
      r <- runSourceWithInput "lazy_and_true.marr" "" $ T.unlines
        [ "funct spin (n Int) : Int = spin n"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (and true (== 1 1));"
        , "  sayn (and true (== 1 2))"
        ]
      case r of
        Left err -> expectationFailure $ "`and true x` must be `x`: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["true", "false"]

    it "`if` does not touch the branch it does not take" $ do
      r <- runSourceWithInput "lazy_if.marr" "" $ T.unlines
        [ "funct spin (n Int) : Int = spin n"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (if true then 1 else spin 2)"
        ]
      case r of
        Left err -> expectationFailure $ "`if` must be lazy: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1"]

  it (rejectedProgram ++ " is rejected with the missing Read effect") $ do
    r <- runProgram rejectedProgram
    case r of
      Left err -> do
        err `shouldSatisfy` ("Read" `isInfixOf`)
        -- The diagnostic must look like a diagnostic: a coded header, then a
        -- location, then the source line and a caret run.
        let ls = lines err
        ls `shouldSatisfy` (not . null)
        listToMaybe ls `shouldSatisfy` maybe False isCodedHeader
        ls `shouldSatisfy` any (" --> " `isPrefixOf`)
        ls `shouldSatisfy` any ("^" `isInfixOf`)
      Right out -> expectationFailure $
        "expected a type error, got output: " ++ take 300 out

  describe "enums and match" $ do
    it "builds a value by applying its constructor, and prints it without `#`" $ do
      r <- runSourceWithInput "enum_print.marr" "" $ T.unlines
        [ "enum Maybe[a] | Some (val v : a) | None"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (Some 5);"
        , "  sayn None"
        ]
      case r of
        Left err -> expectationFailure $ "an enum value must print: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["Some 5", "None"]

    it "selects the clause whose constructor matches" $ do
      r <- runSourceWithInput "enum_match.marr" "" $ T.unlines
        [ "enum Maybe[a] | Some (val v : a) | None"
        , ""
        , "funct value (m Maybe#[Int]) : Int ="
        , "  match (m) to"
        , "    | #Some x => x"
        , "    | #None => 0"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (value (Some 3));"
        , "  sayn (value None)"
        ]
      case r of
        Left err -> expectationFailure $ "`match` must select a clause: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3", "0"]

    it "lets the first clause that fits win, and a guard decide" $ do
      r <- runSourceWithInput "match_guard.marr" "" $ T.unlines
        [ "funct classify (n Int) : String ="
        , "  match (n) to"
        , "    | x if (== x 0) => 'zero'"
        , "    | 1 => 'one'"
        , "    | 2 3 => 'two or three'"
        , "    | _ => 'other'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (classify 0);"
        , "  sayn (classify 1);"
        , "  sayn (classify 3);"
        , "  sayn (classify 9)"
        ]
      case r of
        Left err -> expectationFailure $ "a guarded clause must decide: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["zero", "one", "two or three", "other"]

    it "binds the whole subject with `as`" $ do
      r <- runSourceWithInput "match_as.marr" "" $ T.unlines
        [ "funct name (n Int) : String ="
        , "  match (n) to"
        , "    | 1 as one => 'one'"
        , "    | other => 'other'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (name 1);"
        , "  sayn (name 2)"
        ]
      case r of
        Left err -> expectationFailure $ "`as` must bind the subject: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["one", "other"]

    it "matches a pair with a tuple pattern" $ do
      r <- runSourceWithInput "match_tuple.marr" "" $ T.unlines
        [ "funct left_of (p (Int, Int)) : Int ="
        , "  match (p) to"
        , "    | (a, b) => a"
        , ""
        , "funct right_of (p (Int, Int)) : Int ="
        , "  match (p) to"
        , "    | a, b => b"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (left_of (1, 2));"
        , "  sayn (right_of (1, 2))"
        ]
      case r of
        Left err -> expectationFailure $ "a tuple pattern must match a pair: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1", "2"]

    it "matches nested tuple patterns" $ do
      r <- runSourceWithInput "match_nested_tuple.marr" "" $ T.unlines
        [ "funct left (p ((Int, Int), Int)) : Int ="
        , "  match p to | ((a, b), c) => a"
        , ""
        , "funct inner_right (p ((Int, Int), Int)) : Int ="
        , "  match p to | ((a, b), c) => b"
        , ""
        , "funct outer_right (p ((Int, Int), Int)) : Int ="
        , "  match p to | ((a, b), c) => c"
        , ""
        , "funct let_right (p ((Int, Int), Int)) : Int ="
        , "  let ((a, b), c) = p in c"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (left ((1, 2), 3));"
        , "  sayn (inner_right ((1, 2), 3));"
        , "  sayn (outer_right ((1, 2), 3));"
        , "  sayn (let_right ((1, 2), 3))"
        ]
      case r of
        Left err -> expectationFailure $ "nested tuple patterns must match: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1", "2", "3", "3"]

    it "nests a `<-|` chain to the left" $ do
      r <- runSourceWithInput "match_ends_chain.marr" "" $ T.unlines
        [ "funct middle (s String) : String ="
        , "  match (s) to"
        , "    | 'a' <-| x <-| 'c' => x"
        , "    | _ => 'none'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (middle 'abc');"
        , "  sayn (middle 'axc');"
        , "  sayn (middle 'ab')"
        ]
      case r of
        Left err -> expectationFailure $ "a `<-|` chain must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["b", "x", "none"]

    it "compares against a value the program already has with `val`" $ do
      r <- runSourceWithInput "match_val.marr" "" $ T.unlines
        [ "funct same (n Int) (m Int) : Boolean ="
        , "  match (n) to"
        , "    | val m => true"
        , "    | _ => false"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (same 1 1);"
        , "  sayn (same 1 2)"
        ]
      case r of
        Left err -> expectationFailure $ "`val` must compare with `==`: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["true", "false"]

    it "splits a string with `|->` and `<-|`" $ do
      r <- runSourceWithInput "match_split.marr" "" $ T.unlines
        [ "funct tail_of (s String) : String ="
        , "  match (s) to"
        , "    | 'ab' |-> rest => rest"
        , "    | rest <-| 'yz' => rest"
        , "    | _ => 'none'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (tail_of 'abcdef');"
        , "  sayn (tail_of 'wxyz');"
        , "  sayn (tail_of 'nope')"
        ]
      case r of
        Left err -> expectationFailure $ "a split pattern must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["cdef", "wx", "none"]

    it "tells an exact array, a head and a tail, and at least two apart" $ do
      r <- runSourceWithInput "match_array.marr" "" $ T.unlines
        [ "funct shape (xs [Int]) : String ="
        , "  match (xs) to"
        , "    | [a b] => 'two'"
        , "    | [a; rest] => 'head'"
        , "    | [] => 'empty'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (shape [1, 2]);"
        , "  sayn (shape [1, 2, 3]);"
        , "  sayn (shape [])"
        ]
      case r of
        Left err -> expectationFailure $ "an array pattern must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["two", "head", "empty"]

    it "reads a var field of an enum and charges Read" $ do
      r <- runSourceWithInput "enum_var_read.marr" "" $ T.unlines
        [ "enum Mut | Box (var x : Int) | Empty"
        , ""
        , "funct unbox (b Mut) : {Read} Int ="
        , "  match (b) to"
        , "    | #Box x => x"
        , "    | #Empty => 0"
        , ""
        , "funct main () : {Output; Var; Read; Cell} () ="
        , "  sayn (unbox (Box 7));"
        , "  sayn (unbox Empty)"
        ]
      case r of
        Left err -> expectationFailure $ "a var field must be readable: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["7", "0"]

    it "mutates a var field of an enum through a pattern binder" $ do
      r <- runSourceWithInput "enum_var_mutate.marr" "" $ T.unlines
        [ "enum Box | MkBox (var x : Int)"
        , ""
        , "funct bump (b Box) : {Read; Rebind} () ="
        , "  match b to"
        , "    | #MkBox x => (x := + x 1; ())"
        , ""
        , "funct get (b Box) : {Read} Int ="
        , "  match b to"
        , "    | #MkBox x => x"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  var b = MkBox 1;"
        , "  sayn (get b);"
        , "  bump b;"
        , "  sayn (get b);"
        , "  match b to"
        , "    | #MkBox x => (sayn x; x := * x 10; sayn x; ());"
        , "  sayn (get b)"
        ]
      case r of
        Left err -> expectationFailure $ "a var field must be mutable through its binder: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1", "2", "2", "20", "20"]

    it "mutates a var field through an alias around a destructuring pattern" $ do
      r <- runSourceWithInput "enum_var_alias.marr" "" $ T.unlines
        [ "enum PairBox | MkPairBox (var pair : (Int, Int))"
        , ""
        , "funct swap (b PairBox) : {Read; Rebind} () ="
        , "  match b to"
        , "    | #MkPairBox ((a, c) as whole) => (whole := (c, a); ())"
        , ""
        , "funct first (b PairBox) : {Read} Int ="
        , "  match b to"
        , "    | #MkPairBox (a, _) => a"
        , ""
        , "funct second (b PairBox) : {Read} Int ="
        , "  match b to"
        , "    | #MkPairBox (_, b) => b"
        , ""
        , "funct main () : {Output; Var; Read; Rebind; Cell} () ="
        , "  var b = MkPairBox (1, 2);"
        , "  sayn (first b);"
        , "  sayn (second b);"
        , "  swap b;"
        , "  sayn (first b);"
        , "  sayn (second b)"
        ]
      case r of
        Left err -> expectationFailure $ "a var field alias must assign the field: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1", "2", "2", "1"]

    it "rejects alternatives that disagree on a pattern binder's mutability" $ do
      r <- runSourceWithInput "match_mut_mismatch.marr" "" $ T.unlines
        [ "enum Box | A (val x : Int) | B (var x : Int)"
        , ""
        , "funct value (b Box) : Int ="
        , "  match b to"
        , "    | (#A x) (#B x) => x"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("same mutability" `isInfixOf`)
        Right out -> expectationFailure $
          "alternatives with different binder mutability must be rejected, but the program printed: "
            ++ take 200 out

    it "rejects a match that leaves a constructor unhandled" $ do
      r <- runSourceWithInput "match_gap.marr" "" $ T.unlines
        [ "enum Maybe[a] | Some (val v : a) | None"
        , ""
        , "funct value (m Maybe#[Int]) : Int ="
        , "  match (m) to"
        , "    | #Some x => x"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (value (Some 1))"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0021" `isInfixOf`)
          -- The diagnostic names the missing alternative, with a wildcard for
          -- each field, so it can be pasted into the match as it stands.
          err `shouldSatisfy` ("missing: #None" `isInfixOf`)
        Right out -> expectationFailure $
          "a missing constructor is a static error; got output: " ++ take 300 out

    it "names every missing constructor of an enum" $ do
      r <- runSourceWithInput "match_gap_many.marr" "" $ T.unlines
        [ "enum Color | Red | Green | Blue | Shade (val level : Int)"
        , ""
        , "funct name (c Color) : String ="
        , "  match (c) to | #Red => 'red'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (name Red)"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("missing: #Green, #Blue, #Shade _" `isInfixOf`)
        Right out -> expectationFailure $
          "a missing constructor is a static error; got output: " ++ take 300 out

    it "names the missing boolean literal" $ do
      r <- runSourceWithInput "match_gap_bool.marr" "" $ T.unlines
        [ "funct label (b Boolean) : String ="
        , "  match (b) to | true => 'yes'"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (label true)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("missing: false" `isInfixOf`)
        Right out -> expectationFailure $
          "a missing boolean is a static error; got output: " ++ take 300 out

    it "points out the empty array and the tail clause" $ do
      r <- runSourceWithInput "match_gap_array.marr" "" $ T.unlines
        [ "funct first (xs [Int]) : Int ="
        , "  match (xs) to | [a] => a"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (first [1])"
        ]
      case r of
        Left err -> err `shouldSatisfy`
          ("add `[]` and a `[first; rest]` clause" `isInfixOf`)
        Right out -> expectationFailure $
          "an uncovered array length is a static error; got output: " ++ take 300 out

    it "compares two values structurally with `==` and by identity with `===`" $ do
      -- `===` is the value itself, not its content: the two `1`s are two
      -- values, so `1 === 1` is false while `== 1 1` is true.
      r <- runSourceWithInput "builtin_compare.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn (== 1 1);"
        , "  sayn (=== 1 1);"
        , "  sayn (!= 1 2);"
        , "  sayn (!== 1 1)"
        ]
      case r of
        Left err -> expectationFailure $ "the comparisons must type-check: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["true", "false", "true", "true"]

  -- describe "memory" $ do
  --   it "a long tail-recursive loop finishes and prints its result" $ do
  --     r <- runSourceWithInput "long_loop.marr" "" $ T.unlines
  --       [ "funct step (i Int) (acc Int) : Int ="
  --       , "  if == i 0 then acc else step (pred i) (+ acc 1)"
  --       , ""
  --       , "funct main () : {Output} () ="
  --       , "  sayn (step 1000000 0)"
  --       ]
  --     case r of
  --       Left err -> expectationFailure $ "the loop must not run out of memory: " ++ err
  --       Right out -> filter (not . isReport) (lines out) `shouldBe` ["1000000"]

  --   it "a structure that becomes unreachable is collected" $ do
  --     -- Each iteration builds a record over `i` and drops it.  With a growing
  --     -- table of cells this loop is the one that used to exhaust the heap.
  --     r <- runSourceWithInput "gc_records.marr" "" $ T.unlines
  --       [ "funct burn (i Int) : Int ="
  --       , "  if == i 0 then 0 else"
  --       , "    let garbage = #{ val left = i; val right = - i 1 } in"
  --       , "    if == garbage@left 0 then 0 else burn (pred i)"
  --       , ""
  --       , "funct main () : {Output} () ="
  --       , "  sayn (burn 200000)"
  --       ]
  --     case r of
  --       Left err -> expectationFailure $ "the garbage must be collected: " ++ err
  --       Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

  --   it "an exhausted heap is a diagnostic with a code and a position" $ do
  --     let err = heapError (spanAt "mem.marr" 5 3) HeapOverflow
  --     errorCodeOf err `shouldBe` Just "E0019"
  --     T.unpack (pretty err) `shouldSatisfy` ("out of memory" `isInfixOf`)
  --     ieSpan err `shouldSatisfy` (not . isNoSpan)

  --   it "a value that needs itself is a diagnostic, not a hang" $ do
  --     -- `val y = + x 0` closes over the environment before `x` is rebound, so
  --     -- `y` reads whatever `x` is when it is forced; after `x := + y 1` the two
  --     -- cells wait for each other.  The model has no rule for the term, so the
  --     -- interpreter must not spin: it reports the cycle at the delayed
  --     -- expression and keeps the position a reader can act on.
  --     r <- runSourceWithInput "blackhole.marr" "" $ T.unlines
  --       [ "funct main () : {Output; Var; Read; Rebind; Cell} () ="
  --       , "  var x = 1;"
  --       , "  val y = + x 0;"
  --       , "  x := + y 1;"
  --       , "  sayn y"
  --       ]
  --     case r of
  --       Left err -> do
  --         err `shouldSatisfy` ("E0020" `isInfixOf`)
  --         err `shouldSatisfy` ("depends on itself" `isInfixOf`)
  --         lines err `shouldSatisfy` any (" --> " `isPrefixOf`)
  --       Right out -> expectationFailure $
  --         "a cyclic thunk must be a diagnostic, got output: " ++ take 300 out

  describe "the standard library" $ do
    it "gives a native name to a module that imported it, and hides it otherwise" $ do
      -- A native name is not a global: a module sees the names of the native
      -- modules it imported.  Importing `Numbers` brings `+` and `pred`, and
      -- nothing else; importing nothing leaves even `+` unbound.
      r <- runSource "native_imports.marr" "" $ T.unlines
        [ "module Main [funct main]"
        , "import @native Numbers [_]"
        , "import @native Output [_]"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (+ 1 2);"
        , "  sayn (pred 5)"
        ]
      case r of
        Left err -> expectationFailure $ "the imported names must be visible: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["3", "4"]

    it "refuses a native name of a module that was not imported" $ do
      -- `length` belongs to `Strings`, which this module did not import, so the
      -- checker reports it although the interpreter has the value below.
      r <- runSource "native_hidden.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Numbers"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (length 'abc')"
        ]
      case r of
        Left err -> err `shouldSatisfy` isInfixOf "E0007"
        Right out -> expectationFailure $
          "a native name that was not imported must be rejected, got: " ++ take 300 out

    it "orders strings by code point with `compare`" $ do
      -- `compare` is the primitive `Ordering.compare_string` wraps.  The
      -- last pair separates code-point order from UTF-16 code-unit order:
      -- U+10000 is above U+E000, but its surrogate pair sorts below it.
      r <- runSource "string_compare.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Strings [compare]"
        , "import @native Output [sayn]"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (compare 'a' 'b');"
        , "  sayn (compare 'b' 'a');"
        , "  sayn (compare 'a' 'a');"
        , "  sayn (compare 'a' 'ab');"
        , "  sayn (compare 'ab' 'a');"
        , "  sayn (compare '\x10000' '\xe000')"
        ]
      case r of
        Left err -> expectationFailure $ "comparing strings must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["-1", "1", "0", "-1", "1", "1"]

    it "reports a zero divisor through `Error`, so a handler can catch it" $ do
      r <- runSourceWithInput "division_by_zero.marr" "" $ T.unlines
        [ "funct safe_div (a Int) (b Int) : {Output} Int ="
        , "  (under Error to"
        , "    (/ a b)"
        , "  handle"
        , "  | error e => sayn (++ 'caught: ' e); 0"
        , "  | then x => x)"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (safe_div 10 2);"
        , "  sayn (safe_div 1 0)"
        ]
      case r of
        Left err -> expectationFailure $ "`/` must be catchable: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["5", "caught: division by zero", "0"]

    it "takes a remainder of decimals whose quotient repeats" $ do
      -- `%.` computed the quotient with `Scientific`'s `Fractional` instance,
      -- which goes through `fromRational` and throws on a repeating decimal:
      -- `5.7 %. 6.28` killed the interpreter instead of returning 5.7.
      r <- runSourceWithInput "decimal_remainder.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn (5.7 `%.` 6.28);"
        , "  sayn (neg. 7.5 `%.` 2.0);"
        , "  sayn (6.28 `%.` 2.0)"
        ]
      case r of
        Left err -> expectationFailure $ "`%.` must not crash on 5.7 %. 6.28: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["5.7", "-1.5", "0.28"]

    it "keeps the float specials as values and orders NaN totally" $ do
      r <- runSourceWithInput "float_specials.marr" "" $ T.unlines
        [ "import ordering [Ordering compare_float]"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (1.0 `/.` 0.0);"
        , "  sayn ((neg. 1.0) `/.` 0.0);"
        , "  sayn (0.0 `/.` 0.0);"
        , "  sayn (== (0.0 `/.` 0.0) (0.0 `/.` 0.0));"
        , "  sayn (compare_float (0.0 `/.` 0.0) (0.0 `/.` 0.0));"
        , "  sayn (compare_float (1.0 `/.` 0.0) 100.0);"
        , "  sayn (compare_float (0.0 `/.` 0.0) (1.0 `/.` 0.0))"
        ]
      case r of
        Left err -> expectationFailure $ "float specials must work: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          ["Infinity", "-Infinity", "NaN", "false", "EQ", "GT", "GT"]

    it "an uncaught `error` is a diagnostic with a code of its own" $ do
      r <- runSourceWithInput "uncaught_error.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (error 'boom')"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("boom" `isInfixOf`)
        Right out -> expectationFailure $
          "an uncaught error must be a diagnostic; got output: " ++ take 300 out

    it "a recursive `val` that needs itself is a blackhole, not a hang" $ do
      -- The trampoline forwards the cells of a tail-call chain.  A call that
      -- returns a cell already on the chain can never produce a value; it is
      -- the same blackhole `withForcing` reports, and must not be followed
      -- forever.
      r <- runSourceWithInput "self_recursive_val.marr" "" $ T.unlines
        [ "funct f (x Int) : Int = x"
        , ""
        , "funct main () : {Output} () ="
        , "  val rec a : Int = f a;"
        , "  sayn (show a)"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("depends on itself" `isInfixOf`)
        Right out -> expectationFailure $
          "a self-dependent value must be a diagnostic; got output: " ++ take 300 out

    it "`||` does not touch its second argument when the first one decides" $ do
      r <- runSourceWithInput "lazy_or.marr" "" $ T.unlines
        [ "funct spin (n Int) : Boolean = spin n"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (|| true (spin 1));"
        , "  sayn (&& false (spin 2))"
        ]
      case r of
        Left err -> expectationFailure $ "`||` and `&&` must short-circuit: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["true", "false"]

    it "slices a string past its ends without failing" $ do
      -- `sub` takes a start and a length, so a slice that runs past the end is
      -- simply shorter: a reader of `sub 0 n s` should not have to guard n.
      r <- runSourceWithInput "sub_slice.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  sayn (sub 1 3 'abcdef');"
        , "  sayn (sub 0 100 'abc');"
        , "  sayn (sub 10 2 'abc');"
        , "  sayn (length (sub 2 0 'abc'))"
        ]
      case r of
        Left err -> expectationFailure $ "`sub` must not fail on a long length: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["bcd", "abc", "", "0"]

    it "keeps `id` and `const` lazy, so an argument they ignore is not forced" $ do
      -- `id` returns its argument's address, not its value: a delayed spin that
      -- neither is asked for must not run, and `head` must not force the first
      -- element either -- the pending row of the array says what that costs.
      r <- runSourceWithInput "lazy_id.marr" "" $ T.unlines
        [ "funct spin (n Int) : Int = spin n"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (const 1 (spin 2));"
        , "  sayn (array_length (map {x = spin x} []))"
        ]
      case r of
        Left err -> expectationFailure $ "`const` and `map` must not force: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["1", "0"]

    it "reports an index past the end through `Error`, so `try` can catch it" $ do
      r <- runSourceWithInput "at_out_of_range.marr" "" $ T.unlines
        [ "funct main () : {Output; Error} () ="
        , "  sayn (try {u = at [1, 2] 5} {e = 0});"
        , "  sayn (at [10, 20] 1)"
        ]
      case r of
        Left err -> expectationFailure $ "`at` must report through `Error`: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0", "20"]

    it "runs `Env` and `File` as effects with operations, not as constants" $ do
      -- The operations are named by a row: a program that does not declare
      -- `File` cannot call `write_file`, and `get_env` of a name that was just
      -- set reads the value back.
      r <- runSourceWithInput "env_and_file.marr" "" $ T.unlines
        [ "import @native File [write_file read_file delete_file exists]"
        , "funct main () : {Output; Env; File; Error} () ="
        , "  set_env 'MARRAN_TEST_VAR' 'v';"
        , "  sayn (get_env 'MARRAN_TEST_VAR');"
        , "  val path = 'marran_spec_probe.tmp';"
        , "  write_file path 'x';"
        , "  sayn (read_file path);"
        , "  delete_file path;"
        , "  sayn (exists path)"
        ]
      case r of
        Left err -> expectationFailure $ "`Env` and `File` must run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["v", "x", "false"]

    it "rejects `write_file` in a function whose row does not name `File`" $ do
      r <- runSourceWithInput "file_without_row.marr" "" $ T.unlines
        [ "import @native File [write_file]"
        , "funct main () : {Output} () ="
        , "  write_file 'x' 'y'"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("File" `isInfixOf`)
        Right out -> expectationFailure $
          "a call to `write_file` must charge `File`; got output: " ++ take 300 out

    it "reads a line of input as a string, without requiring quotes" $ do
      -- The line is the answer, not source: a program that asks a person for a
      -- name must accept `world` typed as it is.  A line that happens to be a
      -- string literal keeps it, because the input is never parsed.
      r <- runSourceWithInput "read_string_plain.marr" "world\n'quoted'\n" $ T.unlines
        [ "funct main () : {Output; Input} () ="
        , "  sayn (++ 'hello, ' (read_string ()));"
        , "  sayn (read_string ())"
        ]
      case r of
        Left err -> expectationFailure $ "`read_string` must take the line as it is: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["hello, world", "'quoted'"]

  describe "inference variables and Read" $ do
    it "accepts a mention whose type is still a type parameter" $ do
      -- The accumulator's element types are not solved when the lambda body
      -- mentions it.  A conditional Read must not turn that into a definite
      -- one: the declaration only decides it after the signature is known.
      r <- runSourceWithInput "read_unresolved_pure.marr" "" $ T.unlines
        [ "import array [foldl length as array_length]"
        , "funct myempty [K] () : [K] = []"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (array_length (foldl {acc p = acc} (myempty ()) [(1, 2), (3, 4)]))"
        ]
      case r of
        Left err -> expectationFailure $
          "an unresolved accumulator that stays polymorphic needs no Read: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

    it "accepts a mention whose local val resolves to a pure type" $ do
      r <- runSourceWithInput "read_local_pure.marr" "" $ T.unlines
        [ "import array [length as array_length]"
        , "funct myempty [K] () : [K] = []"
        , ""
        , "funct f () : {} Int ="
        , "  val m = myempty ();"
        , "  val g = {(u) = m};"
        , "  val y : [Int] = m;"
        , "  array_length (g ())"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (f ())"
        ]
      case r of
        Left err -> expectationFailure $
          "a local val that resolves to [Int] needs no Read: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

    it "charges Read when the unsolved type becomes a state array" $ do
      r <- runSourceWithInput "read_unresolved_state.marr" "" $ T.unlines
        [ "import array [foldl length as array_length]"
        , "funct emptyState () : {} [#{var n : Int}] = []"
        , ""
        , "funct f () : {} Int ="
        , "  array_length (foldl {acc p = acc} (emptyState ()) (emptyState ()))"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (f ())"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "an accumulator that becomes a state array needs Read"

    it "charges Read when a local val resolves to a state array" $ do
      r <- runSourceWithInput "read_local_state.marr" "" $ T.unlines
        [ "import array [length as array_length]"
        , "funct myempty [K] () : [K] = []"
        , ""
        , "funct f () : {} Int ="
        , "  val m = myempty ();"
        , "  val g = {(u) = m};"
        , "  val y : [#{var n : Int}] = m;"
        , "  array_length (g ())"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (f ())"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "a local val that resolves to a state array needs Read"

    it "keeps a conditional Read when a pair joins another open row" $ do
      -- The pair's component `h ()` has an open row, and the union of two
      -- effect rows can name only one tail.  The conditional Read belongs to
      -- the row that survives, or the mention would silently cost nothing.
      r <- runSourceWithInput "read_pair_open_row.marr" "" $ T.unlines
        [ "funct myempty [K] () : [K] = []"
        , ""
        , "funct f (h () -> `R Int) : {} Int ="
        , "  val m = myempty ();"
        , "  val y : (Int, [#{var n : Int}]) = (h (), m);"
        , "  0"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (f {1})"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("Read" `isInfixOf`)
        Right _ -> expectationFailure
          "the pair mentions a state array, so the open component row must not hide its Read"

    it "accepts the same pair when the component stays pure" $ do
      r <- runSourceWithInput "read_pair_open_pure.marr" "" $ T.unlines
        [ "funct myempty [K] () : [K] = []"
        , ""
        , "funct f (h () -> `R Int) : {} Int ="
        , "  val m = myempty ();"
        , "  val y : (Int, [Int]) = (h (), m);"
        , "  0"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn (f {1})"
        ]
      case r of
        Left err -> expectationFailure $
          "a pair of a pure array and an open component needs no Read: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["0"]

  describe "module constants" $ do
    it "initializes constants before main and exposes native Bytes.empty" $ do
      r <- runSourceWithInput "module_val.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import @native Numbers [+]"
        , "import @native Bytes [empty]"
        , "module val a : Int = + 40 2"
        , "module val b : Int = + a 1"
        , "module val bs : Bytes = Bytes::empty"
        , ""
        , "funct main () : {Output} () ="
        , "  sayn a;"
        , "  sayn b;"
        , "  sayn bs"
        ]
      case r of
        Left err -> expectationFailure $ "program failed: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe` ["42", "43", "[]"]

    it "reports an initialization cycle through a pure function" $ do
      r <- runSourceWithInput "constant_cycle.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "import @native Numbers [+]"
        , "module val a : Int = f ()"
        , "module val b : Int = a"
        , "funct f () : Int = b"
        , "funct main () : {Output} () = sayn a"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0020" `isInfixOf`)
          err `shouldSatisfy` ("initialized through a cycle" `isInfixOf`)
        Right _ -> expectationFailure "a constant cycle must be a diagnostic"

    it "rejects an effectful initializer" $ do
      r <- runSourceWithInput "constant_effect.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "module val g : () = sayn 1"
        , "funct main () : {Output} () = sayn 0"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0005" `isInfixOf`)
        Right _ -> expectationFailure "an effectful constant must be rejected"

    it "rejects a non-data constant type" $ do
      r <- runSourceWithInput "constant_type.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "module val h : `T = 1"
        , "funct main () : {Output} () = sayn 0"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("E0018" `isInfixOf`)
        Right _ -> expectationFailure "a non-data constant type must be rejected"

    it "points a call of a constant at the constant without ()" $ do
      r <- runSourceWithInput "constant_call.marr" "" $ T.unlines
        [ "module Main"
        , "import @native Output [sayn]"
        , "module val pi : Int = 3"
        , "funct main () : {Output} () = sayn (pi ())"
        ]
      case r of
        Left err -> do
          err `shouldSatisfy` ("E0017" `isInfixOf`)
          err `shouldSatisfy` ("without `()`" `isInfixOf`)
        Right _ -> expectationFailure "calling a constant must be rejected"

  describe "running a program by path" $ do
    it "finds a file whose path has a directory, not just a bundled name" $ do
      -- `--run` used to accept only a bare name under `app/marr`, so a file
      -- anywhere else could not be run at all.  A path with a separator is
      -- taken as written; a bare name still looks in the bundled directories.
      let dir = "app/marr"
      found <- programPath (dir ++ "/scoping")
      found `shouldBe` Just (dir ++ "/scoping.marr")
      -- An absolute path is a path too, and `.marr` is not doubled.
      abs1 <- programPath (dir ++ "/scoping.marr")
      abs1 `shouldBe` Just (dir ++ "/scoping.marr")

    it "does not invent a path for a name it cannot find" $ do
      found <- programPath "no_such_program_anywhere"
      found `shouldBe` Nothing

  describe "suggestions for a name that is one edit away" $ do
    it "suggests the declared effect a handler misspells" $ do
      r <- runSourceWithInput "effect_typo.marr" "" $ T.unlines
        [ "funct main () : {Output} () ="
        , "  (under Outptu to"
        , "    sayn 1"
        , "  handle"
        , "  | then x => x)"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("did you mean `Output`?" `isInfixOf`)
        Right _ -> expectationFailure "a misspelled effect must be a diagnostic"

    it "suggests the constructor a pattern misspells" $ do
      r <- runSourceWithInput "constructor_typo.marr" "" $ T.unlines
        [ "enum Color | Red | Green"
        , ""
        , "funct main () : {Output} () ="
        , "  match Red to"
        , "  | #Greem => sayn 1"
        , "  | #Red => sayn 2"
        ]
      case r of
        Left err -> err `shouldSatisfy` ("did you mean `Green`?" `isInfixOf`)
        Right _ -> expectationFailure "a misspelled constructor must be a diagnostic"

  describe "collection constructors and literals" $ do
    it "evaluates comprehensions eagerly in source, guard, element order" $ do
      r <- runSourceWithInput "comprehension_order.marr" "" $ T.unlines
        [ "funct source_val (n Int) : {Output} Int = (sayn n; n)"
        , "funct guard_val (x Int) : {Output} Boolean = (sayn (+ 10 x); x `<` 3)"
        , "funct elem_val (x Int) : {Output} Int = (sayn (+ 100 x); x `*` 2)"
        , "funct main () : {Output} () ="
        , "  sayn [ elem_val x | x in [source_val 1, source_val 2, source_val 3] if guard_val x ];"
        , "  sayn [ x | x in (sayn 50; [1, 2]) ];"
        , "  sayn [ x `+` 1 | x in [] ];"
        , "  sayn [ (a, b) | (a, b) in [(1, 'x'), (2, 'y')] ];"
        , "  sayn [ n | #{n} in [#{n = 3}, #{n = 4}] ]"
        ]
      case r of
        Left err -> expectationFailure $ "comprehensions must run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "1", "11", "101"
          , "2", "12", "102"
          , "3", "13"
          , "[2, 4]"
          , "50"
          , "[1, 2]"
          , "[]"
          , "[(1, x), (2, y)]"
          , "[3, 4]"
          ]

    it "runs multiple generators as nested loops with per-generator guards" $ do
      r <- runSourceWithInput "comprehension_generators.marr" "" $ T.unlines
        [ "funct source_val (n Int) : {Output} [Int] = (sayn (+ 100 n); [n, n `+` 1])"
        , "funct guard_val (x Int) : {Output} Boolean = (sayn (+ 200 x); x `<` 3)"
        , "funct elem_val (x Int) : {Output} Int = (sayn (+ 300 x); x)"
        , "funct main () : {Output} () ="
        , "  sayn [ y | x in [1, 2, 3] if x `<` 3 | y in [x, x `*` 10] if y `>` 1 ];"
        , "  sayn [ c | a, b in [([1, 2], [3]), ([4], [4])] | c in concat [a, b] if (a `==` b) ];"
        , "  sayn [ c | a, b in [([1, 2], [3]), ([4], [4])] if (a `==` b) | c in concat [a, b] ];"
        , "  sayn [ y | x in [1, 2, 3] if x `<` 2 | y in source_val x ];"
        , "  sayn [ y | x in [] | y in source_val x ];"
        , "  sayn [ elem_val z | x in [1, 2] if guard_val x | y in [10, 20] | z in [x `+` y] if y `>` 10 ];"
        , "  sayn [ y | () in [()] | y in [1, 2] ];"
        , "  sayn [ x | x in [1, 2] | x in [x `*` 10] ]"
        ]
      case r of
        Left err -> expectationFailure $ "multiple comprehension generators must run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "[10, 2, 20]"
          , "[4, 4]"
          , "[4, 4]"
          , "101"
          , "[1, 2]"
          , "[]"
          , "201"
          , "321"
          , "202"
          , "322"
          , "[21, 22]"
          , "[1, 2]"
          , "[10, 20]"
          ]

    it "spreads sources eagerly while ordinary elements stay delayed and shared" $ do
      r <- runSourceWithInput "spread_order.marr" "" $ T.unlines
        [ "import array [at as array_at]"
        , "funct src (n Int) : {Output} [Int] = (sayn (+ 100 n); [n, n `+` 1])"
        , "funct val_eff (n Int) : {Output} Int = (sayn n; n)"
        , "funct main () : {Output; Error; Read; Rebind; Var; Cell} () ="
        , "  sayn [... [1, 2], 3, ... [], ... [4, 5]];"
        , "  sayn [... (src 1), val_eff 9, ... (src 4)];"
        , "  (val a = [(sayn 70; 7), (sayn 71; 8)];"
        , "   val b = [... a, (sayn 72; 9)];"
        , "   sayn 'made';"
        , "   sayn b);"
        , "  (var r = #{var n = 0};"
        , "   val source = [r];"
        , "   val out = [... source, r];"
        , "   val first = array_at source 0;"
        , "   first@n := 6;"
        , "   sayn (array_at out 0)@n;"
        , "   sayn (array_at out 1)@n)"
        ]
      case r of
        Left err -> expectationFailure $ "spreads must run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "[1, 2, 3, 4, 5]"
          , "101"
          , "104"
          , "9"
          , "[1, 2, 9, 4, 5]"
          , "made"
          , "70"
          , "71"
          , "72"
          , "[7, 8, 9]"
          , "6"
          , "6"
          ]

    it "checks range literals and native range functions when forced" $ do
      r <- runSourceWithInput "range_checks.marr" "" $ T.unlines
        [ "import @native Arrays [range range.]"
        , "funct tick (n Int) : {Output} Int = (sayn n; n)"
        , "funct bad_int () : {Error} [Int] = [0, 0; 5]"
        , "funct bad_native () : {Error} [Int] = Arrays::range 0 0 5"
        , "funct bad_float_zero () : {Error} [Float] = Arrays::range. 0.0 0.0 5.0"
        , "funct bad_float_nan () : {Error} [Float] = [0.0 `/.` 0.0, 1.0; 5.0]"
        , "funct bad_float_inf () : {Error} [Float] = Arrays::range. (1.0 `/.` 0.0) 1.0 5.0"
        , "funct bad_float_ninf () : {Error} [Float] = Arrays::range. 0.0 (neg. 1.0 `/.` 0.0) 5.0"
        , "funct bad_float_ninf_bound () : {Error} [Float] = Arrays::range. 0.0 1.0 (neg. 1.0 `/.` 0.0)"
        , "funct bad_lit_negzero () : {Error} [Float] = [1.0, -0.0; 3.0]"
        , "funct main () : {Output; Error} () ="
        , "  sayn [0, 1; 5];"
        , "  sayn [5, -1; 0];"
        , "  sayn [0, 2; 4];"
        , "  sayn [2, 1; 2];"
        , "  sayn [1.0, 0.5; 2.0];"
        , "  sayn [0.0, 0.1; 0.3];"
        , "  sayn [2.0, 1.0; 2.0];"
        , "  sayn [1.0, 1.0; 0.0];"
        , "  sayn (Arrays::range 0 2 4);"
        , "  sayn (Arrays::range. 0.0 0.5 1.0);"
        , "  sayn [tick 1, tick 1; tick 3];"
        , "  sayn (try bad_int {m = []});"
        , "  sayn (try bad_native {m = []});"
        , "  sayn (try bad_float_zero {m = []});"
        , "  sayn (try bad_float_nan {m = []});"
        , "  sayn (try bad_float_inf {m = []});"
        , "  sayn (try bad_float_ninf {m = []});"
        , "  sayn (try bad_float_ninf_bound {m = []});"
        , "  sayn (try bad_lit_negzero {m = []});"
        , "  sayn (under Error to (Arrays::range 0 0 5) handle"
        , "    | error m => [99]"
        , "    | then xs => xs)"
        ]
      case r of
        Left err -> expectationFailure $ "ranges must run: " ++ err
        Right out -> filter (not . isReport) (lines out) `shouldBe`
          [ "[0, 1, 2, 3, 4, 5]"
          , "[5, 4, 3, 2, 1, 0]"
          , "[0, 2, 4]"
          , "[2]"
          , "[1.0, 1.5, 2.0]"
          , "[0.0, 0.1, 0.2, 0.3]"
          , "[2.0]"
          , "[]"
          , "[0, 2, 4]"
          , "[0.0, 0.5, 1.0]"
          , "1", "1", "3"
          , "[1, 2, 3]"
          , "[]", "[]", "[]", "[]", "[]", "[]", "[]", "[]"
          , "[99]"
          ]

    it "rejects mixed range operand types and a range row without Error" $ do
      r1 <- runSourceWithInput "range_mixed.marr" "" $ T.unlines
        [ "funct main () : {Output} () = sayn [1, 1.0; 2]" ]
      case r1 of
        Left err -> err `shouldSatisfy` ("E0003" `isInfixOf`)
        Right _ -> expectationFailure "mixed range operands must be rejected"
      r2 <- runSourceWithInput "range_no_error.marr" "" $ T.unlines
        [ "funct f () : {} [Int] = [0, 1; 2]"
        , "funct main () : {Output} () = sayn (f ())"
        ]
      case r2 of
        Left err -> do
          err `shouldSatisfy` ("E0005" `isInfixOf`)
          err `shouldSatisfy` ("Error" `isInfixOf`)
        Right _ -> expectationFailure "a range literal must require Error in the row"

    it "rejects non-array comprehension sources and spreads" $ do
      r1 <- runSourceWithInput "comp_list.marr" "" $ T.unlines
        [ "import list [of_array]"
        , "funct main () : {Output} () = sayn [x | x in (of_array [1, 2])]"
        ]
      case r1 of
        Left err -> err `shouldSatisfy` ("E0003" `isInfixOf`)
        Right _ -> expectationFailure "a List comprehension source must be rejected"
      r2 <- runSourceWithInput "comp_iter.marr" "" $ T.unlines
        [ "import iter [of_array as iter_of_array]"
        , "funct main () : {Output} () = sayn [x | x in (iter_of_array [1, 2])]"
        ]
      case r2 of
        Left err -> err `shouldSatisfy` ("E0003" `isInfixOf`)
        Right _ -> expectationFailure "an Iter comprehension source must be rejected"
      r3 <- runSourceWithInput "spread_not_array.marr" "" $ T.unlines
        [ "funct main () : {Output} () = sayn [... 1]" ]
      case r3 of
        Left err -> err `shouldSatisfy` ("E0003" `isInfixOf`)
        Right _ -> expectationFailure "a non-array spread must be rejected"
      r4 <- runSourceWithInput "spread_pending.marr" "" $ T.unlines
        [ "funct bad () : {Output} [Int] = [... [(sayn 1; 1)]]"
        , "funct main () : {Output} () = sayn (bad ())"
        ]
      case r4 of
        Left err -> do
          err `shouldSatisfy` ("E0005" `isInfixOf`)
          err `shouldSatisfy` ("Output" `isInfixOf`)
        Right _ -> expectationFailure "a spread source's pending row must reach the result pending row"

    it "rejects record spread syntax" $ do
      r <- runSourceWithInput "record_spread.marr" "" $ T.unlines
        [ "funct main () : {Output} () = sayn #{... 1}" ]
      case r of
        Left _ -> pure ()
        Right _ -> expectationFailure "record spread must not parse"

  where
    isReport l = "EVENTS:" `isInfixOf` l || "EVENT-VIOLATION" `isInfixOf` l
    isCodedHeader l =
      case words l of
        (w:_) -> "error[" `isPrefixOf` w
        [] -> False
