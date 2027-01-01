{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @marran fmt@: the canonical layout, the properties it must keep, and the
--   command's exit codes.
--
--   The properties are the contract of the design note (D1–D31): formatting is
--   idempotent, it does not change the program the parser reads, it does not
--   change the token stream, and it keeps every comment.  The command tests run
--   @marran@ itself, because an exit code is not something a library call
--   can promise: they are skipped unless @MARRAN_EXE@ points at a built
--   executable (or @marran@ is on @PATH@).
module FormatSpec (formatSpec) where

import Control.Exception (finally)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (
    createDirectory, findExecutable, getTemporaryDirectory, removeDirectoryRecursive, removeFile
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcessWithExitCode)
import Test.Hspec

import Format (formatText)
import FormatCli (duplicates, fmtFiles)
import Lexer (LToken (..))
import Parser (chunk, parseFromTextInfo, parseTokens)
import Utils (Pretty (..))

formatSpec :: Spec
formatSpec = describe "fmt" $ do

  describe "the canonical layout" $ do
    it "is idempotent on every construct" $
      mapM_ (\src -> fmt src `shouldBe` fmt (fmt src)) corpus

    it "keeps the program the parser reads" $
      mapM_ keepsAst corpus

    it "keeps the token stream" $
      mapM_ keepsTokens corpus

    it "keeps every comment, in order" $
      mapM_ keepsComments corpus

    it "ends without a trailing blank line and without trailing spaces" $
      mapM_ cleanEnding corpus

    it "keeps every line inside the width, except a comment" $
      mapM_ withinWidth corpus

  -- The shapes below were agreed one by one for 0.2.9.3 (A1-A5, B1-B8,
  -- C1-C4, D32) and for the D7 revision of 0.2.9.4: they are the canonical
  -- form of the corner cases, not illustrations, so a change in the formatter
  -- that changes one of them has to change this list too.
  describe "the agreed shapes" $
    mapM_ shapeCase shapes

  describe "the command" $ do
    it "rewrites a file in place and says nothing" $ withExe $ \exe -> withTempDir $ \dir -> do
      let file = dir </> "Main.marr"
      writeSource file nonCanonical
      (code, out, err) <- readProcessWithExitCode exe ["fmt", file] ""
      code `shouldBe` ExitSuccess
      out `shouldBe` ""
      err `shouldBe` ""
      TIO.readFile file `shouldReturn` fmt nonCanonical

    it "--check names the files that are not canonical and exits 1" $ withExe $ \exe ->
      withTempDir $ \dir -> do
        let good = dir </> "Good.marr"
            bad = dir </> "Bad.marr"
        writeSource good (fmt nonCanonical)
        writeSource bad nonCanonical
        (code, out, _) <- readProcessWithExitCode exe ["fmt", "--check", dir] ""
        code `shouldBe` ExitFailure 1
        lines out `shouldBe` [bad]

    it "--check is silent and exits 0 when everything is canonical" $ withExe $ \exe ->
      withTempDir $ \dir -> do
        let good = dir </> "Good.marr"
        writeSource good (fmt nonCanonical)
        (code, out, err) <- readProcessWithExitCode exe ["fmt", "--check", good] ""
        code `shouldBe` ExitSuccess
        out `shouldBe` ""
        err `shouldBe` ""

    it "reads standard input and writes the canonical text" $ withExe $ \exe -> do
      (code, out, _) <- readProcessWithExitCode exe ["fmt", "-"] (T.unpack nonCanonical)
      code `shouldBe` ExitSuccess
      out `shouldBe` T.unpack (fmt nonCanonical)

    it "refuses a source that is not UTF-8 and writes nothing" $ withExe $ \exe ->
      withTempDir $ \dir -> do
        let good = dir </> "Good.marr"
            bytes = dir </> "Bytes.marr"
        writeSource good nonCanonical
        BS.writeFile bytes (TE.encodeUtf8 nonCanonical <> BS.singleton 0x86)
        (code, _, err) <- readProcessWithExitCode exe ["fmt", dir] ""
        code `shouldBe` ExitFailure 3
        err `shouldSatisfy` \e -> "not valid UTF-8" `isInfixOf` e
        TIO.readFile good `shouldReturn` nonCanonical

    it "writes nothing and exits 3 when a file does not parse" $ withExe $ \exe ->
      withTempDir $ \dir -> do
        let good = dir </> "Good.marr"
            bad = dir </> "Bad.marr"
        writeSource good nonCanonical
        writeSource bad broken
        (code, _, err) <- readProcessWithExitCode exe ["fmt", dir] ""
        code `shouldBe` ExitFailure 3
        err `shouldSatisfy` \e -> "E0013" `isInfixOf` e
        -- D22: the good file is not rewritten either, because every file is
        -- formatted before the first one is written.
        TIO.readFile good `shouldReturn` nonCanonical

  describe "the file walk" $ do
    it "finds *.marr files below a directory, sorted, skipping dot-directories" $
      withTempDir $ \dir -> do
        createDirectory (dir </> "sub")
        createDirectory (dir </> ".hidden")
        writeFile (dir </> "b.marr") ""
        writeFile (dir </> "sub" </> "a.marr") ""
        writeFile (dir </> ".hidden" </> "x.marr") ""
        writeFile (dir </> "notes.txt") ""
        found <- fmtFiles dir
        found `shouldBe` [dir </> "b.marr", dir </> "sub" </> "a.marr"]

    it "names a file twice when it is given twice" $
      duplicates ["a.marr", "b.marr", "a.marr"] `shouldBe` ["a.marr"]

    it "finds no duplicate in a plain list" $
      duplicates ["a.marr", "b.marr"] `shouldBe` []

-- ---------------------------------------------------------------------------
-- The properties
-- ---------------------------------------------------------------------------

-- | The formatting of a source, which every property below starts from.
fmt :: T.Text -> T.Text
fmt src = case formatText "<test>" src of
  Left err -> error ("fmt failed: " <> T.unpack (T.pack (show err)))
  Right out -> out

keepsAst :: T.Text -> Expectation
keepsAst src = case (parseFromTextInfo "<test>" chunk src, parseFromTextInfo "<test>" chunk (fmt src)) of
  (Right original, Right formatted) -> pretty formatted `shouldBe` pretty original
  (Left err, _) -> expectationFailure ("the sample does not parse: " <> show err)
  (_, Left err) -> expectationFailure ("the formatted text does not parse: " <> show err)

keepsTokens :: T.Text -> Expectation
keepsTokens src = case (parseTokens src, parseTokens (fmt src)) of
  (Right original, Right formatted) ->
    map ltToken formatted `shouldBe` map ltToken original
  (Left err, _) -> expectationFailure ("the sample does not lex: " <> err)
  (_, Left err) -> expectationFailure ("the formatted text does not lex: " <> err)

-- | Every comment of the source is in the output, in the same order.  The
--   lexer skips comments, so they are read from the text itself: a line that
--   starts with @//|@ and a block that starts with @/|@.
keepsComments :: T.Text -> Expectation
keepsComments src = comments (fmt src) `shouldBe` comments src

comments :: T.Text -> [T.Text]
comments = filter isComment . map T.stripStart . T.lines
  where
    isComment line = "//|" `T.isPrefixOf` line
      || "/|" `T.isPrefixOf` line && not ("/|\\" `T.isPrefixOf` line) && not ("/||" `T.isPrefixOf` line)

cleanEnding :: T.Text -> Expectation
cleanEnding src = do
  let out = fmt src
      ls = T.lines out
  ls `shouldSatisfy` (not . null)
  last ls `shouldSatisfy` (not . T.null)
  out `shouldSatisfy` (not . T.isSuffixOf "\n")
  mapM_ (\line -> line `shouldSatisfy` (not . T.isSuffixOf " ")) ls

-- | No line passes the width.  A comment is copied byte for byte and is the
--   one line that may: there is no place to break it (D2, D17).
withinWidth :: T.Text -> Expectation
withinWidth src = mapM_ check (T.lines (fmt src))
  where
    check line = do
      let stripped = T.stripStart line
          isComment = "//|" `T.isPrefixOf` stripped
            || "/|" `T.isPrefixOf` stripped
      (T.length line <= 90 || isComment) `shouldBe` True

-- | A shape test: the source and the canonical text it must become, written as
--   lines so that the cases read like the design note.
shapeCase :: (String, [T.Text], [T.Text]) -> Spec
shapeCase (name, src, want) = it name $ fmt (srcText src) `shouldBe` srcText want
  where
    srcText = T.intercalate "\n"

shapes :: [(String, [T.Text], [T.Text])]
shapes =
  [ ( "keeps record shorthand and qualified export groups as written"
    , [ "module M [Base [map as keep] @tui Widgets [draw]]"
      , "import Base"
      , "import @tui Widgets"
      , ""
      , "funct f () : Int ="
      , "  val foo = 1;"
      , "  val r = #{foo; val foo = foo};"
      , "  r@foo"
      ]
    , [ "module M [Base [map as keep] @tui Widgets [draw]]"
      , "import Base"
      , "import @tui Widgets"
      , ""
      , "funct f () : Int = val foo = 1; val r = #{foo; val foo = foo}; r@foo"
      ]
    )
  , ( "formats a match record pattern with nested fields and a partial tail"
    , [ "module M"
      , ""
      , "type Point = #{val x : Int; val y : Int}"
      , "funct f (p Point) : Int ="
      , "  match p to"
      , "  | #{ x = a; y = b; ... } => + a b"
      ]
    , [ "module M"
      , ""
      , "type Point = #{val x : Int; val y : Int}"
      , "funct f (p Point) : Int = match p to | #{x = a; y = b; ...} => + a b"
      ]
    )
  , ( "keeps a qualified infix name in backticks"
    , [ "module M"
      , ""
      , "import Base"
      , ""
      , "funct f (a Int) (b Int) : Int = a `Base::plus` b `p::Base::times` 2"
      ]
    , [ "module M"
      , ""
      , "import Base"
      , ""
      , "funct f (a Int) (b Int) : Int = a `Base::plus` b `p::Base::times` 2"
      ]
    )
  , ( "keeps a field qualifier as written, including an omitted val"
    , [ "module M"
      , ""
      , "enum E | C (x Int) (val y Int) (var z Int)"
      , "type R = #{x Int; val y Int; var z Int}"
      , "funct f (r R) : Int ="
      , "  val q = #{r | x = 1; var z = 2};"
      , "  let #{x; val y} = q in y"
      ]
    , [ "module M"
      , ""
      , "enum E | C (x Int) (val y Int) (var z Int)"
      , "type R = #{x Int; val y Int; var z Int}"
      , "funct f (r R) : Int = val q = #{r | x = 1; var z = 2}; let #{x; val y} = q in y"
      ]
    )
  , ( "collapses a declaration that fits, however the author broke it"
    , [ "module M"
      , ""
      , "funct f (a Int) : Int ="
      , "  a"
      ]
    , [ "module M"
      , ""
      , "funct f (a Int) : Int = a"
      ]
    )
  , ( "A5: a condition that does not fit breaks before then"
    , [ "module M"
      , ""
      , "funct g (c Boolean) : Int ="
      , "  if someVeryLongConditionFunctionName withManyManyArguments 1 2 3 4 5 6 7 8 9 10 11 12 13 14 then 1 else 2"
      ]
    , [ "module M"
      , ""
      , "funct g (c Boolean) : Int ="
      , "  if someVeryLongConditionFunctionName withManyManyArguments 1 2 3 4 5 6 7 8 9 10 11 12 13"
      , "    14"
      , "  then"
      , "    1"
      , "  else"
      , "    2"
      ]
    )
  , ( "A2/A3: a block branch at +2, and an else if that collapses"
    , [ "module M"
      , ""
      , "funct g (c Boolean) : Int ="
      , "  var a = 0;"
      , "  if c then (a := 1; a := 2; a := 3; a := 4; a := 5; a := 6; a := 7; a := 8; 9) else if c then 3 else 4"
      ]
    , [ "module M"
      , ""
      , "funct g (c Boolean) : Int ="
      , "  var a = 0;"
      , "  if c then"
      , "    (a := 1; a := 2; a := 3; a := 4; a := 5; a := 6; a := 7; a := 8; 9)"
      , "  else if c then 3 else 4"
      ]
    )
  , ( "B1: arms share the line with to only when all of them fit"
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  match x to"
      , "  | #AlphaLongName => someFunctionWithManyArguments 1 2 3 4 5 6 7 8"
      , "  | #BetaLongName => someFunctionWithManyArguments 1 2 3 4 5 6 7 8"
      ]
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  match x to"
      , "  | #AlphaLongName => someFunctionWithManyArguments 1 2 3 4 5 6 7 8"
      , "  | #BetaLongName => someFunctionWithManyArguments 1 2 3 4 5 6 7 8"
      ]
    )
  , ( "B5: a subject that does not fit starts at +2 and to ends its last line"
    , [ "module M"
      , ""
      , "funct g (n Int) : Int ="
      , "  match someVeryLongFunctionNameHereWithManyArgumentsInIt someArgument 1 2 3 4 5 6 7 8 9 10 11 12 to"
      , "  | 0 => 1"
      , "  | _ => 2"
      ]
    , [ "module M"
      , ""
      , "funct g (n Int) : Int ="
      , "  match"
      , "    someVeryLongFunctionNameHereWithManyArgumentsInIt someArgument 1 2 3 4 5 6 7 8 9 10 11"
      , "      12 to | 0 => 1 | _ => 2"
      ]
    )
  , ( "B6: a comment before an arm puts every arm on its own line"
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  match x to"
      , "  //| why"
      , "  | 1 => 2"
      , "  | _ => 3"
      ]
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  match x to"
      , "  //| why"
      , "  | 1 => 2"
      , "  | _ => 3"
      ]
    )
  , ( "B8: an effect that does not fit pushes to to the base"
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  under SomeReallyExtraordinarilyLongEffectNameHere#[SomeVeryLongTypeName; AnotherVeryLongTypeNameHere; ThirdLongName] to x handle | then n => n"
      ]
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  under"
      , "    SomeReallyExtraordinarilyLongEffectNameHere#["
      , "      SomeVeryLongTypeName;"
      , "      AnotherVeryLongTypeNameHere;"
      , "      ThirdLongName"
      , "    ]"
      , "  to"
      , "    x"
      , "  handle | then n => n"
      ]
    )
  , ( "A1: an application the author split collapses when it fits"
    , [ "module M"
      , ""
      , "funct g () : Main () ="
      , "  sayn"
      , "    (1)"
      ]
    , [ "module M"
      , ""
      , "funct g () : Main () = sayn (1)"
      ]
    )
  , ( "A1: a binding the author split collapses when it fits"
    , [ "module M"
      , ""
      , "funct g () : Main () ="
      , "  val x ="
      , "    1;"
      , "  sayn x"
      ]
    , [ "module M"
      , ""
      , "funct g () : Main () = val x = 1; sayn x"
      ]
    )
  , ( "a lambda keeps { on its line and closes at its own column"
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  val k = {"
      , "    val z = someVeryLongFunctionName withManyArguments 1 2 3 4 5 6 7 8 9 10;"
      , "    + z x"
      , "  };"
      , "  k"
      ]
    , [ "module M"
      , ""
      , "funct g (x Int) : Int ="
      , "  val k = {"
      , "    val z = someVeryLongFunctionName withManyArguments 1 2 3 4 5 6 7 8 9 10; + z x"
      , "  };"
      , "  k"
      ]
    )
  , ( "§5.12: every arrow of a long function type stands at +2"
    , [ "module M"
      , ""
      , "funct f (a Int) : Int ="
      , "  val g : Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int = 1;"
      , "  g a"
      ]
    , [ "module M"
      , ""
      , "funct f (a Int) : Int ="
      , "  val g : Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int"
      , "    -> Int = 1;"
      , "  g a"
      ]
    )
  , ( "D35: a body that breaks keeps the lambda head on the = line"
    , [ "module M"
      , ""
      , "funct f [A] (a [A]) : Int ="
      , "  val g : Int -> [A] -> Int = {(i Int) (xs [A]) = someVeryLongFunctionNameWithManyArguments 1 2 3 4 5 6 7 8 9 10};"
      , "  g 1 a"
      ]
    , [ "module M"
      , ""
      , "funct f [A] (a [A]) : Int ="
      , "  val g : Int -> [A] -> Int = {(i Int) (xs [A]) ="
      , "    someVeryLongFunctionNameWithManyArguments 1 2 3 4 5 6 7 8 9 10"
      , "  };"
      , "  g 1 a"
      ]
    )
  , ( "D7: an operator stays with its left operand while the right one starts there"
    , [ "module M"
      , ""
      , "funct g (n Int) (cs [String]) : Either#[String; Int] ="
      , "  Left"
      , "    $"
      , "      regex_err n cs"
      , "        'a range has its lower bound above its upper bound, which is a long message'"
      ]
    , [ "module M"
      , ""
      , "funct g (n Int) (cs [String]) : Either#[String; Int] ="
      , "  Left $ regex_err n cs"
      , "    'a range has its lower bound above its upper bound, which is a long message'"
      ]
    )
  , ( "D7: a chain that does not fit puts each operand on its own line, the operator last"
    , [ "module M"
      , ""
      , "funct g (n Int) : String ="
      , "  x `++` a_function_name n 'a long string that carries the line past the width for sure indeed'"
      ]
    , [ "module M"
      , ""
      , "funct g (n Int) : String ="
      , "  x `++`"
      , "    a_function_name n 'a long string that carries the line past the width for sure indeed'"
      ]
    )
  , ( "D7: a chain is chopped only at its own operator, so a comparison stays whole"
    , [ "module M"
      , ""
      , "funct g (rest Bytes) : Boolean ="
      , "  length_of_whole rest `==` other_value `&&` (byte_at rest 0 `==` 13) `&&` (byte_at rest 1 `==` 10)"
      ]
    , [ "module M"
      , ""
      , "funct g (rest Bytes) : Boolean ="
      , "  length_of_whole rest `==` other_value `&&`"
      , "    (byte_at rest 0 `==` 13) `&&`"
      , "    (byte_at rest 1 `==` 10)"
      ]
    )
  , ( "D7: a chain that is an operand of $ starts on the operator's line"
    , [ "module M"
      , ""
      , "funct g () : Int ="
      , "  go a b c $ first_operand_long_name `++` second_operand_long_name `++` third_operand_long_name `++` fourth_operand_long_name"
      ]
    , [ "module M"
      , ""
      , "funct g () : Int ="
      , "  go a b c"
      , "    $ first_operand_long_name `++`"
      , "      second_operand_long_name `++`"
      , "      third_operand_long_name `++`"
      , "      fourth_operand_long_name"
      ]
    )
  , ( "D7: an operator starts a line when that makes its whole operand one line"
    , [ "module M"
      , ""
      , "funct g (n Int) : Int ="
      , "  some_function_name_with_a_long_name first_argument second_argument $ another_function_name one two three"
      ]
    , [ "module M"
      , ""
      , "funct g (n Int) : Int ="
      , "  some_function_name_with_a_long_name first_argument second_argument"
      , "    $ another_function_name one two three"
      ]
    )
  , ( "nested tuple patterns keep their grouping"
    , [ "module M"
      , ""
      , "funct f (p ((Int, Int), Int)) : Int ="
      , "  match p to"
      , "  | ((a, b), c) => a"
      ]
    , [ "module M"
      , ""
      , "funct f (p ((Int, Int), Int)) : Int = match p to | ((a, b), c) => a"
      ]
    )
  , ( "match on a unit subject formats the unit literal"
    , [ "module M"
      , ""
      , "funct f () : Int ="
      , "  match () to | _ => 1"
      ]
    , [ "module M"
      , ""
      , "funct f () : Int = match () to | _ => 1"
      ]
    )
  , ( "doc comments stay above the module header and record fields"
    , [ "//| Module doc."
      , "module M"
      , ""
      , "//| Record doc."
      , "type Point = #{"
      , "  //| X doc."
      , "  var x : Int;"
      , "  //| Y doc."
      , "  var y : Int;"
      , "}"
      ]
    , [ "//| Module doc."
      , "module M"
      , ""
      , "//| Record doc."
      , "type Point = #{"
      , "  //| X doc."
      , "  var x : Int;"
      , "  //| Y doc."
      , "  var y : Int;"
      , "}"
      ]
    )
  , ( "foreign and using declarations take their canonical layout"
    , [ "module M"
      , "import @native"
      , "opaque type Box [T]=[T]"
      , "foreign 'sqlite' effect Db"
      , " 'sqlite3_open' as open : String -> Db;"
      , " 'sqlite3_close' as close : Db -> CInt32"
      , "end"
      , "foreign 'sqlite' type Db close"
      , "funct f (x CInt32) : CDouble ="
      , " using h = open () in x"
      ]
    , [ "module M"
      , "import @native"
      , "opaque type Box [T] = [T]"
      , "foreign 'sqlite' effect Db"
      , "  'sqlite3_open' as open : String -> Db;"
      , "  'sqlite3_close' as close : Db -> CInt32"
      , "end"
      , "foreign 'sqlite' type Db close"
      , "funct f (x CInt32) : CDouble = using h = open () in x"
      ]
    )
  ]

-- ---------------------------------------------------------------------------
-- The samples
-- ---------------------------------------------------------------------------

-- | A construct from every family: the header and its lists, the declarations,
--   a signature that fits and one that does not, every expression with a fixed
--   shape (D12, D13, D30), comments in every gap, and blank lines.
corpus :: [T.Text]
corpus = [header, decls, newSyntax, importSyntax, exportGroups, expressions, collectionLiterals, commentsEverywhere, oneLine, fieldQualifiers, recordShorthand, moduleVals, recordPatterns]

-- | Record patterns in match clauses, aliases, guards, and qualified infix
--   names including the adjacent operand case.
recordPatterns :: T.Text
recordPatterns = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "type Box = #{var x Int; val y #{a Int; b Int}}"
  , ""
  , "funct f (b Box) : Int ="
  , "  match b to"
  , "  | #{x = n as whole; y = #{a; b = 2}; ...} if true => n"
  , "  | #{x; y} => x"
  , "  | _ => 0"
  , ""
  , "funct h (a Int) (b Int) : Int = a`Base::op`b`p::Base::op`0"
  ]

-- | The collection literals of 0.3.0.6: range, comprehension and spread,
--   with comments inside the new syntactic forms.
collectionLiterals :: T.Text
collectionLiterals = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "funct main () : {Output; Error} () ="
  , "  sayn [0, 1; 5];"
  , "  sayn [0.0, 0.5; 1.0];"
  , "  //| before the comprehension"
  , "  sayn [ x `+` 1 | x in [1, 2, 3] if x `<` 3 ];"
  , "  sayn [ n | #{n} in [#{n = 1}, #{n = 2}] ];"
  , "  sayn [ y | x in [1, 2] if x `<` 2 | y in [x, 3] if y `>` 1 ];"
  , "  //| before the spread"
  , "  sayn [... [1, 2], ... [3], 4];"
  , "  sayn ["
  , "    ... [1, 2],"
  , "    3,"
  , "  ]"
  ]

-- | Every import form of the 0.3.0.2 surface, so formatting keeps each one.
importSyntax :: T.Text
importSyntax = T.unlines
  [ "module M"
  , "import Base"
  , "import Base [map filter as keep]"
  , "import Base as B [map]"
  , "import Base [_]"
  , "import @native"
  , "import @native Numbers"
  , "import @native Numbers [+]"
  , "import @native Numbers [_]"
  , "import @tui"
  , "import @tui Widgets [draw]"
  , "import @tui as T Widgets as W [_]"
  , "import @tui 'widgets/buttons/' [Buttons [_] Util]"
  , "import 'lib' [Base [_] Util]"
  , ""
  , "funct main () : Int = 1"
  ]

-- | Every place a field qualifier may be omitted, next to one that writes it.
fieldQualifiers :: T.Text
fieldQualifiers = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "enum Point"
  , "  | IPoint (x Int) (y Int)"
  , "  | FPoint (val x Float) (var y Float)"
  , ""
  , "type Rec = #{x Int; y Int; var n Int; imm k Int}"
  , "type Boxed = Maybe#[#{x Int; y Int}]"
  , "type Holder = #{val inner #{x Int; var n Int}}"
  , ""
  , "funct pick (r Rec) : Int ="
  , "  let #{x; var n} = r in x"
  , ""
  , "funct main () : {Output} () ="
  , "  val r = #{x = 1; y = 2; var n = 3; imm k = 4};"
  , "  val u = #{r | x = 5; var n = 6};"
  , "  sayn u"
  ]

-- | Qualified export groups, including a package group.
exportGroups :: T.Text
exportGroups = T.unlines
  [ "module M ["
  , "  Base"
  , "  Base [map filter as keep]"
  , "  @tui Widgets [funct draw]"
  , "]"
  , "import Base"
  , "import @tui Widgets"
  ]

-- | Record shorthand fields, with and without a qualifier.
recordShorthand :: T.Text
recordShorthand = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "funct main () : {Output} () ="
  , "  val foo = 1;"
  , "  val bar = 2;"
  , "  val r = #{foo; val bar; var baz = 3};"
  , "  sayn r"
  ]

-- | Top-level constants and their export/import kind.
moduleVals :: T.Text
moduleVals = T.unlines
  [ "module M [val answer]"
  , "import @native"
  , ""
  , "module val answer : Int = 42"
  , "module val label : String = 'ok'"
  ]

header :: T.Text
header = T.unlines
  [ "module Main [run helper]"
  , "import @native"
  , "import Arrays [length empty head]"
  , ""
  , "row Io = {Input; Output}"
  , ""
  , "funct run () : Io () = ()"
  , ""
  , "funct helper (a Int) : Int = a"
  ]

decls :: T.Text
decls = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "type Pair = #{val fst Int; val snd Int}"
  , "type Wide = #{val alpha Int; val beta Int; val gamma Int; val delta Int; val epsilon Int; val zeta Int}"
  , "enum Maybe [T] | None | Some (val value T)"
  , "enum Tiny | A | B"
  , "effect Loop [T]"
  , "  continue : () -> ();"
  , "  break : `T -> `T"
  , "end"
  , ""
  , "funct map [A B] (f A -> B) (xs [A]) : [B] ="
  , "  match xs to"
  , "  | [] => []"
  , "  | [x; rest] => f x :: map f rest"
  ]

newSyntax :: T.Text
newSyntax = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "opaque type Id = Int"
  , "opaque type Box [T] = [T]"
  , "foreign 'sqlite' effect Db"
  , "  'sqlite3_open' as open : String -> (Db, String);"
  , "  'sqlite3_close' as close : Db -> CInt32"
  , "end"
  , "foreign 'db' type Db close"
  , ""
  , "funct f (x CInt32) : CDouble ="
  , "  using h = open () in x"
  ]

expressions :: T.Text
expressions = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "funct cond (a Int) : Int ="
  , "  if a `==` 0 then 1"
  , "  else if a `>` 0 then 2"
  , "  else 3"
  , ""
  , "funct short (a Int) : Int = if a `==` 0 then 1 else 2"
  , ""
  , "funct hand (a Int) : Int ="
  , "  under Error to a"
  , "  handle"
  , "  | error e => 0"
  , "  | then n => n"
  , ""
  , "funct bound (a Int) : Int ="
  , "  let x = a in x"
  , ""
  , "funct block (a Int) : Int ="
  , "  (val x = a;"
  , "   x)"
  , ""
  , "funct touch (p #{val x Int}) : #{val x Int} ="
  , "  #{p | val x = + p@x 1}"
  , ""
  , "funct vals () : () ="
  , "  val xs = [1, 2, 3];"
  , "  val m = #{val a = 1};"
  , "  sayn (show (length xs));"
  , "  sayn (show m@a);"
  , "  sayn (show (-3.5));"
  , "  sayn (show (-0x10))"
  , ""
  , "funct recursive (n Int) : Int ="
  , "  val rec fact : Int -> Int = {(k Int) = if k `==` 0 then 1 else k `*` fact (k `-` 1)};"
  , "  let rec loop = {(k Int) = if k `==` 0 then n else loop (k `-` 1)} in"
  , "  + (fact n) (loop 3)"
  , ""
  , "funct ops (a Int) : Int ="
  , "  a +"
  , "    1"
  ]

-- | A comment before a declaration, inside a body, after a statement on the
--   same line, between statements, and one block comment.  Blank lines around
--   them tell the formatter where a comment belongs.
commentsEverywhere :: T.Text
commentsEverywhere = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "//| The function."
  , "//| A second line."
  , "funct f (a Int) : Int ="
  , "  //| At the start of the body."
  , "  val x = a; //| After the statement."
  , "  //| Between the statements."
  , "  x"
  , ""
  , "/| A block comment."
  , "   It keeps its interior. |\\"
  , "type T = #{val a Int}"
  , ""
  , "//| The last comment."
  ]

-- | A whole declaration on one line, which is the shape D10 asks for when the
--   body fits: the formatter joins what the author split.
oneLine :: T.Text
oneLine = T.unlines
  [ "module M"
  , "import @native"
  , ""
  , "funct f (a Int) : Int ="
  , "  a"
  , ""
  , "funct g (a Int) : Int ="
  , "  if a `==` 0 then 1 else 2"
  ]

-- | A file the formatter rewrites: the `=` at the end of a split signature,
--   a one-line body, and a line with a trailing space.
nonCanonical :: T.Text
nonCanonical = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct f (a Int) : Int "
  , "  = if a `==` 0 then 1 else 2"
  ]

broken :: T.Text
broken = T.unlines
  [ "module Main"
  , "import @native"
  , ""
  , "funct b () : Int ="
  , "  @"
  ]

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

withExe :: (FilePath -> IO ()) -> IO ()
withExe action = do
  fromEnv <- lookupEnv "MARRAN_EXE"
  found <- case fromEnv of
    Just path -> pure (Just path)
    Nothing -> findExecutable "marran"
  case found of
    Nothing -> pendingWith "set MARRAN_EXE to a built marran to run the fmt command tests"
    Just path -> action path

-- | Write a source as UTF-8 bytes.  The file a formatter reads is bytes, and
--   a text-mode write on Windows would turn every line into CRLF, which is not
--   the canonical layout.
writeSource :: FilePath -> T.Text -> IO ()
writeSource path = BS.writeFile path . TE.encodeUtf8

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp "marran-fmt-"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removeDirectoryRecursive path
