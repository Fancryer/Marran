{-# LANGUAGE OverloadedStrings #-}

module DocsSpec (docsSpec) where

import qualified Data.Text as T
import Control.Monad.Except (runExceptT)
import Control.Monad.State.Lazy (evalState)
import Test.Hspec
import Text.Megaparsec (SourcePos(..), unPos)

import Ast (topLevelDoc, topLevelSpan)
import qualified Ast
import Docs
import Elaborator (elaborateProgram, initialElabState)
import Lexer (Comment(..), CommentKind(..), LToken(..), Token(..))
import Loader (loadModuleText)
import Module (Module(..), ModuleHeader(..), Program(..), Unit(..), moduleAt)
import Parser (chunk, parseFromTextInfoWithComments, parseTokensNamed)
import Span (Span(..))
import qualified Types

docsSpec :: Spec
docsSpec = describe "documentation comments" $ do
  it "keeps comments in the lexer side channel without changing tokens" $ do
    let src = T.unlines
          [ "module Demo"
          , "//| line one"
          , "/| block |\\"
          , "funct f () : String = '//| not a comment'"
          ]
    toks <- either (\e -> expectationFailure e >> error "unreachable") pure
      (parseTokensNamed "demo.marr" src)
    (_, _, comments) <- parseOk src
    length toks `shouldSatisfy` (> 0)
    map cmKind comments `shouldBe` [LineComment, BlockComment]
    map cmBody comments `shouldBe` [" line one", " block "]

  it "reads documentation from CRLF source without a trailing carriage return" $ do
    let src = T.replace "\n" "\r\n" $ T.unlines
          [ "module Demo"
          , "//| First line."
          , "//| Second line."
          , "funct f () : () = ()"
          ]
    (m, toks, cs) <- parseOk src
    let sp = topLevelSpan (head (modDecls m))
    docAt (docGroups toks cs) (spanStartLine sp, spanStartColumn sp)
      `shouldBe` Just "First line.\nSecond line."

  it "attaches a line-comment run to the declaration below it" $ do
    let src = T.unlines
          [ "module Demo"
          , "//| First line."
          , "//|"
          , "//| Second line."
          , "funct f () : () = ()"
          ]
    (m, toks, cs) <- parseOk src
    let groups = docGroups toks cs
        sp = topLevelSpan (head (modDecls m))
    docAt groups (spanStartLine sp, spanStartColumn sp)
      `shouldBe` Just "First line.\n\nSecond line."

  it "breaks attachment on a blank line" $ do
    let src = T.unlines
          [ "module Demo"
          , "//| Ordinary now."
          , ""
          , "funct f () : () = ()"
          ]
    (m, toks, cs) <- parseOk src
    let sp = topLevelSpan (head (modDecls m))
    docAt (docGroups toks cs) (spanStartLine sp, spanStartColumn sp)
      `shouldBe` Nothing

  it "attaches a block comment and removes its delimiters" $ do
    let src = T.unlines
          [ "module Demo"
          , "/| Block text"
          , "   second line |\\"
          , "funct f () : () = ()"
          ]
    (m, toks, cs) <- parseOk src
    let sp = topLevelSpan (head (modDecls m))
    docAt (docGroups toks cs) (spanStartLine sp, spanStartColumn sp)
      `shouldBe` Just " Block text\n   second line "

  it "uses the nearest group when a line run and a block comment meet" $ do
    let src = T.unlines
          [ "module Demo"
          , "//| line group"
          , "/| block group |\\"
          , "funct f () : () = ()"
          , ""
          , "/| outer block |\\"
          , "//| inner line"
          , "funct g () : () = ()"
          ]
    (m, toks, cs) <- parseOk src
    let groups = docGroups toks cs
        [f, g] = modDecls m
        fsp = topLevelSpan f
        gsp = topLevelSpan g
    docAt groups (spanStartLine fsp, spanStartColumn fsp)
      `shouldBe` Just " block group "
    docAt groups (spanStartLine gsp, spanStartColumn gsp)
      `shouldBe` Just "inner line"

  it "keeps trailing and body comments ordinary" $ do
    let src = T.unlines
          [ "module Demo"
          , "funct f () : Int = 1 //| trailing"
          , "funct g () : Int = ("
          , "  //| inside a body"
          , "  2"
          , ")"
          ]
    (m, toks, cs) <- parseOk src
    let groups = docGroups toks cs
        [f, g] = modDecls m
        fsp = topLevelSpan f
        gsp = topLevelSpan g
    docAt groups (spanStartLine fsp, spanStartColumn fsp) `shouldBe` Nothing
    docAt groups (spanStartLine gsp, spanStartColumn gsp) `shouldBe` Nothing

  it "attaches docs to enum cases and effect operations separately" $ do
    let src = T.unlines
          [ "module Demo"
          , "//| Enum doc."
          , "enum Color"
          , "//| Red doc."
          , "| Red"
          , "| Blue"
          , "//| Effect doc."
          , "effect Ping"
          , "//| ping doc."
          , "ping : () -> ()"
          , "end"
          ]
    (m, toks, cs) <- parseOk src
    let groups = docGroups toks cs
        [en, ef] = modDecls m
        esp = topLevelSpan en
        efsp = topLevelSpan ef
        red = tokenAnchor "Red" toks
        blue = tokenAnchor "Blue" toks
        ping = tokenAnchor "ping" toks
    docAt groups (spanStartLine esp, spanStartColumn esp) `shouldBe` Just "Enum doc."
    docAt groups (spanStartLine efsp, spanStartColumn efsp) `shouldBe` Just "Effect doc."
    docAt groups red `shouldBe` Just "Red doc."
    docAt groups blue `shouldBe` Nothing
    docAt groups ping `shouldBe` Just "ping doc."

  it "attaches docs to module headers and record fields" $ do
    let src = T.unlines
          [ "//| Module doc."
          , "module Demo"
          , "type Point = #{"
          , "  //| X doc."
          , "  val x : Int;"
          , "  val y : Int;"
          , "}"
          ]
    (m, toks, cs) <- parseOk src
    let groups = docGroups toks cs
        hsp = mhSpan (modHeader m)
        x = tokenAnchor "x" toks
        y = tokenAnchor "y" toks
    docAt groups (spanStartLine hsp, spanStartColumn hsp) `shouldBe` Just "Module doc."
    docAt groups x `shouldBe` Just "X doc."
    docAt groups y `shouldBe` Nothing

  it "carries attached docs through loading and elaboration" $ do
    let src = T.unlines
          [ "//| Module doc."
          , "module Demo"
          , ""
          , "//| Value doc."
          , "funct value () : Int = 1"
          , ""
          , "//| Enum doc."
          , "enum Color"
          , "//| Red doc."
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
    loaded <- loadModuleText "demo.marr" src
    parsed <- case loaded of
      Left e -> expectationFailure (show e) >> error "unreachable"
      Right p -> pure p
    m <- case moduleAt parsed "demo.marr" of
      Nothing -> expectationFailure "module missing" >> error "unreachable"
      Just m -> pure m
    mhDoc (modHeader m) `shouldBe` Just "Module doc."
    let docs = map topLevelDoc (modDecls m)
    docs `shouldBe` [Just "Value doc.", Just "Enum doc.", Just "Effect doc.", Just "Record doc."]
    case modDecls m of
      [_, Ast.EnumDef _ _ _ cases _, _, Ast.TypeDef _ _ _ (Ast.TRecord (Ast.RecordTyp props)) _] -> do
        map (\(Ast.EnumCase _ _ _ d) -> d) cases `shouldBe` [Just "Red doc.", Nothing]
        map (\(Ast.RecordTypProp _ _ _ _ d) -> d) props `shouldBe` [Just "X doc.", Nothing]
      _ -> expectationFailure "unexpected declarations"
    case modDecls m of
      [_, _, Ast.EffectDef _ _ _ ops _, _] ->
        map (\(Ast.EffectOp _ _ _ d) -> d) ops `shouldBe` [Just "ping doc."]
      _ -> expectationFailure "unexpected effect"
    elaborated <- case evalState (runExceptT (elaborateProgram parsed)) initialElabState of
      Left e -> expectationFailure (show e) >> error "unreachable"
      Right p -> pure p
    em <- case moduleAt elaborated "demo.marr" of
      Nothing -> expectationFailure "elaborated module missing" >> error "unreachable"
      Just m -> pure m
    mhDoc (modHeader em) `shouldBe` Just "Module doc."
    case modDecls em of
      [ Types.SFunctDef _ _ fd, Types.SEnumDef _ enumDef ed, Types.SEffDef _ effDef efD, Types.STypeDef _ _ _ (Types.TRecord props _) td ] -> do
        fd `shouldBe` Just "Value doc."
        ed `shouldBe` Just "Enum doc."
        map Types.enumCaseDoc (Types.enumCases enumDef) `shouldBe` [Just "Red doc.", Nothing]
        efD `shouldBe` Just "Effect doc."
        Types.effDoc effDef `shouldBe` Just "Effect doc."
        Types.effOpDoc effDef "ping" `shouldBe` Just "ping doc."
        td `shouldBe` Just "Record doc."
        map Types.tDoc props `shouldBe` [Just "X doc.", Nothing]
      _ -> expectationFailure "unexpected elaborated declarations"

  where
    parseOk src = do
      case parseFromTextInfoWithComments "demo.marr" chunk src of
        Left info -> expectationFailure (show info) >> error "unreachable"
        Right (m, toks, cs) -> pure (m, toks, cs)

    tokenAnchor name toks =
      case [ (unPos (sourceLine p), unPos (sourceColumn p))
           | LToken p (TName n) <- toks
           , n == name
           ] of
        pos : _ -> pos
        [] -> error ("missing token " <> T.unpack name)
