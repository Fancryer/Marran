{-# LANGUAGE OverloadedStrings #-}

-- | The type and effect names the language provides by itself.
--
--   The checker, the typo suggester, the editor's hover and the semantic
--   tokens all need the same spellings.  Keeping one table here means a name
--   cannot be a type to one reader and an unknown word to another.
module BuiltinNames
  ( typeNames
  , effectNames
  , rowNames
  , description
  , isTypeName
  , isEffectName
  , isRowName
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import CScalar (cScalarNames)

-- | The type names an expression or a signature may use without a
--   declaration.  @Nil@ is also the list constructor, so a reader of a value
--   position must not take it for a type; the name is still a built-in type
--   when it appears in a type position.
typeNames :: [Text]
typeNames = ["Int", "Float", "Boolean", "String", "Bytes", "Nil", "Nothing"]
  <> map fst cScalarNames

-- | The effects the language itself provides.  A declared effect is an
--   ordinary declaration and does not belong here.
effectNames :: [Text]
effectNames =
  [ "Input", "Output", "Env", "File", "Random", "Time", "System", "Error"
  , "Process", "Net"
  , "Var", "Read", "Rebind", "Cell"
  ]

-- | The row aliases the language itself provides.  They are visible in every
--   module without a declaration; a local @row@ declaration of the same name
--   wins over the built-in spelling.
rowNames :: [Text]
rowNames = ["Mutation", "Io", "Main"]

-- | One short line for a hover.  The wording follows the guide's tables, so
--   the editor and the guide do not describe a type in two different ways.
description :: Text -> Maybe Text
description name = Map.lookup name descriptions

descriptions :: Map Text Text
descriptions = Map.fromList
  [ ("Int", "whole numbers, without a bound")
  , ("Float", "decimal floating-point numbers")
  , ("Boolean", "truth values")
  , ("String", "text")
  , ("Bytes", "an opaque, contiguous byte string")
  , ("Nil", "the unit type, written ()")
  , ("Nothing", "the bottom type, a subtype of every type")
  , ("CInt8", "an 8-bit signed C integer")
  , ("CInt16", "a 16-bit signed C integer")
  , ("CInt32", "a 32-bit signed C integer")
  , ("CInt64", "a 64-bit signed C integer")
  , ("CUInt8", "an 8-bit unsigned C integer")
  , ("CUInt16", "a 16-bit unsigned C integer")
  , ("CUInt32", "a 32-bit unsigned C integer")
  , ("CUInt64", "a 64-bit unsigned C integer")
  , ("CSize", "C's size type")
  , ("CFloat", "a C float")
  , ("CDouble", "a C double")
  , ("Input", "reads text from the input")
  , ("Output", "writes text to the output")
  , ("Env", "environment variables")
  , ("File", "files and directories")
  , ("Random", "random numbers")
  , ("Time", "clocks and sleeping")
  , ("System", "program arguments, the hostname and exit")
  , ("Error", "failures a handler can catch")
  , ("Process", "child processes")
  , ("Net", "TCP connections and name resolution")
  , ("Var", "a mutable binding")
  , ("Read", "a read of a mutable binding")
  , ("Rebind", "a rebind of a mutable binding")
  , ("Cell", "a mutable cell")
  , ("Mutation", "row alias {Var; Cell; Read; Rebind}")
  , ("Io", "row alias {Input; Output}")
  , ("Main", "open row alias {...Mutation; ...Io | `R}")
  ]

isTypeName :: Text -> Bool
isTypeName name = name `elem` typeNames

isEffectName :: Text -> Bool
isEffectName name = name `elem` effectNames

isRowName :: Text -> Bool
isRowName name = name `elem` rowNames
