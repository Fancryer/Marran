{-# LANGUAGE OverloadedStrings #-}

-- | Hover descriptions and examples for native declarations.
--
--   The native table in 'Builtins' carries the names and kinds; this module
--   carries the prose and ordered example blocks that belong to a name's
--   hover.  Entries are optional: an absent entry simply leaves the hover with
--   only its signature and @Defined in@ line.
module NativeDocs
  ( NativeBlock(..)
  , description
  , examples
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

data NativeBlock
  = NativeCode Text
  | NativeText Text
  deriving (Eq, Show)

description :: Text -> Maybe Text
description name = Map.lookup name descriptions

examples :: Text -> [NativeBlock]
examples name = Map.findWithDefault [] name exampleTable

descriptions :: Map Text Text
descriptions = Map.fromList
  [ ("pred", "decrements a whole number")
  , ("map", "applies a function to every element of an array")
  , ("sayn", "writes a value followed by a newline to the output")
  ]

exampleTable :: Map Text [NativeBlock]
exampleTable = Map.fromList
  [ ( "pred"
    , [ NativeCode "pred 1"
      , NativeText "0"
      ]
    )
  , ( "sayn"
    , [ NativeCode "sayn 42"
      , NativeText "42"
      ]
    )
  ]
