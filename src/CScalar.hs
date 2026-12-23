{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The C scalar types of the FFI boundary.  They are shared by the surface
--   syntax and the core types so both print and compare them the same way.
module CScalar (
    CScalar(..)
  , CScalarValue(..)
  , cScalarName
  , cScalarNames
  , cScalarStem
  , cScalarIsFloat
  , cScalarConversionNames
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Sexp (Sexp(..))
import Utils (Pretty(..))

data CScalar =
    CInt8
  | CInt16
  | CInt32
  | CInt64
  | CUInt8
  | CUInt16
  | CUInt32
  | CUInt64
  | CSize
  | CFloat
  | CDouble
  deriving (Show, Ord, Eq, Enum, Bounded, Generic)

instance Sexp CScalar where sexp = show

-- | The run-time payload of a C scalar: an exact integer in the target
--   range, or an IEEE value.  The type constructor keeps the two apart.
data CScalarValue
  = CScalarInteger Integer
  | CScalarFloating Double
  deriving (Show, Ord, Eq, Generic)

instance Sexp CScalarValue where sexp = show

instance Pretty CScalarValue where
  pretty = \case
    CScalarInteger i -> T.pack (show i)
    CScalarFloating d -> T.pack (show d)

instance Pretty CScalar where
  pretty = \case
    CInt8 -> "CInt8"
    CInt16 -> "CInt16"
    CInt32 -> "CInt32"
    CInt64 -> "CInt64"
    CUInt8 -> "CUInt8"
    CUInt16 -> "CUInt16"
    CUInt32 -> "CUInt32"
    CUInt64 -> "CUInt64"
    CSize -> "CSize"
    CFloat -> "CFloat"
    CDouble -> "CDouble"

cScalarNames :: [(Text, CScalar)]
cScalarNames =
  [ ("CInt8", CInt8)
  , ("CInt16", CInt16)
  , ("CInt32", CInt32)
  , ("CInt64", CInt64)
  , ("CUInt8", CUInt8)
  , ("CUInt16", CUInt16)
  , ("CUInt32", CUInt32)
  , ("CUInt64", CUInt64)
  , ("CSize", CSize)
  , ("CFloat", CFloat)
  , ("CDouble", CDouble)
  ]

cScalarName :: Text -> Maybe CScalar
cScalarName n = lookup n cScalarNames

-- | The lowercase stem used in conversion names: @CInt32@ gives @int32@,
--   @CSize@ gives @size@.
cScalarStem :: CScalar -> Text
cScalarStem = \case
  CInt8 -> "int8"
  CInt16 -> "int16"
  CInt32 -> "int32"
  CInt64 -> "int64"
  CUInt8 -> "uint8"
  CUInt16 -> "uint16"
  CUInt32 -> "uint32"
  CUInt64 -> "uint64"
  CSize -> "size"
  CFloat -> "float"
  CDouble -> "double"

cScalarIsFloat :: CScalar -> Bool
cScalarIsFloat c = c == CFloat || c == CDouble

-- | The two conversion built-ins of a C scalar type, in the order
--   @(to_c, from_c)@.
cScalarConversionNames :: CScalar -> (Text, Text)
cScalarConversionNames c
  | cScalarIsFloat c =
      ("c" <> stem <> "_of_float", "float_of_c" <> stem)
  | otherwise =
      ("c" <> stem <> "_of_int", "int_of_c" <> stem)
  where
    stem = cScalarStem c
