{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes        #-}

module Language.C.Constant (
  Constant (..),
  CIntegerConstant(..),
  CFloatingConstant(..),
  constantType,
  integerConstantVal,
  floatingConstantVal,
  constantInteger,
  integerConstantMap,
  integerConstantZip,
  integerConstantZip',
  integerConstant,
  floatingConstant,
  floatingConstantBits,
  oneConstant,
  zeroConstant,
) where

import           Control.Applicative (Alternative (empty))
import           Data.Bits           (Bits)
import           Data.Int            (Int32, Int64, Int8)
import qualified Data.Text           as T
import           Data.Word           (Word32, Word64, Word8)
import           GHC.Float           (castDoubleToWord64)
import           Language.C.Type     (CType (AggregateType, ArrayType, CharacterType, FloatingType, FunctionType, IntegerType, PointerType, VoidType),
                                      CharacterKind (..),
                                      FloatingRank (DoubleRank),
                                      IntegerRank (..), Signedness (..))
import           Pretty              (PrettyPrinter (..))

data Constant
  = IntegerConstant CIntegerConstant
  | FloatingConstant CFloatingConstant
  deriving (Show, Eq, Ord)

data CIntegerConstant
  = CInt   Int32
  | CChar  Int8
  | CUChar Word8
  | CLong  Int64
  | CUInt  Word32
  | CULong Word64
  deriving (Show, Eq, Ord)

newtype CFloatingConstant
  = CDouble Double
  deriving (Show, Eq, Ord)

constantType :: Constant -> CType
constantType (IntegerConstant (CInt _))     = IntegerType IntRank  Signed
constantType (IntegerConstant (CChar _))    = CharacterType PlainCharacter
constantType (IntegerConstant (CUChar _))   = CharacterType UnsignedCharacter
constantType (IntegerConstant (CUInt _))    = IntegerType IntRank  Unsigned
constantType (IntegerConstant (CLong _))    = IntegerType LongRank Signed
constantType (IntegerConstant (CULong _))   = IntegerType LongRank Unsigned
constantType (FloatingConstant (CDouble _)) = FloatingType DoubleRank

integerConstantVal :: Integral a => CIntegerConstant -> a
integerConstantVal (CInt v)   = fromIntegral v
integerConstantVal (CChar v)  = fromIntegral v
integerConstantVal (CUChar v) = fromIntegral v
integerConstantVal (CUInt v)  = fromIntegral v
integerConstantVal (CLong v)  = fromIntegral v
integerConstantVal (CULong v) = fromIntegral v

floatingConstantVal :: CFloatingConstant -> Double
floatingConstantVal (CDouble value) = value

floatingConstantBits ::  CFloatingConstant -> Word64
floatingConstantBits (CDouble value) = castDoubleToWord64 value

constantInteger :: CIntegerConstant -> Integer
constantInteger = integerConstantVal

integerConstantMap :: (forall a. (Integral a, Bits a) => a -> a) -> CIntegerConstant -> CIntegerConstant
integerConstantMap f (CInt v)   = CInt   (f v)
integerConstantMap f (CChar v)  = CChar  (f v)
integerConstantMap f (CUChar v) = CUChar (f v)
integerConstantMap f (CUInt v)  = CUInt  (f v)
integerConstantMap f (CLong v)  = CLong  (f v)
integerConstantMap f (CULong v) = CULong (f v)

integerConstantZip :: (Applicative f, Alternative f) =>
  (forall a. (Integral a, Bits a) => a -> a -> f a) -> CIntegerConstant -> CIntegerConstant -> f CIntegerConstant
integerConstantZip f (CInt v1)   (CInt v2)   = CInt <$> f v1 v2
integerConstantZip f (CChar v1)  (CChar v2)  = CChar <$> f v1 v2
integerConstantZip f (CUChar v1) (CUChar v2) = CUChar <$> f v1 v2
integerConstantZip f (CUInt v1)  (CUInt v2)  = CUInt <$> f v1 v2
integerConstantZip f (CLong v1)  (CLong v2)  = CLong <$> f v1 v2
integerConstantZip f (CULong v1) (CULong v2) = CULong <$> f v1 v2
integerConstantZip _ _ _                     = empty

integerConstantZip' :: (Applicative f, Alternative f) =>
  (forall a. (Num a, Bits a) => a -> a -> a) -> CIntegerConstant -> CIntegerConstant -> f CIntegerConstant
integerConstantZip' f = integerConstantZip ((pure .) . f)


integerConstant :: IntegerRank -> Signedness -> Integer -> Constant
integerConstant IntRank  Signed   = IntegerConstant . CInt   . fromInteger
integerConstant IntRank  Unsigned = IntegerConstant . CUInt  . fromInteger
integerConstant LongRank Signed   = IntegerConstant . CLong  . fromInteger
integerConstant LongRank Unsigned = IntegerConstant . CULong . fromInteger

characterConstant :: CharacterKind -> Integer -> Constant
characterConstant UnsignedCharacter = IntegerConstant . CUChar . fromInteger
characterConstant _                 = IntegerConstant . CChar . fromInteger

floatingConstant :: FloatingRank -> Double -> Constant
floatingConstant DoubleRank = FloatingConstant . CDouble

zeroConstant :: CType -> Maybe Constant
zeroConstant VoidType = Nothing
zeroConstant AggregateType {} = Nothing
zeroConstant (IntegerType rank signedness) = Just $ integerConstant rank signedness 0
zeroConstant (CharacterType kind) = Just $ characterConstant kind 0
zeroConstant (FloatingType rank) = Just $ floatingConstant rank 0
zeroConstant PointerType {} = Nothing
zeroConstant ArrayType {} = Nothing
zeroConstant (FunctionType _ _) = Nothing

oneConstant :: CType -> Maybe Constant
oneConstant VoidType = Nothing
oneConstant AggregateType {} = Nothing
oneConstant (IntegerType rank signedness) = Just $ integerConstant rank signedness 1
oneConstant (CharacterType kind) = Just $ characterConstant kind 1
oneConstant (FloatingType rank) = Just $ floatingConstant rank 1
oneConstant PointerType {} = Nothing
oneConstant ArrayType {} = Nothing
oneConstant (FunctionType _ _) = Nothing

instance PrettyPrinter Constant where
  pretty :: Constant -> T.Text
  pretty (IntegerConstant (CInt   value))   = pretty value
  pretty (IntegerConstant (CChar  value))   = pretty (toInteger value)
  pretty (IntegerConstant (CUChar value))   = pretty (toInteger value)
  pretty (IntegerConstant (CUInt  value))   = pretty value <> "u"
  pretty (IntegerConstant (CLong  value))   = pretty value <> "l"
  pretty (IntegerConstant (CULong value))   = pretty value <> "ul"
  pretty (FloatingConstant (CDouble value)) = pretty value
