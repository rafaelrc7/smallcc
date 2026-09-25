{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes        #-}

module Language.C.Constant (Constant (..), CIntegerConstant(..), constantType, constantVal, constantInteger, constantMap, constantZip, constantZip') where

import           Control.Applicative (Alternative (empty))
import           Data.Bits           (Bits)
import           Data.Int            (Int32, Int64)
import qualified Data.Text           as T
import           Language.C.Type     (CType (IntegerType), IntegerRank (..),
                                      Signedness (..))
import           Pretty              (PrettyPrinter (..))

newtype Constant
  = IntegerConstant CIntegerConstant
  deriving (Show, Eq, Ord)

data CIntegerConstant
  = CInt Int32
  | CLong Int64
  deriving (Show, Eq, Ord)

constantType :: Constant -> CType
constantType (IntegerConstant (CInt _))  = IntegerType IntRank Signed
constantType (IntegerConstant (CLong _)) = IntegerType LongRank Signed

constantVal :: Num a => Constant -> a
constantVal (IntegerConstant (CInt v))  = fromIntegral v
constantVal (IntegerConstant (CLong v)) = fromIntegral v

constantInteger :: Constant -> Integer
constantInteger = constantVal

constantMap :: (forall a. (Integral a, Bits a) => a -> a) -> Constant -> Constant
constantMap f (IntegerConstant (CInt v))  = IntegerConstant (CInt (f v))
constantMap f (IntegerConstant (CLong v)) = IntegerConstant (CLong (f v))

constantZip :: (Applicative f, Alternative f) => (forall a. (Integral a, Bits a) => a -> a -> f a) -> Constant -> Constant -> f Constant
constantZip f (IntegerConstant (CInt v1)) (IntegerConstant (CInt v2)) =
  IntegerConstant . CInt <$> f v1 v2
constantZip f (IntegerConstant (CLong v1)) (IntegerConstant (CLong v2)) =
  IntegerConstant . CLong <$> f v1 v2
constantZip _ _ _ = empty

constantZip' :: (Applicative f, Alternative f) => (forall a. (Integral a, Bits a) => a -> a -> a) -> Constant -> Constant -> f Constant
constantZip' f = constantZip ((pure .) . f)

instance PrettyPrinter Constant where
  pretty :: Constant -> T.Text
  pretty (IntegerConstant (CInt value))  = pretty value
  pretty (IntegerConstant (CLong value)) = pretty value <> "l"

